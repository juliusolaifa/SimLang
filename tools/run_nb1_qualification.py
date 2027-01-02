"""Qualify the installed NB1 inspection interface against a pinned native binary."""

import argparse
import hashlib
import importlib.metadata
import json
import os
from pathlib import Path
import platform
import shutil
import subprocess
import sys
import tempfile
import time
import zipfile


ROOT = Path(__file__).resolve().parents[1]
PROFILE = json.loads((ROOT / "planning/phase6/nb1/profile.json").read_text())
SOURCE_MANIFEST = "planning/phase6/nb1/source-manifest.sha256"
BASE_TREE = "adccbb5b807477ec2e63017bca70b8bc74670025"
NATIVE_ARCHIVE_SHA = "1f36431cf8680f03b3c04a60a3763ec422c545444423d2144f1045df0863d096"
BINARY_SHA = "e98fa1324ce9c4ca5ab108c1aab73a478295ddc73e6db5f993e47549493a6d1c"


def require(ok, message):
    if not ok:
        raise RuntimeError(message)


def sha(data):
    return hashlib.sha256(data).hexdigest()


def git(*args):
    return subprocess.check_output(["git", "-C", str(ROOT), *args])


def save_json(path, value):
    path.write_text(json.dumps(value, indent=2, ensure_ascii=False) + "\n", encoding="utf-8")


def tree(ref):
    rows = {}
    for entry in git("ls-tree", "-rz", ref).split(b"\0"):
        if entry:
            metadata, name = entry.split(b"\t", 1)
            rows[name.decode()] = metadata.decode().split()
    return rows


def custody(destination, phase):
    require(PROFILE["baseline_tree"] == BASE_TREE, "profile baseline mismatch")
    before, after = tree(BASE_TREE), tree("HEAD")
    require(len(before) == PROFILE["baseline_blobs"], "baseline inventory count mismatch")
    changed = [p for p, record in before.items() if after.get(p) != record]
    require(not changed, "baseline entries changed: " + repr(changed))
    for path, expected in (("native", PROFILE["native_tree"]), ("SimLang", PROFILE["frozen_r_tree"])):
        require(git("rev-parse", "HEAD:" + path).decode().strip() == expected,
                "preserved subtree changed: " + path)
    require(not git("status", "--porcelain", "--untracked-files=no"), "tracked source is dirty")
    manifest = {}
    for line in (ROOT / SOURCE_MANIFEST).read_text().splitlines():
        digest, name = line.split("  ", 1)
        require(name not in manifest, "duplicate source manifest entry")
        require(not Path(name).is_absolute() and ".." not in Path(name).parts, "unsafe source path")
        manifest[name] = digest
    additions = set(after) - set(before)
    require(additions == set(manifest) | {SOURCE_MANIFEST}, "source manifest does not match all additions")
    allowed_files = {"tools/run_nb1_qualification.py", ".github/workflows/p6-nb1-inspection.yml",
                     "planning/phase6/adoptions/nb0.md"}
    prefixes = ("interfaces/notebook/", "qualification/nb1/", "planning/phase6/nb1/")
    require(all(p in allowed_files or p.startswith(prefixes) for p in additions), "addition outside NB1 scope")
    for name, digest in manifest.items():
        require(after[name][:2] == ["100644", "blob"], "unexpected source mode/type")
        require(sha((ROOT / name).read_bytes()) == digest, "source fingerprint mismatch: " + name)
    head = git("rev-parse", "HEAD").decode().strip()
    if os.environ.get("GITHUB_ACTIONS") == "true":
        require(head == os.environ.get("GITHUB_SHA"), "trigger/checkout identity mismatch")
        require(os.environ.get("GITHUB_REPOSITORY") == "juliusolaifa/SimLang", "repository mismatch")
        require(os.environ.get("GITHUB_REF_NAME") == PROFILE["branch"], "branch mismatch")
        require(os.environ.get("GITHUB_EVENT_NAME") == "push", "event mismatch")
        git("merge-base", "--is-ancestor", PROFILE["baseline_commit"], head)
    result = {"commit": head, "tree": git("rev-parse", "HEAD^{tree}").decode().strip(),
              "baseline_commit": PROFILE["baseline_commit"], "baseline_tree": BASE_TREE,
              "preserved_entries": len(before), "new_sources": len(additions),
              "sources": manifest, "native_tree": PROFILE["native_tree"],
              "frozen_r_tree": PROFILE["frozen_r_tree"]}
    save_json(destination / ("source-custody-" + phase + ".json"), result)
    return result


def run(destination, label, args, cwd, env=None, timeout=120):
    started = time.monotonic()
    record = {"command": [str(a) for a in args], "cwd": str(cwd), "timeout_seconds": timeout}
    with (destination / (label + ".stdout")).open("wb") as stdout, \
            (destination / (label + ".stderr")).open("wb") as stderr:
        try:
            p = subprocess.run(args, cwd=cwd, env=env, stdout=stdout, stderr=stderr, timeout=timeout)
            record["exit_code"] = p.returncode
        except subprocess.TimeoutExpired:
            record["exit_code"] = None
            record["timed_out"] = True
    record["elapsed_seconds"] = round(time.monotonic() - started, 4)
    save_json(destination / (label + ".command.json"), record)
    require(record["exit_code"] == 0, label + " failed; retained stdout/stderr contain the result")
    print("PASS:", label, flush=True)


def qualify(archive, output):
    require(sys.version_info[:2] == (3, 12), "NB1 requires the pinned Python 3.12 profile")
    require(platform.system() == "Linux" and platform.machine() == "x86_64", "unsupported platform")
    initial = custody(output, "before")
    wheels = json.loads((ROOT / "interfaces/notebook/dependency-wheels.json").read_text())["wheels"]
    dependencies = {}
    for wheel in wheels:
        installed = importlib.metadata.version(wheel["name"])
        require(installed == wheel["version"], "dependency version mismatch: " + wheel["name"])
        dependencies[wheel["name"]] = installed
    save_json(output / "dependencies.json", {"python": sys.version, "platform": platform.platform(),
                                            "locked_distributions": dependencies})
    require(PROFILE["native_archive_sha256"] == NATIVE_ARCHIVE_SHA, "archive pin mismatch")
    require(archive.stat().st_size == PROFILE["native_archive_bytes"], "native archive size mismatch")
    require(sha(archive.read_bytes()) == NATIVE_ARCHIVE_SHA, "native archive fingerprint mismatch")
    require(PROFILE["native_binary_sha256"] == BINARY_SHA, "native binary pin mismatch")
    with zipfile.ZipFile(archive) as z:
        name = PROFILE["native_binary_member"]
        require(z.namelist().count(name) == 1, "native binary member is absent or ambiguous")
        payload = z.read(name)
    require(len(payload) == PROFILE["native_binary_bytes"] and sha(payload) == BINARY_SHA,
            "published native binary differs")
    native = output / "native"
    native.mkdir()
    binary = native / "simlang"
    binary.write_bytes(payload)
    binary.chmod(0o755)
    save_json(output / "native-custody.json", {
        "artifact_id": PROFILE["native_artifact"], "run_id": PROFILE["native_run"],
        "run_attempt": PROFILE["native_attempt"], "archive_bytes": archive.stat().st_size,
        "archive_sha256": NATIVE_ARCHIVE_SHA, "binary_member": name,
        "binary_bytes": len(payload), "binary_sha256": BINARY_SHA,
        "native_version": PROFILE["native_version"], "native_build": PROFILE["native_build"],
        "native_rebuilt": False})
    env = os.environ.copy()
    env.pop("PYTHONPATH", None)
    env.pop("PYTHONHOME", None)
    env.pop("GH_TOKEN", None)
    env.pop("GITHUB_TOKEN", None)
    env["PYTHONNOUSERSITE"] = "1"
    run(output, "native-capabilities", [str(binary), "capabilities"], output, env)
    capabilities = json.loads((output / "native-capabilities.stdout").read_text())
    require(capabilities["version"] == PROFILE["native_version"] and
            capabilities["build_commit"] == PROFILE["native_build"], "native discovery mismatch")
    require(all(capabilities[name] is False for name in
                ["runtime_ready", "plan_ready", "dispatch_authorized", "scientific_execution", "scientific_admission"]),
            "native inspection capability mismatch")
    distribution = output / "distribution"
    distribution.mkdir()
    with tempfile.TemporaryDirectory(prefix="nb1-build-") as tmp:
        build_source = Path(tmp) / "package"
        shutil.copytree(ROOT / "interfaces/notebook", build_source,
                        ignore=shutil.ignore_patterns("build", "dist", "*.egg-info", "__pycache__", ".ipynb_checkpoints"))
        run(output, "package-build", [sys.executable, "-m", "build", "--no-isolation", "--wheel", "--sdist",
                                     "--outdir", str(distribution), str(build_source)], Path(tmp), env)
    built = list(distribution.glob("*.whl"))
    require(len(built) == 1, "ambiguous wheel output")
    run(output, "package-install", [sys.executable, "-m", "pip", "install", "--no-deps", "--force-reinstall", str(built[0])], output, env)
    run(output, "installed-package", [sys.executable, "-c",
        "import simlang_kernel,importlib.metadata,json;print(json.dumps({'path':simlang_kernel.__file__,'version':importlib.metadata.version('simlang-notebook')}))"], output, env)
    installed = json.loads((output / "installed-package.stdout").read_text())
    require(installed["version"] == PROFILE["package_version"], "installed package version mismatch")
    require(not Path(installed["path"]).resolve().is_relative_to(ROOT), "test would import source checkout")
    prefix = output / "kernel-prefix"
    run(output, "kernel-install", [sys.executable, "-m", "simlang_kernel.install", "--prefix", str(prefix),
                                  "--engine", str(binary), "--engine-sha256", BINARY_SHA], output, env)
    env["JUPYTER_PATH"] = str(prefix / "share/jupyter")
    # Connection files remain outside the published evidence and are removed.
    with tempfile.TemporaryDirectory(prefix="nb1-runtime-") as runtime:
        env["JUPYTER_RUNTIME_DIR"] = runtime
        run(output, "notebook-interface", [sys.executable, str(ROOT / "qualification/nb1/run.py"),
            "--engine", str(binary), "--kernel-prefix", str(prefix),
            "--kernel-name", PROFILE["kernel_name"], "--evidence-dir", str(output / "tests"),
            "--example-notebook", str(ROOT / "interfaces/notebook/examples/inspection.ipynb")],
            output, env, timeout=600)
    summary = json.loads((output / "tests/summary.json").read_text())
    require(summary.get("status") == "PASS", "independent interface harness did not pass")
    final = custody(output, "after")
    require(initial == final, "source custody changed during qualification")
    for name in ["README.md", "requirements-linux-py312.lock", "dependency-wheels.json"]:
        shutil.copyfile(ROOT / "interfaces/notebook" / name, distribution / name)
    (distribution / "examples").mkdir()
    shutil.copyfile(ROOT / "interfaces/notebook/examples/inspection.ipynb", distribution / "examples/inspection.ipynb")
    save_json(output / "qualification.json", {
        "status": "PASS", "scope": "NB1 installed notebook inspection profile only",
        "environment": "github-linux" if os.environ.get("GITHUB_ACTIONS") == "true" else "local-development",
        "commit": initial["commit"], "tree": initial["tree"],
        "run_id": os.environ.get("GITHUB_RUN_ID"), "run_attempt": os.environ.get("GITHUB_RUN_ATTEMPT"),
        "baseline_commit": PROFILE["baseline_commit"], "baseline_tree": BASE_TREE,
        "preserved_entries": initial["preserved_entries"], "new_sources": initial["new_sources"],
        "native_binary_sha256": BINARY_SHA, "dependency_distributions": len(dependencies),
        "installed_package": installed, "interface_summary": summary,
        "scientific_tests_run": 0, "scientific_units_run": 0, "native_builds_run": 0,
        "notebook_scientific_execution_qualified": False})
    print("PASS: NB1 installed inspection interface; source preservation; zero scientific work", flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--native-archive", type=Path, required=True)
    parser.add_argument("--evidence-dir", type=Path, required=True)
    args = parser.parse_args()
    output = args.evidence_dir.resolve()
    require(not output.is_relative_to(ROOT), "evidence must be outside the source checkout")
    output.mkdir(parents=True, exist_ok=True)
    require(not (output / "qualification.json").exists(), "refuse to overwrite prior qualification")
    try:
        qualify(args.native_archive.resolve(), output)
        status = 0
    except Exception as error:
        save_json(output / "qualification.json", {"status": "FAIL", "scope": "NB1 inspection interface",
                  "error_type": type(error).__name__, "error": str(error),
                  "run_id": os.environ.get("GITHUB_RUN_ID"), "run_attempt": os.environ.get("GITHUB_RUN_ATTEMPT")})
        print("FAIL:", type(error).__name__, str(error), file=sys.stderr, flush=True)
        status = 1
    finally:
        paths = sorted(p for p in output.rglob("*") if p.is_file() and p.name != "EVIDENCE_SHA256SUMS")
        (output / "EVIDENCE_SHA256SUMS").write_text("".join(
            f"{sha(p.read_bytes())}  {p.relative_to(output).as_posix()}\n" for p in paths), encoding="utf-8")
    return status


if __name__ == "__main__":
    sys.exit(main())
