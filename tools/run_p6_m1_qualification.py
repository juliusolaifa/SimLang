#!/usr/bin/env python3
"""Qualify the bounded P6-M1 native foundations increment and retain its evidence.

The native program never calls R or Python. These processes are independent
qualification oracles. This suite performs no scientific simulation or fit.
"""

from __future__ import annotations

import argparse
from datetime import datetime, timezone
import hashlib
import json
import os
from pathlib import Path
import platform
import re
import shutil
import subprocess
import sys
import tarfile
import time


ROOT = Path(__file__).resolve().parents[1]
SCOPE = Path("planning/phase6/m1-native-entry")
MANIFEST = SCOPE / "source-manifest.sha256"
REFERENCE_TREE = "66c0f8a02c523af97a73e98a0a19958871182e6b"
REFERENCE_COMMIT = "ee38b7f630baa7f152c7fde92af88762432a3879"
REFERENCE_MANIFEST = "78d8190c4015164b357052a5e2cff0700b9baa082b3a4d2271d0855f38d20883"
FROZEN_ADOPTION = "391cd2a2778f42d15cc3994d3a855b0ab7c8bed0"
BOOK_COMMIT = "4bf25f870b01f627a5acda1436beddf816824083"
WORKFLOW = Path(".github/workflows/p6-m1-native-entry.yml")


class QualificationError(Exception):
    pass


def require(condition: bool, message: str) -> None:
    if not condition:
        raise QualificationError(message)


def digest(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def save_json(path: Path, value: dict) -> None:
    path.write_text(json.dumps(value, ensure_ascii=False, sort_keys=True, indent=2) + "\n",
                    encoding="utf-8")


def git(*arguments: str) -> str:
    result = subprocess.run(["git", "-C", str(ROOT), *arguments], check=True,
                            capture_output=True, text=True, timeout=30)
    return result.stdout.strip()


def check_sha_manifest(path: Path, root: Path) -> dict[str, str]:
    entries: dict[str, str] = {}
    for line in path.read_text(encoding="utf-8").splitlines():
        match = re.fullmatch(r"([0-9a-f]{64})  (.+)", line)
        require(match is not None, f"Malformed source manifest line: {path}")
        sha, name = match.groups()
        relative = Path(name)
        require(not relative.is_absolute() and ".." not in relative.parts and name not in entries,
                f"Unsafe or duplicate manifest path: {name}")
        target = root / relative
        require(target.is_file() and not target.is_symlink(), f"Missing regular source file: {target}")
        require(digest(target) == sha, f"Source hash differs: {name}")
        entries[name] = sha
    return entries


def native_inventory() -> set[str]:
    files = {WORKFLOW.as_posix(), "tools/run_p6_m1_qualification.py"}
    for directory in (Path("native"), Path("qualification/p6-m1-native-entry"), SCOPE):
        for path in (ROOT / directory).rglob("*"):
            relative = path.relative_to(ROOT)
            if "target" in relative.parts or "__pycache__" in relative.parts or relative == MANIFEST:
                continue
            if path.is_file():
                files.add(relative.as_posix())
    return files


def verify_custody(manifest: Path = MANIFEST, inventory_function=native_inventory) -> dict:
    require(git("rev-parse", "HEAD:SimLang") == REFERENCE_TREE, "Frozen R package tree differs")
    require(git("rev-parse", f"{FROZEN_ADOPTION}:SimLang") == REFERENCE_TREE,
            "Frozen adoption package tree differs")
    package = ROOT / "SimLang"
    tracked: set[str] = set()
    for line in git("ls-tree", "-r", "HEAD:SimLang").splitlines():
        metadata, name = line.split("\t", 1)
        mode, kind, sha = metadata.split()
        target = package / name
        require(mode in {"100644", "100755"} and kind == "blob" and target.is_file()
                and not target.is_symlink(), f"Unexpected frozen package object: {name}")
        data = target.read_bytes()
        actual = hashlib.sha1(b"blob " + str(len(data)).encode("ascii") + b"\0" + data).hexdigest()
        require(actual == sha, f"Frozen package blob differs: {name}")
        tracked.add(name)
    inventory = {path.relative_to(package).as_posix() for path in package.rglob("*") if path.is_file()}
    require(inventory == tracked, "Frozen R package inventory differs")
    frozen_manifest = package / "inst/provenance/integrated-source.sha256"
    require(digest(frozen_manifest) == REFERENCE_MANIFEST, "Frozen source manifest identity differs")
    frozen_entries = check_sha_manifest(frozen_manifest, package)
    require(len(frozen_entries) == 218, "Frozen source manifest count differs")
    native_entries = check_sha_manifest(ROOT / manifest, ROOT)
    require(set(native_entries) == inventory_function(), "Native source manifest inventory differs")
    copied = []
    for name in ("compose.tsv", "nfd.tsv", "nfkd.tsv", "properties.tsv", "LICENSE.txt",
                 "NOTICE.txt", "SHA256SUMS"):
        original = package / "inst/unicode" / name
        native = ROOT / "native/profiles/unicode" / name
        require(original.read_bytes() == native.read_bytes(), f"Copied Unicode file differs: {name}")
        copied.append({"name": name, "sha256": digest(native)})
    return {"status": "PASS", "reference_version": "0.0.0.9214",
            "reference_commit": REFERENCE_COMMIT, "package_tree": REFERENCE_TREE,
            "package_blobs_verified": len(tracked), "frozen_source_hashes_verified": len(frozen_entries),
            "frozen_source_manifest_sha256": REFERENCE_MANIFEST,
            "native_source_files_verified": len(native_entries),
            "native_source_manifest_sha256": digest(ROOT / manifest), "unicode_copies": copied}


class Runner:
    def __init__(self, evidence: Path, environment: dict[str, str], report: dict):
        self.evidence = evidence
        self.environment = environment
        self.report = report

    def command(self, name: str, argv: list[str], *, cwd: Path = ROOT,
                timeout: int = 300, expected_exit: int = 0,
                environment: dict[str, str] | None = None) -> bytes:
        log = self.evidence / f"{name}.log"
        print(f"START {name}", flush=True)
        start = time.monotonic()
        entry = {"name": name, "argv": argv, "log": log.name, "expected_exit": expected_exit}
        self.report["steps"].append(entry)
        try:
            process = subprocess.run(argv, cwd=cwd, env=environment or self.environment,
                                     capture_output=True, check=False, timeout=timeout)
            # Preserve both channels separately when command output is a JSON transport.
            (self.evidence / f"{name}.stdout").write_bytes(process.stdout)
            (self.evidence / f"{name}.stderr").write_bytes(process.stderr)
            log.write_bytes(process.stdout + process.stderr)
            entry.update(exit=process.returncode, elapsed_seconds=round(time.monotonic() - start, 6))
            require(process.returncode == expected_exit,
                    f"{name}: exit {process.returncode}, expected {expected_exit}; see {log.name}")
        except subprocess.TimeoutExpired as error:
            log.write_bytes((error.stdout or b"") + (error.stderr or b""))
            entry.update(status="FAIL", timed_out=True,
                         elapsed_seconds=round(time.monotonic() - start, 6))
            raise QualificationError(f"{name}: exceeded {timeout}s") from error
        except Exception:
            entry["status"] = "FAIL"
            if log.exists():
                print(log.read_text(encoding="utf-8", errors="replace")[-12000:], flush=True)
            raise
        entry["status"] = "PASS"
        print(f"PASS {name} ({entry['elapsed_seconds']:.2f}s)", flush=True)
        return process.stdout


def package_binary(evidence: Path, binary: Path, identity: dict) -> dict:
    name = "simlang-0.1.0-dev.1-linux-x86_64"
    bundle = evidence / name
    bundle.mkdir()
    for command in ("simlang", "simLang"):
        shutil.copyfile(binary, bundle / command)
        (bundle / command).chmod(0o755)
    (bundle / "examples").mkdir()
    shutil.copyfile(ROOT / "native/examples/SampleMeanDemo.sl", bundle / "examples/SampleMeanDemo.sl")
    shutil.copyfile(ROOT / "native/LICENSE", bundle / "LICENSE")
    (bundle / "unicode-notices").mkdir()
    for notice in ("LICENSE.txt", "NOTICE.txt"):
        shutil.copyfile(ROOT / "native/profiles/unicode" / notice, bundle / "unicode-notices" / notice)
    (bundle / "README.md").write_text(
        "# SimLang native foundations 0.1.0-dev.1\n\n"
        "Target qualification profile: GitHub Ubuntu 24.04 x86_64, Rust 1.101.0.\n"
        "This Linux binary requires the platform C runtime; it does not require R or Python.\n"
        "It is not a macOS binary or a complete M1 execution release.\n\n"
        "```sh\n./simLang capabilities\n"
        "./simLang check --syntax-only examples/SampleMeanDemo.sl\n```\n\n"
        "`simlang` and `simLang` are byte-identical executables. Syntax success does not\n"
        "authorize scientific dispatch. `run FILE` returns exit 4 with\n"
        "`NATIVE_EXECUTION_UNAVAILABLE`; study execution is a later M1 increment.\n\n"
        f"Source commit: `{identity['build_commit']}`.\n"
        f"Qualification context: `{identity['qualification_context']}`.\n"
        f"Development preflight only: `{str(identity['development_only']).lower()}`.\n",
        encoding="utf-8")
    save_json(bundle / "BUILD.json", identity)
    entries = [(digest(path), path.relative_to(bundle).as_posix())
               for path in sorted(bundle.rglob("*")) if path.is_file()]
    (bundle / "SHA256SUMS").write_text("".join(f"{sha}  {path}\n" for sha, path in entries), encoding="utf-8")
    archive = evidence / f"{name}.tar.gz"
    with tarfile.open(archive, "w:gz") as stream:
        stream.add(bundle, arcname=name)
    sha = digest(archive)
    (evidence / f"{archive.name}.sha256").write_text(f"{sha}  {archive.name}\n", encoding="utf-8")
    return {"archive": archive.name, "sha256": sha, "payload_files": len(entries) + 1,
            "binary_sha256": digest(binary), "commands": ["simlang", "simLang"]}


def run(args: argparse.Namespace, evidence: Path, report: dict) -> None:
    head = git("rev-parse", "HEAD")
    require(re.fullmatch(r"[0-9a-f]{40}", head) is not None, "Missing Git source identity")
    if not args.allow_development_tree:
        require(not git("status", "--porcelain", "--untracked-files=all"), "Qualification requires a clean checkout")
        require(not os.environ.get("GITHUB_SHA") or os.environ["GITHUB_SHA"] == head,
                "GitHub event commit differs from checkout")
    build_commit = "development-uncommitted" if args.allow_development_tree else head
    in_github = os.environ.get("GITHUB_ACTIONS") == "true"
    context = "github-linux" if in_github else "local-preflight"
    os_release = platform.freedesktop_os_release()
    if in_github:
        require(not args.allow_development_tree, "GitHub qualification cannot allow a development tree")
        require(os_release.get("ID") == "ubuntu" and os_release.get("VERSION_ID") == "24.04",
                "The GitHub qualification OS profile differs")
        require(os.environ.get("GITHUB_REF") == "refs/heads/phase6/m1-native-entry"
                and os.environ.get("GITHUB_RUN_ID") and os.environ.get("GITHUB_RUN_ATTEMPT"),
                "GitHub qualification identity is incomplete or has the wrong branch")
    build = evidence.parent / f"{evidence.name}-build"
    require(not build.exists(), f"Build directory already exists; preserve it and choose a fresh evidence path: {build}")
    env = dict(os.environ, CARGO_TARGET_DIR=str(build), SIMLANG_BUILD_COMMIT=build_commit,
               CARGO_NET_OFFLINE="true", PYTHONDONTWRITEBYTECODE="1")
    runner = Runner(evidence, env, report)
    report.update(source_commit=head, build_commit=build_commit,
                  development_only=args.allow_development_tree,
                  qualification_context=context, operating_system=os_release,
                  github={key: os.environ.get(key) for key in
                          ("GITHUB_RUN_ID", "GITHUB_RUN_ATTEMPT", "GITHUB_SHA", "GITHUB_REF")})
    before = verify_custody()
    save_json(evidence / "source-custody-before.json", before)
    report["source_custody"] = before
    rust = runner.command("rust-toolchain", ["rustc", "--version", "--verbose"]).decode()
    require(re.search(r"^release: 1\.101\.0$", rust, re.MULTILINE) is not None, "Rust toolchain differs")
    require("host: x86_64-unknown-linux-gnu" in rust, "This qualification profile requires Linux x86_64")
    runner.command("cargo-toolchain", ["cargo", "--version"])
    r_version = runner.command("r-toolchain", [args.rscript, "--vanilla", "-e", "cat(as.character(getRversion()))"])
    require(r_version.strip() == b"4.5.2", "The frozen oracle requires exactly R 4.5.2")
    native = ROOT / "native"
    runner.command("cargo-format", ["cargo", "fmt", "--all", "--", "--check"], cwd=native)
    runner.command("cargo-clippy", ["cargo", "clippy", "--workspace", "--all-targets", "--locked", "--offline", "--", "-D", "warnings"], cwd=native)
    tests = runner.command("cargo-tests", ["cargo", "test", "--workspace", "--all-targets", "--locked", "--offline"], cwd=native)
    counts = re.findall(rb"test result: ok\. (\d+) passed; 0 failed; (\d+) ignored", tests)
    require(counts and sum(int(passed) for passed, _ in counts) >= 44
            and all(int(ignored) == 0 for _, ignored in counts), "Native test counts or ignored controls differ")
    report["rust_test_functions_passed"] = sum(int(passed) for passed, _ in counts)
    runner.command("cargo-release", ["cargo", "build", "--workspace", "--release", "--bins", "--examples", "--locked", "--offline"], cwd=native)
    binary = build / "release/simlang"
    vectors = build / "release/examples/rng_vectors"
    fixture = ROOT / "qualification/p6-m1-native-entry"
    runner.command("frozen-r-frontend", [args.rscript, "--vanilla", str(fixture / "export_r_frontend.R"), "--repo-root", str(ROOT), "--output", str(evidence / "r-frontend.json")])
    runner.command("frozen-r-rng", [args.rscript, "--vanilla", str(fixture / "export_r_rng.R"), "--repo-root", str(ROOT), "--output", str(evidence / "r-rng.json")])
    runner.command("frontend-parity", [sys.executable, "-B", str(fixture / "verify_frontend.py"), "--reference", str(evidence / "r-frontend.json"), "--executable", str(binary), "--output", str(evidence / "frontend-verification.json")])
    runner.command("rng-parity", [sys.executable, "-B", str(fixture / "verify_rng.py"), "--r-reference", str(evidence / "r-rng.json"), "--executable", str(vectors), "--output", str(evidence / "rng-verification.json")])
    frontend = json.loads((evidence / "frontend-verification.json").read_bytes())
    rng = json.loads((evidence / "rng-verification.json").read_bytes())
    require(frontend["status"] == rng["status"] == "PASS" and rng["frozen_r_compared"] is True,
            "Independent reference comparisons did not pass")
    isolated = {"PATH": "/simlang-no-host-runtimes", "LANG": "C.UTF-8"}
    empty = evidence / "standalone-working-directory"
    empty.mkdir()
    capabilities = json.loads(runner.command("standalone-capabilities", [str(binary), "capabilities"], cwd=empty, environment=isolated))
    require(capabilities["build_commit"] == build_commit and capabilities["book_commit"] == BOOK_COMMIT
            and capabilities["reference_commit"] == REFERENCE_COMMIT, "Binary source identity differs")
    require(capabilities["bounds"] == {"source_bytes": 1048576, "tokens": 131072, "parser_depth": 100, "ast_depth": 100},
            "Public resource bounds differ")
    require(all(capabilities[key] is False for key in ("scientific_typing", "plan_ready", "scientific_execution", "scientific_admission", "dispatch_authorized")),
            "Binary makes an unsupported execution claim")
    runner.command("standalone-inspection", [str(binary), "check", "--syntax-only", str(ROOT / "native/examples/SampleMeanDemo.sl")], cwd=empty, environment=isolated)
    runner.command("standalone-run-refusal", [str(binary), "run", "missing.sl"], cwd=empty, expected_exit=4, environment=isolated)
    refusal = json.loads((evidence / "standalone-run-refusal.stderr").read_bytes())
    require(refusal["code"] == "NATIVE_EXECUTION_UNAVAILABLE" and refusal["scientific_work_started"] is False
            and not list(empty.iterdir()), "Unavailable run accessed or mutated the working directory")
    dynamic = runner.command("binary-dependencies", ["ldd", str(binary)]).decode()
    require("not found" not in dynamic and not re.search(r"libR\.|libpython", dynamic), "Unexpected native runtime dependency")
    after = verify_custody()
    require(after == before, "Sources changed during qualification")
    save_json(evidence / "source-custody-after.json", after)
    if not args.allow_development_tree:
        require(not git("status", "--porcelain", "--untracked-files=all"), "Qualification modified the checkout")
    identity = {"schema": "SimLangNativeBuild/v0.1", "native_version": "0.1.0-dev.1",
                "build_commit": build_commit, "source_manifest_sha256": before["native_source_manifest_sha256"],
                "reference_commit": REFERENCE_COMMIT, "reference_version": "0.0.0.9214",
                "book_commit": BOOK_COMMIT, "rust": rust, "R_oracle": "4.5.2",
                "platform": platform.platform(), "development_only": args.allow_development_tree,
                "qualification_context": context,
                "initial_m1_acceptance": False, "scientific_execution": False,
                "github": report["github"]}
    report["delivery"] = package_binary(evidence, binary, identity)
    report.update(frontend={key: frontend[key] for key in ("parsed_cases", "refused_cases", "tokens_compared", "located_ast_nodes_compared", "exact_value_comparisons")},
                  randomization={key: rng[key] for key in ("requests", "refusals", "exact_value_comparisons", "primitive_words_all_engines", "primitive_word_limit")},
                  standalone_runtime_check="PASS; host-language executables absent from PATH",
                  status="PASS", initial_m1_acceptance=False, scientific_simulations=0, fit_attempts=0)


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--evidence-dir", type=Path, required=True,
                        help="Fresh directory outside the checkout; failed attempts are retained")
    parser.add_argument("--rscript", default="Rscript")
    parser.add_argument("--allow-development-tree", action="store_true",
                        help="Local preflight only; never a committed qualification receipt")
    args = parser.parse_args()
    evidence = args.evidence_dir.resolve()
    require(not evidence.is_relative_to(ROOT), "Evidence must be outside the source checkout")
    require(not evidence.exists(), "Evidence path already exists; retain it and choose a new attempt path")
    evidence.mkdir(parents=True)
    report = {"schema": "SimLang-P6-M1-NativeFoundationsQualification-v1", "status": "RUNNING",
              "started_utc": datetime.now(timezone.utc).isoformat(), "steps": []}
    exit_code = 1
    try:
        run(args, evidence, report)
        exit_code = 0
    except Exception as error:
        report.update(status="FAIL", error=f"{type(error).__name__}: {error}")
        print(f"FAIL {report['error']}", file=sys.stderr, flush=True)
    finally:
        report["finished_utc"] = datetime.now(timezone.utc).isoformat()
        save_json(evidence / "qualification.json", report)
        hashes = [(digest(path), path.relative_to(evidence).as_posix())
                  for path in sorted(evidence.rglob("*")) if path.is_file()]
        (evidence / "EVIDENCE_SHA256SUMS").write_text("".join(f"{sha}  {path}\n" for sha, path in hashes), encoding="utf-8")
    print(f"{report['status']} P6-M1 native foundations; evidence: {evidence}", flush=True)
    return exit_code


if __name__ == "__main__":
    raise SystemExit(main())
