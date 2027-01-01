#!/usr/bin/env python3
"""Qualify purpose-specific checked scientific plans without scientific execution."""

from __future__ import annotations

import argparse
from datetime import datetime, timezone
import json
import os
from pathlib import Path
import platform
import re
import shutil
import sys
import tarfile

from run_p6_m1_qualification import (
    BOOK_COMMIT, REFERENCE_COMMIT, Runner, digest, git, require, save_json,
    verify_custody as verify_reference_and_source,
)


ROOT = Path(__file__).resolve().parents[1]
SCOPE = Path("planning/phase6/m1-checked-plans")
MANIFEST = SCOPE / "source-manifest.sha256"
ADOPTED_FOUNDATIONS = "e3760731b70c684971959a44ab2ee6200717abe5"
NATIVE_VERSION = "0.1.0-dev.2"


def native_inventory() -> set[str]:
    files = {".github/workflows/p6-m1-native-entry.yml",
             ".github/workflows/p6-m1-checked-plans.yml",
             "tools/run_p6_m1_qualification.py", "tools/run_p6_m1_checked_qualification.py"}
    for directory in ("native", "qualification/p6-m1-native-entry",
                      "qualification/p6-m1-checked-plans", "planning/phase6"):
        for path in (ROOT / directory).rglob("*"):
            relative = path.relative_to(ROOT)
            if "target" in relative.parts or "__pycache__" in relative.parts or relative == MANIFEST:
                continue
            if path.is_file():
                files.add(relative.as_posix())
    return files


def verify_custody() -> dict:
    result = verify_reference_and_source(MANIFEST, native_inventory)
    require(git("merge-base", ADOPTED_FOUNDATIONS, "HEAD") == ADOPTED_FOUNDATIONS,
            "Candidate does not descend from adopted foundations")
    original = ROOT / "SimLang/inst/examples/m1/NormalLocationAndVariance.siml"
    copied = ROOT / "native/examples/NormalLocationAndVariance.sl"
    require(original.read_bytes() == copied.read_bytes(), "Native Normal planning example differs")
    result["adopted_foundations"] = ADOPTED_FOUNDATIONS
    result["normal_example_sha256"] = digest(copied)
    return result


def package_binary(evidence: Path, binary: Path, identity: dict) -> dict:
    name = f"simlang-{NATIVE_VERSION}-linux-x86_64"
    bundle = evidence / name
    bundle.mkdir()
    for command in ("simlang", "simLang"):
        shutil.copyfile(binary, bundle / command)
        (bundle / command).chmod(0o755)
    (bundle / "examples").mkdir()
    for example in ("SampleMeanDemo.sl", "NormalLocationAndVariance.sl"):
        shutil.copyfile(ROOT / "native/examples" / example, bundle / "examples" / example)
    shutil.copyfile(ROOT / "native/LICENSE", bundle / "LICENSE")
    shutil.copyfile(ROOT / SCOPE / "IDENTITY_SCHEMA.md", bundle / "IDENTITY_SCHEMA.md")
    (bundle / "unicode-notices").mkdir()
    for notice in ("LICENSE.txt", "NOTICE.txt"):
        shutil.copyfile(ROOT / "native/profiles/unicode" / notice, bundle / "unicode-notices" / notice)
    (bundle / "README.md").write_text(
        f"# SimLang checked plans {NATIVE_VERSION}\n\n"
        "Target profile: Ubuntu24.04 x86_64, Rust1.101.0. This is a Linux binary.\n"
        "The platform C runtime is required; R and Python are qualification tools only.\n\n"
        "```sh\n./simLang capabilities\n"
        "./simLang check examples/SampleMeanDemo.sl\n"
        "./simLang plan examples/NormalLocationAndVariance.sl\n```\n\n"
        "Use --study NAME to choose among multiple study declarations. This profile binds\n"
        "study, execute and report declarations from one module. --syntax-only preserves\n"
        "the structural frontend inspection. Printed plans are inspection descriptors,\n"
        "not importable runtime handles or dispatch credentials.\n\n"
        "Planning creates no store or stream assignment. Scientific realization, admission,\n"
        "durable evidence, recovery and reporting remain subsequent M1 work. run FILE\n"
        "returns NATIVE_EXECUTION_UNAVAILABLE. Full M1 acceptance is not closed.\n\n"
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
    if not args.allow_development_tree:
        require(not git("status", "--porcelain", "--untracked-files=all"), "A clean source checkout is required")
        require(not os.environ.get("GITHUB_SHA") or os.environ["GITHUB_SHA"] == head,
                "GitHub source identity differs")
    in_github = os.environ.get("GITHUB_ACTIONS") == "true"
    os_release = platform.freedesktop_os_release()
    if in_github:
        require(not args.allow_development_tree, "GitHub cannot qualify a development tree")
        require(os_release.get("ID") == "ubuntu" and os_release.get("VERSION_ID") == "24.04",
                "GitHub OS profile differs")
        require(os.environ.get("GITHUB_REF") == "refs/heads/phase6/m1-checked-plans"
                and os.environ.get("GITHUB_RUN_ID") and os.environ.get("GITHUB_RUN_ATTEMPT"),
                "GitHub branch or occurrence identity differs")
    build_commit = "development-uncommitted" if args.allow_development_tree else head
    build = evidence.parent / f"{evidence.name}-build"
    require(not build.exists(), "Build path exists; preserve it and choose a fresh attempt path")
    library = build / "r-oracle-library"
    env = dict(os.environ, CARGO_TARGET_DIR=str(build), SIMLANG_BUILD_COMMIT=build_commit,
               CARGO_NET_OFFLINE="true", PYTHONDONTWRITEBYTECODE="1", R_LIBS_USER=str(library))
    runner = Runner(evidence, env, report)
    report.update(source_commit=head, build_commit=build_commit,
                  development_only=args.allow_development_tree,
                  qualification_context="github-linux" if in_github else "local-preflight",
                  operating_system=os_release,
                  github={key: os.environ.get(key) for key in
                          ("GITHUB_RUN_ID", "GITHUB_RUN_ATTEMPT", "GITHUB_SHA", "GITHUB_REF")})
    before = verify_custody()
    save_json(evidence / "source-custody-before.json", before)
    report["source_custody"] = before
    rust = runner.command("rust-toolchain", ["rustc", "--version", "--verbose"]).decode()
    require(re.search(r"^release: 1\.101\.0$", rust, re.MULTILINE) is not None
            and "host: x86_64-unknown-linux-gnu" in rust, "Rust toolchain/profile differs")
    runner.command("cargo-toolchain", ["cargo", "--version"])
    r_version = runner.command("r-toolchain", [args.rscript, "--vanilla", "-e", "cat(as.character(getRversion()))"])
    require(r_version.strip() == b"4.5.2", "Frozen oracle requires R4.5.2")
    native = ROOT / "native"
    runner.command("cargo-format", ["cargo", "fmt", "--all", "--", "--check"], cwd=native)
    runner.command("cargo-clippy", ["cargo", "clippy", "--workspace", "--all-targets", "--locked", "--offline", "--", "-D", "warnings"], cwd=native)
    tests = runner.command("cargo-tests", ["cargo", "test", "--workspace", "--all-targets", "--locked", "--offline"], cwd=native)
    counts = re.findall(rb"test result: ok\. (\d+) passed; 0 failed; (\d+) ignored", tests)
    require(counts and sum(int(passed) for passed, _ in counts) >= 81
            and all(int(ignored) == 0 for _, ignored in counts), "Native regression counts or ignored controls differ")
    report["rust_test_functions_passed"] = sum(int(passed) for passed, _ in counts)
    runner.command("cargo-release", ["cargo", "build", "--workspace", "--release", "--bins", "--examples", "--locked", "--offline"], cwd=native)
    binary = build / "release/simlang"
    vectors = build / "release/examples/rng_vectors"
    baseline = ROOT / "qualification/p6-m1-native-entry"
    runner.command("frozen-r-frontend", [args.rscript, "--vanilla", str(baseline / "export_r_frontend.R"), "--repo-root", str(ROOT), "--output", str(evidence / "r-frontend.json")])
    runner.command("frozen-r-rng", [args.rscript, "--vanilla", str(baseline / "export_r_rng.R"), "--repo-root", str(ROOT), "--output", str(evidence / "r-rng.json")])
    runner.command("frontend-parity", [sys.executable, "-B", str(baseline / "verify_frontend.py"), "--reference", str(evidence / "r-frontend.json"), "--executable", str(binary), "--output", str(evidence / "frontend-verification.json")])
    runner.command("rng-parity", [sys.executable, "-B", str(baseline / "verify_rng.py"), "--r-reference", str(evidence / "r-rng.json"), "--executable", str(vectors), "--output", str(evidence / "rng-verification.json")])
    fixture = ROOT / "qualification/p6-m1-checked-plans"
    runner.command("oracle-dependency", [args.rscript, "--vanilla", str(fixture / "install_oracle_dependency.R"), "--library", str(library), "--output", str(evidence / "digest-dependency.json")], timeout=480)
    runner.command("frozen-r-checked", [args.rscript, "--vanilla", str(fixture / "export_r_checked.R"), "--repo-root", str(ROOT), "--output", str(evidence / "r-checked.json")])
    runner.command("checked-parity", [sys.executable, "-B", str(fixture / "verify_checked.py"), "--reference", str(evidence / "r-checked.json"), "--executable", str(binary), "--output", str(evidence / "checked-verification.json")])
    results = {name: json.loads((evidence / filename).read_bytes()) for name, filename in
               (("frontend", "frontend-verification.json"), ("randomization", "rng-verification.json"),
                ("checked_plans", "checked-verification.json"))}
    require(all(value["status"] == "PASS" for value in results.values())
            and results["randomization"]["frozen_r_compared"] is True, "An independent comparison did not pass")
    isolated = {"PATH": "/simlang-no-host-runtimes", "LANG": "C.UTF-8"}
    working = evidence / "standalone-working-directory"
    working.mkdir()
    capabilities = json.loads(runner.command("standalone-capabilities", [str(binary), "capabilities"], cwd=working, environment=isolated))
    require(capabilities["build_commit"] == build_commit and capabilities["version"] == NATIVE_VERSION
            and capabilities["reference_commit"] == REFERENCE_COMMIT and capabilities["book_commit"] == BOOK_COMMIT,
            "Native binary identity differs")
    require(capabilities["scientific_typing"] is True and capabilities["plan_verification"] is True,
            "Checked-plan capabilities missing")
    for flag in ("runtime_ready", "plan_ready", "scientific_execution", "scientific_admission", "dispatch_authorized"):
        require(capabilities[flag] is False, f"Unsupported capability claim: {flag}")
    for command in ("check", "plan"):
        output = json.loads(runner.command(f"standalone-{command}", [str(binary), command, str(ROOT / "native/examples/SampleMeanDemo.sl")], cwd=working, environment=isolated))
        require(output["scientific_typing"] is True and output["plan_verified"] is True, "Static verification missing")
        for flag in ("runtime_ready", "plan_ready", "scientific_execution", "scientific_admission", "dispatch_authorized"):
            require(output[flag] is False, f"Static request claimed runtime authority: {flag}")
    runner.command("standalone-run-refusal", [str(binary), "run", "missing.sl"], cwd=working, expected_exit=4, environment=isolated)
    refusal = json.loads((evidence / "standalone-run-refusal.stderr").read_bytes())
    require(refusal["code"] == "NATIVE_EXECUTION_UNAVAILABLE" and not list(working.iterdir()), "Static operations mutated the working directory")
    dynamic = runner.command("binary-dependencies", ["ldd", str(binary)]).decode()
    require("not found" not in dynamic and not re.search(r"libR\.|libpython", dynamic), "Unexpected binary dependency")
    after = verify_custody()
    require(after == before, "Sources changed during qualification")
    save_json(evidence / "source-custody-after.json", after)
    if not args.allow_development_tree:
        require(not git("status", "--porcelain", "--untracked-files=all"), "Qualification modified source")
    identity = {"schema": "SimLangNativeBuild/v0.2", "native_version": NATIVE_VERSION,
                "build_commit": build_commit, "source_manifest_sha256": before["native_source_manifest_sha256"],
                "reference_commit": REFERENCE_COMMIT, "reference_version": "0.0.0.9214", "book_commit": BOOK_COMMIT,
                "adopted_foundations": ADOPTED_FOUNDATIONS, "rust": rust, "R_oracle": "4.5.2",
                "platform": platform.platform(), "development_only": args.allow_development_tree,
                "qualification_context": report["qualification_context"], "github": report["github"],
                "scientific_execution": False, "initial_m1_acceptance": False}
    report["delivery"] = package_binary(evidence, binary, identity)
    report.update(status="PASS", verification_reports={name: {key: value for key, value in result.items()
                    if key not in {"cases", "invalid_requests", "raw_output"}} for name, result in results.items()},
                  initial_m1_acceptance=False, scientific_simulations=0, fit_attempts=0,
                  planning_primitive_words=0, planning_stream_assignments=0)


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--evidence-dir", type=Path, required=True)
    parser.add_argument("--rscript", default="Rscript")
    parser.add_argument("--allow-development-tree", action="store_true")
    args = parser.parse_args()
    evidence = args.evidence_dir.resolve()
    require(not evidence.is_relative_to(ROOT) and not evidence.exists(), "Use a fresh evidence path outside source")
    evidence.mkdir(parents=True)
    report = {"schema": "SimLang-P6-M1-CheckedPlansQualification-v1", "status": "RUNNING",
              "started_utc": datetime.now(timezone.utc).isoformat(), "steps": []}
    result = 1
    try:
        run(args, evidence, report)
        result = 0
    except Exception as error:
        report.update(status="FAIL", error=f"{type(error).__name__}: {error}")
        print(f"FAIL {report['error']}", file=sys.stderr, flush=True)
    finally:
        report["finished_utc"] = datetime.now(timezone.utc).isoformat()
        save_json(evidence / "qualification.json", report)
        entries = [(digest(path), path.relative_to(evidence).as_posix())
                   for path in sorted(evidence.rglob("*")) if path.is_file()]
        (evidence / "EVIDENCE_SHA256SUMS").write_text("".join(f"{sha}  {name}\n" for sha, name in entries), encoding="utf-8")
    print(f"{report['status']} P6-M1 checked plans; evidence: {evidence}", flush=True)
    return result


if __name__ == "__main__":
    raise SystemExit(main())
