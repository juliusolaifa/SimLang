#!/usr/bin/env python3
"""Qualify governed observation and declared-method consumers with all adopted regressions."""

from __future__ import annotations

import argparse
from datetime import datetime, timezone
import json
import os
from pathlib import Path
import platform
import re
import shutil
import subprocess
import sys
import tarfile

from run_p6_m1_qualification import (
    BOOK_COMMIT, REFERENCE_COMMIT, Runner, digest, git, require, save_json,
    verify_custody as verify_reference_and_source,
)


ROOT = Path(__file__).resolve().parents[1]
SCOPE = Path("planning/phase6/m1-governed-consumers")
MANIFEST = SCOPE / "source-manifest.sha256"
ADOPTED_COMMITMENT = "186bb868ae902a51538abf7ace39ff028e968cba"
NATIVE_VERSION = "0.1.0-dev.7"


def native_inventory() -> set[str]:
    files = {".github/workflows/p6-m1-native-entry.yml",
             ".github/workflows/p6-m1-checked-plans.yml",
             ".github/workflows/p6-m1-serial-realization.yml",
             ".github/workflows/p6-m1-durable-begin.yml",
             ".github/workflows/p6-m1-governed-invocation.yml",
             ".github/workflows/p6-m1-admission-commit.yml",
             ".github/workflows/p6-m1-governed-consumers.yml",
             "tools/run_p6_m1_qualification.py", "tools/run_p6_m1_checked_qualification.py",
             "tools/run_p6_m1_realization_qualification.py",
             "tools/run_p6_m1_begin_qualification.py",
             "tools/run_p6_m1_invocation_qualification.py",
             "tools/run_p6_m1_commitment_qualification.py",
             "tools/run_p6_m1_consumer_qualification.py"}
    for directory in ("native", "qualification/p6-m1-native-entry",
                      "qualification/p6-m1-checked-plans",
                      "qualification/p6-m1-serial-realization", "qualification/p6-m1-durable-begin",
                      "qualification/p6-m1-governed-invocation",
                      "qualification/p6-m1-admission-commit", "qualification/p6-m1-governed-consumers",
                      "planning/phase6"):
        for path in (ROOT / directory).rglob("*"):
            relative = path.relative_to(ROOT)
            if "target" in relative.parts or "__pycache__" in relative.parts or relative == MANIFEST:
                continue
            if path.is_file():
                files.add(relative.as_posix())
    return files


def verify_custody() -> dict:
    result = verify_reference_and_source(MANIFEST, native_inventory)
    require(git("merge-base", ADOPTED_COMMITMENT, "HEAD") == ADOPTED_COMMITMENT,
            "Candidate does not descend from adopted generator commitment")
    original = ROOT / "SimLang/inst/examples/m1/NormalLocationAndVariance.siml"
    copied = ROOT / "native/examples/NormalLocationAndVariance.sl"
    require(original.read_bytes() == copied.read_bytes(), "Native Normal planning example differs")
    retained_paths = ["native/crates/simlang-engine/src/numerics.rs",
                      "native/crates/simlang-engine/src/rng.rs",
                      "native/crates/simlang-engine/src/exact.rs",
                      "native/crates/simlang-engine/tests/numerical_contracts.rs",
                      "native/crates/simlang-engine/tests/realization_contracts.rs",
                      "native/crates/simlang-engine/examples/realization_vectors.rs",
                      "native/examples",
                      "qualification/p6-m1-serial-realization",
                      "native/crates/simlang-engine/examples/begin_vectors.rs",
                      "qualification/p6-m1-durable-begin/qualification_profile.json",
                      "qualification/p6-m1-durable-begin/README.md",
                      "native/crates/simlang-engine/examples/invocation_vectors.rs",
                      "qualification/p6-m1-governed-invocation/qualification_profile.json",
                      "qualification/p6-m1-governed-invocation/README.md",
                      "native/crates/simlang-engine/examples/commitment_vectors.rs",
                      "qualification/p6-m1-admission-commit/qualification_profile.json",
                      "qualification/p6-m1-admission-commit/README.md"]
    require(not git("diff", ADOPTED_COMMITMENT, "--", *retained_paths),
            "Adopted numerical kernels, examples, thresholds, corpus or BEGIN driver/profile changed")
    evaluator_path = "native/crates/simlang-engine/src/realization.rs"
    original_evaluator = subprocess.check_output(
        ["git", "show", f"{ADOPTED_COMMITMENT}:{evaluator_path}"], cwd=ROOT)
    expected_evaluator = original_evaluator
    visibility_changes = (
        (b"enum Value {", b"pub(crate) enum Value {"),
        (b"    fn json(&self) -> Json {", b"    pub(crate) fn json(&self) -> Json {"),
        (b"fn eval(node: &Json, env: &BTreeMap<String, Result<Value>>) -> Result<Value> {",
         b"pub(crate) fn eval(node: &Json, env: &BTreeMap<String, Result<Value>>) -> Result<Value> {"),
        (b"fn validate_value(value: Value, ty: &Json) -> Result<Value> {",
         b"pub(crate) fn validate_value(value: Value, ty: &Json) -> Result<Value> {"),
    )
    for old, new in visibility_changes:
        require(expected_evaluator.count(old) == 1, "Ambiguous numerical visibility bridge")
        expected_evaluator = expected_evaluator.replace(old, new)
    require((ROOT / evaluator_path).read_bytes() == expected_evaluator,
            "Numerical evaluator changed beyond four crate-private visibility declarations")
    commitment_verifier_path = "qualification/p6-m1-admission-commit/verify_commitment.py"
    expected_commitment_verifier = subprocess.check_output(
        ["git", "show", f"{ADOPTED_COMMITMENT}:{commitment_verifier_path}"], cwd=ROOT)
    version_bridge_changes = (
        (b"    def __init__(self, repo, binary, reference, output):",
         b"    def __init__(self, repo, binary, reference, output, expected_version=NATIVE_VERSION):"),
        (b"        super().__init__(repo, binary, reference, output, expected_version=NATIVE_VERSION)",
         b"        super().__init__(repo, binary, reference, output, expected_version=expected_version)"),
        (b'    parser.add_argument("--evidence-dir", required=True, type=Path)\n',
         b'    parser.add_argument("--evidence-dir", required=True, type=Path)\n'
         b'    parser.add_argument("--native-version", default=NATIVE_VERSION)\n'),
        (b"        harness = Harness(repo, binary, reference, output)",
         b"        harness = Harness(repo, binary, reference, output, expected_version=args.native_version)"),
    )
    for old, new in version_bridge_changes:
        require(expected_commitment_verifier.count(old) == 1,
                "Ambiguous retained commitment verifier version bridge")
        expected_commitment_verifier = expected_commitment_verifier.replace(old, new)
    require((ROOT / commitment_verifier_path).read_bytes() == expected_commitment_verifier,
            "Retained commitment verifier changed beyond four explicit expected-version bridge edits")
    result["numerical_evaluator_algorithm_bytes_preserved"] = True
    result["numerical_evaluator_visibility_changes"] = len(visibility_changes)
    result["adopted_generator_commitment"] = ADOPTED_COMMITMENT
    result["retained_numerical_kernels_examples_and_profiles_unchanged"] = True
    result["retained_commitment_verifier_scientific_and_storage_checks_unchanged"] = True
    result["retained_commitment_verifier_default_native_version"] = "0.1.0-dev.6"
    result["retained_commitment_verifier_version_bridge_changes"] = len(version_bridge_changes)
    result["normal_example_sha256"] = digest(copied)
    return result


def package_binary(evidence: Path, binary: Path, driver: Path, begin_driver: Path,
                   invocation_driver: Path, commitment_driver: Path, consumer_driver: Path, identity: dict) -> dict:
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
    shutil.copyfile(ROOT / "planning/phase6/m1-checked-plans/IDENTITY_SCHEMA.md", bundle / "IDENTITY_SCHEMA.md")
    shutil.copyfile(ROOT / "planning/phase6/m1-durable-begin/CONTRACT.md", bundle / "BEGIN_SCOPE.md")
    shutil.copyfile(ROOT / "planning/phase6/m1-governed-invocation/CONTRACT.md", bundle / "INVOCATION_SCOPE.md")
    shutil.copyfile(ROOT / "planning/phase6/m1-admission-commit/CONTRACT.md", bundle / "COMMITMENT_SCOPE.md")
    shutil.copyfile(ROOT / SCOPE / "CONTRACT.md", bundle / "CONSUMER_SCOPE.md")
    shutil.copyfile(ROOT / "planning/phase6/m1-serial-realization/CONTRACT.md", bundle / "REALIZATION_SCOPE.md")
    (bundle / "qualification").mkdir()
    shutil.copyfile(driver, bundle / "qualification/realization_vectors")
    (bundle / "qualification/realization_vectors").chmod(0o755)
    shutil.copyfile(begin_driver, bundle / "qualification/begin_vectors")
    (bundle / "qualification/begin_vectors").chmod(0o755)
    shutil.copyfile(invocation_driver, bundle / "qualification/invocation_vectors")
    (bundle / "qualification/invocation_vectors").chmod(0o755)
    shutil.copyfile(commitment_driver, bundle / "qualification/commitment_vectors")
    (bundle / "qualification/commitment_vectors").chmod(0o755)
    shutil.copyfile(consumer_driver, bundle / "qualification/consumer_vectors")
    (bundle / "qualification/consumer_vectors").chmod(0o755)
    shutil.copyfile(ROOT / "qualification/p6-m1-serial-realization/numerical_profile.json",
                    bundle / "qualification/numerical_profile.json")
    shutil.copyfile(ROOT / "qualification/p6-m1-durable-begin/qualification_profile.json",
                    bundle / "qualification/begin_profile.json")
    shutil.copyfile(ROOT / "qualification/p6-m1-governed-invocation/qualification_profile.json",
                    bundle / "qualification/invocation_profile.json")
    shutil.copyfile(ROOT / "qualification/p6-m1-admission-commit/qualification_profile.json",
                    bundle / "qualification/commitment_profile.json")
    shutil.copyfile(ROOT / "qualification/p6-m1-governed-consumers/qualification_profile.json",
                    bundle / "qualification/consumer_profile.json")
    (bundle / "unicode-notices").mkdir()
    for notice in ("LICENSE.txt", "NOTICE.txt"):
        shutil.copyfile(ROOT / "native/profiles/unicode" / notice, bundle / "unicode-notices" / notice)
    (bundle / "README.md").write_text(
        f"# SimLang governed consumer qualification {NATIVE_VERSION}\n\n"
        "Target profile: Ubuntu24.04 x86_64, Rust1.101.0. This is a Linux binary.\n"
        "The platform C runtime is required; R and Python are qualification tools only.\n\n"
        "```sh\n./simLang capabilities\n"
        "./simLang check examples/SampleMeanDemo.sl\n"
        "./simLang plan examples/NormalLocationAndVariance.sl\n```\n\n"
        "Use --study NAME to choose among multiple study declarations. This profile binds\n"
        "study, execute and report declarations from one module. --syntax-only preserves\n"
        "the structural frontend inspection. Printed plans are inspection descriptors,\n"
        "not importable runtime handles or dispatch credentials.\n\n"
        "Planning creates no store or stream assignment. A separate development driver\n"
        "realizes bounded source-derived numerical candidates in memory:\n\n"
        "```sh\n./qualification/realization_vectors examples/NormalLocationAndVariance.sl\n```\n\n"
        "The driver is for numerical qualification. Its receipts do not authorize dispatch,\n"
        "scientific admission or commitment. It never opens a source execute/report store.\n"
        "A separate begin_vectors development driver qualifies occurrence registration\n"
        "and durable generator BEGIN under an explicit private-root mapping. See BEGIN_SCOPE.md.\n"
        "It consumes no random words and grants no production invocation authority.\n"
        "A separate invocation_vectors driver executes one exact begun generator and\n"
        "checks candidate eligibility under the owning store. See INVOCATION_SCOPE.md.\n"
        "It consumes only that task\'s assigned packet and retains actual work. Eligibility\n"
        "is a historical scoped snapshot, with no admitted-parent or resume authority.\n"
        "A commitment_vectors driver qualifies one generator-task admission and durable commit,\n"
        "including exact-request repetition and resolution under the same live owner.\n"
        "See COMMITMENT_SCOPE.md. Accepted tasks do not complete whole scientific units.\n"
        "The consumer_vectors driver qualifies same-unit observation and declared-method tasks\n"
        "from the live committed generator, each with its own BEGIN and commitment.\n"
        "See CONSUMER_SCOPE.md. It consumes no additional random words.\n"
        "Whole-study scheduling, reporting, evidence selection and recovery remain M1 work.\n"
        "run FILE returns NATIVE_EXECUTION_UNAVAILABLE. Full M1 acceptance is not closed.\n\n"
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
            "binary_sha256": digest(binary), "qualification_driver_sha256": digest(driver),
            "commands": ["simlang", "simLang"],
            "development_driver": "qualification/realization_vectors",
            "begin_driver": "qualification/begin_vectors",
            "begin_driver_sha256": digest(begin_driver),
            "invocation_driver": "qualification/invocation_vectors",
            "invocation_driver_sha256": digest(invocation_driver),
            "commitment_driver": "qualification/commitment_vectors",
            "commitment_driver_sha256": digest(commitment_driver),
            "consumer_driver": "qualification/consumer_vectors",
            "consumer_driver_sha256": digest(consumer_driver)}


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
        require(os.environ.get("GITHUB_REF") == "refs/heads/phase6/m1-governed-consumers"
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
    libc_version = runner.command("platform-math-runtime", ["ldd", "--version"]).decode()
    report["platform_math_runtime"] = libc_version
    r_version = runner.command("r-toolchain", [args.rscript, "--vanilla", "-e", "cat(as.character(getRversion()))"])
    require(r_version.strip() == b"4.5.2", "Frozen oracle requires R4.5.2")
    native = ROOT / "native"
    runner.command("cargo-format", ["cargo", "fmt", "--all", "--", "--check"], cwd=native)
    runner.command("cargo-clippy", ["cargo", "clippy", "--workspace", "--all-targets", "--locked", "--offline", "--", "-D", "warnings"], cwd=native)
    tests = runner.command("cargo-tests", ["cargo", "test", "--workspace", "--all-targets", "--locked", "--offline"], cwd=native)
    counts = re.findall(rb"test result: ok\. (\d+) passed; 0 failed; (\d+) ignored", tests)
    require(counts and sum(int(passed) for passed, _ in counts) >= 214
            and all(int(ignored) == 0 for _, ignored in counts), "Native regression counts or ignored controls differ")
    report["rust_test_functions_passed"] = sum(int(passed) for passed, _ in counts)
    runner.command("cargo-release", ["cargo", "build", "--workspace", "--release", "--bins", "--examples", "--locked", "--offline"], cwd=native)
    binary = build / "release/simlang"
    vectors = build / "release/examples/rng_vectors"
    realization_driver = build / "release/examples/realization_vectors"
    begin_driver = build / "release/examples/begin_vectors"
    invocation_driver = build / "release/examples/invocation_vectors"
    commitment_driver = build / "release/examples/commitment_vectors"
    consumer_driver = build / "release/examples/consumer_vectors"
    baseline = ROOT / "qualification/p6-m1-native-entry"
    runner.command("frozen-r-frontend", [args.rscript, "--vanilla", str(baseline / "export_r_frontend.R"), "--repo-root", str(ROOT), "--output", str(evidence / "r-frontend.json")])
    runner.command("frozen-r-rng", [args.rscript, "--vanilla", str(baseline / "export_r_rng.R"), "--repo-root", str(ROOT), "--output", str(evidence / "r-rng.json")])
    runner.command("frontend-parity", [sys.executable, "-B", str(baseline / "verify_frontend.py"), "--reference", str(evidence / "r-frontend.json"), "--executable", str(binary), "--output", str(evidence / "frontend-verification.json")])
    runner.command("rng-parity", [sys.executable, "-B", str(baseline / "verify_rng.py"), "--r-reference", str(evidence / "r-rng.json"), "--executable", str(vectors), "--output", str(evidence / "rng-verification.json")])
    fixture = ROOT / "qualification/p6-m1-checked-plans"
    runner.command("oracle-dependency", [args.rscript, "--vanilla", str(fixture / "install_oracle_dependency.R"), "--library", str(library), "--output", str(evidence / "digest-dependency.json")], timeout=480)
    runner.command("frozen-r-checked", [args.rscript, "--vanilla", str(fixture / "export_r_checked.R"), "--repo-root", str(ROOT), "--output", str(evidence / "r-checked.json")])
    runner.command("checked-parity", [sys.executable, "-B", str(fixture / "verify_checked.py"), "--reference", str(evidence / "r-checked.json"), "--executable", str(binary), "--output", str(evidence / "checked-verification.json")])
    realization = ROOT / "qualification/p6-m1-serial-realization"
    shutil.copyfile(realization / "numerical_profile.json", evidence / "numerical_profile.json")
    shutil.copyfile(realization / "numeric_cases.tsv", evidence / "numeric_cases.tsv")
    runner.command("numerical-case-registration", [sys.executable, "-B", str(realization / "build_numeric_cases.py"), str(evidence / "numeric_cases.regenerated.tsv")])
    require((evidence / "numeric_cases.regenerated.tsv").read_bytes() == (realization / "numeric_cases.tsv").read_bytes(),
            "Registered numerical cases differ from the independent deterministic generator")
    runner.command("frozen-r-realization", [args.rscript, "--vanilla", str(realization / "export_r_realization.R"), "--repo-root", str(ROOT), "--output", str(evidence / "r-realization.json")])
    runner.command("realization-parity", [sys.executable, "-B", str(realization / "verify_realization.py"), "--repo-root", str(ROOT), "--binary", str(realization_driver), "--r-reference", str(evidence / "r-realization.json"), "--output-dir", str(evidence / "realization")])
    begin = ROOT / "qualification/p6-m1-durable-begin"
    runner.command("durable-begin-contracts", [sys.executable, "-B", str(begin / "verify_begin.py"), "--repo", str(ROOT), "--binary", str(begin_driver), "--evidence-dir", str(evidence / "durable-begin"), "--native-version", NATIVE_VERSION])
    invocation = ROOT / "qualification/p6-m1-governed-invocation"
    runner.command("governed-invocation-contracts", [sys.executable, "-B", str(invocation / "verify_invocation.py"), "--repo", str(ROOT), "--binary", str(invocation_driver), "--r-reference", str(evidence / "r-realization.json"), "--evidence-dir", str(evidence / "governed-invocation"), "--native-version", NATIVE_VERSION])
    commitment = ROOT / "qualification/p6-m1-admission-commit"
    runner.command("generator-commitment-contracts", [sys.executable, "-B", str(commitment / "verify_commitment.py"), "--repo", str(ROOT), "--binary", str(commitment_driver), "--r-reference", str(evidence / "r-realization.json"), "--evidence-dir", str(evidence / "generator-commitment"), "--native-version", NATIVE_VERSION])
    consumers = ROOT / "qualification/p6-m1-governed-consumers"
    runner.command("governed-consumer-contracts", [sys.executable, "-B", str(consumers / "verify_consumers.py"), "--repo", str(ROOT), "--binary", str(consumer_driver), "--r-reference", str(evidence / "r-realization.json"), "--output", str(evidence / "governed-consumers")])
    results = {name: json.loads((evidence / filename).read_bytes()) for name, filename in
               (("frontend", "frontend-verification.json"), ("randomization", "rng-verification.json"),
                ("checked_plans", "checked-verification.json"),
                ("realization", "realization/verification.json"),
                ("durable_begin", "durable-begin/verification.json"),
                ("governed_invocation", "governed-invocation/verification.json"),
                ("generator_commitment", "generator-commitment/verification.json"),
                ("governed_consumers", "governed-consumers/verification.json"))}
    require(all(value["status"] == "PASS" for value in results.values())
            and results["randomization"]["frozen_r_compared"] is True
            and results["realization"]["frozen_r_compared"] is True
            and results["governed_invocation"]["frozen_r_compared"] is True
            and results["generator_commitment"]["frozen_r_compared"] is True
            and results["governed_consumers"]["frozen_r_compared"] is True,
            "An independent comparison did not pass")
    invocation_work = results["governed_invocation"]["all_invocation_work"]
    require(invocation_work["invocations_started"] > 0
            and invocation_work["primitive_words_consumed"] > 0
            and 0 < invocation_work["eligibility_checks_completed"]
            <= invocation_work["numeric_candidates_returned"]
            <= invocation_work["invocations_started"]
            <= invocation_work["invocations_issued"], "Governed invocation work is missing or inconsistent")
    require(all(invocation_work[key] == 0 for key in
                ("method_invocations", "scientific_admissions", "scientific_commits", "reports", "recovered_executions")),
            "Governed generator component exceeded its qualified scope")
    commitment_work = results["generator_commitment"]["all_commitment_work"]
    commitment_invocation = results["generator_commitment"]["all_invocation_work"]
    require(0 < commitment_work["commit_events_published"]
            == commitment_work["scientific_admissions"]
            == commitment_work["scientific_task_versions_committed"]
            == commitment_work["attempts_resolved"]
            <= commitment_work["commit_requests_prepared"],
            "Generator commitment publication/admission/resolution accounting differs")
    require(commitment_work["available_ports_admitted"] + commitment_work["unavailable_ports_admitted"]
            == commitment_work["scientific_task_versions_committed"]
            and commitment_work["scientific_task_versions_committed"]
            <= commitment_invocation["numeric_candidates_returned"],
            "Typed committed outcomes exceed actually generated candidates")
    require(commitment_work["exact_redeliveries_returned"] > 0
            and commitment_work["exact_resolutions_returned"] > 0,
            "Exact-request retransmission or live resolution evidence missing")
    require(all(commitment_work[key] == 0 for key in
                ("commitment_primitive_steps", "commitment_transform_calls",
                 "downstream_method_invocations", "whole_scientific_units_completed",
                 "scientific_units_committed", "reports", "recovered_executions")),
            "Generator commitment component exceeded its qualified scope")
    consumer_work = results["governed_consumers"]["all_consumer_work"]
    require(0 < consumer_work["committed_task_versions"]
            == consumer_work["commit_events_published"]
            == consumer_work["payload_files_written"]
            == consumer_work["resolved_attempts"]
            == consumer_work["scientific_admissions"]
            <= consumer_work["requests_prepared"]
            <= consumer_work["candidates_produced"]
            <= consumer_work["consumer_invocations"]
            <= consumer_work["begin_records"],
            "Consumer per-task lifecycle and admitted publication accounting differs")
    require(consumer_work["available_results_committed"]
            + consumer_work["unavailable_results_committed"]
            == consumer_work["committed_task_versions"],
            "Typed consumer outcomes differ from committed task versions")
    require(all(consumer_work[key] > 0 for key in
                ("observation_invocations", "method_invocations", "role_outputs_committed",
                 "exact_replays", "resolution_calls", "historical_generator_resolutions",
                 "historical_consumer_resolutions", "unavailable_results_committed")),
            "Consumer positive, sibling-unavailability or historical exact-request evidence missing")
    consumer_profile = json.loads((consumers / "qualification_profile.json").read_bytes())
    require(set(consumer_profile["excluded_effects"]).issubset(consumer_work)
            and all(consumer_work[key] == expected == 0
                    for key, expected in consumer_profile["excluded_effects"].items()),
            "Consumer component performed an out-of-scope effect or omitted its accounting")
    isolated = {"PATH": "/simlang-no-host-runtimes", "LANG": "C.UTF-8"}
    working = evidence / "standalone-working-directory"
    working.mkdir()
    capabilities = json.loads(runner.command("standalone-capabilities", [str(binary), "capabilities"], cwd=working, environment=isolated))
    require(capabilities["build_commit"] == build_commit and capabilities["version"] == NATIVE_VERSION
            and capabilities["reference_commit"] == REFERENCE_COMMIT and capabilities["book_commit"] == BOOK_COMMIT,
            "Native binary identity differs")
    require(capabilities["scientific_typing"] is True and capabilities["plan_verification"] is True,
            "Checked-plan capabilities missing")
    require(capabilities["numerical_candidate_library"] is True
            and capabilities["qualification_driver_only"] is True
            and capabilities["occurrence_begin_library"] is True
            and capabilities["governed_generator_invocation_library"] is True
            and capabilities["generator_commitment_library"] is True
            and capabilities["governed_consumer_library"] is True,
            "Numerical/BEGIN/invocation component capability is missing or mis-scoped")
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
    driver_dynamic = runner.command("qualification-driver-dependencies", ["ldd", str(realization_driver)]).decode()
    require("not found" not in driver_dynamic and not re.search(r"libR\.|libpython", driver_dynamic),
            "Unexpected qualification driver runtime dependency")
    begin_dynamic = runner.command("begin-driver-dependencies", ["ldd", str(begin_driver)]).decode()
    require("not found" not in begin_dynamic and not re.search(r"libR\.|libpython", begin_dynamic),
            "Unexpected BEGIN driver runtime dependency")
    invocation_dynamic = runner.command("invocation-driver-dependencies", ["ldd", str(invocation_driver)]).decode()
    require("not found" not in invocation_dynamic and not re.search(r"libR\.|libpython", invocation_dynamic),
            "Unexpected invocation driver runtime dependency")
    commitment_dynamic = runner.command("commitment-driver-dependencies", ["ldd", str(commitment_driver)]).decode()
    require("not found" not in commitment_dynamic and not re.search(r"libR\.|libpython", commitment_dynamic),
            "Unexpected commitment driver runtime dependency")
    consumer_dynamic = runner.command("consumer-driver-dependencies", ["ldd", str(consumer_driver)]).decode()
    require("not found" not in consumer_dynamic and not re.search(r"libR\.|libpython", consumer_dynamic),
            "Unexpected governed consumer runtime dependency")
    after = verify_custody()
    require(after == before, "Sources changed during qualification")
    save_json(evidence / "source-custody-after.json", after)
    if not args.allow_development_tree:
        require(not git("status", "--porcelain", "--untracked-files=all"), "Qualification modified source")
    identity = {"schema": "SimLangNativeBuild/v0.7", "native_version": NATIVE_VERSION,
                "build_commit": build_commit, "source_manifest_sha256": before["native_source_manifest_sha256"],
                "reference_commit": REFERENCE_COMMIT, "reference_version": "0.0.0.9214", "book_commit": BOOK_COMMIT,
                "adopted_generator_commitment": ADOPTED_COMMITMENT, "rust": rust, "R_oracle": "4.5.2",
                "platform_math_runtime": libc_version,
                "platform": platform.platform(), "development_only": args.allow_development_tree,
                "qualification_context": report["qualification_context"], "github": report["github"],
                "numerical_candidate_library": True, "occurrence_begin_library": True,
                "governed_generator_invocation_library": True,
                "generator_commitment_library": True,
                "governed_consumer_library": True,
                "qualification_driver_only": True,
                "scientific_execution": False, "scientific_admission": False,
                "scientific_units_committed": 0, "initial_m1_acceptance": False}
    report["delivery"] = package_binary(evidence, binary, realization_driver, begin_driver, invocation_driver, commitment_driver, consumer_driver, identity)
    for path in evidence.rglob("*"):
        require(not path.is_symlink() and (path.is_dir() or path.is_file()),
                f"Evidence contains an unaccounted symlink or special object: {path}")
    report.update(status="PASS", verification_reports={name: {key: value for key, value in result.items()
                    if key not in {"cases", "invalid_requests", "raw_output"}} for name, result in results.items()},
                  initial_m1_acceptance=False, production_scientific_campaigns=0,
                  scientific_units_admitted=0, scientific_units_committed=0, fit_attempts=0,
                  planning_primitive_words=0, planning_stream_assignments=0,
                  begin_component_primitive_words=0, begin_component_numeric_candidates=0,
                  governed_invocation_component_work=invocation_work,
                  governed_invocation_store_work=results["governed_invocation"]["all_new_store_work"],
                  generator_commitment_invocation_work=results["generator_commitment"]["all_invocation_work"],
                  generator_commitment_store_work=results["generator_commitment"]["all_new_store_work"],
                  generator_commitment_component_work=results["generator_commitment"]["all_commitment_work"],
                  governed_consumer_component_work=results["governed_consumers"]["all_consumer_work"],
                  governed_consumer_generator_invocation_work=results["governed_consumers"]["all_generator_invocation_work"],
                  evidence_inventory_regular_only=True)


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--evidence-dir", type=Path, required=True)
    parser.add_argument("--rscript", default="Rscript")
    parser.add_argument("--allow-development-tree", action="store_true")
    args = parser.parse_args()
    evidence = args.evidence_dir.resolve()
    require(not evidence.is_relative_to(ROOT) and not evidence.exists(), "Use a fresh evidence path outside source")
    evidence.mkdir(parents=True)
    report = {"schema": "SimLang-P6-M1-GovernedConsumerQualification-v1", "status": "RUNNING",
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
    print(f"{report['status']} P6-M1 governed observation and method consumers; evidence: {evidence}", flush=True)
    return result


if __name__ == "__main__":
    raise SystemExit(main())
