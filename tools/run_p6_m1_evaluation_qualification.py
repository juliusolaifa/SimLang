#!/usr/bin/env python3
"""Qualify governed evaluation, immutable snapshots and scientific reports with adopted regressions."""

from __future__ import annotations

import argparse
from datetime import datetime, timezone
from collections import Counter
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
SCOPE = Path("planning/phase6/m1-evaluation-reports")
MANIFEST = SCOPE / "source-manifest.sha256"
ADOPTED_CONSUMERS = "5d48ca2e725fa9471b6123dca3ac5678c45fe005"
ADOPTED_SERIAL = "6f6bd8bbaf141624875a7d4de0aa9062e2b6b13e"
BASE_MAIN = ADOPTED_SERIAL
NATIVE_VERSION = "0.1.0-dev.9"


def native_inventory() -> set[str]:
    from run_p6_m1_serial_study_qualification import native_inventory as retained_inventory
    files = retained_inventory()
    files.add("planning/phase6/m1-serial-study/source-manifest.sha256")
    files.discard(MANIFEST.as_posix())
    files.update({".github/workflows/p6-m1-evaluation-reports.yml",
                  "tools/run_p6_m1_evaluation_qualification.py"})
    for path in (ROOT / "qualification/p6-m1-evaluation-reports").rglob("*"):
        if path.is_file() and "__pycache__" not in path.parts:
            files.add(path.relative_to(ROOT).as_posix())
    return files


def verify_custody() -> dict:
    result = verify_reference_and_source(MANIFEST, native_inventory)
    require(git("merge-base", ADOPTED_SERIAL, "HEAD") == ADOPTED_SERIAL,
            "Candidate does not descend from adopted serial study scheduling")
    require(not git("diff", ADOPTED_SERIAL, "--", ".github/workflows/p6-nb0-contract.yml",
                    "planning/phase6/nb0/CONTRACT.md", "planning/phase6/nb0/verify_scope.py"),
            "Separately adopted notebook contract files changed")
    retained_paths = [
        "native/crates/simlang-engine/src/numerics.rs",
        "native/crates/simlang-engine/src/rng.rs",
        "native/crates/simlang-engine/src/exact.rs",
        "native/crates/simlang-engine/src/realization.rs",
        "native/crates/simlang-engine/src/source.rs",
        "native/crates/simlang-engine/src/frontend.rs",
        "native/crates/simlang-engine/src/lexer.rs",
        "native/crates/simlang-engine/src/parser.rs",
        "native/crates/simlang-engine/src/identity.rs",
        "native/crates/simlang-engine/tests", "native/crates/simlang-cli/tests", "native/examples",
    ]
    retained_paths += [str(p.relative_to(ROOT)) for p in
                      (ROOT / "qualification").glob("p6-m1-*")
                      if p.is_dir() and p.name != "p6-m1-evaluation-reports"]
    retained_paths += [str(p.relative_to(ROOT)) for p in
                      (ROOT / "tools").glob("run_p6_m1*_qualification.py")
                      if p.name != "run_p6_m1_evaluation_qualification.py"]
    retained_paths += [str(p.relative_to(ROOT)) for p in
                      (ROOT / ".github/workflows").glob("p6-m1-*.yml")
                      if p.name != "p6-m1-evaluation-reports.yml"]
    retained_paths += [str(p.relative_to(ROOT)) for p in
                      (ROOT / "native/crates/simlang-engine/examples").glob("*.rs")
                      if p.name != "evaluation_vectors.rs"]
    require(not git("diff", ADOPTED_SERIAL, "--", *retained_paths),
            "Retained algorithms, examples, drivers, predicates or qualification sources changed")
    path = "native/crates/simlang-engine/src/checked.rs"
    original = subprocess.check_output(["git", "show", f"{ADOPTED_SERIAL}:{path}"], cwd=ROOT)
    current = (ROOT / path).read_bytes()
    accessor = (b"    pub(crate) fn report_descriptor(&self) -> &Json {\n"
                b"        &self.report_request\n    }\n\n")
    require(current.count(accessor) == 1 and current.replace(accessor, b"") == original,
            "Checked plan changed beyond its one immutable crate-private report accessor")
    original_example = ROOT / "SimLang/inst/examples/m1/NormalLocationAndVariance.siml"
    native_example = ROOT / "native/examples/NormalLocationAndVariance.sl"
    require(original_example.read_bytes() == native_example.read_bytes(), "Original native example differs")
    result.update(adopted_serial_study=ADOPTED_SERIAL,
                  adopted_governed_consumers=ADOPTED_CONSUMERS,
                  base_main_commit=BASE_MAIN, separate_nb0_files_preserved=3,
                  retained_numerical_and_source_algorithms_unchanged=True,
                  checked_report_descriptor_accessor_insertions=1,
                  retained_qualification_profiles_and_predicates_unchanged=True,
                  retained_qualification_sources_byte_identical=True,
                  retained_consumer_verifier_default_native_version="0.1.0-dev.7",
                  retained_serial_verifier_default_native_version="0.1.0-dev.8",
                  normal_example_sha256=digest(native_example))
    return result


def package_binary(evidence: Path, binary: Path, driver: Path, begin_driver: Path,
                   invocation_driver: Path, commitment_driver: Path, consumer_driver: Path, serial_driver: Path, evaluation_driver: Path, identity: dict) -> dict:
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
    shutil.copyfile(ROOT / "planning/phase6/m1-governed-consumers/CONTRACT.md", bundle / "CONSUMER_SCOPE.md")
    shutil.copyfile(ROOT / "planning/phase6/m1-serial-study/CONTRACT.md", bundle / "SERIAL_SCOPE.md")
    shutil.copyfile(ROOT / SCOPE / "CONTRACT.md", bundle / "EVALUATION_SCOPE.md")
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
    shutil.copyfile(serial_driver, bundle / "qualification/serial_vectors")
    (bundle / "qualification/serial_vectors").chmod(0o755)
    shutil.copyfile(evaluation_driver, bundle / "qualification/evaluation_vectors")
    (bundle / "qualification/evaluation_vectors").chmod(0o755)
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
    shutil.copyfile(ROOT / "qualification/p6-m1-serial-study/qualification_profile.json",
                    bundle / "qualification/serial_profile.json")
    shutil.copyfile(ROOT / "qualification/p6-m1-evaluation-reports/qualification_profile.json",
                    bundle / "qualification/evaluation_profile.json")
    (bundle / "unicode-notices").mkdir()
    for notice in ("LICENSE.txt", "NOTICE.txt"):
        shutil.copyfile(ROOT / "native/profiles/unicode" / notice, bundle / "unicode-notices" / notice)
    (bundle / "README.md").write_text(
        f"# SimLang evaluation and scientific report qualification {NATIVE_VERSION}\n\n"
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
        "The serial_vectors driver schedules all supported producer tasks across one fixed study\n"
        "under the original live occurrence and reconciles every registered task. See SERIAL_SCOPE.md.\n"
        "Evaluation tasks remain explicitly deferred. Producer completion is not scientific-unit\n"
        "completion, a sealed selection or a report in the retained serial-only API.\n"
        "The evaluation_vectors driver qualifies all original registered metric tasks, durable\n"
        "unit closures, immutable partial/final snapshots and source-requested public reports.\n"
        "See EVALUATION_SCOPE.md. Reports use the complete declared eligible cohort and explicitly\n"
        "withhold missing primary quantities. Uncertainty=none remains NotRequested.\n"
        "Reports and private forensic audit material have separate disclosure scopes.\n"
        "Same-binding recovery and integrated public execution remain the next M1 group.\n"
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
            "consumer_driver_sha256": digest(consumer_driver),
            "serial_driver": "qualification/serial_vectors",
            "serial_driver_sha256": digest(serial_driver),
            "evaluation_driver": "qualification/evaluation_vectors",
            "evaluation_driver_sha256": digest(evaluation_driver)}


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
        require(os.environ.get("GITHUB_REF") == "refs/heads/phase6/m1-evaluation-reports"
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
    require(counts and sum(int(passed) for passed, _ in counts) >= 231
            and all(int(ignored) == 0 for _, ignored in counts), "Native regression counts or ignored controls differ")
    report["rust_test_functions_passed"] = sum(int(passed) for passed, _ in counts)
    retained = json.loads((ROOT / "qualification/p6-m1-evaluation-reports/retained_native_tests.json").read_bytes())
    require(retained["native_test_functions"] == 231
            and retained["integration_commit"] == ADOPTED_SERIAL,
            "Retained native test registration differs")
    passed_names = Counter(name.decode() for name in re.findall(rb"^test (.+) \.\.\. ok$", tests, re.MULTILINE))
    require(all(passed_names[name] >= count for name, count in retained["test_name_multiplicities"].items()),
            "An adopted native test is absent from the passing log")
    report["retained_native_test_functions_verified"] = retained["native_test_functions"]
    serial_test_names = sorted(name for name in passed_names if name.startswith("serial::tests::"))
    require(len(serial_test_names) >= 17, "A registered serial native control is absent from the passing log")
    report["serial_native_test_functions_passed"] = len(serial_test_names)
    report["serial_native_test_names"] = serial_test_names
    evaluation_test_names = sorted(name for name in passed_names if name.startswith("evaluation::tests::"))
    require(evaluation_test_names, "No new evaluation native control passed")
    report["evaluation_native_test_functions_passed"] = len(evaluation_test_names)
    report["evaluation_native_test_names"] = evaluation_test_names
    runner.command("cargo-release", ["cargo", "build", "--workspace", "--release", "--bins", "--examples", "--locked", "--offline"], cwd=native)
    binary = build / "release/simlang"
    vectors = build / "release/examples/rng_vectors"
    realization_driver = build / "release/examples/realization_vectors"
    begin_driver = build / "release/examples/begin_vectors"
    invocation_driver = build / "release/examples/invocation_vectors"
    commitment_driver = build / "release/examples/commitment_vectors"
    consumer_driver = build / "release/examples/consumer_vectors"
    serial_driver = build / "release/examples/serial_vectors"
    evaluation_driver = build / "release/examples/evaluation_vectors"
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
    runner.command("governed-consumer-contracts", [sys.executable, "-B", str(consumers / "verify_consumers.py"), "--repo", str(ROOT), "--binary", str(consumer_driver), "--r-reference", str(evidence / "r-realization.json"), "--output", str(evidence / "governed-consumers"), "--native-version", NATIVE_VERSION])
    serial = ROOT / "qualification/p6-m1-serial-study"
    serial_profile = json.loads((serial / "qualification_profile.json").read_bytes())
    runner.command("serial-study-contracts", [sys.executable, "-B", str(serial / "verify_serial_study.py"),
                   "--repo", str(ROOT), "--binary", str(serial_driver),
                   "--r-reference", str(evidence / "r-realization.json"),
                   "--output", str(evidence / "serial-study"), "--native-version", NATIVE_VERSION],
                   timeout=serial_profile["resource_limits"]["qualification_timeout_seconds"])
    evaluation = ROOT / "qualification/p6-m1-evaluation-reports"
    evaluation_profile = json.loads((evaluation / "qualification_profile.json").read_bytes())
    runner.command("evaluation-case-registration", [sys.executable, "-B", str(evaluation / "build_evaluation_cases.py"),
                   "--repo", str(ROOT), "--r-reference", str(evidence / "r-realization.json"),
                   "--output", str(evidence / "evaluation-cases.tsv")])
    runner.command("frozen-r-evaluation", [args.rscript, "--vanilla", str(evaluation / "frozen_r_evaluation.R"),
                   "--repo-root", str(ROOT), "--cases", str(evidence / "evaluation-cases.tsv"),
                   "--output", str(evidence / "r-evaluation.json")])
    runner.command("evaluation-report-contracts", [sys.executable, "-B", str(evaluation / "verify_evaluation_reports.py"),
                   "--repo", str(ROOT), "--binary", str(evaluation_driver),
                   "--r-reference", str(evidence / "r-realization.json"),
                   "--evaluation-reference", str(evidence / "r-evaluation.json"),
                   "--output", str(evidence / "evaluation-reports")],
                   timeout=evaluation_profile["resource_limits"]["qualification_timeout_seconds"])
    results = {name: json.loads((evidence / filename).read_bytes()) for name, filename in
               (("frontend", "frontend-verification.json"), ("randomization", "rng-verification.json"),
                ("checked_plans", "checked-verification.json"),
                ("realization", "realization/verification.json"),
                ("durable_begin", "durable-begin/verification.json"),
                ("governed_invocation", "governed-invocation/verification.json"),
                ("generator_commitment", "generator-commitment/verification.json"),
                ("governed_consumers", "governed-consumers/verification.json"),
                ("serial_study", "serial-study/verification.json"),
                ("evaluation_reports", "evaluation-reports/verification.json"))}
    require(all(value["status"] == "PASS" for value in results.values())
            and results["randomization"]["frozen_r_compared"] is True
            and results["realization"]["frozen_r_compared"] is True
            and results["governed_invocation"]["frozen_r_compared"] is True
            and results["generator_commitment"]["frozen_r_compared"] is True
            and results["governed_consumers"]["frozen_r_compared"] is True
            and results["serial_study"]["frozen_r_compared"] is True
            and results["evaluation_reports"]["frozen_r_compared"] is True,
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
    serial_result = results["serial_study"]
    serial_work = serial_result["all_serial_work"]
    require(serial_result["qualification_profile_sha256"] == digest(serial / "qualification_profile.json")
            and serial_result["frozen_r_reference_sha256"] == digest(evidence / "r-realization.json")
            and serial_result["binary_sha256"] == digest(serial_driver),
            "Serial verification profile, frozen oracle or tested binary differs")
    require(serial_result["primary_counts"] == serial_profile["primary_counts"],
            "Complete source-study primary registration or accounting differs")
    require(len(serial_result["primary_studies"]) == serial_profile["primary_counts"]["studies"]
            and serial_result["frozen_R_sample_comparisons"] >= serial_profile["primary_counts"]["sampled_scalars"]
            and serial_result["frozen_R_output_comparisons"] >= serial_profile["primary_counts"]["scalar_and_interval_endpoint_comparisons"],
            "Complete source-matched numerical evidence is missing")
    require(serial_result["native_processes"] == len(serial_result["cases"])
            and 0 < serial_result["native_processes"] <= serial_profile["resource_limits"]["maximum_processes"],
            "Serial process/case inventory or registered bound differs")
    require(serial_result["registered_stores_checked_for_reopen_refusal"] > 0
            and serial_result["semantic_mutation_controls"]
            and all(row["status"] == "REFUSED" for row in serial_result["semantic_mutation_controls"]),
            "Serial custody or semantic rejection evidence missing")
    require(all(value == sum(row[key] for row in serial_result["serial_case_work"])
                for key, value in serial_work.items()),
            "Serial aggregate work differs from its original per-case register")
    require(0 < serial_work["committed_task_versions"]
            == serial_work["commit_events_published"]
            <= serial_work["requests_prepared"]
            <= serial_work["candidates_produced"]
            <= serial_work["begin_records"],
            "Serial BEGIN, candidate, request and commitment accounting differs")
    require(serial_work["available_results_committed"] + serial_work["unavailable_results_committed"]
            == serial_work["committed_task_versions"]
            and serial_work["generator_invocations"] + serial_work["consumer_invocations"]
            >= serial_work["committed_task_versions"],
            "Serial typed outcomes exceed original execution work")
    require(all(serial_work[key] > 0 for key in
                ("generator_invocations", "primitive_words_consumed", "sampled_scalars",
                 "declared_method_invocations", "role_outputs_committed", "unit_reconciliations",
                 "serial_reconciliations", "exact_replays", "resolution_calls",
                 "discarded_returned_acknowledgements", "unavailable_results_committed")),
            "Serial numerical, reconciliation, replay or unavailable-outcome evidence missing")
    require(all(serial_work[key] == expected == 0 for key, expected in serial_profile["excluded_effects"].items())
            and serial_result["scientific_units_completed"] == serial_result["reports"] == 0,
            "Serial producer scheduling exceeded its qualified scientific scope")
    evaluation_result = results["evaluation_reports"]
    require(evaluation_result["binary_sha256"] == digest(evaluation_driver)
            and evaluation_result["qualification_profile_sha256"] == digest(evaluation / "qualification_profile.json"),
            "Evaluation verification source/profile or tested binary differs")
    require(evaluation_result["primary_counts"] == evaluation_profile["primary_counts"],
            "Complete source-to-report primary corpus differs")
    require(evaluation_result["native_processes"] == len(evaluation_result["cases"])
            and 0 < evaluation_result["native_processes"] <= evaluation_profile["resource_limits"]["maximum_processes"],
            "Evaluation process inventory differs")
    require(evaluation_result["r_realization_sha256"] == digest(evidence / "r-realization.json")
            and evaluation_result["frozen_reduction_reference_sha256"] == digest(evidence / "r-evaluation.json")
            and evaluation_result["evaluation_cases_sha256"] == digest(evidence / "evaluation-cases.tsv"),
            "Evaluation oracle or source-derived operand projection differs")
    reduction_reference = json.loads((evidence / "r-evaluation.json").read_bytes())
    require(reduction_reference["qualification_profile_sha256"] == digest(evaluation / "qualification_profile.json")
            and reduction_reference["evaluation_cases_sha256"] == digest(evidence / "evaluation-cases.tsv")
            and reduction_reference["r_realization_sha256"] == digest(evidence / "r-realization.json"),
            "Frozen reducer evidence has a different registered input")
    require(reduction_reference["primary_counts"] == {"cells": 8, "contributions": 32, "units": 12, "studies": 2}
            and reduction_reference["component_control_cases"] == 33,
            "Frozen reducer complete primary/control corpus differs")
    require(reduction_reference["call_counts"] == {
                "scalar_reductions": 34, "coverage_reductions": 7, "membership_comparisons": 27}
            and evaluation_result["frozen_reducer_work"] == reduction_reference["call_counts"],
            "Frozen reduction work differs or was omitted")
    require(all(value == 0 for value in reduction_reference["new_scientific_work"].values())
            and reduction_reference["forbidden_calls"] == []
            and reduction_reference["global_rng_unchanged"] is True
            and reduction_reference["lifecycle_custody_oracle_claimed"] is False,
            "Frozen numerical oracle exceeded its registered reduction scope")
    evaluation_work = evaluation_result["all_evaluation_work"]
    evaluation_rows = evaluation_result["evaluation_case_work"]
    require(len(evaluation_rows) == evaluation_result["native_processes"]
            and len({row["case"] for row in evaluation_rows}) == len(evaluation_rows)
            and all(isinstance(value, int) and not isinstance(value, bool) and value >= 0
                    and value == sum(row[key] for row in evaluation_rows)
                    for key, value in evaluation_work.items()),
            "Evaluation positive-work totals differ from the distinct original process register")
    require(0 < evaluation_work["evaluation_commits"] <= evaluation_work["evaluation_candidates"]
            <= evaluation_work["evaluation_invocations"] <= evaluation_work["evaluation_begins"],
            "Evaluation BEGIN, invocation, candidate or commitment accounting differs")
    require(evaluation_work["available_contributions"] + evaluation_work["unavailable_contributions"]
            == evaluation_work["evaluation_commits"]
            and evaluation_work["available_unit_closures"] + evaluation_work["unavailable_unit_closures"]
            == evaluation_work["unit_evaluation_closures"],
            "Typed contribution or durable unit closure accounting differs")
    require(all(evaluation_work[key] > 0 for key in (
                "generator_invocations", "primitive_words_consumed", "sampled_scalars",
                "declared_method_invocations", "role_outputs_committed", "producer_task_commits",
                "producer_unit_reconciliations", "producer_study_reconciliations",
                "available_contributions", "unavailable_contributions", "unit_evaluation_closures",
                "available_unit_closures", "unavailable_unit_closures", "snapshots", "reports",
                "snapshot_aggregate_reductions",
                "evaluation_replays", "closure_replays", "snapshot_replays", "report_replays")),
            "Evaluation lifecycle, typed unavailability, immutable publication or exact replay evidence missing")
    require(all(evaluation_work[key] == 0 for key in (
                "report_generator_invocations", "report_consumer_invocations", "report_evaluation_invocations",
                "report_aggregate_reductions",
                "consumer_primitive_words", "recovered_executions", "original_campaign_units"))
            and evaluation_result["original_campaign_units"] == 0,
            "Report projection, recovery or original campaign scope was exceeded")
    require(evaluation_result["control_inventory"] == evaluation_profile["control_inventory"],
            "Registered evaluation, snapshot, custody and refusal control inventory differs")
    require(evaluation_result["native_processes"] == evaluation_profile["control_inventory"]["native_processes"] == 71,
            "Complete registered native process control inventory differs")
    numerical_component_work = evaluation_result["numerical_component_work"]
    numerical_component_rows = evaluation_result["numerical_component_case_work"]
    require(len(numerical_component_rows) == 33
            and len({row["case"] for row in numerical_component_rows}) == 33
            and all(value >= 0 and value == sum(row[key] for row in numerical_component_rows)
                    for key, value in numerical_component_work.items()),
            "Pure numerical component work differs from its complete per-control register")
    require(all(numerical_component_work[key] > 0 for key in (
                "typed_contribution_checks", "scalar_subtractions", "membership_comparisons",
                "aggregate_reductions", "finite_carrier_refusals"))
            and numerical_component_work["scientific_unit_dispatches"] == 0,
            "Pure numerical controls have missing arithmetic work or fabricated scientific-unit dispatch")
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
            and capabilities["governed_consumer_library"] is True
            and capabilities["serial_study_library"] is True
            and capabilities["evaluation_report_library"] is True,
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
    serial_dynamic = runner.command("serial-driver-dependencies", ["ldd", str(serial_driver)]).decode()
    require("not found" not in serial_dynamic and not re.search(r"libR\.|libpython", serial_dynamic),
            "Unexpected serial study runtime dependency")
    evaluation_dynamic = runner.command("evaluation-driver-dependencies", ["ldd", str(evaluation_driver)]).decode()
    require("not found" not in evaluation_dynamic and not re.search(r"libR\.|libpython", evaluation_dynamic),
            "Unexpected evaluation/report driver runtime dependency")
    after = verify_custody()
    require(after == before, "Sources changed during qualification")
    save_json(evidence / "source-custody-after.json", after)
    if not args.allow_development_tree:
        require(not git("status", "--porcelain", "--untracked-files=all"), "Qualification modified source")
    identity = {"schema": "SimLangNativeBuild/v0.9", "native_version": NATIVE_VERSION,
                "build_commit": build_commit, "source_manifest_sha256": before["native_source_manifest_sha256"],
                "reference_commit": REFERENCE_COMMIT, "reference_version": "0.0.0.9214", "book_commit": BOOK_COMMIT,
                "adopted_governed_consumers": ADOPTED_CONSUMERS,
                "adopted_serial_study": ADOPTED_SERIAL, "base_main_commit": BASE_MAIN,
                "rust": rust, "R_oracle": "4.5.2",
                "platform_math_runtime": libc_version,
                "platform": platform.platform(), "development_only": args.allow_development_tree,
                "qualification_context": report["qualification_context"], "github": report["github"],
                "numerical_candidate_library": True, "occurrence_begin_library": True,
                "governed_generator_invocation_library": True,
                "generator_commitment_library": True,
                "governed_consumer_library": True, "serial_study_library": True,
                "evaluation_report_library": True, "scientific_authority_scope": "public-cli",
                "qualification_driver_only": True,
                "scientific_execution": False, "scientific_admission": False,
                "initial_m1_acceptance": False}
    report["delivery"] = package_binary(evidence, binary, realization_driver, begin_driver, invocation_driver, commitment_driver, consumer_driver, serial_driver, evaluation_driver, identity)
    for path in evidence.rglob("*"):
        require(not path.is_symlink() and (path.is_dir() or path.is_file()),
                f"Evidence contains an unaccounted symlink or special object: {path}")
    report.update(status="PASS", verification_reports={name: {key: value for key, value in result.items()
                    if key not in {"cases", "invalid_requests", "raw_output"}} for name, result in results.items()},
                  initial_m1_acceptance=False, production_scientific_campaigns=0,
                  production_scientific_units_admitted=0, production_scientific_units_committed=0, fit_attempts=0,
                  planning_primitive_words=0, planning_stream_assignments=0,
                  begin_component_primitive_words=0, begin_component_numeric_candidates=0,
                  governed_invocation_component_work=invocation_work,
                  governed_invocation_store_work=results["governed_invocation"]["all_new_store_work"],
                  generator_commitment_invocation_work=results["generator_commitment"]["all_invocation_work"],
                  generator_commitment_store_work=results["generator_commitment"]["all_new_store_work"],
                  generator_commitment_component_work=results["generator_commitment"]["all_commitment_work"],
                  governed_consumer_component_work=results["governed_consumers"]["all_consumer_work"],
                  governed_consumer_generator_invocation_work=results["governed_consumers"]["all_generator_invocation_work"],
                  serial_study_component_work=serial_work,
                  serial_study_primary_counts=serial_result["primary_counts"],
                  evaluation_report_verification=evaluation_result,
                  evaluation_report_primary_counts=evaluation_result["primary_counts"],
                  evaluation_report_component_work=evaluation_work,
                  evaluation_numerical_component_work=numerical_component_work,
                  evaluation_frozen_reducer_work=evaluation_result["frozen_reducer_work"],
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
    report = {"schema": "SimLang-P6-M1-EvaluationReportQualification-v1", "status": "RUNNING",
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
    print(f"{report['status']} P6-M1 evaluation snapshots and scientific reports; evidence: {evidence}", flush=True)
    return result


if __name__ == "__main__":
    raise SystemExit(main())
