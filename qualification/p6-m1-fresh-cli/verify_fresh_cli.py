#!/usr/bin/env python3
"""Independent explicit fresh execution controls; does not qualify recovery."""
from __future__ import annotations
import argparse
import hashlib
import json
from pathlib import Path
import stat
import subprocess

ROOT = Path(__file__).resolve().parents[2]
BASE = "fcca3fa66ad04721f4d0739f0ef967bdb386594e"
ALLOWED = {
    ".github/workflows/p6-m1-fresh-cli.yml",
    "native/Cargo.toml", "native/Cargo.lock",
    "native/crates/simlang-engine/src/lib.rs",
    "native/crates/simlang-cli/src/main.rs",
    "planning/phase6/m1-fresh-cli/CONTRACT.md",
    "qualification/p6-m1-fresh-cli/verify_fresh_cli.py",
}

def command(args):
    return subprocess.run(args, cwd=ROOT, text=True, capture_output=True, check=False)

def need(ok, message):
    if not ok:
        raise AssertionError(message)

def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()

def inventory(folder):
    return {p.relative_to(folder).as_posix(): digest(p)
            for p in sorted(folder.rglob("*")) if p.is_file()}

def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--binary", required=True, type=Path)
    ap.add_argument("--evidence", required=True, type=Path)
    args = ap.parse_args()
    binary = args.binary.resolve()
    evidence = args.evidence.resolve()
    evidence.mkdir(parents=True, exist_ok=False)
    need("0.1.0-dev.10" in command([str(binary), "--version"]).stdout,
         "native executable version differs")
    capabilities = json.loads(command([str(binary), "capabilities"]).stdout)
    need(capabilities.get("explicit_fresh_serial_cli") is True
         and capabilities.get("same_binding_recovery") is False
         and capabilities.get("ordinary_run_enabled") is False
         and "scientific.run.fresh" in capabilities.get("operations", []),
         "CLI capability disclosure differs from scoped execution boundary")
    changes = set(command(["git", "diff", "--name-only", BASE, "HEAD"]).stdout.splitlines())
    need(changes == ALLOWED, f"source change scope mismatch: {changes ^ ALLOWED}")
    need(command(["git", "diff", "--quiet", BASE, "HEAD", "--", "SimLang"]).returncode == 0,
         "frozen R source changed")
    hashes = {}
    for name in command(["git", "ls-files"]).stdout.splitlines():
        if name.startswith(("native/", "qualification/p6-m1", "planning/phase6",
                            ".github/workflows/p6-")):
            hashes[name] = digest(ROOT / name)
    (evidence / "SOURCE_SHA256.json").write_text(
        json.dumps(hashes, indent=2, sort_keys=True) + "\n")
    cases = []
    for key, fname, expected_units, expected_cells in (
        ("mean", "SampleMeanDemo.sl", 4, 2),
        ("normal", "NormalLocationAndVariance.sl", 8, 6),
    ):
        parent = evidence / key
        parent.mkdir()
        root = parent / "root"
        source = (ROOT / "native/examples" / fname).resolve()
        cmd = [str(binary), "run", "--fresh", str(source),
               "--root", str(root), "--occurrence", f"cli-{key}"]
        result = command(cmd)
        need(result.returncode == 0, f"fresh {key} failed: {result.stderr[:1500]}")
        need(root.is_dir() and stat.S_IMODE(root.stat().st_mode) == 0o700,
             "fresh root not created with private mode")
        reports = list(root.rglob("REPORT-*.json"))
        snapshots = list(root.rglob("SNAPSHOT-*.json"))
        closures = list(root.rglob("UNIT-*-EVALUATION-CLOSURE.json"))
        need(len(reports) == 1 and len(snapshots) == 1, "not one report and snapshot")
        need(len(closures) == expected_units, "scientific unit closure count mismatch")
        public = json.loads(result.stdout)
        need(public == json.loads(reports[0].read_text()), "CLI did not emit stored report")
        descriptor = public["descriptor"]
        need(len(descriptor["tables"]) == 1, "source report shape changed")
        cells = [cell for row in descriptor["tables"][0]["rows"] for cell in row["cells"]]
        need(len(cells) == expected_cells, "public metric cells mismatch")
        need(descriptor.get("resume_authorized") is False,
             "newly completed report incorrectly asserted recovery")
        need("observations" not in result.stdout and "primitive_words" not in result.stdout,
             "private forensic details disclosed")
        saved = inventory(root)
        repeated = command(cmd)
        need(repeated.returncode == 5 and "CLI_ROOT_IO" in repeated.stderr,
             "existing root silently reopened")
        need(saved == inventory(root), "repeated fresh run altered saved history")
        other = command(cmd[:-1] + [f"other-{key}"])
        need(other.returncode == 5 and saved == inventory(root),
             "different occurrence reused saved root")
        cases.append({"source": fname, "units": len(closures), "metric_cells": len(cells),
                      "snapshot_sha256": digest(snapshots[0]),
                      "report_sha256": digest(reports[0]), "saved_files": len(saved),
                      "exact_repeat_refused_without_writes": True})
    source = str((ROOT / "native/examples/SampleMeanDemo.sl").resolve())
    plain = command([str(binary), "run", source])
    need(plain.returncode == 4 and "NATIVE_EXECUTION_UNAVAILABLE" in plain.stderr,
         "unqualified ordinary run was enabled")
    incomplete = command([str(binary), "run", "--fresh", source])
    need(incomplete.returncode == 2 and "CLI_FRESH_SCOPE" in incomplete.stderr,
         "missing root/occurrence passed")
    badroot = evidence / "bad-duplicate"
    duplicate = command([str(binary), "run", "--fresh", source,
                         "--root", str(badroot), "--occurrence", "once",
                         "--occurrence", "twice"])
    need(duplicate.returncode == 2 and not badroot.exists(),
         "duplicate option wrote to filesystem")
    wrong = evidence / "bad-study"
    invalid = command([str(binary), "run", "--fresh", source,
                       "--root", str(wrong), "--occurrence", "one",
                       "--study", "not-a-study"])
    need(invalid.returncode != 0 and not wrong.exists(),
         "invalid source/study wrote a root")
    outcome = {"schema": "SimLang-ExplicitFreshCLIQualification-v1",
               "source_commit": command(["git", "rev-parse", "HEAD"]).stdout.strip(),
               "status": "PASS", "scientific_units_completed": 12,
               "recovered_executions": 0, "default_run_unavailable": True,
               "cases": cases, "source_fingerprint_count": len(hashes)}
    (evidence / "QUALIFICATION.json").write_text(
        json.dumps(outcome, indent=2, sort_keys=True) + "\n")
    print("PASS explicit fresh CLI: 12 units, eight report cells; no recovered work")

if __name__ == "__main__":
    main()
