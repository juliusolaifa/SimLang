#!/usr/bin/env python3
"""Verify committed R-reference freeze custody without R, science, or network.

Run from a committed checkout with complete local Git history. Evidence is
written only to the explicitly supplied directory outside the repository.
This verifies the copied acceptance records; it does not rerun their scientific
work or turn a recorded owner decision into new implementation authority.
"""

import argparse
import csv
import hashlib
import json
from pathlib import Path, PurePosixPath
import re
import subprocess
import sys


ROOT = Path(__file__).resolve().parents[3]
FREEZE_REL = "planning/r-reference-freeze/v0.0.0.9214"
FREEZE = ROOT / FREEZE_REL
PRODUCTION = "ee38b7f630baa7f152c7fde92af88762432a3879"
CONTROLLER = "944094d22bca54be2396e07f15df01a55de37e7a"
BUILD = "d194269e9890cafa234aaed6025421ba514f46d7"
TREE = "66c0f8a02c523af97a73e98a0a19958871182e6b"
SOURCE_SHA = "78d8190c4015164b357052a5e2cff0700b9baa082b3a4d2271d0855f38d20883"
LINUX_SHA = "0e11c4ea64f8a42c19fbaf3e4c9d61028ed5ae6e8ccbf415b33870a5270f5058"
A4_SHA = "3f857ebae06a941ee06deb5e191f447474d4fb5a1a8f66c9678ad2ff7ad65391"
SCIENCE = {"LC46", "LC51", "LC56", "LC80", "ST03", "ST15", "ST26", "ST31",
           "OP55", "ST33", "ST34", "PM14", "PM23", "MC19"}
UNEXECUTED = {"RP09-S" + str(i) for i in range(2, 7)}
PHASE6 = {"LC19", "LC20", "LC22", "LC102", "LC103", "LC104", "LC105", "LC115"}
AF = {"AF" + str(i).zfill(2) for i in range(1, 13)}
INPUT_NAMES = {
    "SIMLANG_R_REFERENCE_FINAL_CLOSURE_REGISTER.tsv",
    "SIMLANG_RP09_FINAL_ADOPTION_REGISTER.tsv",
    "SIMLANG_R_REFERENCE_FREEZE_READINESS.md",
    "SIMLANG_PHASE6_HANDOFF_EVIDENCE.md",
    "SIMLANG_RP09_AUTOMATED_LOOK_REGISTER.csv",
}
RP09 = {
    "units": 36000,
    "covered": 34213,
    "lower_tick": 9451,
    "upper_tick": 9551,
    "registered_looks": 36,
    "autonomous_blocks": 33,
    "disposition": "PrecisionAchieved",
    "terminal_anchor": "05a3385b1c28c2559c6ff7c89f18daccdcacb420fdedfa95acab1cb5068066e4",
    "terminal_archive_sha256": "fccabd210e14b908bfb4177a343bec0959e2cac1b84209ed5b6b14d3061852d6",
    "report_sha256": "6d5f73301dbec2eba0b7b21926bbd1b29bfbdf7dcbedc27f5c4ba26227331f22",
}


class VerificationError(Exception):
    pass


def require(condition, message):
    if not condition:
        raise VerificationError(message)


def sha256(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def git(*args):
    proc = subprocess.run(
        ["git", "--no-optional-locks", "-c", "core.fsmonitor=false", "-C", str(ROOT), *args],
        stdout=subprocess.PIPE, stderr=subprocess.PIPE, check=False,
    )
    require(proc.returncode == 0, "Git read failed: " + " ".join(args) + ": " +
            proc.stderr.decode("utf-8", errors="replace").strip())
    return proc.stdout


def clean_checkout():
    require(not git("status", "--porcelain=v1", "--untracked-files=all").strip(),
            "checkout must contain only committed changes and no untracked files")


def safe_file(base, name):
    require(isinstance(name, str) and bool(name), "empty manifest path")
    posix = PurePosixPath(name)
    require(not posix.is_absolute() and "\\" not in name and
            all(part not in ("", ".", "..") for part in name.split("/")),
            "unsafe manifest path: " + name)
    path = base / name
    require(path.is_file() and not path.is_symlink() and base.resolve() in path.resolve().parents,
            "missing, nonregular, or escaping manifest path: " + name)
    return path


def manifest_entries(manifest, base):
    entries = {}
    for line_number, line in enumerate(manifest.read_text(encoding="utf-8").splitlines(), 1):
        require(bool(line), f"empty manifest line {line_number}: {manifest.name}")
        match = re.fullmatch(r"([0-9a-f]{64})[ \t]+\*?(.+)", line)
        require(match is not None, f"malformed manifest line {line_number}: {manifest.name}")
        digest, name = match.groups()
        require(name not in entries, "duplicate manifest path: " + name)
        path = safe_file(base, name)
        require(sha256(path) == digest, "SHA-256 mismatch: " + name)
        entries[name] = digest
    require(bool(entries), "empty manifest: " + manifest.name)
    return entries


def table(path, delimiter, key, expected_count):
    with path.open(encoding="utf-8", newline="") as stream:
        reader = csv.DictReader(stream, delimiter=delimiter)
        fields = reader.fieldnames
        require(fields is not None and len(set(fields)) == len(fields) and key in fields,
                "invalid table header: " + path.name)
        rows = list(reader)
    require(len(rows) == expected_count, "unexpected row count: " + path.name)
    require(all(None not in row and all(value is not None for value in row.values()) for row in rows),
            "malformed table row: " + path.name)
    require(all(row[key] for row in rows) and len({row[key] for row in rows}) == len(rows),
            "missing or duplicate record identifier: " + path.name)
    return rows


def exact_array(record, key, expected):
    values = record.get(key)
    require(isinstance(values, list) and all(isinstance(x, str) for x in values) and
            len(values) == len(expected) and set(values) == expected,
            "incorrect freeze scope array: " + key)


def verify(result):
    require(Path(__file__).resolve() == FREEZE / "verify_freeze.py", "unexpected verifier location")
    require(Path(git("rev-parse", "--show-toplevel").decode().strip()).resolve() == ROOT,
            "unexpected Git repository root")
    clean_checkout()
    head = git("rev-parse", "HEAD").decode().strip()
    require(re.fullmatch(r"[0-9a-f]{40}", head) is not None, "invalid committed HEAD")
    git("merge-base", "--is-ancestor", CONTROLLER, "HEAD")
    result["head_commit"] = head
    trees = {revision: git("rev-parse", revision + ":SimLang").decode().strip()
             for revision in (head, PRODUCTION, BUILD, CONTROLLER)}
    require(all(value == TREE for value in trees.values()), "package tree identity changed")
    result["package_trees"] = trees

    source_manifest = ROOT / "SimLang/inst/provenance/integrated-source.sha256"
    require(sha256(source_manifest) == SOURCE_SHA, "qualified source manifest changed")
    require((source_manifest.parent / "manifest.sha256").read_text().strip() == SOURCE_SHA,
            "qualified source manifest fingerprint changed")
    source_entries = manifest_entries(source_manifest, ROOT / "SimLang")
    r_files = {path.relative_to(ROOT / "SimLang").as_posix()
               for path in (ROOT / "SimLang/R").glob("*.R")}
    require(len(source_entries) == 218 and len(r_files) == 157 and r_files <= set(source_entries),
            "qualified source inventory is not 218 files / 157 registered R files")
    counts = result["counts"]
    counts.update(package_source_hashes=218, r_files=157, package_tree_identities=4)
    print("PASS: 218 package source hashes; 157 R files; four identical package trees.", flush=True)

    freeze_manifest = FREEZE / "MANIFEST.sha256"
    entries = manifest_entries(freeze_manifest, ROOT)
    manifest_rel = freeze_manifest.relative_to(ROOT).as_posix()
    require(manifest_rel not in entries, "freeze manifest must not include itself")
    required_paths = {FREEZE_REL + "/" + name for name in
                      ("FREEZE_RECORD.json", "INDEPENDENT_REVIEW.md", "verify_freeze.py")}
    required_paths |= {FREEZE_REL + "/review-inputs/" + name for name in INPUT_NAMES}
    require(required_paths <= set(entries), "required freeze files missing from manifest")
    raw_changes = git("diff", "--no-ext-diff", "--no-textconv", "--no-renames", "--name-status",
                      "-z", CONTROLLER, "HEAD").decode().split("\0")
    require(raw_changes[-1] == "", "invalid committed-diff framing")
    fields = raw_changes[:-1]
    require(len(fields) % 2 == 0, "invalid committed-diff entries")
    changes = list(zip(fields[0::2], fields[1::2]))
    require(all(status == "A" for status, _ in changes),
            "freeze delta must only add new records; existing paths changed")
    require(len(changes) == len({name for _, name in changes}), "duplicate committed diff path")
    require({name for _, name in changes} == set(entries) | {manifest_rel},
            "committed delta and freeze manifest disagree")
    counts.update(freeze_manifest_hashes=len(entries), added_paths=len(changes))
    result["freeze_manifest_sha256"] = sha256(freeze_manifest)
    print(f"PASS: {len(entries)} freeze manifest hashes; {len(changes)} added paths only.", flush=True)

    record = json.loads((FREEZE / "FREEZE_RECORD.json").read_text(encoding="utf-8"))
    require(isinstance(record, dict), "freeze record must be an object")
    constants = {
        "schema": "SimLangRReferenceFreeze/v1", "version": "0.0.0.9214",
        "production_commit": PRODUCTION, "package_tree": TREE,
        "controller_commit": CONTROLLER, "qualification_build_commit": BUILD,
        "source_manifest_sha256": SOURCE_SHA, "linux_package_sha256": LINUX_SHA,
        "freeze_tag": "r-reference-v0.0.0.9214",
        "records_branch": "freeze/r-reference-v0.0.0.9214",
        "previous_main": "14cc8b8cefb5a4eca0948ed8a0c229f3ddb41ad8",
    }
    for key, expected in constants.items():
        require(record.get(key) == expected, "freeze record identity mismatch: " + key)
    require(record.get("phase6_authorized") is False, "Phase 6 implementation must remain unauthorized")
    exact_array(record, "scientific_obligations_closed", SCIENCE)
    exact_array(record, "unexecuted_scenarios", UNEXECUTED)
    exact_array(record, "phase6_boundaries", PHASE6)
    rp09 = record.get("rp09")
    require(isinstance(rp09, dict), "missing RP09 record")
    for key, expected in RP09.items():
        require(type(rp09.get(key)) is type(expected) and rp09[key] == expected,
                "RP09 identity mismatch: " + key)
    a4 = record.get("a4")
    require(isinstance(a4, dict) and a4.get("archive_sha256") == A4_SHA, "A4 archive identity mismatch")
    input_hashes = a4.get("original_file_hashes")
    require(isinstance(input_hashes, dict) and set(input_hashes) == INPUT_NAMES,
            "A4 original-file hash inventory mismatch")
    for name, digest in input_hashes.items():
        require(isinstance(digest, str) and re.fullmatch(r"[0-9a-f]{64}", digest) is not None,
                "invalid copied evidence digest: " + name)
        require(sha256(FREEZE / "review-inputs" / name) == digest, "copied A4 input changed: " + name)
    require(sha256(FREEZE / "INDEPENDENT_REVIEW.md") == a4.get("independent_review_sha256"),
            "independent review identity mismatch")
    counts["copied_review_input_hashes"] = len(input_hashes)

    inputs = FREEZE / "review-inputs"
    closure = table(inputs / "SIMLANG_R_REFERENCE_FINAL_CLOSURE_REGISTER.tsv", "\t", "obligation_id", 75)
    require(all(all(value.strip() for value in row.values()) for row in closure),
            "closure register contains an empty field")
    closed = {row["obligation_id"] for row in closure
              if row["current_disposition"] == "CLOSED_OWNER_APPROVED_SCOPE"}
    unexecuted = {row["obligation_id"] for row in closure
                  if row["current_disposition"] == "UNEXECUTED_IN_ADOPTED_CAMPAIGN"}
    boundaries = {row["obligation_id"] for row in closure
                  if row["current_disposition"] == "PRESERVED_PHASE6_ENTRY_NOT_AUTHORIZED"}
    require(closed == SCIENCE and unexecuted == UNEXECUTED and boundaries == PHASE6,
            "closure register changed the accepted scientific or deferred scope")
    require({row["obligation_id"] for row in closure if row["obligation_id"].startswith("AF")} == AF,
            "retained AF inventory mismatch")
    by_id = {row["obligation_id"]: row for row in closure}
    require(by_id["RP09_TERMINAL"]["current_disposition"] == "CLOSED_OWNER_ADOPTED_SELECTED_SCENARIO",
            "separate RP09 terminal disposition missing")
    require(all(by_id[identifier]["blocks_final_r_reference_freeze"] == "No" and
                by_id[identifier]["remaining_mandatory_action"] == "None" for identifier in SCIENCE),
            "a retained scientific obligation has an unresolved freeze action")
    require(by_id["P6-ENTRY"]["current_disposition"] == "ENTRY_REMAINS_CLOSED",
            "copied reconciliation improperly authorizes Phase 6 entry")
    counts.update(closure_rows=75, scientific_obligations=14, retained_af_rows=12,
                  unexecuted_scenarios=5, phase6_boundaries=8)
    print("PASS: 75 closure rows; 14 scientific closures; 12 AF rows; five unexecuted scenarios; eight Phase 6 boundaries.", flush=True)

    adoption = table(inputs / "SIMLANG_RP09_FINAL_ADOPTION_REGISTER.tsv", "\t", "record_id", 12)
    adopted = {row["record_id"]: row for row in adoption}
    terminal = adopted["RP09_TERMINAL"]
    terminal_values = {
        "production_version": "0.0.0.9214", "production_commit": PRODUCTION,
        "package_tree": TREE, "controller_commit": CONTROLLER,
        "scientific_units": "36000", "covered_intervals": "34213",
        "confidence_lower": "0.9451", "confidence_upper": "0.9551", "interval_width": "0.0100",
        "scientific_disposition": "PrecisionAchieved", "registered_looks": "36",
        "autonomous_blocks": "33", "ledger_events": "72000", "sha256": RP09["terminal_anchor"],
    }
    for key, expected in terminal_values.items():
        require(terminal.get(key) == expected, "terminal adoption mismatch: " + key)
    for identifier in UNEXECUTED:
        row = adopted[identifier]
        require(row["adoption_disposition"] == "UNEXECUTED_IN_ADOPTED_CAMPAIGN" and
                row["scientific_units"] == "0" and row["registered_looks"] == "0",
                "unexecuted scenario adoption mismatch: " + identifier)
    require(adopted["TERMINAL_NATIVE_PUBLIC_REPORT"]["sha256"] == RP09["report_sha256"] and
            adopted["RP09-A3"]["sha256"] == RP09["terminal_archive_sha256"],
            "terminal evidence digests disagree with the adoption register")

    looks = table(inputs / "SIMLANG_RP09_AUTOMATED_LOOK_REGISTER.csv", ",", "N", 36)
    previous_k = 0
    memberships = 0
    for index, row in enumerate(looks, 1):
        n, k, lower, upper, width = (int(row[key]) for key in ("N", "K", "lower_tick", "upper_tick", "width_ticks"))
        require(n == 1000 * index and 0 <= k - previous_k <= 1000, "noncontiguous scientific look counts")
        require(0 <= lower < upper <= 10000 and upper - lower == width and int(row["sequence"]) == 2 * n,
                "look interval or event count mismatch at N=" + str(n))
        require(all(re.fullmatch(r"[0-9a-f]{64}", row[key]) for key in ("anchor_sha256", "tip")),
                "invalid anchor or event-tip digest at N=" + str(n))
        accepted = []
        for tick in range(10001):
            d = 10000 * k - n * tick
            if d * d <= 18 * n * tick * (10000 - tick) + 60000 * abs(d):
                accepted.append(tick)
            memberships += 1
        require(bool(accepted) and lower == max(0, min(accepted) - 1) and
                upper == min(10000, max(accepted) + 1), "registered integer-grid inversion mismatch at N=" + str(n))
        if index < 36:
            require(width > 100 and row["status"] == "AwaitingLook" and row["next_look"] == str(n + 1000),
                    "missed or incorrectly reported earlier stop at N=" + str(n))
        else:
            require((n, k, lower, upper, width) == (36000, 34213, 9451, 9551, 100) and
                    row["status"] == "PrecisionAchieved" and row["next_look"] == "" and
                    row["anchor_sha256"] == RP09["terminal_anchor"], "terminal look mismatch")
        previous_k = k
    require(len({row["anchor_sha256"] for row in looks}) == 36, "duplicate look anchor")
    counts.update(registered_looks=36, integer_grid_memberships=memberships, adoption_rows=len(adoption))
    result["rp09"] = rp09
    result["phase6_authorized"] = False
    result["a4_archive_sha256"] = A4_SHA
    result["source_manifest_sha256"] = SOURCE_SHA
    clean_checkout()
    print(f"PASS: all 36 looks and {memberships:,} integer-grid memberships; first qualifying stop at N=36,000.", flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--evidence-dir", type=Path, required=True,
                        help="output directory outside the repository")
    args = parser.parse_args()
    evidence = args.evidence_dir.expanduser().resolve()
    if evidence == ROOT or ROOT in evidence.parents:
        parser.error("--evidence-dir must resolve outside the repository")
    evidence.mkdir(parents=True, exist_ok=True)
    result = {"schema": "SimLangRReferenceFreezeVerification/v1", "status": "FAIL", "counts": {},
              "verification_scope": "Static committed custody and registered arithmetic only; no R, scientific execution, or network."}
    exit_code = 0
    try:
        verify(result)
        result["status"] = "PASS"
    except (VerificationError, OSError, ValueError, KeyError, TypeError) as error:
        result["error"] = str(error)
        print("FREEZE CUSTODY FAIL: " + str(error), file=sys.stderr, flush=True)
        exit_code = 1
    destination = evidence / "verification.json"
    destination.write_text(json.dumps(result, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    if exit_code == 0:
        print("FREEZE CUSTODY PASS. Evidence: " + str(destination), flush=True)
    return exit_code


if __name__ == "__main__":
    raise SystemExit(main())
