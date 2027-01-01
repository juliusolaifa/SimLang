"""RP09.3 accepted-prefix custody and independent third-look qualification."""

import math
import shutil
import sys
from pathlib import Path

from custody import inventory, load_json, rows, sha, single, verify_boundary, write_json
from second import double_grid, journal, prefix_check as first_prefix_check
from streams import master, verify_stream_row

PARENT_SHA = "9f2c31b349a851280e236fe240d535d83ad4d75fdd738e6e9c9a8768ad8a4ef7"
PARENT_HEAD = "7234eb67359e6abf1e14d5ae28933c8d6f570521"
PARENT_TIP = "b6fb0169fdd79a9fec42a3ff7fead2a981841b08cd397eb11f30e942b0b899bc"
PARENT_REPORT = "8f838366a501d4e7d1f4212679fe105e91895781cf8dd6c39c9af3cd140fac36"
START = 2000
END = 3000

RETAINED_ROWS = (
    ("predecessor/first-look-membership-rows.tsv", "first-look-membership-rows.tsv"),
    ("independent-unit-audit.tsv", "second-look-membership-rows.tsv"),
    ("second-look.tsv", "second-look.tsv"),
)


def parent_anchor(path):
    if sha(path) != PARENT_SHA:
        raise ValueError("Accepted second-look anchor digest differs")
    record = load_json(path)
    look = record["look"]
    if (record["execution_commit"], record["look_file"], len(record["store_inventory"])) != (
        PARENT_HEAD, "second-look.tsv", 4002
    ):
        raise ValueError("Accepted second-look provenance differs")
    keys = ("N", "K", "sequence", "lower_tick", "upper_tick", "width_ticks", "status", "next_look", "tip")
    if tuple(look[key] for key in keys) != (
        "2000", "1897", "4000", "9214", "9671", "457", "AwaitingLook", "3000", PARENT_TIP
    ):
        raise ValueError("Accepted second-look registration differs")
    return record


def combined_rows(proof):
    pieces = [(proof / path).read_bytes().splitlines(keepends=True) for _, path in RETAINED_ROWS[:2]]
    if any(len(piece) != 1001 for piece in pieces) or pieces[0][0] != pieces[1][0]:
        raise ValueError("Retained first and second looks do not form two complete compatible blocks")
    return b"".join(pieces[0] + pieces[1][1:])


def prefix_check(executed, events):
    proof = executed / "predecessor"
    parent = parent_anchor(proof / "SECOND_LOOK_BOUNDARY.json")
    manifest = proof / "second-look-MANIFEST.sha256"
    if sha(manifest) != parent["execution_manifest_sha256"]:
        raise ValueError("Accepted second-look execution manifest differs")
    members = dict(line.split("  ", 1)[::-1] for line in manifest.read_text().splitlines())
    for source, copied in RETAINED_ROWS:
        if sha(proof / copied) != members[f"./{source}"]:
            raise ValueError(f"Accepted second-look evidence differs: {source}")
    if (proof / "cumulative-membership-rows.tsv").read_bytes() != combined_rows(proof):
        raise ValueError("Cumulative predecessor evidence differs from the checked original blocks")
    current = inventory(executed / "live-store", events)
    if current[:4002] != parent["store_inventory"]:
        raise ValueError("One or more accepted predecessor store files differ")
    return current, parent


def prepare(second, anchor_dir, verified, executed):
    path = anchor_dir / "SECOND_LOOK_BOUNDARY.json"
    parent = parent_anchor(path)
    verify_boundary(second, parent)
    first_prefix_check(second, 4000)
    if (verified / "VERIFICATION_PASS").read_text().strip() != "RP09.2 ANCHORED RESTORE AND PUBLIC REPORT PASS":
        raise ValueError("Accepted second-look native report qualification is absent")
    before = verified / "verified-prefix-before.json"
    after = verified / "verified-prefix-after.json"
    audit = load_json(after)
    report = single(verified / "public-report-verification.tsv")
    if (
        (verified / "accepted-boundary.sha256").read_text().strip() != PARENT_SHA
        or sha(verified / path.name) != PARENT_SHA
        or before.read_bytes() != after.read_bytes()
        or (audit["anchor_sha256"], audit["files"], audit["registered_look"], audit["structural_science_work"])
        != (PARENT_SHA, 4002, 2000, 0)
        or (report["verified"], report["sha256"], report["restored_sequence"], report["restored_tip"], report["scientific_work"])
        != ("TRUE", PARENT_REPORT, "4000", PARENT_TIP, "0")
        or sha(verified / "rp09-second-look-public.rds") != PARENT_REPORT
    ):
        raise ValueError("Accepted second-look custody/report evidence does not match immutable boundary")
    shutil.copytree(second / "live-store", executed / "live-store")
    proof = executed / "predecessor"
    proof.mkdir()
    shutil.copyfile(path, proof / path.name)
    shutil.copyfile(second / "MANIFEST.sha256", proof / "second-look-MANIFEST.sha256")
    for source, copied in RETAINED_ROWS:
        shutil.copyfile(second / source, proof / copied)
    for name in ("VERIFICATION_PASS", "verified-prefix-after.json", "public-report-verification.tsv"):
        shutil.copyfile(verified / name, proof / f"second-{name}")
    (proof / "cumulative-membership-rows.tsv").write_bytes(combined_rows(proof))
    prefix_check(executed, 4000)
    print(f"RP09.3 PARENT PASS: SHA-256 {PARENT_SHA}. All 4,002 predecessor files authenticated and copied.")


def issue(executed, destination, run, head, artifact, digest):
    current, parent = prefix_check(executed, 6000)
    if (executed / "EXECUTION_PASS").read_text().strip() != "RP09 THIRD LOOK NATIVE EXECUTION PASS":
        raise ValueError("No complete authorized third look")
    predecessor_rows = rows(executed / "predecessor/cumulative-membership-rows.tsv")
    if (
        [int(row["scientific_slot"]) for row in predecessor_rows] != list(range(START))
        or any(row["membership"] not in {"0", "1"} for row in predecessor_rows)
        or tuple(sum(int(row["membership"]) for row in block)
                 for block in (predecessor_rows[:1000], predecessor_rows[1000:])) != (949, 948)
    ):
        raise ValueError("Original cohorts or membership counts differ")
    new_rows = rows(executed / "independent-unit-audit.tsv")
    allocation = rows(executed / "allocation.tsv")
    if len(new_rows) != 1000 or len(allocation) != 1000:
        raise ValueError("Third look does not contain exactly 1,000 observations of the unit-level coverage indicator")
    if len({row["assignment_sha256"] for row in allocation}) != 1000:
        raise ValueError("Third-look allocation digest repeats")
    initial = master(2026)
    new_k = 0
    for slot, source, assigned in zip(range(START, END), new_rows, allocation):
        if int(assigned["slot"]) != slot or assigned["task_id"] != source["task_id"]:
            raise ValueError("Retained third-look allocation differs from dispatched scientific task")
        for key in ("observation_max_abs_error", "interval_max_abs_error"):
            value = float(source[key])
            if not math.isfinite(value) or value < 0:
                raise ValueError(f"Invalid arithmetic audit: {key}")
        new_k += verify_stream_row(source, slot, initial)

    k = 1897 + new_k
    lo, hi, width = double_grid(END, k)
    look = single(executed / "third-look.tsv")
    plan = single(executed / "plan-identities.tsv")
    keys = ("N", "K", "lower_tick", "upper_tick", "width_ticks", "retained_N", "retained_K", "new_N", "new_K", "sequence")
    if tuple(int(look[key]) for key in keys) != (END, k, lo, hi, width, START, 1897, 1000, new_k, 6000):
        raise ValueError("Native third-look result disagrees with independently inverted cumulative sequence")
    if plan != parent["plan"] or any(look[key] != plan[key] for key in ("plan_id", "binding_id")):
        raise ValueError("Third look changed the accepted plan or binding")
    if (
        width <= 100 or look["status"] != "AwaitingLook" or look["next_look"] != "4000"
        or look["adaptive_terminal"] != "FALSE" or look["predecessor_tip"] != PARENT_TIP
    ):
        raise ValueError("Third-look decision or predecessor link differs")
    journal_count = journal(executed, start=START)
    record = {
        "scope": "RP09 original third look; independent continuation boundary; same build",
        "production_commit": parent["production_commit"],
        "package_tree": parent["package_tree"],
        "predecessor_anchor_sha256": PARENT_SHA,
        "predecessor_store_files": 4002,
        "predecessor_run": parent["execution_run"],
        "predecessor_artifact": parent["execution_artifact"],
        "execution_run": run,
        "execution_commit": head,
        "execution_artifact": artifact,
        "execution_artifact_digest": digest,
        "execution_manifest_sha256": sha(executed / "MANIFEST.sha256"),
        "plan": plan,
        "look": look,
        "look_file": "third-look.tsv",
        "store_inventory": current,
    }
    file = destination / "THIRD_LOOK_BOUNDARY.json"
    write_json(file, record)
    print(f"RP09.3 INDEPENDENT PASS. 1,000 stream assignments, 40,000 primitive numerators, "
          f"{journal_count:,} operation entries, 10,001 grid ticks. "
          f"N={END} K={k} (1,897+{new_k}), ticks {lo}:{hi}, width {width}. AwaitingLook.")
    print("Independently issued continuation anchor:", sha(file))


def verify(executed, path, output):
    current, _ = prefix_check(executed, 6000)
    boundary = load_json(path)
    if boundary["predecessor_anchor_sha256"] != PARENT_SHA or current != verify_boundary(executed, boundary):
        raise ValueError("Third-look boundary or immutable predecessor differs")
    write_json(output, {
        "anchor_sha256": sha(path),
        "predecessor_anchor_sha256": PARENT_SHA,
        "unchanged_predecessor_store_files": 4002,
        "files": len(current),
        "bytes": sum(row["bytes"] for row in current),
        "registered_look": END,
        "structural_science_work": 0,
    })


if __name__ == "__main__":
    action, *args = sys.argv[1:]
    if action == "prepare":
        prepare(*(Path(x) for x in args))
    elif action == "prefix":
        files, _ = prefix_check(Path(args[0]), int(args[1]))
        print(f"All 4,002 predecessor files preserved in {len(files):,} authenticated live-store entries.")
    elif action == "issue":
        issue(Path(args[0]), Path(args[1]), *args[2:])
    elif action == "verify":
        verify(*(Path(x) for x in args))
    else:
        raise SystemExit("Unknown RP09.3 custody operation")
