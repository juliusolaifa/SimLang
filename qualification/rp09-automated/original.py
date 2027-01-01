"""RP09 scientific adapter. Inputs and receipts are owned by the existing native harness."""

import csv
from pathlib import Path
import shutil
import sys

from controller import Boundary, Policy, Refusal, require

LEGACY = Path(__file__).resolve().parents[1] / "rp09-first-look"
sys.path.insert(0, str(LEGACY))
from custody import inventory, load_json, rows, sha, single, verify_boundary, write_json
from second import double_grid, journal
from streams import master, verify_stream_row

PRODUCTION = "ee38b7f630baa7f152c7fde92af88762432a3879"
PACKAGE = "66c0f8a02c523af97a73e98a0a19958871182e6b"
PLAN = "abc54ba3d600f725519fc552fd5ac967a7427ed144e1a23566bf9f4181e8600f"
BINDING = "5d906dee838e1aefbfdadfc910a7ad49c5f641cd11adb53afb219910a0ac472b"
INITIAL_ANCHOR = "a31cf1739f4fe2ed0a35de0f4048cf5909e95397803acf11eb608a69f9b64f10"
INITIAL = 3000
LOOK = 1000
CAP = 100000
SCENARIO = "8:scenario1:n15:PositiveInteger1:11:21:12:μ4:Real1:01:01:02:σ12:PositiveReal1:11:21:0"
COUNTERS = dict(attempts=1000, units=1000, sample_blocks=1000, observations=20000,
                primitives=40000, students=1000, contributions=1000, commits=1000,
                fits=0, retries=0, replacements=0, scientific_replays=0, forbidden_calls=0)


def policy(campaign):
    return Policy(campaign, SCENARIO, PLAN, 0, LOOK, LOOK, CAP, 2)


def bound(record, checksum):
    look = record["look"]
    return Boundary(SCENARIO, PLAN, int(look["N"]), int(look["K"]), int(look["lower_tick"]),
                    int(look["upper_tick"]), look["status"], int(look["next_look"]) if look["next_look"] else None,
                    int(look["sequence"]), checksum)


def check_source(record):
    identity = record["plan"]
    require((record["production_commit"], record["package_tree"], identity["plan_id"], identity["binding_id"]) ==
            (PRODUCTION, PACKAGE, PLAN, BINDING), "Original source or plan provenance differs")


def prepare(old, path, expected, result):
    require(sha(path) == expected, "Untrusted RP09 predecessor anchor")
    record = load_json(path)
    check_source(record)
    b = bound(record, expected)
    b.check(policy("preflight"))
    require(b.disposition == "AwaitingLook" and b.units >= INITIAL, "Predecessor cannot continue")
    if b.units == INITIAL:
        require(expected == INITIAL_ANCHOR and b.covered == 2840, "Third-look boundary differs")
    verify_boundary(old, record)
    parent = result / "predecessor"
    parent.mkdir()
    shutil.copyfile(path, parent / "ACCEPTED_BOUNDARY.json")
    shutil.copytree(old / "live-store", result / "live-store")
    for name in ("plan.rds", "original-header.rds", "original-monitor.rds"):
        shutil.copyfile(old / name, parent / name)
    shutil.copyfile(old / record["look_file"], parent / "registered-parent.tsv")
    print(f"ORIGINAL PREDECESSOR PASS {b.units} {b.events} {b.anchor}", flush=True)


def qualify(result, parent_path, parent_digest, artifact, run, source, output):
    require(sha(parent_path) == parent_digest, "Stale or corrupt predecessor")
    parent = load_json(parent_path)
    check_source(parent)
    b = bound(parent, parent_digest)
    b.check(policy("verify"))
    require(b.disposition == "AwaitingLook", "Terminal dispatch is prohibited")
    require((result / "EXECUTION_PASS").read_text().strip() == "RP09 CAMPAIGN LOOK NATIVE EXECUTION PASS",
            "No complete unambiguous native execution to qualify")
    counts = single(result / "computational-accounting.tsv")
    require(all(int(counts[key]) == value for key, value in COUNTERS.items()), "Scientific budget mismatch")
    look = single(result / "campaign-look.tsv")
    plan = single(result / "plan-identities.tsv")
    require(plan == parent["plan"] and (look["plan_id"], look["binding_id"], look["predecessor_tip"]) ==
            (PLAN, BINDING, parent["look"]["tip"]), "Original scientific plan or tip differs")
    current = inventory(result / "live-store", b.events + 2*LOOK)
    require(current[:b.events+2] == parent["store_inventory"], "Previously accepted events changed")
    actual = rows(result / "independent-unit-audit.tsv")
    assigned = rows(result / "allocation.tsv")
    require(len(actual) == len(assigned) == LOOK and len({r["assignment_sha256"] for r in assigned}) == LOOK,
            "Incomplete or duplicate new scientific membership")
    new_k = 0
    initial = master(int(plan["seed"]))
    for slot, observed, allocation in zip(range(b.units, b.next_look), actual, assigned, strict=True):
        require(int(allocation["slot"]) == slot and allocation["task_id"] == observed["task_id"],
                "New allocation does not match its original slot")
        new_k += verify_stream_row(observed, slot, initial)
    n = b.next_look
    k = b.covered + new_k
    lo, hi, width = double_grid(n, k)
    expected = "PrecisionAchieved" if width <= 100 else "BudgetExhausted" if n == CAP else "AwaitingLook"
    require(tuple(int(look[key]) for key in ("N","K","lower_tick","upper_tick","width_ticks",
                "retained_N","retained_K","new_N","new_K","sequence")) ==
            (n,k,lo,hi,width,b.units,b.covered,LOOK,new_k,2*n) and look["status"] == expected and
            look["next_look"] == (str(n+LOOK) if expected == "AwaitingLook" else "") and
            look["adaptive_terminal"] == ("FALSE" if expected == "AwaitingLook" else "TRUE"),
            "Independent registered count, confidence sequence or disposition differs")
    operations = journal(result, start=b.units)
    record = {"scope": "RP09 selected scenario, original same-build continuation",
              "production_commit": PRODUCTION, "package_tree": PACKAGE, "plan": plan,
              "look": look, "look_file": "campaign-look.tsv", "store_inventory": current,
              "predecessor_anchor_sha256": parent_digest, "predecessor_store_files": b.events+2,
              "execution_manifest_sha256": sha(result / "MANIFEST.sha256"), "execution_artifact": artifact,
              "execution_run": run, "execution_commit": source}
    write_json(output, record)
    print(f"INDEPENDENT ORIGINAL PASS {n} {k} {lo}:{hi} {width} {expected}; "
          f"{operations} operations; anchor {sha(output)}", flush=True)
    return record


def write_register(boundaries, path):
    fields = ("N","K","lower_tick","upper_tick","width_ticks","status","next_look","sequence","tip")
    count = 0
    with path.open("w", newline="") as stream:
        writer = csv.DictWriter(stream, fieldnames=("anchor_sha256", *fields))
        writer.writeheader()
        for file in boundaries:
            row = load_json(file)
            check_source(row)
            if count:
                require(row["predecessor_anchor_sha256"] == previous and earlier["status"] == "AwaitingLook",
                        "Terminal acceptance or anchor-chain ordering failed")
            look = row["look"]
            n, k = int(look["N"]), int(look["K"])
            require(n == count + LOOK and tuple(int(look[key]) for key in fields[2:5]) == double_grid(n,k),
                    "Independent cumulative history differs")
            earlier = look
            previous = sha(file)
            count = n
            writer.writerow({"anchor_sha256": previous} | {key: look[key] for key in fields})
    require(count and earlier["status"] in ("PrecisionAchieved", "BudgetExhausted"), "No terminal look admitted")


if __name__ == "__main__":
    activity, *args = sys.argv[1:]
    if activity == "prepare":
        old, path, expected, result = args
        prepare(Path(old), Path(path), expected, Path(result))
    elif activity == "qualify":
        result, parent, expected, artifact, run, source, output = args
        qualify(Path(result), Path(parent), expected, artifact, run, source, Path(output))
    elif activity == "register":
        write_register([Path(x) for x in args[1:]], Path(args[0]))
    else:
        raise Refusal("Unknown original-study adapter operation")
