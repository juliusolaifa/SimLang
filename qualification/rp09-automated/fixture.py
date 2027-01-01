"""Native deterministic fixture for the same cross-run scheduler used by adapters."""

import csv
import os
from pathlib import Path
import subprocess
import sys
from time import perf_counter

from controller import Boundary, Policy, accept, begin, claim, digest, encode, fail, require, retain, start
from github import Register

LEGACY = Path(__file__).resolve().parents[1] / "rp09-first-look"
sys.path.insert(0, str(LEGACY))
from second import double_grid  # Reuse the already-used independent integer reference.


def execute(n, k, root):
    report = root / f"native-{n}.tsv"
    t = perf_counter()
    subprocess.run(["Rscript", "--vanilla", str(Path(__file__).with_name("fixture.R")),
                    str(root.parent / "library"), str(n), str(k), str(report)], check=True)
    return report.read_text(), perf_counter() - t


def audit(payload, n, k):
    row, = list(csv.DictReader(payload.splitlines(), delimiter="\t"))
    low, high, width = double_grid(n, k)
    expected = "PrecisionAchieved" if width <= 100 else "BudgetExhausted" if n == 100000 else "AwaitingLook"
    required = dict(N=str(n), K=str(k), lower=str(low), upper=str(high),
                    disposition=expected, next_look=str(n + 1000) if expected == "AwaitingLook" else "")
    require(row == required, "Independent native decision qualification failed")
    return row

def boundary(policy, row, anchor):
    return Boundary(policy.scenario, policy.plan, int(row["N"]), int(row["K"]), int(row["lower"]),
                    int(row["upper"]), row["disposition"], int(row["next_look"]) if row["next_look"] else None,
                    2*int(row["N"]), anchor)


def run(root, campaign, revision):
    run_id = os.environ["GITHUB_RUN_ID"]
    owner = f"{run_id}:{os.environ['GITHUB_RUN_ATTEMPT']}"
    require(os.environ["GITHUB_RUN_ATTEMPT"] == "1", "Use an explicit reconciled continuation run")
    if not campaign:
        require(not revision and os.environ["GITHUB_EVENT_NAME"] == "push",
                "The fixture must originate at its qualifying feature push")
        campaign = f"fixture-{run_id}"
    require(campaign.startswith("fixture-"), "Original scientific execution is separately authorized")
    register = Register(campaign, os.environ["GITHUB_SHA"])
    policy = Policy(campaign, "synthetic-supplied-memberships", digest(b"RP09-A1 fixture v1"),
                    0, 1000, 1000, 100000, 2)
    if not revision:
        payload, _ = execute(1000, 1000, root)
        first = audit(payload, 1000, 1000)
        initial = boundary(policy, first, digest(encode(first)))
        s = start(policy, initial)
        revision = register.commit(s)
        maximum, _ = execute(100000, 50000, root)
        require(audit(maximum, 100000, 50000)["disposition"] == "BudgetExhausted", "Native cap control")
    s = register.read(revision)
    parent = Boundary(**s["boundary"])
    if s["history"]:
        stored = s["history"][-1]["verification"]["fixture_anchor"]
        require(digest(encode(stored)) == parent.anchor, "Corrupted retained fixture anchor")
    wanted = parent.next_look
    if s["phase"] == "verifying":
        require(wanted == 2000 and s["lease"]["owner"] != owner,
                "Cross-run check requires a different workflow owner")
        require(s["evidence"]["sha256"] == digest(s["evidence"]["native_tsv"].encode()),
                "Durable interrupted fixture evidence changed")
        checking, current_revision = s, revision
        print("CHECKPOINT RECOVERY PASS zero native calls to the recorded fixture block", flush=True)
    else:
        acquired = claim(policy, s, parent.anchor, owner)
        (root / "reservation.json").write_bytes(encode(acquired["lease"]))
        lease_revision = register.commit(acquired, parent=revision)
        competing = claim(policy, s, parent.anchor, f"{owner}-other")
        try:
            register.commit(competing, parent=revision)
        except Exception as error:
            require("fast forward" in str(error).lower(), "Git CAS refusal had an unexpected cause")
            print("CONCURRENT OWNER CAS REFUSED", flush=True)
        else:
            raise AssertionError("Concurrent owner advanced the progress register")
        live = begin(acquired, owner)
        live_revision = register.commit(live, parent=lease_revision)
        slot = acquired["lease"]["start"]
        register.fence(slot, live_revision)
        try:
            register.fence(slot, live_revision)
        except Exception as error:
            require("already exists" in str(error).lower(), "Duplicate fence had an unexpected cause")
            print("DURABLE DUPLICATE FENCE REFUSED", flush=True)
        else:
            raise AssertionError("Duplicate dispatch fence was created")
        try:
            payload, seconds = execute(wanted, wanted, root)
            ev = {"owner": owner, "sha256": digest(payload.encode()), "kind": "supplied-counts",
                  "native_tsv": payload, "seconds": seconds}
            checking = retain(live, owner, ev)
            current_revision = register.commit(checking, parent=live_revision)
        except Exception as error:
            register.commit(fail(live, owner, str(error)), parent=live_revision)
            raise
        if wanted == 2000:
            print("DURABLE CHECKPOINT PUBLISHED before independent qualification", flush=True)
            register.trigger(current_revision)
            return
    try:
        execution = checking["evidence"]
        row = audit(execution["native_tsv"], wanted, wanted)
        anchor = {"parent_anchor": parent.anchor, "scope": policy.identity,
                  "run": run_id, "look": row, "execution_sha256": execution["sha256"]}
        encoded = encode(anchor)
        (root / "continuation-anchor.json").write_bytes(encoded)
        bound = boundary(policy, row, digest(encoded))
        proof = {"execution_sha256": execution["sha256"], "anchor": bound.anchor,
                 "fixture_anchor": anchor, "queued_by": revision, "run": run_id}
        terminal_or_ready = accept(policy, checking, bound, parent.anchor, proof)
    except Exception as error:
        register.commit(fail(checking, checking["lease"]["owner"], str(error)), parent=current_revision)
        raise
    final_revision = register.commit(terminal_or_ready, parent=current_revision)
    (root / "progress.json").write_bytes(encode(terminal_or_ready))
    print(f"FIXTURE PASS {wanted} {bound.disposition} {bound.anchor}", flush=True)
    if bound.disposition == "AwaitingLook":
        register.trigger(final_revision)
    else:
        require(wanted == 3000 and bound.disposition == "PrecisionAchieved",
                "Fixture did not stop at its independent precision boundary")


if __name__ == "__main__":
    path, campaign, revision = sys.argv[1:]
    run(Path(path), campaign, revision)
