"""Native deterministic fixture for the same cross-run scheduler used by adapters."""

import csv
import json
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


def audit(n, k, run, root):
    report = root / f"native-{n}.tsv"
    t = perf_counter()
    subprocess.run(["Rscript", "--vanilla", str(Path(__file__).with_name("fixture.R")),
                    str(root.parent / "library"), str(n), str(k), str(report)], check=True)
    with report.open() as stream:
        row, = list(csv.DictReader(stream, delimiter="\t"))
    low, high, width = double_grid(n, k)
    expected = "PrecisionAchieved" if width <= 100 else "BudgetExhausted" if n == 100000 else "AwaitingLook"
    required = dict(N=str(n), K=str(k), lower=str(low), upper=str(high),
                    disposition=expected, next_look=str(n + 1000) if expected == "AwaitingLook" else "")
    require(row == required, "Independent native decision qualification failed")
    return row, {"run": run, "seconds": perf_counter() - t, "reference": required}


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
        first, proof = audit(1000, 1000, run_id, root)
        initial = boundary(policy, first, digest(encode(proof["reference"])))
        s = start(policy, initial)
        revision = register.commit(s)
        _, maximum = audit(100000, 50000, run_id, root)
        require(maximum["reference"]["disposition"] == "BudgetExhausted", "Native cap control")
    s = register.read(revision)
    parent = Boundary(**s["boundary"])
    if s["history"]:
        retained = s["history"][-1]["verification"]["fixture_anchor"]
        require(digest(encode(retained)) == parent.anchor, "Corrupted retained fixture anchor")
    acquired = claim(policy, s, parent.anchor, owner)
    request = root / "reservation.json"
    request.write_bytes(encode(acquired["lease"]))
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
    try:
        wanted = parent.next_look
        row, proof = audit(wanted, wanted, run_id, root)
        raw = (root / f"native-{wanted}.tsv").read_bytes()
        ev = {"owner": owner, "sha256": digest(raw), "kind": "supplied-counts"}
        checking = retain(live, owner, ev)
        current_revision = register.commit(checking, parent=live_revision)
        anchor = {"parent_anchor": parent.anchor, "scope": policy.identity,
                  "run": run_id, "look": row, "execution_sha256": ev["sha256"]}
        encoded = encode(anchor)
        (root / "continuation-anchor.json").write_bytes(encoded)
        bound = boundary(policy, row, digest(encoded))
        proof |= {"execution_sha256": ev["sha256"], "anchor": bound.anchor,
                  "fixture_anchor": anchor, "queued_by": revision}
        terminal_or_ready = accept(policy, checking, bound, parent.anchor, proof)
    except Exception as error:
        last = locals().get("checking", live)
        last_revision = locals().get("current_revision", live_revision)
        register.commit(fail(last, owner, str(error)), parent=last_revision)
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
