"""Initialize an original register after the independently approved A2 grant."""

from pathlib import Path
import sys

from controller import require, start
from github import Register
from original import INITIAL_ANCHOR, bound, check_source, policy, sha
from original_run import check_grant
from custody import load_json


def bootstrap(campaign, approval, path):
    grant = load_json(approval)
    require(campaign.startswith("original-"), "Not an original campaign")
    source = grant["source"]
    register = Register(campaign, source)
    fixture = Register(grant["qualification_campaign"], source)
    require(fixture.campaign.startswith("fixture-"), "No completed A1 controller fixture")
    evidence = fixture.read(grant["qualification_revision"])
    require(evidence["phase"] == "terminal" and evidence["boundary"]["units"] == 3000 and
            evidence["boundary"]["disposition"] == "PrecisionAchieved" and len(evidence["history"]) == 2,
            "Pinned A1 fixture has no terminal cross-run qualification")
    ids = {item["verification"]["run"] for item in evidence["history"]}
    ids |= {item["reservation"]["owner"].split(":")[0] for item in evidence["history"]}
    require(len(ids) >= 3, "A1 lacks observed cross-run checkpoint recovery")
    for run in ids:
        checked = register.api(f"actions/runs/{run}")
        require(checked["head_sha"] == source and checked["status"] == "completed" and
                checked["conclusion"] == "success", "A1 native Linux run is incomplete or from another source")
    require(sha(path) == INITIAL_ANCHOR, "Only the independently accepted third-look anchor can start A2")
    anchor = load_json(path)
    check_source(anchor)
    selected = policy(campaign)
    initial = start(selected, bound(anchor, INITIAL_ANCHOR)) | {"grant": grant}
    check_grant(initial, source, selected, register.repo)
    require(register.api("git/ref/heads/feature/rp09-automated-sequential")["object"]["sha"] == source,
            "Original dispatch source is not the exact approved feature head")
    # This creates the grant record only. A separate workflow dispatch names
    # this exact revision, so record publication cannot initiate science.
    revision = register.commit(initial)
    print(f"Registered bounded authorization {revision}")


if __name__ == "__main__":
    campaign_id, authorization, trusted_anchor = sys.argv[1:]
    bootstrap(campaign_id, Path(authorization), Path(trusted_anchor))
