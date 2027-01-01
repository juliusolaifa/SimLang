"""GitHub worker for the original RP09 adapter, gated by a separately recorded A2 grant."""

from dataclasses import asdict
import json
import os
from pathlib import Path
import re
import subprocess
import sys

from controller import accept, begin, claim, current, encode, fail, recover, require, retain
from github import Register
from original import (BINDING, CAP, INITIAL, INITIAL_ANCHOR, PLAN, PRODUCTION, SCENARIO,
                      bound, check_source, policy, prepare, qualify, sha, verify_boundary)
from custody import check_zip, load_json, single
from terminal import assemble

ROOT = Path(__file__).resolve().parent
LEGACY = ROOT.parent / "rp09-first-look"
THIRD_RUN = "53083526870"
THIRD_SOURCE = "980ff9c03e882102d394672170bec547db3d4761"
THIRD_EXECUTION = {"id": "18379756608", "run": THIRD_RUN, "source": THIRD_SOURCE,
                   "sha256": "122c01a04bf406d313347dbb3f1767bde9484ecfc5c100cd3413c5f238dfbb84"}
THIRD_BOUNDARY = {"id": "18379368196", "run": THIRD_RUN, "source": THIRD_SOURCE,
                  "sha256": "9c0f8dc9952f5a832cfaa76d52894a7dc2361ea1b406ce83f2103da9139fd45c"}


def check_grant(state, source, selected, repo):
    require(repo == "juliusolaifa/SimLang", "Unauthorized repository")
    grant = state.get("grant", {})
    required = {"repository": repo, "scheme": "RP09-A2", "scenario": SCENARIO, "source": source,
                "plan": PLAN, "binding": BINDING, "production": PRODUCTION, "first_slot": INITIAL,
                "maximum_new_attempts": CAP-INITIAL, "last_slot": CAP-1,
                "predecessor_anchor": INITIAL_ANCHOR}
    require(all(grant.get(key) == value for key,value in required.items()) and
            isinstance(grant.get("owner_authorization"), str) and grant["owner_authorization"].strip(),
            "Separate recorded bounded campaign authorization required")
    point = current(selected, state)
    require(point.units >= INITIAL and (point.units > INITIAL or point.anchor == INITIAL_ANCHOR),
            "Original checkpoint is outside the authorized campaign")
    return point


def fetch(register, pointer, target):
    artifact = register.api(f"actions/artifacts/{pointer['id']}")
    require(not artifact["expired"] and str(artifact["workflow_run"]["id"]) == pointer["run"] and
            artifact["workflow_run"]["head_sha"] == pointer["source"] and
            artifact["digest"] == f"sha256:{pointer['sha256']}", "Immutable artifact provenance differs")
    target.mkdir()
    zip_file = target.with_suffix(".zip")
    with zip_file.open("wb") as stream:
        subprocess.run(["gh", "api", "--allow-escape-sequences",
                        f"repos/{register.repo}/actions/artifacts/{pointer['id']}/zip"],
                       stdout=stream, check=True)
    check_zip(zip_file, target, pointer["sha256"])
    zip_file.unlink()


def artifact(register, run, name):
    artifacts = register.api(f"actions/runs/{run}/artifacts?name={name}")["artifacts"]
    require(len(artifacts) == 1, "No unique retained execution artifact for the reserved run")
    found, = artifacts
    require(not found["expired"] and found["workflow_run"]["head_sha"] == register.source and
            str(found["workflow_run"]["id"]) == run, "Artifact source or owner changed")
    return {"id": str(found["id"]), "run": run, "source": register.source,
            "sha256": found["digest"].removeprefix("sha256:")}


def store_parent(register, s, p, root):
    if p.units == INITIAL:
        executed, anchor, name = THIRD_EXECUTION, THIRD_BOUNDARY, "THIRD_LOOK_BOUNDARY.json"
    else:
        item = s["history"][-1]
        require(item["boundary"] == asdict(p), "Register head does not match its last accepted look")
        executed, anchor, name = item["execution"], item["verification"]["artifact"], "CAMPAIGN_BOUNDARY.json"
    fetch(register, executed, root / "parent-execution")
    fetch(register, anchor, root / "parent-anchor")
    path = root / "parent-anchor" / name
    require(sha(path) == p.anchor, "The stored predecessor is stale, corrupt or rolled back")
    record = load_json(path)
    check_source(record)
    require(bound(record, p.anchor) == p, "The independently issued look differs from its register")
    return path


def output(file, **fields):
    with file.open("a") as stream:
        for key, value in fields.items():
            print(f"{key}={value}", file=stream)


def work(register, state, rev, selected, p, root, library, outputs):
    owner = f"{os.environ['GITHUB_RUN_ID']}:{os.environ['GITHUB_RUN_ATTEMPT']}"
    if state["phase"] in {"executing", "verifying"}:
        # A completed original artifact can be recovered. A missing, incomplete or uncertain
        # attempt remains held. This path never calls the scientific worker.
        dead = state["lease"]["owner"]
        prior_run = dead.split(":")[0]
        previous = register.api(f"actions/runs/{prior_run}")
        require(previous["status"] == "completed" and prior_run != owner.split(":")[0],
                "Existing execution owner is still active")
        pointer = artifact(register, prior_run, f"rp09-a-original-execution-{prior_run}")
        require(state["phase"] != "verifying" or pointer == {k: state["evidence"][k] for k in pointer},
                "Recovered evidence is not the previously retained artifact")
        output(outputs, revision=rev, executed_run=prior_run)
        return
    result = root / "execution"
    result.mkdir()
    parent = store_parent(register, state, p, root)
    prepare(root / "parent-execution", parent, p.anchor, result)
    if state["phase"] == "claimed":
        previous = register.api(f"actions/runs/{state['lease']['owner'].split(':')[0]}")
        require(previous["status"] == "completed", "The reservation owner is still active")
        s = recover(state, owner)
    else:
        s = claim(selected, state, p.anchor, owner)
    reserved = register.commit(s, parent=rev)
    executing = register.commit(begin(s, owner), parent=reserved)
    register.fence(s["lease"]["start"], executing)
    output(outputs, revision=executing, executed_run=owner.split(":")[0])
    subprocess.run(["Rscript", "--vanilla", str(LEGACY / "execute.R"), str(Path.cwd()), str(result),
                    str(library), "campaign", str(LEGACY), str(result / "predecessor"), str(p.units), p.anchor],
                   check=True)


def audit(register, state, rev, root, executed_run, outputs):
    pointer = artifact(register, executed_run, f"rp09-a-original-execution-{executed_run}")
    owner = state["lease"]["owner"]
    require(executed_run == owner.split(":")[0], "Execution artifact does not belong to reserved run")
    destination = root / "qualification"
    destination.mkdir()
    evidence = pointer | {"owner": owner}
    if state["phase"] == "executing":
        state = retain(state, owner, evidence)
        rev = register.commit(state, parent=rev)
    else:
        require(state["phase"] == "verifying" and state["evidence"] == evidence,
                "Execution evidence differs from the saved verification checkpoint")
    output(outputs, revision=rev)
    try:
        executed = root / "executed-artifact"
        fetch(register, pointer, executed)
        result = qualify(executed, executed / "predecessor/ACCEPTED_BOUNDARY.json",
                         state["lease"]["parent"], pointer["id"], executed_run, pointer["source"],
                         destination / "CAMPAIGN_BOUNDARY.json")
        measures = {"budget": single(executed / "computational-accounting.tsv"),
                    "phases": (executed / "phase-timing.tsv").read_text(),
                    "process": (executed / "runtime/resources.txt").read_text(),
                    "store_bytes": sum(row["bytes"] for row in result["store_inventory"])}
        (destination / "execution-resource-measurements.json").write_bytes(encode(measures))
        output(outputs, qualified_count=result["look"]["N"], terminal=result["look"]["adaptive_terminal"])
    except Exception as error:
        register.commit(fail(state, owner, str(error)), parent=rev)
        raise


def publish(register, state, rev, selected, root):
    run = os.environ["GITHUB_RUN_ID"]
    verified = artifact(register, run, f"rp09-a-original-anchor-{run}")
    destination = root / "new-anchor"
    fetch(register, verified, destination)
    path = destination / "CAMPAIGN_BOUNDARY.json"
    record = load_json(path)
    check_source(record)
    require(record["execution_artifact"] == state["evidence"]["id"] and
            record["execution_run"] == state["evidence"]["run"], "Verified artifact identifies another execution")
    successor = bound(record, sha(path))
    if successor.disposition != "AwaitingLook":
        require((destination / "TERMINAL_PASS").is_file(), "Terminal native report has no verified evidence")
    proof = {"execution_sha256": state["evidence"]["sha256"], "anchor": successor.anchor,
             "artifact": verified, "run": run,
             "resources": load_json(destination / "execution-resource-measurements.json")}
    accepted = accept(selected, state, successor, record["predecessor_anchor_sha256"], proof)
    if successor.disposition != "AwaitingLook":
        assemble(root, accepted, register, fetch, THIRD_BOUNDARY, destination)
    revision = register.commit(accepted, parent=rev)
    (root / "progress.json").write_bytes(encode(accepted))
    print(json.dumps({"N": successor.units, "K": successor.covered, "lower": successor.lower,
                      "upper": successor.upper, "width": successor.upper-successor.lower,
                      "status": successor.disposition, "remaining_attempts": selected.cap-successor.units,
                      "revision": revision}), flush=True)
    if successor.disposition == "AwaitingLook":
        register.trigger(revision)


def main(activity, root_name, campaign, expected, *args):
    require(os.environ["GITHUB_RUN_ATTEMPT"] == "1" and
            re.fullmatch(r"original-[1-9][0-9]*", campaign) is not None,
            "Original dispatch requires a new run and an authorized original campaign")
    root = Path(root_name)
    root.mkdir(parents=True, exist_ok=True)
    register = Register(campaign, os.environ["GITHUB_SHA"])
    selected = policy(campaign)
    state = register.read(expected)
    p = check_grant(state, register.source, selected, register.repo)
    if activity == "work":
        work(register, state, expected, selected, p, root, Path(args[0]), Path(args[1]))
    elif activity == "audit":
        audit(register, state, expected, root, args[0], Path(args[1]))
    elif activity == "publish":
        publish(register, state, expected, selected, root)
    elif activity == "abort":
        require(state["phase"] == "verifying", "No active verification to refuse")
        register.commit(fail(state, state["lease"]["owner"], args[0]), parent=expected)
    else:
        raise ValueError(activity)


if __name__ == "__main__":
    if sys.argv[1] == "postcheck":
        execution, anchor = map(Path, sys.argv[2:])
        files = verify_boundary(execution, load_json(anchor))
        print(f"Terminal store unchanged after native report qualification. {len(files)} entries.")
    else:
        main(*sys.argv[1:])
