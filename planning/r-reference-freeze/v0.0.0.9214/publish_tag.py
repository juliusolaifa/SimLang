#!/usr/bin/env python3
"""Publish only the owner-adopted R reference tag after static custody passes."""
import argparse
import json
import os
from pathlib import Path
import subprocess
from urllib.error import HTTPError
from urllib.request import Request, urlopen


REPOSITORY = "juliusolaifa/SimLang"
PRODUCTION = "ee38b7f630baa7f152c7fde92af88762432a3879"
PACKAGE_TREE = "66c0f8a02c523af97a73e98a0a19958871182e6b"
TAG = "r-reference-v0.0.0.9214"
BRANCH = "freeze/r-reference-v0.0.0.9214"
HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]


def require(condition, message):
    if not condition:
        raise SystemExit(message)


def git(*args):
    return subprocess.check_output(["git", *args], cwd=ROOT, text=True).strip()


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--evidence-dir", required=True, type=Path)
    args = parser.parse_args()
    require(os.environ.get("GITHUB_REPOSITORY") == REPOSITORY, "Unexpected repository")
    require(os.environ.get("GITHUB_REF") == "refs/heads/" + BRANCH, "Unexpected publication ref")
    require(os.environ.get("GITHUB_EVENT_NAME") == "push", "Unexpected publication event")
    record_commit = git("rev-parse", "HEAD")
    require(record_commit == os.environ.get("GITHUB_SHA"), "Checkout and workflow head differ")
    require(git("rev-parse", "HEAD:SimLang") == PACKAGE_TREE, "Record package tree changed")
    require(git("rev-parse", PRODUCTION + ":SimLang") == PACKAGE_TREE, "Production package tree changed")
    record = json.loads((HERE / "FREEZE_RECORD.json").read_text())
    require(record["production_commit"] == PRODUCTION and record["freeze_tag"] == TAG, "Freeze identity mismatch")
    require(record["package_tree"] == PACKAGE_TREE and record["phase6_authorized"] is False, "Scope mismatch")
    token = os.environ.get("GH_TOKEN")
    require(bool(token), "Workflow publication token is missing")
    output = args.evidence_dir.resolve()
    require(output != ROOT and ROOT not in output.parents, "Evidence directory must be outside the checkout")
    output.mkdir(parents=True, exist_ok=True)

    def api(path, payload=None, allow_missing=False):
        data = None if payload is None else json.dumps(payload).encode("utf-8")
        request = Request(
            "https://api.github.com/repos/" + REPOSITORY + path,
            data=data,
            headers={
                "Authorization": "Bearer " + token,
                "Accept": "application/vnd.github+json",
                "X-GitHub-Api-Version": "2022-11-28",
                "Content-Type": "application/json",
                "User-Agent": "SimLang-scoped-freeze-publication",
            },
            method="GET" if payload is None else "POST",
        )
        try:
            with urlopen(request, timeout=30) as response:
                return json.load(response)
        except HTTPError as error:
            if error.code == 404 and allow_missing:
                return None
            raise SystemExit("GitHub freeze publication failed: HTTP " + str(error.code)) from None

    annotation = (
        "Owner-adopted final scoped SimLang R reference 0.0.0.9214\n\n"
        "Production commit: " + PRODUCTION + "\n"
        "Package tree: " + PACKAGE_TREE + "\n"
        "Adoption-record commit: " + record_commit + "\n"
        "A4 archive SHA-256: " + record["a4"]["archive_sha256"] + "\n"
        "Independent review SHA-256: " + record["a4"]["independent_review_sha256"] + "\n"
        "Terminal archive SHA-256: " + record["rp09"]["terminal_archive_sha256"] + "\n\n"
        "Fourteen retained scientific obligations and the separate selected-scenario RP09 terminal obligation are closed at their adopted scopes.\n"
        "RP09: N=36000, K=34213, registered bounds [0.9451,0.9551], first PrecisionAchieved look.\n"
        "The other five scenarios remain unexecuted in the adopted campaign.\n"
        "Operative FCR reconstruction provenance and all retained AF limits are preserved.\n"
        "Phase 6 implementation remains separately gated.\n"
    )
    ref = api("/git/ref/tags/" + TAG, allow_missing=True)
    created = ref is None
    if created:
        obj = api("/git/tags", {
            "tag": TAG,
            "message": annotation,
            "object": PRODUCTION,
            "type": "commit",
            "tagger": {
                "name": "github-actions[bot]",
                "email": "41898282+github-actions[bot]@users.noreply.github.com",
            },
        })
        require(obj.get("object", {}).get("sha") == PRODUCTION, "Created tag targets an unexpected commit")
        tag_sha = obj["sha"]
        api("/git/refs", {"ref": "refs/tags/" + TAG, "sha": tag_sha})
        ref = api("/git/ref/tags/" + TAG)
        require(ref["object"]["sha"] == tag_sha, "Created tag ref differs from the tag object")
    require(ref["object"]["type"] == "tag", "Existing freeze ref is not an annotated tag; never overwrite it")
    tag_sha = ref["object"]["sha"]
    obj = api("/git/tags/" + tag_sha)
    require(obj.get("tag") == TAG, "Annotated tag name mismatch")
    require(obj.get("object", {}).get("type") == "commit", "Annotated tag target is not a commit")
    require(obj["object"]["sha"] == PRODUCTION, "Existing tag targets another commit; never move it")
    require(obj.get("message", "").rstrip() == annotation.rstrip(), "Existing annotation differs; never rewrite it")
    receipt = {
        "schema": "SimLangRReferenceFreezePublication/v1",
        "disposition": "FROZEN_SCOPED_TAG_VERIFIED",
        "repository": REPOSITORY,
        "tag": TAG,
        "tag_object_sha": tag_sha,
        "target_commit": PRODUCTION,
        "package_tree": PACKAGE_TREE,
        "adoption_record_commit": record_commit,
        "workflow_run_id": os.environ["GITHUB_RUN_ID"],
        "workflow_attempt": os.environ["GITHUB_RUN_ATTEMPT"],
        "created_new_tag": created,
        "phase6_authorized": False,
        "scientific_work_executed": False,
        "main_advance_pending": True,
        "tag_url": "https://github.com/" + REPOSITORY + "/tree/" + TAG,
        "record_url": "https://github.com/" + REPOSITORY + "/blob/" + record_commit + "/planning/r-reference-freeze/v0.0.0.9214/FREEZE.md",
        "a4_archive_sha256": record["a4"]["archive_sha256"],
        "terminal_archive_sha256": record["rp09"]["terminal_archive_sha256"],
    }
    (output / "publication.json").write_text(json.dumps(receipt, indent=2) + "\n")
    print("FROZEN TAG PASS: " + TAG + " -> " + PRODUCTION + "; annotated object " + tag_sha)
    print("No scientific work. Phase 6 authorization remains false. Main advancement awaits independent publication readback.")


if __name__ == "__main__":
    main()
