"""Verify NB0's add-only repository scope; never invoke scientific code."""

import argparse
import hashlib
import json
import os
from pathlib import Path
import subprocess
import sys


BASE = "63772794d13b93f81bd5e906f11cd9200ed2f763"
BASE_TREE = "c9f05b3dee688d65c7c2c89a33b62732607909ab"
NATIVE_TREE = "86c18a25ebd70ca1129495053788b7ffdc074845"
R_TREE = "66c0f8a02c523af97a73e98a0a19958871182e6b"
ADDITIONS = {
    "planning/phase6/nb0/CONTRACT.md",
    "planning/phase6/nb0/verify_scope.py",
    ".github/workflows/p6-nb0-contract.yml",
}
ROOT = Path(__file__).resolve().parents[3]


def git(*args):
    return subprocess.run(
        ["git", "-C", str(ROOT), *args], check=True, capture_output=True
    ).stdout


def revision(name):
    return git("rev-parse", "--verify", name).decode().strip()


def inventory(ref):
    records = {}
    for record in git("ls-tree", "-rz", ref).split(b"\0"):
        if not record:
            continue
        metadata, path = record.split(b"\t", 1)
        mode, kind, oid = metadata.decode("ascii").split()
        records[path.decode("utf-8")] = [mode, kind, oid]
    return records


def require(condition, message):
    if not condition:
        raise ValueError(message)


def qualify(output):
    head = revision("HEAD")
    expected = os.environ.get("GITHUB_SHA")
    if os.environ.get("GITHUB_ACTIONS") == "true":
        require(expected == head, "checkout does not match triggering SHA")
        require(os.environ.get("GITHUB_REPOSITORY") == "juliusolaifa/SimLang",
                "unexpected repository")
        require(os.environ.get("GITHUB_REF_NAME") == "phase6/nb0-notebook-contract",
                "unexpected branch")
        require(os.environ.get("GITHUB_EVENT_NAME") == "push", "unexpected event")
    require(revision(BASE + "^{tree}") == BASE_TREE, "baseline tree differs")
    git("merge-base", "--is-ancestor", BASE, head)
    before, after = inventory(BASE), inventory(head)
    require(set(after) - set(before) == ADDITIONS, "unexpected added paths")
    changed = [path for path, entry in before.items() if after.get(path) != entry]
    require(not changed, "existing entries changed or removed: " + repr(changed))
    require(revision("HEAD:native") == NATIVE_TREE, "native tree changed")
    require(revision("HEAD:SimLang") == R_TREE, "frozen R package tree changed")
    require(not git("status", "--porcelain", "--untracked-files=no"),
            "tracked worktree differs from committed source")

    sources = []
    for path in sorted(ADDITIONS):
        mode, kind, oid = after[path]
        require((mode, kind) == ("100644", "blob"), "unexpected file type: " + path)
        payload = git("show", head + ":" + path)
        require(payload == (ROOT / path).read_bytes(), "worktree bytes differ: " + path)
        text = payload.decode("utf-8")
        require("\0" not in text and len(payload) <= 24576, "invalid/big file: " + path)
        sources.append({"path": path, "git_blob": oid, "bytes": len(payload),
                        "sha256": hashlib.sha256(payload).hexdigest()})

    (output / "source-manifest.sha256").write_text(
        "".join(f"{row['sha256']}  {row['path']}\n" for row in sources), encoding="utf-8"
    )
    (output / "preserved-inventory.tsv").write_text(
        "path\tmode\ttype\tgit_object\n" + "".join(
            f"{path}\t{entry[0]}\t{entry[1]}\t{entry[2]}\n"
            for path, entry in sorted(before.items())
        ), encoding="utf-8"
    )
    (output / "CONTRACT.md").write_bytes((ROOT / "planning/phase6/nb0/CONTRACT.md").read_bytes())
    result = {
        "status": "PASS", "scope": "NB0 document and source custody only",
        "commit": head, "tree": revision("HEAD^{tree}"),
        "baseline_commit": BASE, "baseline_tree": BASE_TREE,
        "preserved_entries": len(before), "added_entries": len(sources),
        "native_tree": NATIVE_TREE, "frozen_r_tree": R_TREE,
        "sources": sources,
        "github_run_id": os.environ.get("GITHUB_RUN_ID"),
        "github_run_attempt": os.environ.get("GITHUB_RUN_ATTEMPT"),
        "scientific_tests_run": 0, "scientific_units_run": 0,
        "native_builds_run": 0, "notebook_runtime_qualified": False,
        "architectural_review": "separate independent review required",
    }
    (output / "scope.json").write_text(json.dumps(result, indent=2) + "\n", encoding="utf-8")
    print(json.dumps(result, indent=2))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--evidence-dir", type=Path, required=True)
    args = parser.parse_args()
    output = args.evidence_dir.resolve()
    require(output != ROOT and ROOT not in output.parents,
            "evidence directory must be outside the source checkout")
    output.mkdir(parents=True, exist_ok=False)
    try:
        qualify(output)
    except (ValueError, OSError, subprocess.CalledProcessError) as error:
        result = {"status": "FAIL", "scope": "NB0 document and source custody only",
                  "reason": str(error)}
        (output / "scope.json").write_text(json.dumps(result, indent=2) + "\n", encoding="utf-8")
        print(json.dumps(result), file=sys.stderr)
        return 1
    finally:
        files = sorted(path for path in output.iterdir() if path.is_file())
        (output / "evidence.sha256").write_text("".join(
            f"{hashlib.sha256(path.read_bytes()).hexdigest()}  {path.name}\n" for path in files
        ), encoding="utf-8")
    return 0


if __name__ == "__main__":
    sys.exit(main())
