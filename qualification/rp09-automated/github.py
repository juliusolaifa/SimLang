"""GitHub transport for a single append-only campaign register."""

import json
import os
import re
import subprocess

from controller import Refusal, encode, require

SHA = r"[a-f0-9]{40}"


class Register:
    def __init__(self, campaign, source):
        require(re.fullmatch(r"(fixture|original)-[1-9][0-9]*", campaign) is not None,
                "Invalid campaign register name")
        require(re.fullmatch(SHA, source) is not None, "Unpinned workflow source")
        self.campaign = campaign
        self.source = source
        self.repo = os.environ["GITHUB_REPOSITORY"]
        self.branch = f"state/rp09-automated/{campaign}"

    def api(self, endpoint, payload=None, method="GET"):
        result = subprocess.run(["gh", "api", "--method", method,
                                 f"repos/{self.repo}/{endpoint}"] +
                                (["--input", "-"] if payload is not None else []),
                                input=None if payload is None else encode(payload),
                                capture_output=True, check=False)
        if result.returncode:
            raise Refusal(result.stderr.decode().strip())
        return json.loads(result.stdout) if result.stdout else None

    def read(self, expected):
        require(re.fullmatch(SHA, expected) is not None, "Missing exact expected register revision")
        ref = self.api(f"git/ref/heads/{self.branch}")
        require(ref["object"]["sha"] == expected, "Stale or rolled-back register revision")
        commit = self.api(f"git/commits/{expected}")
        entries = self.api(f"git/trees/{commit['tree']['sha']}")["tree"]
        require(len(entries) == 1 and entries[0]["path"] == "progress.json" and
                entries[0]["type"] == "blob", "Invalid progress tree")
        record = self.api(f"git/blobs/{entries[0]['sha']}")
        import base64
        value = json.loads(base64.b64decode(record["content"]))
        require(value["source"] == self.source and value["campaign"] == self.campaign,
                "Register source or campaign differs")
        return value

    def commit(self, state, *, parent=None):
        value = state | {"source": self.source, "campaign": self.campaign}
        tree = self.api("git/trees", {"tree": [{"path": "progress.json", "type": "blob",
            "mode": "100644", "content": encode(value).decode()}]}, "POST")
        commit = self.api("git/commits", {"message": f"{self.campaign} {state['phase']}",
            "tree": tree["sha"], "parents": [] if parent is None else [parent]}, "POST")
        if parent is None:
            self.api("git/refs", {"ref": f"refs/heads/{self.branch}", "sha": commit["sha"]}, "POST")
        else:
            # Only a child of the currently committed revision is a fast-forward.
            self.api(f"git/refs/heads/{self.branch}", {"sha": commit["sha"], "force": False}, "PATCH")
        print(f"REGISTER {self.branch} {commit['sha']} {state['phase']}", flush=True)
        return commit["sha"]

    def fence(self, slot, executing):
        require(isinstance(slot, int) and 0 <= slot and re.fullmatch(SHA, executing),
                "Invalid dispatch fence")
        # This is a create-only ref independent of the mutable register head. A
        # replay of a stale register cannot reuse its previously fenced slot.
        ref = f"refs/tags/rp09-automated/{self.campaign}/slot-{slot}"
        self.api("git/refs", {"ref": ref, "sha": executing}, "POST")
        print(f"DISPATCH FENCE {slot} {executing}", flush=True)

    def trigger(self, revision):
        require(os.environ["GITHUB_REF_NAME"] == "feature/rp09-automated-sequential",
                "Unexpected dispatch ref")
        actual = self.api(f"git/ref/heads/{os.environ['GITHUB_REF_NAME']}")["object"]["sha"]
        require(actual == self.source, "Feature head changed before scheduling the successor")
        result = self.api("actions/workflows/native-qualification.yml/dispatches",
                          {"ref": os.environ["GITHUB_REF_NAME"], "inputs": {
                              "sequential_campaign": self.campaign, "sequential_revision": revision}}, "POST")
        print(f"SUCCESSOR DISPATCH {self.campaign} {revision} {result}", flush=True)
        return result
