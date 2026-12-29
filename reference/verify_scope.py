#!/usr/bin/env python3
"""Fail closed unless this documentation increment preserves W3F source."""
import hashlib
import subprocess
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
BASE = "736c244fcee3e0ea8fbb6b91f0928578fe1c88a0"

def git(*args):
    return subprocess.check_output(["git", "-C", str(ROOT), *args])

def allowed(path):
    return path.startswith("reference/") or path == ".github/workflows/reference-qualification.yml"

def require(ok, message):
    if not ok:
        raise SystemExit("REFERENCE SCOPE FAIL: " + message)

# Positive and negative controls for scope classification.
for name in ["reference/index.qmd", ".github/workflows/reference-qualification.yml"]:
    require(allowed(name), "positive scope control")
for name in ["SimLang/R/runtime.R", "qualification/verify_native.R",
             "tools/run_qualification.py", ".github/workflows/native-qualification.yml",
             "reference-elsewhere/file", "README.md"]:
    require(not allowed(name), "negative scope control")
subprocess.run(["git", "-C", str(ROOT), "merge-base", "--is-ancestor", BASE, "HEAD"], check=True)
require(not git("status", "--porcelain", "--untracked-files=all").strip(), "dirty checkout")
changed = [p.decode("utf-8") for p in git("diff", "--no-renames", "--name-only", "-z", BASE, "HEAD").split(b"\0") if p]
require(bool(changed), "empty increment")
require(all(allowed(p) for p in changed), "changes outside documentation allowlist: " + repr([p for p in changed if not allowed(p)]))
manifest = ROOT / "SimLang/inst/provenance/integrated-source.sha256"
print("REFERENCE SCOPE PASS:", len(changed), "documentation paths; frozen W3F package, qualification sources and native workflow unchanged")
print("baseline=" + BASE)
print("commit=" + git("rev-parse", "HEAD").decode().strip())
print("manifest_sha256=" + hashlib.sha256(manifest.read_bytes()).hexdigest())
