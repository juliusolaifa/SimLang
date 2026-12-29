#!/usr/bin/env python3
"""Focused documentation consistency checks; not scientific qualification."""
import csv
import hashlib
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
REF = ROOT / "reference"
def need(ok, message):
    if not ok:
        raise SystemExit(message)

def git_blob(data):
    return hashlib.sha1(b"blob " + str(len(data)).encode("ascii") + b"\0" + data).hexdigest()

with (REF / "operation-register.tsv").open(encoding="utf-8", newline="") as f:
    rows = list(csv.DictReader(f, delimiter="\t"))
need(bool(rows), "empty register")
need(len({r["operation"] for r in rows}) == len(rows), "duplicate operations")
for r in rows:
    path, anchor = r["entry"].split("#", 1)
    page = (REF / path).read_text(encoding="utf-8")
    need("{#" + anchor + "}" in page, "missing anchor: " + r["operation"])
    data = (ROOT / r["fixture"]).read_bytes()
    need(git_blob(data) == r["git_blob_sha1"], "source changed: " + r["fixture"])
    need(r["native_expression"] in data.decode("utf-8"), "expression missing from fixture")
    need("\n" + r["native_expression"] + "\n" in page, "example missing from page")
    need((ROOT / r["runner"]).is_file(), "runner missing")
    need(r["evidence_scope"] == "W2H-reduced-profile", "unexpected initial evidence scope")
example = (REF / "examples.qmd").read_text(encoding="utf-8")
fixture = (ROOT / rows[0]["fixture"]).read_text(encoding="utf-8").rstrip()
need("\n" + fixture + "\n" in example, "full example differs from fixture")
need("not a demonstrated production run" in example, "missing scope warning")
print(f"REFERENCE STATIC PASS: {len(rows)} distinct entries; source identities, snippets, anchors and example scope checked")
