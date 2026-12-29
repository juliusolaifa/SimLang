#!/usr/bin/env python3
"""Reconcile the scalar page with the executable expression register."""
import csv
from pathlib import Path
R = Path(__file__).resolve().parent
def need(x,m):
    if not x: raise SystemExit("SCALAR REFERENCE FAIL: "+m)
def read(name):
    with (R/name).open(encoding="utf-8",newline="") as f: return list(csv.DictReader(f,delimiter="\t"))
rows=read("scalar-register.tsv")
controls=read("scalar-controls.tsv")
page=(R/"scalar.qmd").read_text(encoding="utf-8")
need(len(rows)==20 and len({r["id"] for r in rows})==20,"unique operation forms")
need(len({(r["form"],r["operation"]) for r in rows})==20,"unique signatures")
need(len(controls)==18 and len({r["id"] for r in controls})==18,"unique control cases")
for r in rows:
    section=page.split("{#"+r["anchor"]+"}",1)
    need(len(section)==2,"missing anchor")
    section=section[1].split("\n## ",1)[0]
    need("\n"+r["expression"]+"\n" in section,"missing expression "+r["id"])
    need("Expected value: "+chr(96)+r["expected_value"]+chr(96) in section,"wrong expectation "+r["id"])
need((R/"verify_scalar.R").is_file(),"missing native runner")
print("SCALAR REFERENCE STATIC PASS: 20 operation forms, 18 controls, source snippets and expectations")
