import csv
from pathlib import Path
r=Path(__file__).resolve().parent
def read(n):
    with (r/n).open(encoding="utf-8",newline="") as f:return list(csv.DictReader(f,delimiter="\t"))
def need(x,m):
    if not x:raise SystemExit("PROBABILITY REFERENCE FAIL: "+m)
laws=read("law-register.tsv"); forms=read("probability-register.tsv"); ctrl=read("probability-controls.tsv")
page=(r/"probability.qmd").read_text(encoding="utf-8")
need(len(laws)==11 and len({x["law"] for x in laws})==11,"law inventory")
need(len(forms)==4 and len({x["id"] for x in forms})==4,"form inventory")
need(len(ctrl)==10 and len({x["id"] for x in ctrl})==10,"controls")
for x in laws:
    need("{#law-"+x["law"]+"}" in page and "\n"+x["expression"]+"\n" in page,"law example "+x["law"])
for x in forms:
    need("{#prob-"+x["id"]+"}" in page and "\n"+x["expression"]+"\n" in page,"binder example "+x["id"])
print("PROBABILITY REFERENCE STATIC PASS: 11 descriptors, 4 forms, 10 controls")
