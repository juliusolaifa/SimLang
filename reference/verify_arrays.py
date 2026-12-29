import csv
from pathlib import Path
r=Path(__file__).resolve().parent
def read(n):
    with (r/n).open(encoding="utf-8",newline="") as f:return list(csv.DictReader(f,delimiter="\t"))
def need(x,m):
    if not x:raise SystemExit("ARRAY REFERENCE FAIL: "+m)
rows=read("array-register.tsv"); controls=read("array-controls.tsv"); page=(r/"arrays.qmd").read_text(encoding="utf-8")
need(len(rows)==13 and len({x["id"] for x in rows})==13,"form uniqueness")
need(len(controls)==17 and len({x["id"] for x in controls})==17,"control uniqueness")
for x in rows:
    s=page.split("{#"+x["anchor"]+"}",1)
    need(len(s)==2,"anchor")
    s=s[1].split("\n## ",1)[0]
    need("\n"+x["expression"]+"\n" in s,"expression "+x["id"])
    need("expected row-major values: "+chr(96)+x["values"]+chr(96) in s,"expected values "+x["id"])
print("ARRAY REFERENCE STATIC PASS: 13 additional forms, 17 controls")
