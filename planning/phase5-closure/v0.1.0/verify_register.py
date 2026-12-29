"""Static C1.0 inventory validation, not software qualification."""
from pathlib import Path
import csv
P=Path(__file__).resolve().parent
def read(n):
    with (P/n).open(encoding="utf-8",newline="") as f:
        return list(csv.DictReader(f,delimiter="\t"))
r,g,a,c,d,p=[read(n) for n in ("REQUIREMENTS.tsv","GROUPS.tsv","ARCHITECTURE_GATES.tsv","CROSSWALK.tsv","DEPENDENCIES.tsv","PROGRAM_GATES.tsv")]
ids={x["id"] for x in r}; groups={x["id"] for x in g}
assert len(r)==len(ids)==287
assert len(g)==36 and groups=={f"CG{i:02d}" for i in range(1,37)}
assert len(a)==len({x["gate"] for x in a})==88
assert len(c)==373 and all(x["source_id"] in ids and x["owner_or_dependency"] in groups for x in c)
assert len(d)==10 and all(x["prerequisite"] in groups and x["dependent"] in groups for x in d)
assert len(p)==91 and {(x["program"],x["gate"]) for x in p}=={(f"RP{i:02d}",f"RP-G{j}") for i in range(1,14) for j in range(1,8)}
assert sum(x["original_group"]=="CG36" for x in r)==8
for x in r:
    assert all(k in groups for k in x["original_group"].split(";"))
    if x["id"].startswith(("LC","ST","PM","MC","OP")):
        assert any(y["source_id"]==x["id"] and y["owner_or_dependency"]==x["original_group"] for y in c)
print("C1.0 STATIC REGISTER PASS: 287 requirements; 36 groups; 88 gates; 373 links; 10 dependencies; 91 program gates; no software qualification")
