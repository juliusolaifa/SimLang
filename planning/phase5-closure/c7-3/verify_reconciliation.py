"""C7.3 static reconciliation check; not scientific qualification."""
from pathlib import Path
import csv,hashlib
D=Path(__file__).resolve().parent; ROOT=D.parents[2]
def read(p):
    with p.open(encoding="utf-8",newline="") as f:return list(csv.DictReader(f,delimiter="\t"))
def require(ok,msg):
    if not ok:raise SystemExit("FAIL: "+msg)
a=[x for x in read(D.parent/"v0.1.0"/"REQUIREMENTS.tsv") if x["closure_stage"] in ("C5","C6")]
b=read(D/"RECONCILIATION.tsv"); m={x["id"]:x for x in b}
require(len(a)==len(b)==len(m)==15,"primary count")
for x in a:
    y=m[x["id"]]
    require((x["original_register"],x["original_obligation"],x["original_group"],x["closure_stage"])==(y["original_register"],y["obligation"],y["group"],y["owner_stage"]),"authority "+x["id"])
    require(y["final_promotion"]=="NO_GENERAL_PROMOTION" and bool(y["residual_gap"]),"limits "+x["id"])
for x in read(ROOT/"qualification/c5-10/RECONCILIATION.tsv"):
    require(m[x["id"]]["disposition"]==x["disposition"] and m[x["id"]]["residual_gap"]==x["remaining_gap"],"C5 disposition "+x["id"])
for x in read(ROOT/"qualification/c6-9/RECONCILIATION.tsv"):
    require(m[x["id"]]["prior_disposition"]==x["disposition"] and m[x["id"]]["disposition"]=="SCOPED_SUPPORTED" and m[x["id"]]["residual_gap"]==x["remaining_limit"],"C6 disposition "+x["id"])
c=read(D/"CROSS_STAGE_RECONCILIATION.tsv"); d={x["id"]:x for x in c}
require(len(c)==len(d)==25,"cross-stage count")
for x in read(ROOT/"qualification/c5-10/CROSS_STAGE.tsv"):
    require(d[x["id"]]["C5_disposition"]==x["disposition"] and d[x["id"]]["C5_gap"]==x["remaining_gap"],"cross "+x["id"])
for x in read(ROOT/"qualification/c6-9/CROSS_STAGE.tsv"):
    require(d[x["id"]]["C6_disposition"]==x["disposition"],"C6 cross "+x["id"])
for x in read(D/"EVIDENCE_BLOBS.tsv"):
    b=(ROOT/x["path"]).read_bytes()
    require(hashlib.sha1(b"blob "+str(len(b)).encode()+b"\0"+b).hexdigest()==x["git_blob_sha"],"blob "+x["path"])
print("C7.3 STATIC RECONCILIATION PASS: 15 primary and 25 unique cross-stage rows; no general promotion")
