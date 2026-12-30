"""C7.1 static reconciliation check, not native scientific qualification."""
from pathlib import Path
import csv,hashlib
D=Path(__file__).resolve().parent; ROOT=D.parents[2]
def read(p):
    with p.open(encoding="utf-8",newline="") as f:return list(csv.DictReader(f,delimiter="\t"))
def require(ok,msg):
    if not ok: raise SystemExit("FAIL: "+msg)
r=[x for x in read(D.parent/"v0.1.0"/"REQUIREMENTS.tsv") if x["closure_stage"] in ("C1","C2")]
q=read(D/"RECONCILIATION.tsv"); a={x["id"]:x for x in q}
require(len(r)==len(q)==len(a)==141,"141 unique rows")
for x in r:
    y=a[x["id"]]
    require((x["original_register"],x["original_obligation"],x["original_group"],x["closure_stage"])==(y["original_register"],y["obligation"],y["group"],y["owner_stage"]),"original obligation "+x["id"])
    require(y["final_promotion"]=="NO_GENERAL_PROMOTION" and bool(y["residual_gap"]),"limits "+x["id"])
for x in read(ROOT/"qualification/c2-8/RECONCILIATION.tsv"):
    y=a[x["id"]]; require(x["disposition"]==y["disposition"] and x["residual_gap"]==y["residual_gap"],"C2 prior scope "+x["id"])
for x in read(D/"EVIDENCE_BLOBS.tsv"):
    b=(ROOT/x["path"]).read_bytes()
    require(hashlib.sha1(b"blob "+str(len(b)).encode()+b"\0"+b).hexdigest()==x["git_blob_sha"],"blob "+x["path"])
print("C7.1 STATIC RECONCILIATION PASS: 141 requirements; no general promotion")
