"""C7.4 static gate reconciliation check; not scientific qualification."""
from pathlib import Path
import csv,hashlib
D=Path(__file__).resolve().parent; ROOT=D.parents[2]
def read(p):
    with p.open(encoding="utf-8",newline="") as f:return list(csv.DictReader(f,delimiter="\t"))
def require(ok,msg):
    if not ok:raise SystemExit("FAIL: "+msg)
a=read(D.parent/"v0.1.0"/"PROGRAM_GATES.tsv");b=read(D/"PROGRAM_GATE_RECONCILIATION.tsv")
m={(x["program"],x["gate"]):x for x in b}
require(len(a)==len(b)==len(m)==91,"gate count")
for x in a:
    y=m[x["program"],x["gate"]]
    require(all(x[k]==y[k] for k in ("program","gate","historical_wave","required_evidence")) and x["status"]==y["original_status"],"original gate")
    require(y["final_review"]=="FINAL_APPLICABILITY_AND_FREEZE_REVIEW_REQUIRED","no final promotion")
r=[x for x in read(D.parent/"v0.1.0"/"REQUIREMENTS.tsv") if x["closure_stage"]=="C7"];q=read(D/"RECONCILIATION.tsv")
require(len(r)==len(q)==13 and [x["id"] for x in r]==[x["id"] for x in q],"RP inventory")
for x,y in zip(r,q):
    require(x["original_obligation"]==y["obligation"] and x["original_group"]==y["group"],"RP authority")
for x in read(D/"EVIDENCE_BLOBS.tsv"):
    b=(ROOT/x["path"]).read_bytes()
    require(hashlib.sha1(b"blob "+str(len(b)).encode()+b"\0"+b).hexdigest()==x["git_blob_sha"],"blob "+x["path"])
print("C7.4 STATIC RECONCILIATION PASS: 13 RP IDs and 91 gates; no final qualification promotion")
