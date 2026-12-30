"""C7.5 static review, not native qualification."""
from pathlib import Path
import csv,hashlib,re
D=Path(__file__).resolve().parent; ROOT=D.parents[2]
def read(p):
    with p.open(encoding="utf-8",newline="") as f:return list(csv.DictReader(f,delimiter="\t"))
def require(ok,msg):
    if not ok:raise SystemExit("FAIL: "+msg)
a=read(D.parent/"v0.1.0"/"ARCHITECTURE_GATES.tsv"); b=read(D/"ARCHITECTURE_RECONCILIATION.tsv"); m={x["gate"]:x for x in b}
require(len(a)==len(b)==len(m)==88,"architecture count")
for x in a:
    y=m[x["gate"]];require(x["requirement"]==y["requirement"] and x["freeze_review"]==y["original_freeze_review"] and x["freeze_note"]==y["original_freeze_note"],"gate authority "+x["gate"])
for stage in ("c5-10","c6-9"):
    for x in read(ROOT/"qualification"/stage/"ARCHITECTURE_GATES.tsv"):
        require(m[x["gate"]]["C"+stage[1]+"_disposition"]==x["disposition"],"prior gate "+x["gate"])
r=[x for x in read(D.parent/"v0.1.0"/"REQUIREMENTS.tsv") if x["closure_stage"]=="Phase6"];q=read(D/"RECONCILIATION.tsv")
require(len(r)==len(q)==8 and [x["id"] for x in r]==[x["id"] for x in q],"Phase6 count")
for x,y in zip(r,q):require(x["original_obligation"]==y["obligation"] and y["group"]=="CG36","Phase6 authority")
o=read(D/"COMPONENT_OWNERSHIP.tsv");p={x["path"] for x in o}
require(len(o)==len(p)==129 and p=={x.relative_to(ROOT).as_posix() for x in (ROOT/"SimLang"/"R").glob("*.R")},"ownership")
collate=re.findall(r"(?m)^\s+'([^']+\.R)'$", (ROOT/"SimLang"/"DESCRIPTION").read_text())
require(len(collate)==len(set(collate))==129 and p=={"SimLang/R/"+x for x in collate},"collation")
for x in read(D/"EVIDENCE_BLOBS.tsv"):
    b=(ROOT/x["path"]).read_bytes();require(hashlib.sha1(b"blob "+str(len(b)).encode()+b"\0"+b).hexdigest()==x["git_blob_sha"],"blob "+x["path"])
print("C7.5 STATIC RECONCILIATION PASS: 88 gates, 8 Phase6 IDs, 129 R paths; final freeze not established")
