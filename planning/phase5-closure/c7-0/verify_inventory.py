"""C7.0 inventory integrity only; no scientific qualification or promotion."""
from pathlib import Path
import csv, hashlib
D=Path(__file__).resolve().parent
ROOT=D.parents[2]
A=D.parent/"v0.1.0"
def read(p):
    with p.open(encoding="utf-8",newline="") as f: return list(csv.DictReader(f,delimiter="\t"))
def require(ok,msg):
    if not ok: raise SystemExit("FAIL: "+msg)
r=read(A/"REQUIREMENTS.tsv");q=read(D/"REQUIREMENT_INVENTORY.tsv")
require(len(r)==len(q)==287 and len({x["id"] for x in q})==287,"requirement inventory")
for a,b in zip(r,q):
    require(all(a[k]==b[k] for k in ("id","original_register","original_obligation","original_group")) and a["closure_stage"]==b["owner_stage"],"requirement identity "+a["id"])
require(sum(x["owner_stage"]=="Phase6" for x in q)==8,"Phase6 boundary")
from collections import Counter
require(Counter(x["owner_stage"] for x in q)=={"C1":57,"C2":84,"C3":45,"C4":65,"C5":13,"C6":2,"C7":13,"Phase6":8},"stage counts")
p=read(A/"PROGRAM_GATES.tsv");z=read(D/"PROGRAM_GATE_INVENTORY.tsv")
require(len(p)==len(z)==91,"program count")
for a,b in zip(p,z):
    require(all(a[k]==b[k] for k in ("program","gate","historical_wave","required_evidence")) and a["status"]==b["original_status"],"program identity")
p=read(A/"ARCHITECTURE_GATES.tsv");z=read(D/"ARCHITECTURE_GATE_INVENTORY.tsv")
require(len(p)==len(z)==88,"architecture count")
for a,b in zip(p,z):
    require(a["gate"]==b["gate"] and a["requirement"]==b["requirement"] and a["freeze_review"]==b["original_freeze_review"] and a["freeze_note"]==b["original_freeze_note"],"architecture identity")
require(len(read(A/"GROUPS.tsv"))==36 and len(read(A/"CROSSWALK.tsv"))==373 and len(read(A/"DEPENDENCIES.tsv"))==10,"original links")
def verify(n,expected):
    rows=read(D/n)
    require(len(rows)==expected and len({x["path"] for x in rows})==expected,n+" count")
    for x in rows:
        p=ROOT/x["path"]; b=p.read_bytes()
        require(hashlib.sha1(b"blob "+str(len(b)).encode()+b"\0"+b).hexdigest()==x["git_blob_sha"],"blob "+x["path"])
verify("AUTHORITY_BLOBS.tsv",211)
verify("FROZEN_PACKAGE_BLOBS.tsv",256)
require({x["path"] for x in read(D/"FROZEN_PACKAGE_BLOBS.tsv")}=={p.relative_to(ROOT).as_posix() for p in (ROOT/"SimLang").rglob("*") if p.is_file()},"exact frozen package inventory")
print("C7.0 STATIC INVENTORY PASS: 287 IDs, 91 RP gates, 88 architecture gates, 211 authority blobs, 256 package blobs; no scientific promotion")
