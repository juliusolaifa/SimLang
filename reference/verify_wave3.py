import csv, hashlib
from pathlib import Path
r=Path(__file__).resolve().parent; root=r.parent
def need(ok,m):
    if not ok:raise SystemExit("WAVE3 REFERENCE FAIL: "+m)
def read(n):
    with (r/n).open(encoding="utf-8",newline="") as f:return list(csv.DictReader(f,delimiter="\t"))
def blob(b):return hashlib.sha1(b"blob "+str(len(b)).encode()+b"\0"+b).hexdigest()
page=(r/"wave3.qmd").read_text(encoding="utf-8")
rows=read("wave3-operation-register.tsv");programs=read("wave3-program-register.tsv")
need(len(rows)==18 and len({x["id"] for x in rows})==18,"operation inventory")
need(len(programs)==9 and len({(x["program"],x["kind"]) for x in programs})==9,"program inventory")
for x in programs:
    b=(root/x["fixture"]).read_bytes()
    need(blob(b)==x["git_blob_sha1"],"program fingerprint")
    need("{#"+x["anchor"]+"}" in page and "\n"+b.decode("utf-8").rstrip()+"\n" in page,"program text")
for x in rows:
    b=(root/x["fixture"]).read_bytes()
    need(blob(b)==x["git_blob_sha1"],"operation fingerprint")
    need(x["expression"] in b.decode("utf-8"),"operation source")
    need("{#"+x["anchor"]+"}" in page and "\n"+x["expression"]+"\n" in page,"documented expression")
need("Version: 0.0.0.9082" in (root/"SimLang/DESCRIPTION").read_text(),"current version; historical fixture hashes checked above")
print("WAVE3 REFERENCE STATIC PASS: 18 source-backed examples, 9 exact source blocks")
