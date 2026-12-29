import csv,hashlib
from pathlib import Path
r=Path(__file__).resolve().parent;root=r.parent
def need(ok,m):
    if not ok:raise SystemExit("WAVE5 REFERENCE FAIL: "+m)
def read(n):
    with (r/n).open(encoding="utf-8",newline="") as f:return list(csv.DictReader(f,delimiter="\t"))
def blob(b):return hashlib.sha1(b"blob "+str(len(b)).encode()+b"\0"+b).hexdigest()
page=(r/"wave5.qmd").read_text(encoding="utf-8")
rows=read("wave5-operation-register.tsv");programs=read("wave5-program-register.tsv")
need(len(rows)==9 and len({x["id"] for x in rows})==9,"forms")
need(len(programs)==6 and len({(x["program"],x["kind"]) for x in programs})==6,"program inventory")
for x in programs:
    b=(root/x["fixture"]).read_bytes()
    need(blob(b)==x["git_blob_sha1"],"source fingerprint")
    need("{#"+x["anchor"]+"}" in page and "\n"+b.decode("utf-8").rstrip()+"\n" in page,"exact block")
for x in rows:
    b=(root/x["fixture"]).read_bytes()
    need(blob(b)==x["git_blob_sha1"] and x["expression"] in b.decode("utf-8"),"source expression")
    need("{#"+x["id"]+"}" in page and "\n"+x["expression"]+"\n" in page and x["scope"] in page,"reference expression and disposition")
need("Version: 0.0.0.9091" in (root/"SimLang/DESCRIPTION").read_text(),"version")
print("WAVE5 REFERENCE STATIC PASS: 9 recognized source forms; 6 exact source blocks; explicit dispatch limitations")
