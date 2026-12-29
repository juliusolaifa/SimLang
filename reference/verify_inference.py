import csv, hashlib
from pathlib import Path
r=Path(__file__).resolve().parent
root=r.parent
def read(n):
    with (r/n).open(encoding="utf-8",newline="") as f:return list(csv.DictReader(f,delimiter="\t"))
def need(x,m):
    if not x:raise SystemExit("INFERENCE REFERENCE FAIL: "+m)
def blob(b):return hashlib.sha1(b"blob "+str(len(b)).encode()+b"\0"+b).hexdigest()
page=(r/"inference.qmd").read_text(encoding="utf-8")
rows=read("inference-register.tsv"); programs=read("inference-programs.tsv")
need(len(rows)==6 and len({x["id"] for x in rows})==6,"role examples")
need(len(programs)==3 and len({x["name"] for x in programs})==3,"programs")
for x in programs:
    b=(root/x["fixture"]).read_bytes()
    need(blob(b)==x["git_blob_sha1"],"source identity")
    need("{#"+x["anchor"]+"}" in page and "\n"+b.decode("utf-8").rstrip()+"\n" in page,"full source "+x["name"])
for x in rows:
    b=(root/x["fixture"]).read_bytes()
    need(blob(b)==x["git_blob_sha1"],"snippet source identity")
    need(x["expression"] in [s.strip() for s in b.decode("utf-8").splitlines()],"snippet not in source")
    need("{#"+x["anchor"]+"}" in page and "\n"+x["expression"]+"\n" in page,"snippet not documented")
    need((root/x["runner"]).is_file(),"runner missing")
print("INFERENCE REFERENCE STATIC PASS: 6 role examples, 3 exact programs, source and runner identities")
