import csv,hashlib
from pathlib import Path
r=Path(__file__).resolve().parent; root=r.parent
def need(x,m):
    if not x:raise SystemExit("UNCERTAINTY REFERENCE FAIL: "+m)
def blob(b):return hashlib.sha1(b"blob "+str(len(b)).encode()+b"\0"+b).hexdigest()
with (r/"uncertainty-register.tsv").open(encoding="utf-8",newline="") as f:rows=list(csv.DictReader(f,delimiter="\t"))
page=(r/"uncertainty.qmd").read_text(encoding="utf-8")
need(len(rows)==5 and len({x["id"] for x in rows})==5,"unique examples")
for x in rows:
    b=(root/x["fixture"]).read_bytes()
    need(blob(b)==x["git_blob_sha1"],"source identity")
    need(x["expression"] in b.decode("utf-8"),"source expression")
    need("{#"+x["anchor"]+"}" in page and "\n"+x["expression"]+"\n" in page,"documented expression")
    need((root/x["runner"]).is_file(),"runner")
for a in ("uncertainty-joint-bias-rmse","uncertainty-worked"):
    need("{#"+a+"}" in page,"missing section")
print("UNCERTAINTY REFERENCE STATIC PASS: 5 source-backed forms, 2 worked-example sections")
