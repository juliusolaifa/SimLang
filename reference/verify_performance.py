import csv,hashlib
from pathlib import Path
r=Path(__file__).resolve().parent; root=r.parent
def need(x,m):
    if not x:raise SystemExit("PERFORMANCE REFERENCE FAIL: "+m)
def blob(b):return hashlib.sha1(b"blob "+str(len(b)).encode()+b"\0"+b).hexdigest()
with (r/"performance-register.tsv").open(encoding="utf-8",newline="") as f:rows=list(csv.DictReader(f,delimiter="\t"))
page=(r/"performance.qmd").read_text(encoding="utf-8")
need(len(rows)==14 and len({x["id"] for x in rows})==14,"unique entries")
for x in rows:
    b=(root/x["fixture"]).read_bytes()
    need(blob(b)==x["git_blob_sha1"],"source identity "+x["id"])
    need(x["expression"] in b.decode("utf-8"),"source expression")
    need("{#"+x["anchor"]+"}" in page and "\n"+x["expression"]+"\n" in page,"documented expression")
    need((root/x["runner"]).is_file(),"runner")
for p in ["SimLang/inst/examples/normal-baseline.sim","qualification/wave2/CustomMetric.study.siml","qualification/wave2/FailureAware.study.siml"]:
    need("\n"+(root/p).read_text(encoding="utf-8").rstrip()+"\n" in page,"exact full program "+p)
print("PERFORMANCE REFERENCE STATIC PASS: 14 entries, 3 exact full programs")
