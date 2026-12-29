import csv, subprocess
from pathlib import Path
r=Path(__file__).resolve().parent; root=r.parent
def read(p):
    with p.open(encoding="utf-8",newline="") as f:return list(csv.DictReader(f,delimiter="\t"))
def need(ok,m):
    if not ok:raise SystemExit("INDEX AUDIT FAIL: "+m)
specs={"operation-register.tsv":"operations","scalar-register.tsv":"scalar","array-register.tsv":"arrays","law-register.tsv":"probability","probability-register.tsv":"probability","inference-register.tsv":"inference","performance-register.tsv":"performance","uncertainty-register.tsv":"uncertainty","wave3-operation-register.tsv":"wave3","wave4-operation-register.tsv":"wave4","wave5-operation-register.tsv":"wave5"}
expected={}
for file,page in specs.items():
    for x in read(r/file):
        a=x.get("anchor") or (x["entry"].split("#",1)[1] if "entry" in x else "law-"+x["law"] if "law" in x else x["id"] if page in ("wave4","wave5") else "prob-"+x["id"])
        key=page+".qmd#"+a
        need(key not in expected,"duplicate source anchor "+key)
        expected[key]=(file,x.get("expression",x.get("native_expression")))
rows=read(r/"integrated-index.tsv")
need(len(rows)==len(expected)==122 and len({x["link"] for x in rows})==122,"index size")
need({x["link"]:(x["register"],x["expression"]) for x in rows}==expected,"index equality")
page=(r/"operation-index.qmd").read_text(encoding="utf-8")
for x in rows:
    need("["+x["group"]+"]("+x["link"]+")" in page and chr(96)+x["expression"]+chr(96) in page,"index row")
    path,a=x["link"].split("#",1)
    need("{#"+a+"}" in (r/path).read_text(encoding="utf-8"),"target anchor "+a)
history=read(root/"SimLang/dev/architecture/SimLang_S0D_Conformance_v1.0.0/OPERATION_CONFORMANCE.tsv")
a=read(r/"catalog-audit.tsv")
need(len(a)==60 and len({x["id"] for x in a})==60,"historical size")
need([(x["id"],x["form"],x["operation"]) for x in a]==[(x["id"],x["form"],x["operation"]) for x in history],"historical identity")
need(sum(x["status"] in ("RealizedCore","Descriptor") for x in a)==48,"realized coverage")
need([x["id"] for x in a if x["status"] in ("StaticOnly","RegisteredProfileOnly")]==["OP49","OP50","OP51","OP52"],"static disposition")
need(sum(x["status"]=="Descriptor" for x in a)==11,"descriptor count")
need(sum(x["status"].startswith("ConditionalPreview") for x in a)==4,"preview count")
audit=(r/"catalog-audit.qmd").read_text(encoding="utf-8")
for x in a:
    need("| "+x["id"]+" |" in audit and "[Scope]("+x["link"]+")" in audit,"audit mapping")
    path,*anc=x["link"].split("#",1);p=r/path
    need(p.is_file() and (not anc or "{#"+anc[0]+"}" in p.read_text(encoding="utf-8")),"audit target")
base="f0e6eb456b5e2d1400b12c7a706cb2445f17462a"
allowed={"reference/integrated-index.tsv","reference/catalog-audit.tsv","reference/operation-index.qmd","reference/catalog-audit.qmd","reference/verify_index.py","reference/verify_index.R","reference/_quarto.yml","reference/index.qmd","reference/verify_rendered.py","reference/qualification-route.md",".github/workflows/reference-qualification.yml"}
# Preserve the exact R8B qualified delta; the separate editorial verifier checks its successor.
qualified="ea2b25d3468f1eb91e49e9d21696340df3bf1ca9"
subprocess.run(["git","-C",str(root),"merge-base","--is-ancestor",qualified,"HEAD"],check=True)
changed=set(subprocess.check_output(["git","-C",str(root),"diff","--no-renames","--name-only",base,qualified],text=True).splitlines())
need(changed==allowed,"R8A evidence reuse scope "+repr(changed^allowed))
print("INDEX STATIC PASS: 122 entries; 60 historical rows; 48 realized core forms; 4 static-only generic binders; 4 conditional previews; R8A evidence inputs unchanged")
