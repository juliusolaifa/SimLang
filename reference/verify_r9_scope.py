import subprocess
from pathlib import Path
root=Path(__file__).resolve().parents[1]
def tree(ref):
    out=subprocess.check_output(["git","-C",str(root),"ls-tree","-r","-z",ref])
    return {path.decode():meta.split()[2] for item in out.split(b"\0") if item for meta,path in [item.split(b"\t",1)]}
a=tree("497a31c4c8839e4004e5926ecc605988bbd8087f")
b=tree("HEAD")
def docs(k):return k.startswith("reference/") or k==".github/workflows/reference-qualification.yml"
changed={k for k in a.keys()|b.keys() if docs(k) and a.get(k)!=b.get(k)}
allowed=set(["reference/wave4.qmd","reference/wave4-operation-register.tsv","reference/wave4-program-register.tsv","reference/verify_wave4.py","reference/integrated-index.tsv","reference/operation-index.qmd","reference/index.qmd","reference/catalog-audit.qmd","reference/_quarto.yml","reference/verify_index.py","reference/verify_index.R","reference/verify_scope.py","reference/verify_wave3.py","reference/verify_rendered.py",".github/workflows/reference-qualification.yml","reference/qualification-route.md","reference/verify_r9_scope.py"])
if changed!=allowed:raise SystemExit("R9 documentation delta mismatch: "+repr(changed^allowed))
base=tree("1f8f3a9cd65567cbcc650d3034a0aa36c3cd8428")
if any(b.get(k)!=v for k,v in base.items()) or any(k not in base and not docs(k) for k in b):raise SystemExit("R9 frozen software mismatch")
print("R9 SCOPE PASS: exact Wave 4 baseline and 17-path documentation delta; all remaining R8C documentation blobs preserved")
