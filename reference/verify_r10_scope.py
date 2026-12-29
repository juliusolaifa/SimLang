import subprocess
from pathlib import Path
root=Path(__file__).resolve().parents[1]
def tree(ref):
    out=subprocess.check_output(["git","-C",str(root),"ls-tree","-r","-z",ref])
    return {path.decode():meta.split()[2] for item in out.split(b"\0") if item for meta,path in [item.split(b"\t",1)]}
a=tree("0a5afe43796d504cbe7ccf4900948151354ec59f")
b=tree("HEAD")
def docs(k):return k.startswith("reference/") or k==".github/workflows/reference-qualification.yml"
changed={k for k in a.keys()|b.keys() if docs(k) and a.get(k)!=b.get(k)}
allowed=set(["reference/wave5.qmd","reference/wave5-operation-register.tsv","reference/wave5-program-register.tsv","reference/verify_wave5.py","reference/integrated-index.tsv","reference/operation-index.qmd","reference/index.qmd","reference/catalog-audit.qmd","reference/_quarto.yml","reference/verify_index.py","reference/verify_index.R","reference/verify_scope.py","reference/verify_wave3.py","reference/verify_wave4.py","reference/verify_rendered.py",".github/workflows/reference-qualification.yml","reference/qualification-route.md","reference/verify_r10_scope.py"])
if changed!=allowed:raise SystemExit("R10 documentation delta mismatch: "+repr(changed^allowed))
base=tree("19dcaf43fb2c9f53b4ccc62e76af276787090e77")
if any(b.get(k)!=v for k,v in base.items()) or any(k not in base and not docs(k) for k in b):raise SystemExit("R10 frozen software mismatch")
print("R10 SCOPE PASS: exact Wave 5 baseline and 18-path documentation delta; all remaining R9 documentation blobs preserved")
