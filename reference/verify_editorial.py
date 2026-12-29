import csv, re, subprocess
from pathlib import Path
from io import StringIO
root=Path(__file__).resolve().parents[1]
base="ea2b25d3468f1eb91e49e9d21696340df3bf1ca9"
def git(*a):return subprocess.check_output(["git","-C",str(root),*a])
def need(ok,m):
    if not ok:raise SystemExit("EDITORIAL FAIL: "+m)
pages=["reference/arrays.qmd","reference/examples.qmd","reference/index.qmd","reference/inference.qmd","reference/operations.qmd","reference/performance.qmd","reference/probability.qmd","reference/scalar.qmd","reference/uncertainty.qmd","reference/wave3.qmd"]
allowed=set([".github/workflows/reference-qualification.yml","reference/arrays.qmd","reference/examples.qmd","reference/index.qmd","reference/inference.qmd","reference/operation-register.tsv","reference/operations.qmd","reference/performance.qmd","reference/probability.qmd","reference/qualification-route.md","reference/scalar.qmd","reference/uncertainty.qmd","reference/verify_editorial.py","reference/verify_index.py","reference/wave3.qmd"])
subprocess.run(["git","-C",str(root),"merge-base","--is-ancestor",base,"HEAD"],check=True)
delta=set(git("diff","--no-renames","--name-only",base,"HEAD").decode().splitlines())
need(delta==allowed,"scope "+repr(delta^allowed))
def old(p):return git("show",base+":"+p).decode("utf-8")
def now(p):return (root/p).read_text(encoding="utf-8")
fence_pattern=r"(?ms)^"+chr(96)*3+r"[^\n]*\n.*?^"+chr(96)*3+r"[ \t]*$"
def fences(s):return re.findall(fence_pattern,s)
def math(s):
    return re.findall(r"(?s)\$\$.*?\$\$|\$[^$\n]+\$",re.sub(fence_pattern,"",s))
def anchors(s):return re.findall(r"\{#[^}]+\}",s)
ncode=nmath=nanchor=0
for p in pages:
    a,b=old(p),now(p)
    need(fences(a)==fences(b),"code changed "+p)
    need(math(a)==math(b),"math changed "+p)
    need(anchors(a)==anchors(b),"anchor changed "+p)
    ncode+=len(fences(b));nmath+=len(math(b));nanchor+=len(anchors(b))
p="reference/operation-register.tsv"
def table(s):return list(csv.DictReader(StringIO(s),delimiter="\t"))
a,b=table(old(p)),table(now(p))
need(len(a)==len(b)==8,"operation register length")
for x,y in zip(a,b):
    need(x["runner"]=="qualification/verify_native.R" and y["runner"]=="qualification/w2d3-verify_native.R","exact runner pointer correction")
    need({k:v for k,v in x.items() if k!="runner"}=={k:v for k,v in y.items() if k!="runner"},"non-runner register change")
need((root/"qualification/w2d3-verify_native.R").is_file(),"runner exists")
print(f"EDITORIAL STATIC PASS: {len(pages)} edited pages; {ncode} code blocks, {nmath} math spans, {nanchor} explicit anchors unchanged; 8 runner pointers corrected; exact R8B evidence-input scope preserved")
