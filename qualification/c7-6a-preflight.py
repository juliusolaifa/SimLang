"""Execute accumulated reconciliation verifiers and cross-ledger identity checks."""
from pathlib import Path
import csv, subprocess, sys
ROOT=Path(__file__).resolve().parents[1]
D=ROOT/"planning"/"phase5-closure"
def read(p):
    with p.open(encoding="utf-8",newline="") as f:
        return list(csv.DictReader(f,delimiter="\t"))
def require(ok,msg):
    if not ok: raise SystemExit("FAIL: "+msg)
failed=[]
for i in range(6):
    p=D/f"c7-{i}"/("verify_inventory.py" if i==0 else "verify_reconciliation.py")
    print("C7.6A RUN",p.relative_to(ROOT),flush=True)
    result=subprocess.run([sys.executable,"-B",str(p)],cwd=ROOT)
    if result.returncode: failed.append((i,result.returncode))
require(not failed,"standalone verifier failures "+repr(failed))
a=read(D/"v0.1.0"/"REQUIREMENTS.tsv")
rows=[r for i in range(1,6) for r in read(D/f"c7-{i}"/"RECONCILIATION.tsv")]
ids={r["id"]:r for r in rows}
require(len(a)==len(rows)==len(ids)==287,"unique 287 requirements")
for x in a:
    y=ids[x["id"]]
    require((x["original_register"],x["original_obligation"],x["original_group"],x["closure_stage"])==(y["original_register"],y["obligation"],y["group"],y["owner_stage"]),"authority "+x["id"])
rp=read(D/"c7-4"/"PROGRAM_GATE_RECONCILIATION.tsv")
ag=read(D/"c7-5"/"ARCHITECTURE_RECONCILIATION.tsv")
require(len(rp)==len({(x["program"],x["gate"]) for x in rp})==91,"RP gate count")
require(len(ag)==len({x["gate"] for x in ag})==88,"architecture gate count")
require(sum(x["disposition"]=="GENERAL_GAP_OPEN" for x in rows)==14,"retain general gaps")
require(sum(x["disposition"]=="AUTHORIZED_GENERAL_PHASE6_BOUNDARY" for x in rows)==8,"Phase6 assignments")
print("C7.6A STATIC PREFLIGHT PASS: 6/6 standalone verifiers; 287 unique requirements, 91 RP gates, 88 architecture gates, 14 general gaps retained, 8 Phase6 assignments; no scientific promotion",flush=True)
