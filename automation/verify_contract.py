"""AD1 offline contract validation. No execution, network, or mutation."""
import csv
import hashlib
import json
import re
import subprocess
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
BASE = "5bfbec7b4718ca5757057a150b455f0baec5376a"
REPO = "juliusolaifa/SimLang"
AUTHORITY = ["SimLang/dev/architecture/SimLang_S0A_Architecture_v1.0.0/ROADMAP.md","planning/phase5-closure/v0.1.0/README.md","planning/phase5-closure/v0.1.0/STAGES.tsv","planning/phase5-closure/v0.1.0/DEPENDENCIES.tsv","planning/phase5-closure/c3-freeze/README.md","planning/phase5-closure/c3-freeze/MATRIX_EVIDENCE.tsv",".github/workflows/native-qualification.yml"]
STAGES = ["C1","C2","C3","C4","C5","C6","C7","Phase6"]
DEPENDENCIES = [[],["C1"],["C1","C2"],["C3"],["C1","C2","C3","C4"],["C5"],["C1","C2","C3","C4","C5","C6"],["C7"]]
STATUSES = ["frozen_scoped"]*3+["awaiting_bounded_contract"]+["blocked"]*4
AUTO = ["AD"+str(i) for i in range(1,8)]
FALSE_KEYS = ["enabled","network_agent_calls","repository_write_agent","automatic_main_promotion","automatic_release","automatic_reference_deployment"]
ZERO_KEYS = ["max_agent_calls","max_correction_attempts","max_api_spend_usd","max_scientific_runs"]
TRUE_KEYS = ["fail_closed","require_exact_run_attempt_commit","require_actual_logs","require_artifact_digest","require_preserved_failure_evidence","require_human_approval_for_scope_change","require_human_approval_for_freeze"]

def need(ok,msg):
    if not ok:
        raise ValueError(msg)

def keys(obj, expected):
    need(type(obj) is dict and set(obj)==set(expected), "unknown or missing fields")

def no_duplicates(pairs):
    out={}
    for k,v in pairs:
        need(k not in out,"duplicate JSON field: "+k)
        out[k]=v
    return out

def load(path):
    return json.loads(path.read_text(encoding="utf-8"),object_pairs_hook=no_duplicates,
                      parse_constant=lambda x: (_ for _ in ()).throw(ValueError("nonfinite JSON")))

def git(*args):
    return subprocess.check_output(["git","-C",str(ROOT),*args])

def blob(b):
    return hashlib.sha1(b"blob "+str(len(b)).encode()+b"\0"+b).hexdigest()

def validate(r,s,p,check_authority=True):
    keys(r,["schema","repository","authority_commit","authority_blobs","scientific_stages","automation_stages","authorized_scientific_milestones"])
    need(r["schema"]=="simlang-autonomy-ad1-v1" and r["repository"]==REPO and r["authority_commit"]==BASE,"roadmap identity")
    need(r["authorized_scientific_milestones"]==[],"AD1 cannot authorize science")
    a=r["authority_blobs"]
    need(type(a) is list and len(a)==len(AUTHORITY),"authority inventory")
    for row,path in zip(a,AUTHORITY):
        keys(row,["path","git_blob_sha1"])
        need(row["path"]==path and re.fullmatch("[0-9a-f]{40}",row["git_blob_sha1"]) is not None,"authority identity")
        if check_authority:
            need(blob(git("show",BASE+":"+path))==row["git_blob_sha1"],"frozen authority fingerprint")
            need(blob((ROOT/path).read_bytes())==row["git_blob_sha1"],"working authority drift")
    need(type(r["scientific_stages"]) is list and len(r["scientific_stages"])==8,"scientific stage inventory")
    for x,i,dep,status in zip(r["scientific_stages"],STAGES,DEPENDENCIES,STATUSES):
        keys(x,["id","requires","status"])
        need(x==dict(id=i,requires=dep,status=status),"scientific stage or dependency drift")
    need(type(r["automation_stages"]) is list and len(r["automation_stages"])==7,"automation stage inventory")
    for j,x in enumerate(r["automation_stages"]):
        keys(x,["id","title","requires","status"])
        need(x["id"]==AUTO[j] and x["requires"]==([AUTO[j-1]] if j else []) and x["status"]==("blocked" if j else "candidate") and isinstance(x["title"],str) and bool(x["title"].strip()),"automation gate drift")
    keys(s,["schema","mode","active_writer","active_milestone","expected_commit","processed_runs","last_frozen","stop_reason"])
    need(s["schema"]=="simlang-autonomy-state-v1" and s["mode"]=="disabled","state disabled")
    need(all(s[k] is None for k in ["active_writer","active_milestone","expected_commit"]) and s["processed_runs"]==[],"AD1 has no execution state")
    need(s["last_frozen"]==dict(stage="C3",commit=BASE,version="0.0.0.9128",candidate="9a880d44e60002ccd8fd9903737ab7cede248398",run_id=52640953568,attempt=1,disposition="scoped_freeze_recorded"),"frozen state identity")
    need(isinstance(s["stop_reason"],str) and bool(s["stop_reason"].strip()),"stop reason")
    keys(p,["schema"]+FALSE_KEYS+ZERO_KEYS+TRUE_KEYS)
    need(p["schema"]=="simlang-autonomy-policy-v1","policy identity")
    need(all(p[k] is False for k in FALSE_KEYS),"execution permission")
    need(all(type(p[k]) is int and p[k]==0 for k in ZERO_KEYS),"nonzero or invalid budget")
    need(all(p[k] is True for k in TRUE_KEYS),"weakened safeguard")

def inputs():
    return tuple(load(ROOT/"automation"/n) for n in ["roadmap.json","state.json","policies/limits.json"])

def verify_scope():
    subprocess.run(["git","-C",str(ROOT),"merge-base","--is-ancestor",BASE,"HEAD"],check=True)
    changed=set(git("diff","--no-renames","--name-only",BASE,"HEAD").decode().splitlines())
    allowed={"AGENTS.md",".github/workflows/autonomy-contract.yml","automation/README.md","automation/roadmap.json","automation/state.json","automation/policies/limits.json","automation/verify_contract.py","automation/tests/test_contract.py"}
    need(changed==allowed,"AD1 scope delta mismatch: "+repr(changed^allowed))
    need(not git("status","--porcelain","--untracked-files=all").strip(),"dirty checkout")
    print("AD1 SCOPE PASS: exact eight-file delta; existing software, authority and qualification workflow preserved")

if __name__=="__main__":
    validate(*inputs())
    verify_scope()
    print("AD1 CONTRACT STATIC PASS: seven pinned authority blobs; eight scientific stages; seven automation gates; disabled, zero budgets")
