import subprocess
from pathlib import Path
from verify_contract import validate,inputs
ROOT=Path(__file__).resolve().parents[1]
PARENT="7ff7df2691f794340fba49a0529ed54c9f5280d1"
def git(*args):return subprocess.check_output(["git","-C",str(ROOT),*args])
def require(ok,m):
    if not ok:raise SystemExit(m)
validate(*inputs())
subprocess.run(["git","-C",str(ROOT),"merge-base","--is-ancestor",PARENT,"HEAD"],check=True)
changed=set(git("diff","--no-renames","--name-only",PARENT,"HEAD").decode().splitlines())
allowed={"automation/agent_adapter.py","automation/fixtures/mock_codex.py","automation/tests/test_agent_adapter.py","automation/AD3A.md","automation/verify_ad3a.py",".github/workflows/autonomy-agent-fixture.yml"}
require(changed==allowed,"AD3A scope mismatch "+repr(changed^allowed))
require(not git("status","--porcelain","--untracked-files=all").strip(),"dirty checkout")
print("AD3A SCOPE PASS: six-file offline increment; AD1 and AD2 preserved; live calls disabled")
