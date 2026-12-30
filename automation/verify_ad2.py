import subprocess
from pathlib import Path
from verify_contract import validate,inputs

ROOT=Path(__file__).resolve().parents[1]
AD1="a9eee1d91db54ebe25dadd7b1b48829d9985cde6"
def git(*args):
    return subprocess.check_output(["git","-C",str(ROOT),*args])
def require(ok,message):
    if not ok:raise SystemExit(message)
validate(*inputs())
subprocess.run(["git","-C",str(ROOT),"merge-base","--is-ancestor",AD1,"HEAD"],check=True)
changed=set(git("diff","--no-renames","--name-only",AD1,"HEAD").decode().splitlines())
allowed={"automation/controller.py","automation/tests/test_controller.py","automation/AD2.md","automation/verify_ad2.py",".github/workflows/autonomy-controller.yml"}
require(changed==allowed,"AD2 scope mismatch: "+repr(changed^allowed))
require(not git("status","--porcelain","--untracked-files=all").strip(),"dirty checkout")
print("AD2 SCOPE PASS: exact five-file increment; AD1 and frozen software preserved; real execution disabled")
