"""AD3A offline Codex invocation contract and fixed synthetic subprocess adapter.

No real Codex executable is invoked. No credentials, repository dispatch or
scientific authorization. The future real executor must enforce isolation.
"""
import hashlib
import json
import os
import resource
import signal
import stat
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT=Path(__file__).resolve().parent
FIXTURE=ROOT/"fixtures"/"mock_codex.py"
SCENARIOS=("ok","no_change","protected","extra","symlink","exit","timeout","oversize","malformed","self_pass","metadata","delete")
ALLOWED={"candidate.txt"}
MAX_LOG=65536
MAX_FILE=65536

class Refused(ValueError):
    pass

def sha(b):
    return hashlib.sha256(b).hexdigest()

def need(ok,msg):
    if not ok:raise Refused(msg)

def codex_plan(prompt,model):
    """Inert argv template, not execution authorization; version pending AD3B."""
    need(type(prompt) is str and 0<len(prompt.encode())<=8192,"bounded prompt required")
    need(type(model) is str and model.isascii() and model and len(model)<=100 and all(c.isalnum() or c in "-._" for c in model) and model[0].isalnum(),"explicit model identifier required")
    return ["codex","exec","--ephemeral","--ignore-user-config","--sandbox","workspace-write","--json","--model",model,prompt]

def authorize_live(*args,**kwargs):
    raise Refused("AD3A real Codex invocation disabled; explicit budget and AD3B qualification required")

def inventory(root):
    result={}
    for p in sorted(root.rglob("*")):
        rel=p.relative_to(root).as_posix()
        st=p.lstat()
        need(not stat.S_ISLNK(st.st_mode),"symlink refused: "+rel)
        if stat.S_ISDIR(st.st_mode):
            continue
        need(stat.S_ISREG(st.st_mode) and st.st_nlink==1 and st.st_size<=MAX_FILE,"unsafe or oversized file: "+rel)
        result[rel]={"sha256":sha(p.read_bytes()),"mode":stat.S_IMODE(st.st_mode)}
        need(len(result)<=256,"file inventory limit")
    return result

def _limit():
    resource.setrlimit(resource.RLIMIT_FSIZE,(MAX_LOG,MAX_LOG))
    resource.setrlimit(resource.RLIMIT_CORE,(0,0))

def _git(cwd,env,*args):
    subprocess.run(["git","-c","user.name=AD3 Fixture","-c","user.email=fixture@example.invalid",*args],cwd=cwd,env=env,check=True,stdout=subprocess.DEVNULL,stderr=subprocess.DEVNULL,timeout=10)

def run_fixture(scenario,timeout=2):
    """Only fixed trusted mock behavior, no arbitrary executable/prompt input."""
    need(type(scenario) is str and scenario in SCENARIOS,"unknown fixture")
    need(type(timeout) is int and 1<=timeout<=5,"fixture timeout out of range")
    with tempfile.TemporaryDirectory(prefix="simlang-ad3-") as tmp:
        root=Path(tmp);work=root/"work";work.mkdir();home=root/"home";home.mkdir()
        # Deliberate allowlist; do not inherit API, GitHub or other ambient keys.
        env={"PATH":"/usr/bin:/bin","HOME":str(home),"LANG":"C.UTF-8","LC_ALL":"C.UTF-8","TZ":"UTC","GIT_CONFIG_NOSYSTEM":"1","GIT_CONFIG_GLOBAL":"/dev/null","GIT_TERMINAL_PROMPT":"0","PYTHONDONTWRITEBYTECODE":"1"}
        (work/"candidate.txt").write_text("before\n")
        (work/"protected.txt").write_text("authority\n")
        _git(work,env,"init","--quiet")
        _git(work,env,"add",".")
        _git(work,env,"commit","--quiet","-m","fixture")
        before=inventory(work)
        out=root/"stdout";err=root/"stderr"
        # This is an actual child process, but a trusted fixed mock, not Codex.
        timed_out=False
        with out.open("wb") as fo,err.open("wb") as fe:
            p=subprocess.Popen([sys.executable,"-I",str(FIXTURE),scenario],cwd=work,env=env,stdin=subprocess.DEVNULL,stdout=fo,stderr=fe,start_new_session=True,preexec_fn=_limit)
            try:
                p.wait(timeout=timeout)
            except subprocess.TimeoutExpired:
                timed_out=True
            finally:
                # Also terminate any surviving members of the mock process group.
                try:os.killpg(p.pid,signal.SIGKILL)
                except ProcessLookupError:pass
                p.wait(timeout=5)
        ob=out.read_bytes();eb=err.read_bytes()
        result=dict(mode="offline_fixture",scenario=scenario,exit_code=p.returncode,timed_out=timed_out,
                    stdout_sha256=sha(ob),stderr_sha256=sha(eb),stdout_bytes=len(ob),stderr_bytes=len(eb),
                    changes=[],candidate_sha256=None,disposition="blocked",reason=None,
                    scientific_qualification=False,dispatch_authorized=False,agent_calls=0)
        if timed_out:
            result["reason"]="timeout";return result
        if p.returncode!=0 or len(ob)>=MAX_LOG or len(eb)>=MAX_LOG:
            result["reason"]="child_failure_or_log_limit";return result
        try:
            after=inventory(work)
            changed=sorted(k for k in set(before)|set(after) if before.get(k)!=after.get(k))
            result["changes"]=changed
            need(changed==["candidate.txt"] and set(before)==set(after),"unauthorized or empty delta")
            need(after["candidate.txt"]["mode"]==before["candidate.txt"]["mode"],"mode changed")
            # Process exit and JSON events are operational evidence, not scientific evidence.
            events=[json.loads(line) for line in ob.decode("utf-8").splitlines()]
            need(len(events)==2 and events[0]=={"type":"thread.started","thread_id":"fixture"} and events[1]=={"type":"turn.completed","usage":{"input_tokens":0,"output_tokens":0}},"invalid fixture trace")
            result.update(disposition="candidate_only",candidate_sha256=after["candidate.txt"]["sha256"],reason=None)
        except (ValueError,UnicodeError,OSError) as e:
            result["reason"]=str(e)
        return result
