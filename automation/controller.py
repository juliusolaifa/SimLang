"""AD2 fixture-only deterministic controller. No agent, network or GitHub calls."""
import hashlib
import json
import sqlite3
from contextlib import contextmanager

REPO = "simlang-fixture/never-dispatch"
WORKFLOW = 9999
MILESTONES = ("FIXTURE-1", "FIXTURE-2")
COMMITS = {m: str(i+1)*40 for i,m in enumerate(MILESTONES)}
FIXTURE_APPROVAL = "synthetic-approval-only"
MAX_RETRIES = 1

class Refused(ValueError):
    pass

def need(ok, message):
    if not ok:
        raise Refused(message)

def integer(v, minimum=0):
    return type(v) is int and v >= minimum

def canonical(x):
    return json.dumps(x, sort_keys=True, separators=(",",":"), ensure_ascii=True, allow_nan=False)

def digest(x):
    return hashlib.sha256(canonical(x).encode("ascii")).hexdigest()

def fields(x, names):
    need(type(x) is dict and set(x)==set(names.split()),"invalid fields")

def initial():
    return dict(mode="fixture_only",revision=0,clock=0,index=0,phase="ready",
                lease=None,commit=None,expected=None,last_event=None,retries=0,
                qualified=[],stop_reason=None)

def milestone(s):
    return MILESTONES[s["index"]] if s["index"] < len(MILESTONES) else None

def event_identity(e):
    fields(e,"repository workflow_id run_id attempt commit conclusion")
    need(e["repository"]==REPO and e["workflow_id"]==WORKFLOW and type(e["workflow_id"]) is int,"wrong fixture repository/workflow")
    need(integer(e["run_id"],1) and integer(e["attempt"],1),"invalid run or attempt")
    need(e["commit"] in COMMITS.values(),"not a fixture commit")
    need(e["conclusion"] in ("success","failure","cancelled","timed_out"),"invalid conclusion")
    return {k:e[k] for k in ("repository","workflow_id","run_id","attempt","commit")}

def transition(s, action, p, now):
    """Pure next-state calculation; caller owns atomic transaction."""
    need(s["mode"]=="fixture_only","live execution refused")
    need(integer(now) and now>=s["clock"],"clock regression")
    need(s["phase"] not in ("stopped","complete"),"terminal state")
    # canonical round-trip avoids aliasing old receipts/state.
    q=json.loads(canonical(s)); phase=s["phase"]; m=milestone(s)
    if action=="reserve":
        fields(p,"milestone owner duration approval")
        need(phase=="ready" and p["milestone"]==m and p["approval"]==FIXTURE_APPROVAL,"unapproved or out-of-order reservation")
        need(type(p["owner"]) is str and 0<len(p["owner"])<=64 and integer(p["duration"],1) and p["duration"]<=60,"invalid fixture lease")
        q.update(phase="leased",lease=dict(owner=p["owner"],fence=s["revision"]+1,expires=now+p["duration"]))
    elif action=="submit":
        fields(p,"owner fence commit")
        l=s["lease"]
        need(phase=="leased" and l is not None,"no active lease")
        need(type(p["fence"]) is int and p["owner"]==l["owner"] and p["fence"]==l["fence"] and now<l["expires"],"stale or expired writer")
        need(p["commit"]==COMMITS[m],"fixture candidate identity mismatch")
        q.update(phase="awaiting_run",commit=p["commit"],lease=None)
    elif action=="expire":
        fields(p,"")
        need(phase=="leased" and now>=s["lease"]["expires"],"not expired")
        q.update(phase="recovery_required",stop_reason="expired lease; no automatic takeover")
    elif action=="reconcile":
        fields(p,"approval old_worker_confirmed_stopped")
        need(phase=="recovery_required" and p["approval"]==FIXTURE_APPROVAL and p["old_worker_confirmed_stopped"] is True,"explicit fixture recovery required")
        need(s["retries"]<MAX_RETRIES,"retry budget exhausted")
        q.update(phase="ready",lease=None,retries=s["retries"]+1,stop_reason=None)
    elif action=="register_run":
        fields(p,"run_id attempt commit")
        need(phase=="awaiting_run" and p["commit"]==s["commit"],"no matching submitted candidate")
        need(integer(p["run_id"],1) and integer(p["attempt"],1),"invalid run registration")
        identity=dict(repository=REPO,workflow_id=WORKFLOW,**p)
        if s["last_event"] is not None:
            old=s["last_event"]
            need(identity!=event_identity(old),"cannot register consumed run")
            need(p["run_id"]>old["run_id"] or (p["run_id"]==old["run_id"] and p["attempt"]==old["attempt"]+1),"stale run registration")
        q.update(phase="awaiting_completion",expected=identity)
    elif action=="completion":
        identity=event_identity(p)
        need(phase=="awaiting_completion" and identity==s["expected"],"unregistered or stale completion")
        q.update(phase="awaiting_audit" if p["conclusion"]=="success" else "blocked",
                 last_event=p,stop_reason=None if p["conclusion"]=="success" else p["conclusion"])
    elif action=="audit":
        fields(p,"event_sha256 verdict fixture_receipt")
        need(phase=="awaiting_audit" and p["event_sha256"]==digest(s["last_event"]),"audit identity mismatch")
        # AD4 will verify actual evidence. AD2 accepts only synthetic verdicts.
        need(p["fixture_receipt"]=="synthetic-audit-only" and p["verdict"] in ("PASS","FAIL","UNRESOLVED"),"not an AD2 fixture audit")
        q.update(phase="qualified" if p["verdict"]=="PASS" else "blocked",
                 stop_reason=None if p["verdict"]=="PASS" else "fixture audit "+p["verdict"])
    elif action=="retry":
        fields(p,"approval")
        need(phase=="blocked" and p["approval"]==FIXTURE_APPROVAL and s["retries"]<MAX_RETRIES,"retry not authorized or exhausted")
        q.update(phase="awaiting_run",expected=None,retries=s["retries"]+1,stop_reason=None)
    elif action=="advance":
        fields(p,"approval")
        need(phase=="qualified" and p["approval"]==FIXTURE_APPROVAL,"advance requires synthetic audit PASS and approval")
        q["qualified"].append(dict(milestone=m,commit=s["commit"],event_sha256=digest(s["last_event"])))
        q.update(index=s["index"]+1,phase="complete" if s["index"]+1==len(MILESTONES) else "ready",
                 commit=None,expected=None,retries=0,stop_reason=None)
    elif action=="stop":
        fields(p,"reason")
        need(type(p["reason"]) is str and bool(p["reason"].strip()),"stop reason required")
        q.update(phase="stopped",stop_reason=p["reason"])
    else:
        raise Refused("unknown action")
    q.update(revision=s["revision"]+1,clock=now)
    return q

class Store:
    """Trusted local SQLite file; atomic state+journal, no external worker authority."""
    def __init__(self,path):
        self.path=str(path)
        with self.transaction() as c:
            c.execute("CREATE TABLE IF NOT EXISTS journal (revision INTEGER PRIMARY KEY, record TEXT NOT NULL, sha TEXT NOT NULL, event_key TEXT UNIQUE)")
            c.execute("CREATE TABLE IF NOT EXISTS snapshot (id INTEGER PRIMARY KEY CHECK(id=1), state TEXT NOT NULL, tip TEXT NOT NULL)")
            row=c.execute("SELECT state,tip FROM snapshot WHERE id=1").fetchone()
            if row is None:
                need(c.execute("SELECT COUNT(*) FROM journal").fetchone()[0]==0,"orphan journal")
                q=initial(); rec=dict(action="init",payload={},previous=None,state=q)
                h=digest(rec)
                c.execute("INSERT INTO journal VALUES(?,?,?,NULL)",(0,canonical(rec),h))
                c.execute("INSERT INTO snapshot VALUES(1,?,?)",(canonical(q),h))
            else:
                self._read(c)
    @contextmanager
    def transaction(self):
        c=sqlite3.connect(self.path,timeout=10,isolation_level=None)
        try:
            c.execute("PRAGMA synchronous=FULL")
            c.execute("BEGIN IMMEDIATE")
            yield c
            c.commit()
        except BaseException:
            c.rollback()
            raise
        finally:
            c.close()
    def _read(self,c):
        row=c.execute("SELECT state,tip FROM snapshot WHERE id=1").fetchone()
        need(row is not None,"missing snapshot")
        saved=json.loads(row[0]); prev=None; q=None
        rows=c.execute("SELECT revision,record,sha,event_key FROM journal ORDER BY revision").fetchall()
        for i,(rev,raw,h,key) in enumerate(rows):
            rec=json.loads(raw)
            fields(rec,"action payload previous state")
            need(rev==i and rec["previous"]==prev and digest(rec)==h,"journal identity mismatch")
            if i==0:
                need(rec["action"]=="init" and rec["payload"]=={} and rec["state"]==initial() and key is None,"invalid genesis")
                q=initial()
            else:
                expected_key=digest(event_identity(rec["payload"])) if rec["action"]=="completion" else None
                need(key==expected_key,"event index mismatch")
                q=transition(q,rec["action"],rec["payload"],rec["state"]["clock"])
                need(q==rec["state"],"journal replay mismatch")
            prev=h
        need(q is not None and saved==q and row[1]==prev,"snapshot mismatch")
        return q,prev
    def inspect(self):
        # Read-only connection: monitor cannot initialize, repair or write.
        from pathlib import Path
        uri=Path(self.path).resolve().as_uri()+"?mode=ro"
        c=sqlite3.connect(uri,uri=True,timeout=10,isolation_level=None)
        try:
            c.execute("BEGIN")
            return self._read(c)[0]
        finally:
            c.close()
    def apply(self,expected_revision,action,payload,now,inject_failure=False):
        need(integer(expected_revision),"invalid expected revision")
        with self.transaction() as c:
            s,tip=self._read(c)
            key=None
            if action=="completion":
                key=digest(event_identity(payload))
                row=c.execute("SELECT record FROM journal WHERE event_key=?",(key,)).fetchone()
                if row is not None:
                    need(json.loads(row[0])["payload"]==payload,"conflicting duplicate event")
                    return dict(disposition="duplicate",state=s)
            need(s["revision"]==expected_revision,"compare-and-swap conflict")
            q=transition(s,action,payload,now)
            rec=dict(action=action,payload=payload,previous=tip,state=q); h=digest(rec)
            c.execute("INSERT INTO journal VALUES(?,?,?,?)",(q["revision"],canonical(rec),h,key))
            if inject_failure:
                raise RuntimeError("fixture interruption before snapshot update")
            c.execute("UPDATE snapshot SET state=?,tip=? WHERE id=1",(canonical(q),h))
            return dict(disposition="applied",state=q)
