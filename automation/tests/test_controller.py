import multiprocessing as mp
import os
import sqlite3
import tempfile
import unittest
from pathlib import Path
from controller import Store, Refused, COMMITS, FIXTURE_APPROVAL, REPO, WORKFLOW, digest

def reserve(store,rev=0,owner="a",now=1,m="FIXTURE-1"):
    return store.apply(rev,"reserve",dict(milestone=m,owner=owner,duration=5,approval=FIXTURE_APPROVAL),now)["state"]

def race(path,barrier,out,owner):
    try:
        st=Store(path)
        barrier.wait(timeout=10)
        reserve(st,owner=owner)
        out.put("win")
    except Refused:
        out.put("refused")
    except Exception as e:
        out.put("error:"+repr(e))

def crash(path):
    st=Store(path)
    # Simulate death inside the real SQLite transaction, after the journal write.
    with st.transaction() as c:
        c.execute("DELETE FROM snapshot")
        os._exit(19)

class ControllerTests(unittest.TestCase):
    def setUp(self):
        self.tmp=tempfile.TemporaryDirectory()
        self.path=Path(self.tmp.name)/"state.db"
        self.st=Store(self.path)
    def tearDown(self):
        self.tmp.cleanup()
    def apply(self,action,payload,now=None):
        s=self.st.inspect()
        return self.st.apply(s["revision"],action,payload,s["clock"]+1 if now is None else now)["state"]
    def start(self,m="FIXTURE-1",run=100):
        s=reserve(self.st,self.st.inspect()["revision"],now=self.st.inspect()["clock"]+1,m=m)
        self.apply("submit",dict(owner="a",fence=s["lease"]["fence"],commit=COMMITS[m]))
        self.apply("register_run",dict(run_id=run,attempt=1,commit=COMMITS[m]))
        return dict(repository=REPO,workflow_id=WORKFLOW,run_id=run,attempt=1,commit=COMMITS[m],conclusion="success")
    def audit(self,e,verdict="PASS"):
        return self.apply("audit",dict(event_sha256=digest(e),verdict=verdict,fixture_receipt="synthetic-audit-only"))
    def test_two_milestones(self):
        for m,run in [("FIXTURE-1",100),("FIXTURE-2",101)]:
            e=self.start(m,run)
            self.assertEqual(self.apply("completion",e)["phase"],"awaiting_audit")
            self.assertEqual(self.audit(e)["phase"],"qualified")
            s=self.apply("advance",dict(approval=FIXTURE_APPROVAL))
        self.assertEqual(s["phase"],"complete")
        self.assertEqual([x["milestone"] for x in s["qualified"]],["FIXTURE-1","FIXTURE-2"])
        self.assertEqual(Store(self.path).inspect(),s)
    def test_green_not_pass(self):
        e=self.start(); self.apply("completion",e)
        with self.assertRaises(Refused):
            self.apply("advance",dict(approval=FIXTURE_APPROVAL))
    def test_unresolved_audit(self):
        e=self.start(); self.apply("completion",e)
        self.assertEqual(self.audit(e,"UNRESOLVED")["phase"],"blocked")
    def test_duplicate_across_advance(self):
        e=self.start(); self.apply("completion",e); self.audit(e)
        s=self.apply("advance",dict(approval=FIXTURE_APPROVAL))
        self.assertEqual(self.st.apply(0,"completion",e,0),dict(disposition="duplicate",state=s))
    def test_conflicting_duplicate(self):
        e=self.start(); self.apply("completion",e)
        with self.assertRaises(Refused):
            self.apply("completion",dict(e,conclusion="failure"))
    def test_wrong_events(self):
        e=self.start()
        for mutation in [dict(repository="juliusolaifa/SimLang"),dict(workflow_id=5),dict(run_id=99),dict(attempt=2),dict(commit=COMMITS["FIXTURE-2"]),dict(attempt=True),dict(conclusion="neutral")]:
            with self.subTest(mutation=mutation),self.assertRaises(Refused):
                self.apply("completion",dict(e,**mutation))
        self.assertEqual(self.st.inspect()["phase"],"awaiting_completion")
    def test_stale_audit(self):
        e=self.start(); self.apply("completion",e)
        with self.assertRaises(Refused):
            self.apply("audit",dict(event_sha256="0"*64,verdict="PASS",fixture_receipt="synthetic-audit-only"))
    def test_retry_budget_and_attempt(self):
        e=dict(self.start(),conclusion="failure"); self.apply("completion",e)
        self.apply("retry",dict(approval=FIXTURE_APPROVAL))
        with self.assertRaises(Refused):
            self.apply("register_run",dict(run_id=100,attempt=1,commit=e["commit"]))
        self.apply("register_run",dict(run_id=100,attempt=2,commit=e["commit"]))
        self.assertEqual(self.st.apply(0,"completion",e,0)["disposition"],"duplicate")
        self.apply("completion",dict(e,attempt=2,conclusion="cancelled"))
        with self.assertRaises(Refused):
            self.apply("retry",dict(approval=FIXTURE_APPROVAL))
    def test_single_writer_and_stale_revision(self):
        reserve(self.st)
        with self.assertRaises(Refused):
            reserve(self.st)
        with self.assertRaises(Refused):
            reserve(self.st,rev=1,owner="b")
    def test_wrong_fence(self):
        s=reserve(self.st)
        for patch in [dict(owner="b"),dict(fence=2),dict(fence=True),dict(commit=COMMITS["FIXTURE-2"])]:
            p=dict(owner="a",fence=s["lease"]["fence"],commit=COMMITS["FIXTURE-1"]);p.update(patch)
            with self.assertRaises(Refused):
                self.apply("submit",p)
    def test_expiration_recovery(self):
        s=reserve(self.st)
        with self.assertRaises(Refused):
            self.apply("submit",dict(owner="a",fence=s["lease"]["fence"],commit=COMMITS["FIXTURE-1"]),now=6)
        self.apply("expire",{},now=6)
        with self.assertRaises(Refused):
            reserve(self.st,rev=2,owner="b",now=7)
        with self.assertRaises(Refused):
            self.apply("reconcile",dict(approval=FIXTURE_APPROVAL,old_worker_confirmed_stopped=False))
        self.apply("reconcile",dict(approval=FIXTURE_APPROVAL,old_worker_confirmed_stopped=True))
        q=reserve(self.st,rev=3,owner="b",now=8)
        self.assertNotEqual(q["lease"]["fence"],s["lease"]["fence"])
        with self.assertRaises(Refused):
            self.apply("submit",dict(owner="a",fence=s["lease"]["fence"],commit=COMMITS["FIXTURE-1"]))
    def test_no_scientific_or_live_actions(self):
        for p in [dict(milestone="C4",owner="a",duration=5,approval=FIXTURE_APPROVAL),dict(milestone="FIXTURE-1",owner="a",duration=5,approval="real")]:
            with self.assertRaises(Refused):
                self.apply("reserve",p)
        with self.assertRaises(Refused):
            self.apply("dispatch",{})
    def test_clock_regression(self):
        reserve(self.st,now=10)
        with self.assertRaises(Refused):
            self.apply("stop",dict(reason="test"),now=9)
    def test_stop_is_terminal(self):
        self.apply("stop",dict(reason="operator stop"))
        with self.assertRaises(Refused):
            reserve(self.st,rev=1,now=2)
    def test_transaction_rollback(self):
        s=self.st.inspect()
        with self.assertRaises(RuntimeError):
            self.st.apply(0,"reserve",dict(milestone="FIXTURE-1",owner="a",duration=5,approval=FIXTURE_APPROVAL),1,inject_failure=True)
        self.assertEqual(Store(self.path).inspect(),s)
        reserve(self.st)
    def test_process_death_rollback(self):
        ctx=mp.get_context("spawn")
        p=ctx.Process(target=crash,args=(str(self.path),));p.start();p.join(10)
        if p.is_alive():p.terminate();p.join();self.fail("child timed out")
        self.assertEqual(p.exitcode,19)
        self.assertEqual(Store(self.path).inspect()["revision"],0)
    def test_concurrent_process_reservation(self):
        ctx=mp.get_context("spawn")
        barrier=ctx.Barrier(2);out=ctx.Queue()
        ps=[ctx.Process(target=race,args=(str(self.path),barrier,out,x)) for x in ("a","b")]
        for p in ps:p.start()
        try:
            results=[out.get(timeout=15) for _ in ps]
        finally:
            for p in ps:
                p.join(5)
                if p.is_alive():p.terminate();p.join()
        self.assertCountEqual(results,["win","refused"])
        self.assertEqual(self.st.inspect()["revision"],1)
    def test_snapshot_corruption(self):
        with sqlite3.connect(self.path) as c:
            c.execute("UPDATE snapshot SET tip=?",("0"*64,))
        with self.assertRaises(Refused):
            self.st.inspect()
    def test_journal_corruption(self):
        reserve(self.st)
        with sqlite3.connect(self.path) as c:
            c.execute("UPDATE journal SET sha=? WHERE revision=1",("0"*64,))
        with self.assertRaises(Refused):
            self.st.inspect()
    def test_read_only_monitor(self):
        reserve(self.st); before=self.path.read_bytes()
        self.st.inspect();self.st.inspect()
        self.assertEqual(self.path.read_bytes(),before)

if __name__=="__main__":
    unittest.main()
