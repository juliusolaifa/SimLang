import os
import unittest
from unittest.mock import patch
from agent_adapter import codex_plan, authorize_live, run_fixture, Refused, sha, MAX_LOG

class AdapterTests(unittest.TestCase):
    def test_command_contract(self):
        a=codex_plan("approved fixture prompt","explicit-model")
        self.assertEqual(a[:8],["codex","exec","--ephemeral","--ignore-user-config","--sandbox","workspace-write","--json","--model"])
        self.assertEqual(a[-2:],["explicit-model","approved fixture prompt"])
        self.assertNotIn("--dangerously-bypass-approvals-and-sandbox",a)
    def test_prompt_and_model_validation(self):
        for p,m in [("","model"),("x"*8193,"model"),("ok","--bad"),("ok","model;echo"),("ok","")]:
            with self.assertRaises(Refused):codex_plan(p,m)
    def test_live_disabled(self):
        with self.assertRaises(Refused):authorize_live("codex")
    def test_success_is_candidate_only(self):
        r=run_fixture("ok")
        self.assertEqual(r["disposition"],"candidate_only")
        self.assertEqual(r["changes"],["candidate.txt"])
        self.assertEqual(r["candidate_sha256"],sha(b"candidate\n"))
        self.assertFalse(r["scientific_qualification"])
        self.assertFalse(r["dispatch_authorized"])
        self.assertEqual(r["agent_calls"],0)
    def test_no_change(self):
        self.assertEqual(run_fixture("no_change")["disposition"],"blocked")
    def test_protected_file(self):
        self.assertEqual(run_fixture("protected")["disposition"],"blocked")
    def test_untracked_file(self):
        self.assertEqual(run_fixture("extra")["disposition"],"blocked")
    def test_symlink(self):
        self.assertEqual(run_fixture("symlink")["disposition"],"blocked")
    def test_git_metadata(self):
        self.assertEqual(run_fixture("metadata")["disposition"],"blocked")
    def test_delete(self):
        self.assertEqual(run_fixture("delete")["disposition"],"blocked")
    def test_exit_failure(self):
        r=run_fixture("exit");self.assertEqual(r["exit_code"],3);self.assertEqual(r["disposition"],"blocked")
    def test_timeout(self):
        r=run_fixture("timeout",1);self.assertTrue(r["timed_out"]);self.assertEqual(r["reason"],"timeout")
    def test_log_limit(self):
        r=run_fixture("oversize");self.assertLessEqual(r["stdout_bytes"],MAX_LOG);self.assertEqual(r["disposition"],"blocked")
    def test_malformed_trace(self):
        self.assertEqual(run_fixture("malformed")["disposition"],"blocked")
    def test_self_certification_refusal(self):
        r=run_fixture("self_pass");self.assertEqual(r["disposition"],"blocked");self.assertFalse(r["scientific_qualification"])
    def test_credential_noninheritance(self):
        with patch.dict(os.environ,{"OPENAI_API_KEY":"fake","CODEX_API_KEY":"fake","GH_TOKEN":"fake","GITHUB_TOKEN":"fake","SIMLANG_TEST_SECRET":"fake"}):
            self.assertEqual(run_fixture("ok")["disposition"],"candidate_only")
    def test_unknown_fixture_and_budget(self):
        with self.assertRaises(Refused):run_fixture("real")
        with self.assertRaises(Refused):run_fixture("ok",100)
    def test_replay(self):
        a=run_fixture("ok");b=run_fixture("ok")
        self.assertEqual(a,b)

if __name__=="__main__":
    unittest.main()
