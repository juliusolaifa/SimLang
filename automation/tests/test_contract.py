import copy
import json
import sys
import unittest
from pathlib import Path
sys.dont_write_bytecode=True
sys.path.insert(0,str(Path(__file__).resolve().parents[1]))
from verify_contract import inputs, validate, no_duplicates

class ContractTests(unittest.TestCase):
    def setUp(self):
        self.r,self.s,self.p=inputs()
    def test_positive(self):
        validate(self.r,self.s,self.p)
    def reject(self,which,mutate):
        args=copy.deepcopy([self.r,self.s,self.p])
        mutate(args[which])
        with self.assertRaises(ValueError):
            validate(*args)
    def test_authority_commit(self):
        self.reject(0,lambda x:x.update(authority_commit="0"*40))
    def test_authority_blob(self):
        self.reject(0,lambda x:x["authority_blobs"][0].update(git_blob_sha1="0"*40))
    def test_authority_path(self):
        self.reject(0,lambda x:x["authority_blobs"][0].update(path="../secrets"))
    def test_stage_skip(self):
        self.reject(0,lambda x:x["scientific_stages"][4].update(requires=[]))
    def test_duplicate_stage(self):
        self.reject(0,lambda x:x["scientific_stages"][3].update(id="C3"))
    def test_false_freeze(self):
        self.reject(0,lambda x:x["scientific_stages"][3].update(status="frozen_scoped"))
    def test_ad_skip(self):
        self.reject(0,lambda x:x["automation_stages"][1].update(status="candidate"))
    def test_unauthorized_science(self):
        self.reject(0,lambda x:x.update(authorized_scientific_milestones=["C4"]))
    def test_enabled_state(self):
        self.reject(1,lambda x:x.update(mode="enabled"))
    def test_active_writer(self):
        self.reject(1,lambda x:x.update(active_writer="codex"))
    def test_stale_identity(self):
        self.reject(1,lambda x:x["last_frozen"].update(attempt=2))
    def test_fake_processed(self):
        self.reject(1,lambda x:x.update(processed_runs=[1]))
    def test_write_permission(self):
        self.reject(2,lambda x:x.update(repository_write_agent=True))
    def test_network_permission(self):
        self.reject(2,lambda x:x.update(network_agent_calls=True))
    def test_budget(self):
        self.reject(2,lambda x:x.update(max_api_spend_usd=1))
    def test_boolean_budget(self):
        self.reject(2,lambda x:x.update(max_agent_calls=False))
    def test_weak_evidence(self):
        self.reject(2,lambda x:x.update(require_actual_logs=False))
    def test_promotion(self):
        self.reject(2,lambda x:x.update(automatic_main_promotion=True))
    def test_extra_key(self):
        self.reject(2,lambda x:x.update(secret="unexpected"))
    def test_duplicate_json(self):
        with self.assertRaises(ValueError):
            json.loads('{"enabled":true,"enabled":false}',object_pairs_hook=no_duplicates)

if __name__=="__main__":
    unittest.main()
