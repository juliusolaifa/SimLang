import unittest
from dataclasses import replace

from controller import (Boundary, Policy, Refusal, accept, begin, claim, digest, encode, fail,
                        recover, retain, start)


class Schedule(unittest.TestCase):
    p = Policy("test", "selected", "1"*64, 0, 1, 1, 3, 2)
    root = Boundary("selected", p.plan, 1, 1, 0, 4, "AwaitingLook", 2, 2, "2"*64)
    candidate = replace(root, units=2, covered=2, events=4, next_look=3, anchor="3"*64)
    evidence = {"owner": "first", "sha256": "5"*64}
    verified = {"execution_sha256": evidence["sha256"], "anchor": candidate.anchor}

    def setUp(self):
        self.s = start(self.p, self.root)
        self.claimed = claim(self.p, self.s, self.root.anchor, "first")
        self.running = begin(self.claimed, "first")
        self.checking = retain(self.running, "first", self.evidence)

    def test_nonterminal(self):
        s = accept(self.p, self.checking, self.candidate, self.root.anchor, self.verified)
        self.assertEqual(claim(self.p, s, self.candidate.anchor, "second")["lease"]["start"], 2)
        self.assertEqual(encode(s["history"][0]["execution"]), encode(self.evidence))

    def test_precision_stop(self):
        b = replace(self.candidate, disposition="PrecisionAchieved", next_look=None)
        terminal = accept(self.p, self.checking, b, self.root.anchor, self.verified)
        self.assertEqual(terminal["phase"], "terminal")
        with self.assertRaises(Refusal):
            claim(self.p, terminal, b.anchor, "second")

    def test_cap_stop_only_at_cap(self):
        with self.assertRaises(Refusal):
            replace(self.candidate, disposition="BudgetExhausted", next_look=None).check(self.p)
        p = replace(self.p, cap=2)
        replace(self.candidate, disposition="BudgetExhausted", next_look=None).check(p)
        with self.assertRaises(Refusal):
            self.candidate.check(p)

    def test_duplicate_and_concurrent_exclusion(self):
        for s in (self.claimed, self.running, self.checking):
            with self.subTest(phase=s["phase"]), self.assertRaises(Refusal):
                claim(self.p, s, self.root.anchor, "concurrent")
        with self.assertRaises(Refusal):
            begin(self.claimed, "concurrent")

    def test_interruption_before_and_after_dispatch(self):
        resumed = recover(self.claimed, "restart")
        self.assertEqual(begin(resumed, "restart")["phase"], "executing")
        with self.assertRaises(Refusal):
            begin(resumed, "first")
        for s in (self.running, self.checking):
            with self.assertRaises(Refusal):
                recover(s, "restart")
        self.assertEqual(accept(self.p, self.checking, self.candidate, self.root.anchor,
                                self.verified)["phase"], "ready")

    def test_wrong_scenario_plan_budget(self):
        for b in (replace(self.candidate, scenario="other"), replace(self.candidate, plan="f"*64),
                  replace(self.candidate, units=4), replace(self.candidate, next_look=4)):
            with self.assertRaises(Refusal):
                accept(self.p, self.checking, b, self.root.anchor, self.verified)

    def test_old_corrupt_anchor_and_failed_independent_verification(self):
        with self.assertRaises(Refusal):
            claim(self.p, self.s, digest(b"corrupt"), "second")
        for parent, verification in ((self.candidate.anchor, self.verified),
                                     (self.root.anchor, self.verified | {"execution_sha256": "f"*64})):
            with self.assertRaises(Refusal):
                accept(self.p, self.checking, self.candidate, parent, verification)
        failure = fail(self.checking, "first", "independent-verification-refused")
        with self.assertRaises(Refusal):
            claim(self.p, failure, self.root.anchor, "second")

    def test_no_replay_after_commit_or_first_unresolved_outcome(self):
        s = accept(self.p, self.checking, self.candidate, self.root.anchor, self.verified)
        with self.assertRaises(Refusal):
            claim(self.p, s, self.root.anchor, "stale")
        with self.assertRaises(Refusal):
            replace(self.candidate, disposition="UncertaintyUnavailable", next_look=None).check(self.p)


if __name__ == "__main__":
    unittest.main()
