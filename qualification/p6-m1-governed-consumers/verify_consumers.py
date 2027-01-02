#!/usr/bin/env python3
"""Independently inspect governed per-task consumers and retained numeric oracles.

Serialized evidence is inspected, never imported into native execution authority.
"""
from __future__ import annotations

import argparse
import copy
from fractions import Fraction
import json
import math
from pathlib import Path
import re
import resource
import stat
import subprocess
import sys
import time

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent / "p6-m1-admission-commit"))
import verify_commitment as generator
from verify_commitment import invocation
from verify_invocation import loads, write_json, inventory, sha, sha_bytes, canonical_bytes, require, number, bits, factor_key

VERSION = "0.1.0-dev.7"
PROFILE = "source-bound-governed-consumers-v1"
BASE_FILES = generator.BASE_FILES | generator.COMMIT_FILES
STAGE_FIELDS = ("begin_json", "invocation_json", "candidate_json", "eligibility_json", "request_json",
                "commitment_json", "replay_json", "resolution_json")
WORK_KEYS = ("begin_records", "consumer_invocations", "candidates_produced", "requests_prepared",
             "payload_files_written", "commit_events_published", "committed_task_versions", "resolved_attempts",
             "scientific_admissions", "observation_invocations", "method_invocations", "role_outputs_committed",
             "available_results_committed", "unavailable_results_committed", "exact_replays", "resolution_calls",
             "historical_generator_resolutions", "historical_consumer_resolutions", "discarded_returned_acknowledgements",
             "primitive_words_consumed", "normal_transformations", "evaluation_invocations",
             "scientific_units_completed", "reports", "recovered_executions")
DOMAINS = {
    "SimLang-Consumer-BEGIN-v1": "simlang/consumer/begin/v1",
    "SimLang-GovernedConsumerCandidate-v1": "simlang/consumer/candidate/v1",
    "SimLang-ConsumerEligibility-v1": "simlang/consumer/eligibility/v1",
    "SimLang-ConsumerCommitRequest-v1": "simlang/consumer/request/v1",
    "SimLang-ConsumerCommitCut-v1": "simlang/consumer/commit/v1",
}


def key(tag, *parts):
    return "|".join(f"{len(value.encode())}:{value}" for value in (tag, *parts))


def sealed(domain, descriptor):
    return {"identity": sha_bytes(canonical_bytes(domain, descriptor)), "descriptor": descriptor}


def scalar_exact(value):
    rational = Fraction(value)
    floating = float(rational)
    return {"status": "Available", "code": None, "value": {
        "kind": "scalar", "bits": bits(floating),
        "display": str(int(floating)) if floating.is_integer() else str(floating),
        "exact": f"{rational.numerator}/{rational.denominator}",
        "conversion_profile": "i128-rational-binary64-nearest-even-v1"}}


class Harness(generator.Harness):
    def __init__(self, repo, binary, reference, output, expected_version=VERSION):
        invocation.Harness.__init__(self, repo, binary, reference, output, expected_version=expected_version)
        self.profile = loads((HERE / "qualification_profile.json").read_bytes())
        self.numeric_profile = loads((HERE.parent / "p6-m1-serial-realization/numerical_profile.json").read_bytes())
        require(self.reference["schema"] == "SimLang-P6-M1-FrozenSerialRealization-v1" and
                self.reference["numerical_profile_sha256"] == sha(HERE.parent / "p6-m1-serial-realization/numerical_profile.json"),
                "frozen R evidence binds unchanged numerical comparison profile")
        for operation in ("source_scalar_output", "source_interval_endpoint"):
            for threshold in ("absolute", "relative"):
                require(self.profile["source_output_comparison"][operation][threshold] ==
                        self.numeric_profile["operations"][operation][threshold], "unchanged adopted output comparison threshold")
        self.commitment_identity_checks = 0
        self.consumer_identity_checks = 0
        self.commitment_work, self.consumer_work, self.publication_checks = [], [], []
        self.store_sources = {}
        self.reopened_roots = set()
        self.output_comparisons = []
        self.primary_results = []
        self.maximum_output_errors = {"source_scalar_output": 0.0, "source_interval_endpoint": 0.0}

    def persisted(self, source, root, label):
        paths = list(root.rglob("REGISTRATION.json"))
        require(len(paths) == 1, "exactly one registered occurrence")
        store = paths[0].parent
        require(all(path.name in BASE_FILES or re.fullmatch(r"CONSUMER-[0-9]{6}-(BEGIN|CANDIDATE|COMMIT)\.json", path.name)
                    for path in store.iterdir()), "bounded individual-task files and immutable original generator inventory")
        bundle = {"root_reservation": loads((root / "ROOT.json").read_bytes())}
        for filename, field in (("OWNER.json", "owner"), ("REGISTRATION.json", "registration"), ("BEGIN.json", "begin")):
            path = store / filename
            if not path.exists():
                bundle[field] = None
                continue
            info = path.lstat()
            require(stat.S_ISREG(info.st_mode) and stat.S_IMODE(info.st_mode) == 0o600 and info.st_nlink == 1,
                    "private single-link original occurrence file")
            bundle[field] = loads(path.read_bytes())
        work = self.begin_inspector.bundle(bundle, source.read_bytes(), str(source), root, label)
        if str(root) not in self.accounted_roots:
            self.accounted_roots.add(str(root))
            self.store_work.append({"case": label, **work})
            self.store_sources[str(root)] = (source, label)
        return bundle

    def check_envelope(self, value, domain, expected=None, reason="exact consumer envelope semantics"):
        require(set(value) == {"identity", "descriptor"}, "exact consumer envelope shape")
        require(value["identity"] == sha_bytes(canonical_bytes(domain, value["descriptor"])),
                "independent consumer identity: " + domain)
        self.consumer_identity_checks += 1
        if expected is not None:
            self.begin_inspector.same(value["descriptor"], expected, reason)
        return value["descriptor"]

    def inspect_generator(self, name, outer, source, root, label, selector, replicate, frozen, account):
        generator.Harness.outer_boundary(outer)
        prefix = loads(outer["invocation_snapshot_json"])
        invocation.Harness.inspect_snapshot(self, name, prefix, source, root, label, selector, replicate, frozen, account=account)
        expected_request, expected_cut, payload_bytes = self.expected_objects(prefix)
        request = loads(outer["request_json"])
        self.check_request(request, expected_request)
        for field in ("commitment_json", "replay_json", "resolution_json"):
            self.check_cut(loads(outer[field]), expected_cut)
        require(outer["commitment_json"] == outer["replay_json"] == outer["resolution_json"],
                "original generator replay and resolution are byte-identical")
        store = root / loads(prefix["prepared_json"])["descriptor"]["source_store_request"]
        require((store / "CANDIDATE.json").read_bytes() == payload_bytes,
                "consumer work preserves exact generator payload bytes")
        require((store / "COMMIT.json").read_bytes() == outer["commitment_json"].encode(),
                "consumer work preserves exact original generator commitment bytes")
        self.inspect_current_audit(outer, prefix, request, expected_cut, True)
        if account:
            self.commitment_work.append({"case": name, "committed_task_versions": 1,
                                         "primitive_words_consumed_during_commitment": 0,
                                         "exact_replays": 1, "resolution_calls": 1})
        return prefix, expected_cut, store

    def source_context(self, prefix):
        preparation = loads(prefix["prepared_json"])
        p = preparation["descriptor"]
        document = loads(p["checked_document_json"])
        science = document["scientific"]["descriptor"]
        generator_task = loads(prefix["begin_json"])["descriptor"]["task"]
        td = generator_task["descriptor"]
        scenario = next(s for s in science["scenarios"] if s["identity"] == td["scenario"])
        registered = {t["descriptor"]["logical_node"]: t for t in p["tasks"]
                      if (t["descriptor"]["scenario"], t["descriptor"]["replicate"]) == (td["scenario"], td["replicate"])}
        roster = []

        def add(logical, kind, name, ty, expression, declaration, owner):
            require(logical in registered, "every consumer is an exact pre-existing registered task version")
            roster.append({"task": registered[logical], "kind": kind, "name": name, "type": ty,
                           "expression": expression, "declaration": declaration, "method_owner": owner})

        for observed in scenario["observed"]:
            add(observed["projection"], "observation", observed["name"], observed["type"], None, observed, None)
        for method in scenario["methods"]:
            owner = method["owner"]
            for entry in method["inputs"]:
                add(key("input", owner, entry["name"]), "input", entry["name"], entry["expected"], None, entry, owner)
            for entry in method["locals"]:
                add(key("local", owner, entry["name"]), "local", entry["name"], entry["type"], entry["expression"], entry, owner)
            for entry in method["ports"]:
                add(key("output", owner, entry["name"]), "output", entry["name"], entry["type"], entry["expression"], entry, owner)
        require(len(roster) == len({task["task"]["identity"] for task in roster}), "no duplicate task version in selected consumer roster")
        return {"preparation": preparation, "document": document, "science": science, "scenario": scenario,
                "generator_task": generator_task, "roster": roster,
                "nodes": {node["id"]: node for node in science["graph"]["nodes"]},
                "grants": {grant["id"]: grant for grant in science["graph"]["grants"]},
                "generator_candidate": loads(prefix["candidate_json"]),
                "registration": loads(prefix["registration_json"])}

    def expected_inputs(self, ctx, task, parent, accepted):
        result = []
        edges = task["task"]["descriptor"]["node"]["inputs"]
        for edge in sorted(edges, key=lambda e: e["name"]):
            node = ctx["nodes"][edge["producer"]]
            grant = ctx["grants"][edge["grant"]]
            require((grant["producer"], grant["port"], grant["consumer"], grant["kind"]) ==
                    (edge["producer"], edge["port"], task["task"]["descriptor"]["logical_node"], edge["required_grant"]),
                    "exact checked-source grant purpose and consumer")
            require(len(node["outputs"]) == 1 and node["outputs"][0] == {"name": edge["port"], "type": edge["type"]},
                    "exact source producer port and type")
            if edge["producer"] == ctx["generator_task"]["descriptor"]["logical_node"]:
                require(task["kind"] == "observation" and edge["required_grant"] == "internal",
                        "private generator is accessible only through registered observation projection")
                port = ctx["generator_candidate"]["descriptor"]["outputs"][0]["descriptor"]
                require(port["status"] == "Available", "external fixture generator is available")
                origin, provenance = "accepted_generator", parent
                value = {"status": "Available", "code": None, "value": {"kind": "vector", "value_bits": port["value_bits"]}}
            elif node["operation"] == "design_literal":
                factor = next(f for f in ctx["scenario"]["factors"]
                              if key("factor", ctx["scenario"]["identity"], f["name"]) == edge["producer"])
                require(task["kind"] == "input" and factor["public"] is True and
                        task["declaration"]["actual_value"] == factor["value"], "only checked public factor input enters method numeric environment")
                origin, provenance, value = "verified_source_declaration", factor, scalar_exact(factor["value"])
            elif node["operation"] == "exact_literal":
                declaration = task["declaration"]
                require(task["kind"] == "input" and declaration["source"]["form"] == "literal", "literal belongs to exact method input")
                origin = "verified_source_declaration"
                provenance = {"value": declaration["actual_value"], "source_identity": declaration["source_identity"]}
                value = scalar_exact(declaration["actual_value"])
            elif node["operation"] == "target_definition":
                require(task["kind"] == "output" and edge["name"] == "@target_identity" and edge["required_grant"] == "reference",
                        "target metadata is descriptive and supplies no numeric truth operand")
                target = next(t for t in ctx["scenario"]["targets"]
                              if key("target", ctx["scenario"]["identity"], t["name"]) == edge["producer"])
                require(target["identity"] == task["declaration"]["target"], "output nominal target identity")
                origin, provenance, value = "descriptive_target_identity", {
                    "identity": target["identity"], "name": target["name"], "producer_node": edge["producer"],
                    "source_binding": ctx["preparation"]["descriptor"]["source_inspection_binding"],
                    "purpose": "descriptive_target_identity", "numerical_truth_access": False}, None
            else:
                require(edge["producer"] in accepted, "consumer prerequisite was durably committed before dependent BEGIN")
                previous = accepted[edge["producer"]]
                prior_task = previous["task"]["task"]["descriptor"]
                require((prior_task["scenario"], prior_task["replicate"], prior_task["revision"]) ==
                        (task["task"]["descriptor"]["scenario"], task["task"]["descriptor"]["replicate"], node["revision"]),
                        "accepted parent is exact same unit and logical version")
                origin, provenance, value = "accepted_consumer", previous["cut"], previous["result"]
            result.append(sealed("simlang/consumer/input/v1", {
                "consumer_task": task["task"]["identity"], "edge": edge, "grant": grant, "producer_node": node,
                "origin": origin, "provenance": provenance, "value": value, "current_applicability": True}))
        return result

    def check_result(self, result, task):
        status = result["status"]
        require(status in ("Available", "NumericalUnavailable"), "only typed completed consumer numerical outcomes")
        if status == "NumericalUnavailable":
            require(set(result) == {"status", "code", "reason", "value"} and isinstance(result["code"], str)
                    and result["code"] and isinstance(result["reason"], str) and result["reason"] and result["value"] is None,
                    "completed numerical unavailability retains reason and withholds operand")
            return
        require(set(result) == {"status", "code", "value"} and result["code"] is None, "available result carries no failure")
        value = result["value"]
        require(isinstance(value, dict), "available typed value")
        ty = task["type"]
        if value["kind"] == "scalar":
            floating = number(value["bits"])
            require(bits(float(value["display"])) == value["bits"], "scalar display agrees with exact binary64 payload")
            require(value["bits"] != "8000000000000000", "canonical scalar zero")
            if value.get("exact") is not None:
                require(bits(float(Fraction(value["exact"]))) == value["bits"], "exact value converts to reported binary64")
            require(not ty.get("shape"), "scalar output cannot satisfy vector shape")
            if ty.get("domain") in ("PositiveReal", "PositiveInteger"):
                require(floating > 0, "positive output domain")
            if ty.get("domain") in ("NonnegativeReal", "Natural"):
                require(floating >= 0, "nonnegative output domain")
        elif value["kind"] == "vector":
            require(ty["shape"] == [len(value["value_bits"])], "complete vector has exact registered dimension")
            for entry in value["value_bits"]:
                number(entry)
                require(entry != "8000000000000000", "canonical vector zero")
        elif value["kind"] == "interval":
            require(number(value["lower_bits"]) <= number(value["upper_bits"]) and value["closed"] is True,
                    "ordered represented closed interval")
        elif value["kind"] == "law":
            require(value["name"] == "StudentT" and number(value["df_bits"]) > 0, "qualified typed Student law")
        elif value["kind"] == "boolean":
            require(type(value["value"]) is bool, "typed boolean value")
        else:
            raise AssertionError("unregistered consumer value carrier")

    def check_begin(self, actual, ctx, task, parent, previous_tip, index, inputs):
        expected = {"schema": "SimLang-Consumer-BEGIN-v1", "profile": PROFILE, "event": "BEGIN",
                    "event_ordinal": 1 + 2 * index, "predecessor": previous_tip,
                    "registration_identity": ctx["registration"]["identity"],
                    "root_identity": ctx["registration"]["descriptor"]["root_reservation"]["identity"],
                    "parent_generator_commit": parent["identity"], "task_identity": task["task"]["identity"],
                    "task": task, "attempt": 1, "inputs": inputs, "status": "Open", "primitive_words_authorized": 0,
                    "scientific_admission": False, "attempt_unresolved": True}
        self.check_envelope(actual, "simlang/consumer/begin/v1", expected,
                            "consumer BEGIN exact source task, grants, predecessor event, unit and attempt")
        for witness in actual["descriptor"]["inputs"]:
            self.check_envelope(witness, "simlang/consumer/input/v1")

    def check_candidate(self, actual, ctx, task, parent, begin, inputs):
        result = actual["descriptor"]["result"]
        self.check_result(result, task)
        expected = {"schema": "SimLang-GovernedConsumerCandidate-v1", "profile": PROFILE,
                    "begin_identity": begin["identity"], "task_identity": task["task"]["identity"], "task": task,
                    "parent_generator_commit": parent["identity"], "inputs": inputs, "result": result,
                    "primitive_words_consumed": 0, "normal_transformations": 0, "scientific_admission": False,
                    "attempt_unresolved": True, "public_release_authorized": False,
                    "numerical_profile": "exact-or-ordered-binary64-scalar-v1", "engine_version": self.begin_inspector.expected_version,
                    "engine_build": ctx["preparation"]["descriptor"]["engine_build"]}
        self.check_envelope(actual, "simlang/consumer/candidate/v1", expected,
                            "consumer candidate exact invocation, source expression, dependencies and no new randomness")
        if task["kind"] in ("observation", "input"):
            numeric = [w["descriptor"]["value"] for w in inputs if w["descriptor"]["value"] is not None]
            require(len(numeric) == 1 and result == numeric[0], "projection/binding preserves the exact committed numeric operand")
        if task["kind"] == "output" and task["declaration"]["standard_error_for"] is not None:
            parent_estimate = next(w for w in inputs if w["descriptor"]["edge"]["name"] == "@estimated_output")
            if parent_estimate["descriptor"]["value"]["status"] == "NumericalUnavailable":
                require(result["status"] == "NumericalUnavailable", "standard error cannot erase exact associated estimate unavailability")
        return result

    def expected_request_cut(self, task, parent, begin, candidate, candidate_bytes, index):
        request = sealed("simlang/consumer/request/v1", {"schema": "SimLang-ConsumerCommitRequest-v1", "profile": PROFILE,
            "begin_identity": begin["identity"], "task_identity": task["task"]["identity"],
            "candidate_identity": candidate["identity"], "parent_generator_commit": parent["identity"], "attempt": 1})
        td = task["task"]["descriptor"]
        cut = sealed("simlang/consumer/commit/v1", {"schema": "SimLang-ConsumerCommitCut-v1", "profile": PROFILE,
            "event": "COMMIT", "event_ordinal": 2 + 2 * index, "predecessor": begin["identity"], "request": request,
            "task_identity": task["task"]["identity"], "task_version": td["revision"],
            "payload": {"file": f"CONSUMER-{index:06}-CANDIDATE.json", "sha256": sha_bytes(candidate_bytes),
                        "bytes": len(candidate_bytes), "identity": candidate["identity"]},
            "accepted_result": {"task_identity": task["task"]["identity"], "logical_node": td["logical_node"],
                                "version": td["revision"], "candidate_identity": candidate["identity"],
                                "type": task["type"], "result": candidate["descriptor"]["result"]},
            "request_index_delta": [{"request_identity": request["identity"], "candidate_identity": candidate["identity"], "disposition": "Accepted"}],
            "accepted_index_delta": [{"task_identity": task["task"]["identity"], "task_version": td["revision"], "candidate_identity": candidate["identity"]}],
            "applicability_index_delta": [{"task_identity": task["task"]["identity"], "task_version": td["revision"],
                "status": "AdmittedAtCommittedCut", "port_status": candidate["descriptor"]["result"]["status"], "consumer_use_requires_live_grant_check": True}],
            "index_semantics": "append_only_deltas_over_exact_predecessor_chain", "event_identity_semantics": "consumer_cut_is_the_committed_event",
            "request_disposition": "Accepted", "attempt_disposition": "Completed", "attempt": 1,
            "attempt_unresolved": False, "current_applicability": True,
            "historical_disposition_only": True, "current_applicability_authority": False, "accepted_parent_authority": False,
            "current_applicability_meaning": "admitted_at_this_committed_cut", "accepted_task_versions_delta": 1,
            "scientific_admissions_delta": 1, "scientific_units_completed": 0, "public_release_authorized": False,
            "resume_authorized": False})
        return request, cut

    def compare_output(self, result, reference, label):
        require((result["status"], result["code"]) == (reference["status"], reference["code"]),
                "frozen R output exact numerical status")
        if result["status"] != "Available":
            return
        value, other = result["value"], reference["value"]
        require(value["kind"] == other["kind"], "frozen R output exact carrier")
        fields = ("bits",) if value["kind"] == "scalar" else ("lower_bits", "upper_bits")
        operation = "source_scalar_output" if fields == ("bits",) else "source_interval_endpoint"
        rule = self.numeric_profile["operations"][operation]
        for field in fields:
            actual, expected = number(value[field]), number(other[field])
            error = abs(actual - expected)
            bound = rule["absolute"] + rule["relative"] * abs(expected)
            require(error <= bound, f"{label}/{field}: frozen R output error {error} exceeds unchanged bound {bound}")
            self.maximum_output_errors[operation] = max(self.maximum_output_errors[operation], error)
            self.output_comparisons.append({"label": label, "field": field, "operation": operation,
                                            "candidate_bits": value[field], "reference_bits": other[field],
                                            "absolute_error": error, "bound": bound})

    def compare_frozen(self, ctx, steps, frozen):
        if frozen is None:
            return
        fixture = next(row for row in self.reference["fixtures"] if row["id"] == frozen)
        factors = factor_key(ctx["scenario"]["factors"])
        replicate = ctx["generator_task"]["descriptor"]["replicate"]
        reference = next(unit for unit in fixture["units"] if (factor_key(unit["factors"]), unit["replicate"]) == (factors, replicate))
        methods = {m["owner"]: m for m in ctx["scenario"]["methods"]}
        rows = {m["name"]: m for m in reference["methods"]}
        compared = 0
        for row in steps:
            if row["task"]["kind"] != "output" or row["cut"] is None:
                continue
            task, result = row["task"], row["result"]
            method = methods[task["method_owner"]]
            target = rows[method["name"]]
            require(target["definition"] == method["definition"], "frozen R exact declared method definition")
            port = next(p for p in target["outputs"] if p["name"] == task["name"])
            declared = task["declaration"]
            require(declared["nominal_level"] is None, "declared role does not manufacture nominal confidence coverage metadata")
            require((port["role"], port["target"], port["producer"]) ==
                    (declared["role"], declared["target_name"], method["name"]), "frozen R role, nominal target and method owner")
            if declared["standard_error_for"] is not None:
                require(port["standard_error_for"] == {"producer": method["name"], "output": declared["standard_error_for"]["port"]},
                        "frozen R exact same-fit standard-error association")
            self.compare_output(result, port, f"{frozen}/slot{reference['slot']}/{method['name']}/{task['name']}")
            compared += 1
        return {"fixture": frozen, "slot": reference["slot"], "replicate": replicate, "outputs_compared": compared,
                "methods": len(methods), "consumer_tasks": len(ctx["roster"])}

    def inspect_output(self, name, output, source, root, label, selector, replicate, frozen, account=True):
        require(set(output) == {"schema", "status", "completed_cut", "generator_snapshot_json", "consumer_tasks_json", "steps",
                               "consumer_audit_json", "generator_resolution_after_consumers_json", "first_consumer_resolution_after_descendants_json",
                               "expected_refusals_json", "qualification_only", "production_dispatch_authorized", "whole_scientific_units_completed", "reports", "resume_authorized"},
                "exact consumer driver snapshot fields")
        require(output["schema"] == "SimLang-Native-ConsumerDriver-v1" and output["qualification_only"] is True,
                "development-only consumer driver boundary")
        require(output["production_dispatch_authorized"] is False and output["resume_authorized"] is False and
                output["reports"] == output["whole_scientific_units_completed"] == 0, "consumer task work grants no full run, report or recovery")
        original = loads(output["generator_snapshot_json"])
        prefix, parent, store = self.inspect_generator(name, original, source, root, label, selector, replicate, frozen, account)
        ctx = self.source_context(prefix)
        self.begin_inspector.same([loads(row) for row in output["consumer_tasks_json"]], ctx["roster"],
                                  "complete declared selected-unit observation/input/local/output roster")
        accepted, rows = {}, []
        previous_tip = parent["descriptor"]["event_tip"]
        require(previous_tip == parent["descriptor"]["event"]["identity"] and previous_tip != parent["identity"],
                "generator committed event tip and enclosing cut anchor remain distinct")
        expected_files = set(BASE_FILES)
        work = {key: 0 for key in WORK_KEYS}
        method_owners = set()
        for index, step in enumerate(output["steps"], 1):
            require(index <= len(ctx["roster"]), "no unrelated consumer node execution")
            task = ctx["roster"][index - 1]
            require(set(step) == {"task_identity", *STAGE_FIELDS, "discarded_returned_acknowledgement"} and
                    step["task_identity"] == task["task"]["identity"], "exact source node and complete stage evidence")
            inputs = self.expected_inputs(ctx, task, parent, accepted)
            begin = loads(step["begin_json"])
            self.check_begin(begin, ctx, task, parent, previous_tip, index, inputs)
            begin_file = f"CONSUMER-{index:06}-BEGIN.json"
            expected_files.add(begin_file)
            require((store / begin_file).read_bytes() == step["begin_json"].encode(), "exact durable individual-task BEGIN bytes")
            work["begin_records"] += 1
            candidate = cut = result = None
            if step["invocation_json"] is not None:
                actual = loads(step["invocation_json"])
                self.begin_inspector.same(actual, {"schema": "SimLang-ScopedConsumerInvocation-v1", "begin": begin, "task": task,
                    "inputs": inputs, "dispatch_authorized": True, "primitive_words_authorized": 0},
                    "consumer invocation is limited to its acknowledged task and exact prerequisite snapshot")
            if step["candidate_json"] is not None:
                require(step["invocation_json"] is not None, "candidate follows actual invocation")
                candidate = loads(step["candidate_json"])
                result = self.check_candidate(candidate, ctx, task, parent, begin, inputs)
                work["consumer_invocations"] += 1
                work["candidates_produced"] += 1
                work["observation_invocations"] += int(task["kind"] == "observation")
                if task["method_owner"] is not None:
                    method_owners.add(task["method_owner"])
            if step["eligibility_json"] is not None:
                require(candidate is not None, "eligibility follows complete typed candidate")
                self.check_envelope(loads(step["eligibility_json"]), "simlang/consumer/eligibility/v1", {
                    "schema": "SimLang-ConsumerEligibility-v1", "candidate_identity": candidate["identity"],
                    "begin_identity": begin["identity"], "task_identity": task["task"]["identity"],
                    "eligible_at_this_cut": True, "scientific_admission": False},
                    "historical eligibility is specific and not admission")
            if step["request_json"] is not None:
                require(step["eligibility_json"] is not None, "commitment request follows candidate eligibility")
                request, expected_cut = self.expected_request_cut(task, parent, begin, candidate, step["candidate_json"].encode(), index)
                self.check_envelope(loads(step["request_json"]), "simlang/consumer/request/v1", request["descriptor"],
                                    "exact consumer commitment request binds same attempt, parent and candidate")
                work["requests_prepared"] += 1
                returned = [step[field] for field in ("commitment_json", "replay_json", "resolution_json") if step[field] is not None]
                for value in returned:
                    self.check_envelope(loads(value), "simlang/consumer/commit/v1", expected_cut["descriptor"],
                                        "one consistent accepted task cut, payload, attempt disposition and predecessor")
                require(not returned or all(value == returned[0] for value in returned), "exact consumer replay/resolution returns original bytes")
                if returned:
                    cut = expected_cut
                    for suffix, content in (("CANDIDATE", step["candidate_json"]), ("COMMIT", returned[0])):
                        filename = f"CONSUMER-{index:06}-{suffix}.json"
                        expected_files.add(filename)
                        require((store / filename).read_bytes() == content.encode(), "exact immutable consumer payload/cut bytes")
                    previous_tip = cut["identity"]
                    accepted[task["task"]["descriptor"]["logical_node"]] = {"task": task, "cut": cut, "result": result}
                    for field in ("payload_files_written", "commit_events_published", "committed_task_versions", "resolved_attempts", "scientific_admissions"):
                        work[field] += 1
                    work["available_results_committed"] += int(result["status"] == "Available")
                    work["unavailable_results_committed"] += int(result["status"] == "NumericalUnavailable")
                    work["role_outputs_committed"] += int(task["kind"] == "output")
                work["exact_replays"] += int(step["replay_json"] is not None)
                work["resolution_calls"] += int(step["resolution_json"] is not None)
            elif any(step[field] is not None for field in ("commitment_json", "replay_json", "resolution_json")):
                raise AssertionError("disposition without original exact request")
            if cut is None:
                require(index == len(output["steps"]), "unresolved active task prevents every later BEGIN")
            if step["discarded_returned_acknowledgement"]:
                require(step["commitment_json"] is None and step["replay_json"] is not None and step["resolution_json"] is not None,
                        "discarded actually returned acknowledgement resolved by same opaque request")
                work["discarded_returned_acknowledgements"] += 1
            rows.append({"task": task, "begin": begin, "inputs": inputs, "candidate": candidate, "cut": cut, "result": result})
        work["method_invocations"] = len(method_owners)
        if output["generator_resolution_after_consumers_json"] is not None:
            require(output["generator_resolution_after_consumers_json"] == original["commitment_json"],
                    "historical generator request resolves original bytes after descendants")
            work["historical_generator_resolutions"] = 1
        if output["first_consumer_resolution_after_descendants_json"] is not None:
            require(rows and rows[0]["cut"] is not None and loads(output["first_consumer_resolution_after_descendants_json"]) == rows[0]["cut"],
                    "historical first consumer request resolves original cut after descendants")
            work["historical_consumer_resolutions"] = 1
            work["resolution_calls"] += 1
        refusals = [loads(row) for row in output["expected_refusals_json"]]
        if output["completed_cut"] == "consumer_request_dropped_without_commitment":
            require(len(refusals) == 1 and refusals[0]["code"] == "CONSUMER_REQUEST_PENDING", "unpublished request stays pending")
            work["resolution_calls"] += 1
        elif output["completed_cut"] == "invalid_consumer_task_refused_before_begin":
            require(len(refusals) == 1 and not rows and not any(key.startswith("CONSUMER-") for key in expected_files),
                    "invalid/not-ready task selector produces no consumer attempt")
        else:
            require(not refusals, "only actually exercised refusal records are reported")
        require({p.name for p in store.iterdir()} == expected_files, "exact consumer durable history; no orphan, duplicate or pending publication")
        for filename in expected_files:
            path = store / filename
            info = path.lstat()
            require(stat.S_ISREG(info.st_mode) and stat.S_IMODE(info.st_mode) == 0o600 and info.st_nlink == 1
                    and info.st_size <= 4194304, "private bounded single-link retained history file")
        self.check_audit(loads(output["consumer_audit_json"]), output, rows, accepted, work)
        if output["completed_cut"] == "all_selected_consumer_tasks_committed_and_exact_requests_resolved":
            require(len(rows) == len(ctx["roster"]) == len(accepted), "all selected observation/method tasks complete individually")
            require(work["historical_generator_resolutions"] == work["historical_consumer_resolutions"] == 1,
                    "both original and earlier consumer receipts remain resolvable after descendants")
        primary = self.compare_frozen(ctx, rows, frozen)
        if account:
            self.consumer_work.append({"case": name, **work, "last_observed_cut": output["completed_cut"], "current_access_held": False})
            self.publication_checks.append({"case": name, "consumer_begin_records": len(rows), "consumer_commit_records": len(accepted),
                                            "event_tip": previous_tip, "no_additional_randomness": True, "original_generator_history_unchanged": True})
        return {"context": ctx, "rows": rows, "parent": parent, "prefix": prefix, "primary": primary, "store": store}

    def check_audit(self, audit, output, rows, accepted, work):
        diagnostic = audit.get("schema") == "SimLang-ConsumerDiagnostic-v1"
        if diagnostic:
            require(audit["status"] == "Refused" and audit["current_access_authorized"] is False,
                    "held audit is explicitly diagnostic, not verified current access")
            audit = audit["consumer_progress"]
        require(audit["schema"] == "SimLang-ConsumerProgress-v1" and audit["profile"] == PROFILE, "typed consumer progress")
        for field in ("begin_records", "consumer_invocations", "method_invocations", "observation_invocations", "candidates_produced",
                      "committed_task_versions", "scientific_admissions", "exact_replays", "resolution_calls",
                      "primitive_words_consumed", "normal_transformations", "scientific_units_completed", "reports", "recovered_executions"):
            require(audit[field] == work[field], "exact current task work: " + field)
        require(audit["begin_records_meaning"] == "acknowledged_durable_begins" and
                audit["acknowledged_committed_task_versions"] == work["committed_task_versions"] and
                audit["unconfirmed_additional_transition"] == 0, "acknowledged history is distinct from uncertain additional transition")
        require(audit["scientific_commits"] == work["committed_task_versions"], "scientific commits count tasks and preserve accepted work")
        unresolved = bool(rows and rows[-1]["cut"] is None)
        require(audit["attempt_unresolved"] is unresolved and audit["publication_unconfirmed"] is False,
                "completed external boundary has exact unresolved-attempt and publication disposition")
        require(audit["active_begin"] == (rows[-1]["begin"] if unresolved else None), "exact active attempt belongs only to latest unfinished task")
        expected_accepted = [{"task_identity": v["task"]["task"]["identity"], "logical_node": node,
                              "commit_identity": v["cut"]["identity"], "result": v["result"]}
                             for node, v in sorted(accepted.items())]
        self.begin_inspector.same(audit["accepted_tasks"], expected_accepted,
                                  "current accepted index contains exact individually committed versions and outcomes")
        phase_for_cut = {
            "after_generator_commit_before_consumer_begin": "Idle",
            "invalid_consumer_task_refused_before_begin": "Idle",
            "after_completed_consumer_begin_before_invocation": "BeginAcknowledged",
            "consumer_begin_handle_dropped_without_invocation": "BeginAcknowledged",
            "consumer_invocation_handle_dropped_without_realization": "Held",
            "consumer_candidate_dropped_without_eligibility": "Held",
            "consumer_request_dropped_without_commitment": "RequestPrepared",
            "after_consumer_request_preparation_before_commit": "RequestPrepared",
            "after_completed_consumer_commit_before_exact_resolution": "Idle",
            "all_selected_consumer_tasks_committed_and_exact_requests_resolved": "Idle",
        }
        require(audit["state"] == phase_for_cut[output["completed_cut"]], "honest live consumer lifecycle state")
        if audit["state"] == "Held":
            require(diagnostic and audit["reason"] in ("CONSUMER_INVOCATION_DROPPED", "CONSUMER_CANDIDATE_DROPPED"),
                    "dropped live authority remains held and unresolved")
        else:
            require(audit["reason"] is None, "successful/unfinished live boundary does not invent a hold reason")

    def run(self, name, source, root, mode="consume", selector="first-generator", replicate=None,
            expected=0, code=None, unchanged=False, label=None, frozen=None):
        self.budget()
        label = label or name
        argv = [str(self.binary), mode, str(source), str(root), label, selector]
        if replicate is not None:
            argv.append(str(replicate))
        before, start = inventory(root), time.monotonic()
        try:
            process = subprocess.run(argv, cwd=self.cwd, env=self.environment, capture_output=True,
                                     timeout=self.profile["resource_limits"]["child_timeout_seconds"], check=False)
        except subprocess.TimeoutExpired as error:
            self.retain(name, argv, error.stdout or b"", error.stderr or b"", None,
                        time.monotonic() - start, before, root, {"timed_out": True})
            raise AssertionError(name + ": native child timed out") from error
        record = self.retain(name, argv, process.stdout, process.stderr, process.returncode,
                             time.monotonic() - start, before, root)
        require(process.returncode == expected, f"{name}: expected exit {expected}, got {process.returncode}: {process.stderr.decode(errors='replace')}")
        inspected = None
        if expected in (0, 77, 78):
            require(process.stderr == b"", "completed/intentional-exit consumer driver stderr is empty")
            output = loads(process.stdout)
            require(output["status"] == ("Complete" if expected == 0 else "BeforeProcessExit"), "honest completed consumer driver boundary")
            inspected = self.inspect_output(name, output, source, root, label, selector, replicate, frozen)
        else:
            output = loads(process.stderr)
            require(output.get("status") == "Refused", "typed refused native operation")
            if mode == "uncommitted-generator":
                prefix = loads(process.stdout)
                invocation.Harness.inspect_snapshot(self, name, prefix, source, root, label, selector, replicate, frozen)
                require(not list(root.rglob("COMMIT.json")) and not list(root.rglob("CONSUMER-*.json")),
                        "uncommitted generator creates no consumer task or scientific acceptance")
            else:
                require(process.stdout == b"", "early refusal creates no success snapshot")
            if code is not None:
                require(output.get("code") == code, f"{name}: exact refusal {code}, observed {output.get('code')}")
            if str(root) not in self.accounted_roots and list(root.rglob("REGISTRATION.json")):
                self.persisted(source, root, label)
        if unchanged:
            require(before == record["root_inventory_after"], "refused operation preserves full durable inventory")
        if name.endswith("_reopen"):
            require(expected == 2 and unchanged and str(root) in self.accounted_roots, "fresh process cannot reopen retained occurrence")
            self.reopened_roots.add(str(root))
        self.cases.append({"name": name, "mode": mode, "status": "PASS", "returncode": expected, "code": output.get("code")})
        return output, inspected

    def hold_corruption(self, name, source, root, mode, target, frozen):
        self.budget()
        argv = [str(self.binary), mode, str(source), str(root), name, "first-generator"]
        before, start = inventory(root), time.monotonic()
        child = subprocess.Popen(argv, cwd=self.cwd, env=self.environment, stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        first, stdout, stderr, extras = b"", b"", b"", {}
        try:
            first = self.first_line(child)
            output = loads(first)
            self.inspect_output(name, output, source, root, name, "first-generator", None, frozen)
            paths = list(root.rglob(target))
            require(len(paths) == 1, "one exact current record selected for deliberate live mutation")
            path = paths[0]
            original = path.read_bytes()
            (self.output / "processes" / (name + ".before.json")).write_bytes(original)
            extras["root_inventory_at_completed_boundary"] = inventory(root)
            path.write_bytes(original + b" ")
            extras["deliberate_live_mutation"] = {"path": str(path), "before_sha256": sha_bytes(original),
                                                 "after_sha256": sha(path), "mutation": "append one whitespace byte"}
            stdout, stderr = child.communicate(input=b"\n", timeout=45)
            extras["changed_evidence_preserved"] = path.read_bytes() == original + b" "
        except Exception as error:
            child.kill()
            tail, errors = child.communicate()
            stdout += tail
            stderr += errors
            extras.update(aborted=True, abort_reason=str(error))
            self.retain(name, argv, first + stdout, stderr, child.returncode, time.monotonic() - start, before, root, extras)
            raise
        self.retain(name, argv, first + stdout, stderr, child.returncode, time.monotonic() - start, before, root, extras)
        require(child.returncode == 2 and stdout == b"" and extras["changed_evidence_preserved"],
                "changed live custody refuses without success, deletion or replacement")
        error = loads(stderr)
        require(error["schema"] == "SimLang-ConsumerDiagnostic-v1" and error["status"] == "Refused"
                and error["current_access_authorized"] is False, "consumer custody refusal is typed and grants no current authority")
        prior = loads(output["consumer_audit_json"])
        now = error["consumer_progress"]
        for field in ("begin_records", "consumer_invocations", "method_invocations", "observation_invocations", "candidates_produced",
                      "committed_task_versions", "scientific_admissions", "scientific_commits", "primitive_words_consumed", "normal_transformations"):
            require(now[field] == prior[field], "custody failure retains actually completed historical work: " + field)
        require(now["accepted_tasks"] == prior["accepted_tasks"] and now["scientific_units_completed"] == now["reports"] == 0,
                "corruption preserves historical committed outcomes without promoting completion")
        row = next(row for row in self.consumer_work if row["case"] == name)
        row.update(current_access_held=True, refusal_code=error["code"])
        row["resolution_calls"] = now["resolution_calls"]
        self.cases.append({"name": name, "mode": mode, "returncode": 2, "code": error["code"], "status": "PASS"})

    def semantic_controls(self, inspected):
        ctx, parent = inspected["context"], inspected["parent"]
        row = inspected["rows"][0]
        task, begin, inputs = row["task"], row["begin"], row["inputs"]
        original_tip = parent["descriptor"]["event_tip"]
        controls = ("first_predecessor_cut_instead_of_event", "event_ordinal", "registration", "root", "parent_commit", "attempt",
                    "input_consumer", "input_port", "grant_consumer", "input_value", "current_applicability")
        for kind in controls:
            altered = copy.deepcopy(begin)
            d = altered["descriptor"]
            if kind == "first_predecessor_cut_instead_of_event":
                d["predecessor"] = parent["identity"]
            elif kind == "event_ordinal":
                d["event_ordinal"] += 2
            elif kind == "registration":
                d["registration_identity"] = "0" * 64
            elif kind == "root":
                d["root_identity"] = "0" * 64
            elif kind == "parent_commit":
                d["parent_generator_commit"] = "0" * 64
            elif kind == "attempt":
                d["attempt"] = 2
            else:
                witness = d["inputs"][0]["descriptor"]
                if kind == "input_consumer": witness["consumer_task"] = "0" * 64
                elif kind == "input_port": witness["edge"]["port"] = "other_port"
                elif kind == "grant_consumer": witness["grant"]["consumer"] += "foreign"
                elif kind == "input_value": witness["value"]["value"]["value_bits"][0] = bits(123)
                elif kind == "current_applicability": witness["current_applicability"] = False
                d["inputs"][0] = sealed("simlang/consumer/input/v1", witness)
            altered = sealed("simlang/consumer/begin/v1", d)
            require(altered["identity"] == sha_bytes(canonical_bytes("simlang/consumer/begin/v1", d)), "semantic control valid outer hash")
            for item in d["inputs"]:
                require(item["identity"] == sha_bytes(canonical_bytes("simlang/consumer/input/v1", item["descriptor"])), "semantic control valid input hashes")
            path = self.output / "mutations" / (kind + ".json")
            write_json(path, altered)
            try:
                self.check_begin(altered, ctx, task, parent, original_tip, 1, inputs)
            except AssertionError as error:
                require("consumer BEGIN exact source" in str(error), "semantic mutation rejected by intended source/lineage rule")
                self.mutations.append({"case": kind, "status": "REFUSED", "reason": str(error), "hashes_recomputed": True,
                                       "native_execution": False, "evidence_sha256": sha(path)})
            else:
                raise AssertionError("semantic mutation accepted: " + kind)
        for kind in ("request_candidate", "task_version", "payload_digest", "attempt_disposition", "whole_unit_promotion", "public_release", "current_authority"):
            altered = copy.deepcopy(row["cut"])
            d = altered["descriptor"]
            if kind == "request_candidate":
                d["request"]["descriptor"]["candidate_identity"] = "0" * 64
                d["request"] = sealed("simlang/consumer/request/v1", d["request"]["descriptor"])
            elif kind == "task_version": d["task_version"] = "r2"
            elif kind == "payload_digest": d["payload"]["sha256"] = "0" * 64
            elif kind == "attempt_disposition": d["attempt_disposition"] = "Open"
            elif kind == "whole_unit_promotion": d["scientific_units_completed"] = 1
            elif kind == "public_release": d["public_release_authorized"] = True
            elif kind == "current_authority": d["current_applicability_authority"] = True
            altered = sealed("simlang/consumer/commit/v1", d)
            path = self.output / "mutations" / (kind + ".json")
            write_json(path, altered)
            try:
                self.check_envelope(altered, "simlang/consumer/commit/v1", row["cut"]["descriptor"], "exact committed consumer semantics")
            except AssertionError as error:
                require("exact committed consumer semantics" in str(error), "semantic cut control refused by exact semantics")
                self.mutations.append({"case": kind, "status": "REFUSED", "reason": str(error), "hashes_recomputed": True,
                                       "native_execution": False, "evidence_sha256": sha(path)})
            else:
                raise AssertionError("semantic cut mutation accepted: " + kind)

    def execute(self):
        mean = self.repo / "native/examples/SampleMeanDemo.sl"
        normal = self.repo / "native/examples/NormalLocationAndVariance.sl"
        reference = {row["id"]: row for row in self.reference["fixtures"]}
        for source, fixture in ((mean, "sample_mean"), (normal, "normal_location_variance")):
            require(sha(source) == reference[fixture]["source_sha256"], "unchanged adopted native/R primary source bytes")
        first_inspected = None
        baseline_mean = None
        for fixture, source, selectors in (("sample_mean", mean, ("first-generator",)),
                                           ("normal_location_variance", normal, ("first-generator", "last-generator"))):
            for selector in selectors:
                for replicate in range(1, 5):
                    name = f"{fixture}_{selector.split('-')[0]}_{replicate}"
                    output, inspected = self.run(name, source, self.root(name), selector=selector, replicate=replicate, frozen=fixture)
                    self.primary_results.append(inspected["primary"])
                    if first_inspected is None:
                        first_inspected = inspected
                        baseline_mean = inspected
        require(len(self.primary_results) == 12 and sum(row["consumer_tasks"] for row in self.primary_results) == 172
                and sum(row["outputs_compared"] for row in self.primary_results) == 44
                and sum(row["methods"] for row in self.primary_results) == 20,
                "complete retained primary corpus: 12 units, 172 individual consumer tasks, 20 methods, 44 role outputs")
        source_text = mean.read_text()
        renamed = self.source("renamed_method", source_text.replace("SampleMean {", "ArithmeticEstimator {")
                              .replace("= SampleMean(", "= ArithmeticEstimator("))
        _, renamed_result = self.run("renamed_method", renamed, self.root("renamed_method"))
        body = self.source("changed_body", source_text.replace("m = mean(X)", "m = mean(X) + 1", 1))
        _, body_result = self.run("changed_body", body, self.root("changed_body"))
        original_value = next(row["result"]["value"]["bits"] for row in baseline_mean["rows"] if row["task"]["kind"] == "output")
        renamed_value = next(row["result"]["value"]["bits"] for row in renamed_result["rows"] if row["task"]["kind"] == "output")
        changed_value = next(row["result"]["value"]["bits"] for row in body_result["rows"] if row["task"]["kind"] == "output")
        require(renamed_value == original_value and changed_value == bits(number(original_value) + 1),
                "declared method name is generic and changed source body changes arithmetic output exactly")
        for item in (renamed_result, body_result):
            require(item["context"]["generator_candidate"]["descriptor"]["primitive_packet"]["descriptor"]["numerators"] ==
                    baseline_mean["context"]["generator_candidate"]["descriptor"]["primitive_packet"]["descriptor"]["numerators"],
                    "method spelling/body changes do not redraw or alter generator primitive positions")
        literal = self.source("literal_method_input", source_text.replace("n = context.n", "n = 4"))
        _, literal_result = self.run("literal_method_input", literal, self.root("literal_method_input"))
        literal_value = next(row["result"]["value"]["bits"] for row in literal_result["rows"] if row["task"]["kind"] == "output")
        require(literal_value == original_value, "exact literal input follows same generic method body")
        constant_text = source_text.replace("    input n : ℕ₊\n    input X : ℝ(n)\n", "")
        constant_text = constant_text.replace("    m = mean(X)\n", "")
        constant_text = constant_text.replace("output estimate : Estimate(T) = m", "output estimate : Estimate(T) = 0")
        constant_text = constant_text.replace("        n = context.n,\n        X = observed.X,\n", "")
        constant = self.source("no_input_constant_method", constant_text)
        _, constant_result = self.run("no_input_constant_method", constant, self.root("no_input_constant_method"))
        constant_ports = [row for row in constant_result["rows"] if row["task"]["kind"] == "output"]
        require(len(constant_ports) == 1 and constant_ports[0]["result"]["value"]["bits"] == bits(0)
                and len(constant_result["rows"]) == 2, "no-input declared method starts at output and exposes no target truth operand")
        sibling_text = source_text.replace("m = mean(X)", "m = mean(X)\n    d = m - m\n    se = sqrt(1 / (d^2))")
        sibling_text = sibling_text.replace("output estimate : Estimate(T) = m", "output estimate : Estimate(T) = m\n    output standard_error : StandardError(T) = se")
        sibling = self.source("unavailable_sibling", sibling_text)
        _, sibling_result = self.run("unavailable_sibling", sibling, self.root("unavailable_sibling"))
        ports = {row["task"]["name"]: row["result"] for row in sibling_result["rows"] if row["task"]["kind"] == "output"}
        require(ports["estimate"]["status"] == "Available" and ports["estimate"]["value"]["bits"] == original_value
                and ports["standard_error"]["status"] == "NumericalUnavailable" and ports["standard_error"]["code"] == "ZERO_DIVISOR",
                "typed numerical failure withholds dependent SE and preserves available estimate sibling")
        association_text = source_text.replace("m = mean(X)", "m = mean(X)\n    d = m - m")
        association_text = association_text.replace("output estimate : Estimate(T) = m", "output estimate : Estimate(T) = m / d\n    output standard_error : StandardError(T) = sqrt(1)")
        association = self.source("unavailable_associated_estimate", association_text)
        _, association_result = self.run("unavailable_associated_estimate", association, self.root("unavailable_associated_estimate"))
        ports = {row["task"]["name"]: row["result"] for row in association_result["rows"] if row["task"]["kind"] == "output"}
        require(all(row["status"] == "NumericalUnavailable" and row["code"] == "ZERO_DIVISOR" for row in ports.values()),
                "otherwise finite SE remains unavailable when exact same-fit estimate is unavailable")
        for mode in ("begin-only", "invocation-only", "candidate-only", "request-only", "discard-ack",
                     "out-of-order", "unknown-task", "generator-task", "other-unit"):
            name = mode.replace("-", "_")
            self.run(name, mean, self.root(name), mode=mode, frozen="sample_mean")
        self.run("uncommitted_generator", mean, self.root("uncommitted_generator"), mode="uncommitted-generator", expected=2, frozen="sample_mean")
        for mode, expected in (("exit-after-begin", 77), ("exit-after-commit", 78)):
            name = mode.replace("-", "_")
            self.run(name, mean, self.root(name), mode=mode, expected=expected, frozen="sample_mean")
        for name, mode, target in (
                ("changed_generator_before_consumer", "hold-before-begin", "COMMIT.json"),
                ("changed_consumer_begin_before_invocation", "hold-after-begin", "CONSUMER-000001-BEGIN.json"),
                ("changed_consumer_begin_before_commit", "hold-before-commit", "CONSUMER-000001-BEGIN.json"),
                ("changed_consumer_payload_after_commit", "hold-after-commit", "CONSUMER-000001-CANDIDATE.json"),
                ("changed_consumer_cut_after_commit", "hold-after-commit", "CONSUMER-000001-COMMIT.json"),
                ("changed_generator_after_consumer", "hold-after-commit", "CANDIDATE.json")):
            self.hold_corruption(name, mean, self.root(name), mode, target, "sample_mean")
        for selector in ("first-observation", "first-method", "unknown"):
            name = "refuse_generator_" + selector
            self.run(name, mean, self.root(name), selector=selector, expected=2,
                     code="OCCURRENCE_TASK_UNKNOWN" if selector == "unknown" else "OCCURRENCE_TASK_DEPENDENCY")
        invalid = self.source("invalid_source", "study {\n")
        self.run("invalid_source", invalid, self.root("invalid_source"), expected=2, unchanged=True)
        self.run("missing_source", self.output / "sources/missing.sl", self.root("missing_source"), expected=2, code="SOURCE_IO", unchanged=True)
        self.run("unknown_mode", mean, self.root("unknown_mode"), mode="import-consumer", expected=2, code="USAGE", unchanged=True)
        self.run("replicate_argument", mean, self.root("replicate_argument"), replicate="1.5", expected=2, code="ARGUMENT_REPLICATE", unchanged=True)
        self.run("unregistered_replicate", mean, self.root("unregistered_replicate"), replicate=99, expected=2, code="DRIVER_TASK_SELECTION", unchanged=True)
        for root, (source, label) in sorted(self.store_sources.items()):
            self.run(label + "_reopen", source, Path(root), expected=2, unchanged=True, label=label)
        require(self.reopened_roots == self.accounted_roots, "every retained registered occurrence refuses fresh-process reopening")
        self.semantic_controls(first_inspected)
        require(inventory(self.cwd) == self.sentinels, "source production-store sentinels unchanged")
        for path in self.output.rglob("*"):
            require(not path.is_symlink() and (path.is_file() or path.is_dir()), "regular publishable evidence only")
            if path.is_file():
                require(path.stat().st_size <= self.profile["resource_limits"]["retained_regular_file_bytes"], "bounded retained evidence file")
        totals = {key: sum(row[key] for row in self.consumer_work) for key in WORK_KEYS}
        require(all(totals[key] == 0 for key in self.profile["excluded_effects"]), "new consumer work preserves all excluded effects")
        report = {"schema": "SimLang-M1-GovernedConsumers-IndependentVerification-v1", "status": "PASS",
                  "binary_sha256": sha(self.binary), "qualification_profile_sha256": sha(HERE / "qualification_profile.json"),
                  "frozen_r_reference_sha256": sha(self.reference_path), "frozen_r_compared": True,
                  "native_processes": len(self.processes), "native_cases": len(self.cases), "cases": self.cases,
                  "primary_fixture_units": self.primary_results, "primary_consumer_task_versions": 172,
                  "primary_declared_method_invocations": 20, "primary_role_outputs": 44,
                  "all_consumer_work": totals, "consumer_case_work": self.consumer_work,
                  "all_generator_invocation_work": self.total_invocation_work(), "generator_invocation_case_work": self.invocation_work,
                  "generator_commitment_case_work": self.commitment_work, "store_case_work": self.store_work,
                  "independent_occurrence_identity_checks": self.begin_inspector.identities,
                  "independent_invocation_identity_checks": self.identity_checks,
                  "independent_generator_commitment_identity_checks": self.commitment_identity_checks,
                  "independent_consumer_identity_checks": self.consumer_identity_checks,
                  "independent_primitive_word_checks": self.packet_word_checks,
                  "independent_sample_checks": self.sample_checks, "frozen_R_sample_comparisons": self.frozen_sample_checks,
                  "frozen_R_output_comparisons": len(self.output_comparisons), "output_comparisons": self.output_comparisons,
                  "maximum_sample_absolute_error": self.maximum_sample_error, "maximum_output_absolute_errors": self.maximum_output_errors,
                  "semantic_mutation_controls": self.mutations, "publication_checks": self.publication_checks,
                  "registered_stores_checked_for_reopen_refusal": len(self.reopened_roots),
                  "source_production_store_sentinels_unchanged": True, "isolated_PATH_without_host_runtimes": True,
                  "publishable_evidence_regular_files_only": True,
                  "process_exit_boundaries": self.profile["fault_claim"]["actual_process_exit_cuts"],
                  "native_internal_fault_work_included_in_driver_totals": False,
                  "host_power_loss_qualified": False, "reopen_or_recovery_qualified": False,
                  "whole_scientific_units_completed": 0, "reports": 0,
                  "candidate_children_peak_rss_kib": resource.getrusage(resource.RUSAGE_CHILDREN).ru_maxrss,
                  "elapsed_seconds": time.monotonic() - self.started}
        write_json(self.output / "verification.json", report)
        return report


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--repo", required=True, type=Path)
    parser.add_argument("--binary", required=True, type=Path)
    parser.add_argument("--r-reference", required=True, type=Path)
    parser.add_argument("--output", required=True, type=Path)
    parser.add_argument("--native-version", default=VERSION)
    args = parser.parse_args()
    repo, binary, reference, output = (p.resolve() for p in (args.repo, args.binary, args.r_reference, args.output))
    require(not output.is_relative_to(repo), "qualification evidence is outside source tree")
    output.mkdir(parents=True, exist_ok=True)
    require(not any(output.iterdir()), "fresh evidence directory; preserve all earlier attempts")
    harness = None
    try:
        harness = Harness(repo, binary, reference, output, expected_version=args.native_version)
        report = harness.execute()
    except Exception as error:
        report = {"schema": "SimLang-M1-GovernedConsumers-IndependentVerification-v1", "status": "FAIL",
                  "error_type": type(error).__name__, "error": str(error), "binary_sha256": sha(binary),
                  "native_processes": len(harness.processes) if harness else 0,
                  "retained_process_records": harness.processes if harness else [],
                  "completed_cases": harness.cases if harness else [],
                  "consumer_case_work": harness.consumer_work if harness else [],
                  "generator_invocation_case_work": harness.invocation_work if harness else [],
                  "elapsed_seconds": time.monotonic() - harness.started if harness else None}
        write_json(output / "verification.json", report)
        print(json.dumps(report, indent=2))
        return 1
    print(json.dumps({key: report[key] for key in ("status", "native_processes", "native_cases", "all_consumer_work",
                                                   "independent_consumer_identity_checks", "frozen_R_output_comparisons", "elapsed_seconds")}, indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
