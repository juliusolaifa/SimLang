#!/usr/bin/env python3
"""Independently qualify one retained serial occurrence and its complete roster.

The checked source, original durable records and retained R oracle are evidence.
No serialized record is imported into native execution authority.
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
sys.path.insert(0, str(HERE.parent / "p6-m1-governed-consumers"))
import verify_consumers as consumer
from verify_consumers import generator, invocation, key, sealed
from verify_invocation import loads, write_json, inventory, sha, sha_bytes, canonical_bytes, require, number, bits, factor_key
from verify_begin import expected_vector, stamp

VERSION = "0.1.0-dev.8"
PROFILE = "bounded-complete-serial-producers-v1"
WORK_KEYS = (
    "generator_invocations", "primitive_words_consumed", "normal_transformations", "sampled_scalars",
    "consumer_invocations", "observation_invocations", "declared_method_invocations", "role_outputs_committed",
    "begin_records", "candidates_produced", "requests_prepared", "commit_events_published",
    "committed_task_versions", "available_results_committed", "unavailable_results_committed",
    "unit_reconciliations", "serial_reconciliations", "exact_replays", "resolution_calls",
    "completion_replays",
    "discarded_returned_acknowledgements", "evaluation_invocations", "scientific_units_completed",
    "reports", "recovered_executions", "consumer_primitive_words", "consumer_normal_transformations",
)


class Harness(consumer.Harness):
    def __init__(self, repo, binary, reference, output, expected_version=VERSION):
        super().__init__(repo, binary, reference, output, expected_version=expected_version)
        self.profile = loads((HERE / "qualification_profile.json").read_bytes())
        self.serial_work, self.primary_studies = [], []
        self.serial_identities = 0
        self.registered_sources = {}
        self.retained_records = []
        self.reopened_roots = set()
        for operation in ("source_scalar_output", "source_interval_endpoint"):
            for threshold in ("absolute", "relative"):
                require(self.profile["source_output_comparison"][operation][threshold] ==
                        self.numeric_profile["operations"][operation][threshold],
                        "unchanged registered output comparison gate")
        for field in ("absolute", "relative", "additional_scale"):
            require(self.profile["source_observation_comparison"][field] == self.normal_rule[field],
                    "unchanged registered generator comparison gate")

    def exact(self, actual, expected, reason):
        # A complete audit is an aggregate of individually bounded identities,
        # not a new canonical descriptor. Compare its full typed tree without
        # changing the retained 4 MiB canonical identity limit for each record.
        def equal(left, right, depth=0):
            require(depth <= 256, "bounded aggregate evidence comparison depth")
            if type(left) is not type(right):
                return False
            if isinstance(left, dict):
                return set(left) == set(right) and all(equal(left[key], right[key], depth + 1) for key in left)
            if isinstance(left, list):
                return len(left) == len(right) and all(equal(a, b, depth + 1) for a, b in zip(left, right))
            require(left is None or isinstance(left, (str, bool, int)), "registered aggregate JSON scalar type")
            return left == right
        require(equal(actual, expected), reason)

    def envelope(self, value, domain, expected=None, reason="exact serial semantics"):
        require(set(value) == {"identity", "descriptor"}, "exact serial evidence envelope")
        require(value["identity"] == sha_bytes(canonical_bytes(domain, value["descriptor"])),
                "independent serial identity: " + domain)
        self.serial_identities += 1
        if expected is not None:
            self.exact(value["descriptor"], expected, reason)
        return value["descriptor"]

    def private_file(self, path):
        info = path.lstat()
        require(stat.S_ISREG(info.st_mode) and stat.S_IMODE(info.st_mode) == 0o600 and info.st_nlink == 1,
                "original serial evidence is a private regular single-link file")
        require(info.st_size <= self.profile["resource_limits"]["retained_regular_file_bytes"],
                "bounded original serial file")
        limit = 4 * 1024 * 1024 if "CONSUMER-" in path.name or path.name.endswith("-CANDIDATE.json") else \
            1024 * 1024 if path.name.endswith("-BEGIN.json") else 2 * 1024 * 1024
        require(info.st_size <= limit, "exact native record ceiling for its original record role")
        return path.read_bytes()

    def registration(self, output, source, root, label, account=True, source_bytes=None):
        paths = list(root.rglob("REGISTRATION.json"))
        require(len(paths) == 1, "one original occurrence serves the complete study")
        store = paths[0].parent
        bundle = {"root_reservation": loads(self.private_file(root / "ROOT.json")),
                  "owner": loads(self.private_file(store / "OWNER.json")),
                  "registration": loads(self.private_file(store / "REGISTRATION.json")), "begin": None}
        # The adopted inspector reconstructs every task and assignment from raw source
        # and verifies the original root/container/store/owner inode witnesses.
        original_source = source.read_bytes() if source_bytes is None else source_bytes
        work = self.begin_inspector.bundle(bundle, original_source, str(source), root, label)
        registration = bundle["registration"]
        preparation = registration["descriptor"]["preparation"]
        for field, value in (("prepared_json", preparation), ("registration_json", registration)):
            self.exact(loads(output[field]), value, "serial export preserves original " + field)
        p = preparation["descriptor"]
        require(store == root / p["source_store_request"], "source-selected store belongs to the shared occurrence")
        if account and str(root) not in self.accounted_roots:
            self.accounted_roots.add(str(root))
            self.store_work.append({"case": label, **work})
            self.registered_sources[str(root)] = (source, label)
        document = loads(p["checked_document_json"])
        return {"bundle": bundle, "registration": registration, "preparation": preparation,
                "p": p, "document": document, "science": document["scientific"]["descriptor"],
                "store": store, "source": source, "source_bytes": original_source, "root": root, "label": label}

    def original_units(self, common):
        """Derive the exact chosen serial order independently from the checked source."""
        science, p = common["science"], common["p"]
        nodes = {node["id"]: node for node in science["graph"]["nodes"]}
        grants = {grant["id"]: grant for grant in science["graph"]["grants"]}
        units = []
        replicates = int(Fraction(science["replication"]["replicates"]))
        for scenario in sorted(science["scenarios"], key=lambda s: s["identity"].encode()):
            for replicate in range(1, replicates + 1):
                registered = [t for t in p["tasks"] if
                              (t["descriptor"]["scenario"], t["descriptor"]["replicate"]) ==
                              (scenario["identity"], replicate)]
                by_node = {t["descriptor"]["logical_node"]: t for t in registered}
                generator_task = by_node[scenario["generator"]["producer"]]
                roster = []

                def add(logical, kind, name, ty, expression, declaration, owner):
                    roster.append({"task": by_node[logical], "kind": kind, "name": name,
                                   "type": ty, "expression": expression, "declaration": declaration,
                                   "method_owner": owner})

                for observed in scenario["observed"]:
                    add(observed["projection"], "observation", observed["name"], observed["type"],
                        None, observed, None)
                for method in scenario["methods"]:
                    owner = method["owner"]
                    for entry in method["inputs"]:
                        add(key("input", owner, entry["name"]), "input", entry["name"], entry["expected"],
                            None, entry, owner)
                    for entry in method["locals"]:
                        add(key("local", owner, entry["name"]), "local", entry["name"], entry["type"],
                            entry["expression"], entry, owner)
                    for entry in method["ports"]:
                        add(key("output", owner, entry["name"]), "output", entry["name"], entry["type"],
                            entry["expression"], entry, owner)
                producers = {generator_task["identity"], *(entry["task"]["identity"] for entry in roster)}
                declarations = [task for task in registered if task["descriptor"]["operation"] in
                                ("design_literal", "exact_literal", "target_definition")]
                evaluations = [task for task in registered if task["descriptor"]["operation"].startswith("metric.")]
                categories = [producers, {t["identity"] for t in declarations}, {t["identity"] for t in evaluations}]
                require(sum(map(len, categories)) == len(registered) and set.union(*categories) ==
                        {t["identity"] for t in registered}, "every original task has exactly one serial scope category")
                units.append({"ordinal": len(units) + 1, "preparation": common["preparation"],
                              "registration": common["registration"], "document": common["document"],
                              "science": science, "scenario": scenario, "replicate": replicate,
                              "registered": registered, "generator_task": generator_task, "roster": roster,
                              "declarations": declarations, "evaluations": evaluations, "nodes": nodes,
                              "grants": grants, "generator_candidate": None})
        require(len(units) == p["unit_count"] and sum(len(u["registered"]) for u in units) == p["task_count"],
                "complete original unit and task roster with no truncation")
        require([u["generator_task"]["effect"]["descriptor"]["slot"] for u in units] == list(range(len(units))),
                "serial traversal preserves the original common registered effect allocation")
        return units

    def schedule(self, common, units, actual):
        execution, unit_rows, roles = [], [], []
        for ctx in units:
            first_step = len(execution) + 1
            generator_task = ctx["generator_task"]["identity"]
            consumer_tasks = [task["task"]["identity"] for task in ctx["roster"]]
            execution += [generator_task, *consumer_tasks]
            declaration_ids = {task["identity"] for task in ctx["declarations"]}
            evaluation_ids = {task["identity"] for task in ctx["evaluations"]}
            for task in ctx["registered"]:
                role = "Generator" if task["identity"] == generator_task else \
                    "Consumer" if task["identity"] in consumer_tasks else \
                    "Declaration" if task["identity"] in declaration_ids else "Evaluation"
                require(role != "Evaluation" or task["identity"] in evaluation_ids, "no unsupported task hidden as evaluation")
                roles.append({"task_identity": task["identity"], "unit_index": ctx["ordinal"], "role": role,
                              "operation": task["descriptor"]["operation"], "revision": task["descriptor"]["revision"]})
            unit_rows.append({"unit_index": ctx["ordinal"], "scenario": ctx["scenario"]["identity"],
                              "replicate": ctx["replicate"], "record_prefix": f"UNIT-{ctx['ordinal']:06}-",
                              "generator_task": generator_task, "consumer_tasks": consumer_tasks,
                              "registered_tasks": [task["identity"] for task in ctx["registered"]],
                              "first_step": first_step})
        limits = self.profile["native_scope_limits"]
        require(len(units) <= limits["registered_units"] and len(execution) <= limits["executable_task_versions"],
                "complete producer roster is within the preregistered native scope")
        records = 3 + 3 * len(execution) + len(units) + 2
        directories = 1 + len(common["p"]["source_store_request"].split("/"))
        resource_plan = {
            "max_units": 16, "max_executable_tasks": 256, "max_retained_records": 789,
            "max_history_bytes": 3 * 1024 * 1024 * 1024,
            "metadata_record_ceiling": 2 * 1024 * 1024, "consumer_record_ceiling": 4 * 1024 * 1024,
            "consumer_unit_history_ceiling": 128 * 1024 * 1024, "retained_record_demand": records,
            "retained_directory_demand": directories, "retained_handle_demand": records + directories,
            "transient_descriptor_reserve": 16,
            "history_byte_upper_bound": (10 + 137 * len(units)) * 1024 * 1024,
            "history_bound_basis": "original-three-record-ceilings-plus-per-unit-generator-consumer-history-and-reconciliation-ceilings-plus-schedule-and-final-ceilings",
            "descriptor_check": "observed-proc-soft-limit-and-open-descriptors-before-root-creation",
            "physical_resource_reservation": False,
        }
        descriptor_admission = actual["descriptor"]["descriptor_admission"]
        require(set(descriptor_admission) == {"observed_open_descriptors", "soft_open_files", "required_open_descriptors", "limit_raised"},
                "complete Linux descriptor admission evidence")
        # subprocess closes inherited descriptors >=3. The preflight observes
        # stdin/out/err plus the /proc/self/fd iterator used for that observation.
        require(descriptor_admission["observed_open_descriptors"] == 4 and
                descriptor_admission["required_open_descriptors"] == 4 + records + directories + 16 and
                descriptor_admission["limit_raised"] is False, "exact complete retained descriptor demand before store creation")
        soft = descriptor_admission["soft_open_files"]
        current_soft = resource.getrlimit(resource.RLIMIT_NOFILE)[0]
        require(soft == ("unlimited" if current_soft == resource.RLIM_INFINITY else str(current_soft)),
                "child records the actual unchanged inherited soft descriptor limit")
        require(isinstance(soft, str) and (soft == "unlimited" or soft.isdecimal() and
                int(soft) >= descriptor_admission["required_open_descriptors"]), "actual Linux soft limit admits all retained handles")
        expected = {
            "schema": "SimLang-Serial-Schedule-v1", "profile": PROFILE,
            "preparation_identity": common["preparation"]["identity"],
            "registration_identity": common["registration"]["identity"],
            "root_reservation_identity": common["bundle"]["root_reservation"]["identity"],
            "predecessor": common["registration"]["identity"], "event_ordinal": 0,
            "order_profile": "scenario-identity-replicate-source-consumer-order-v1",
            "unit_count": len(units), "registered_task_count": len(roles), "executable_task_count": len(execution),
            "execution_order": execution, "units": unit_rows, "task_roles": roles,
            "resource_plan": resource_plan, "descriptor_admission": descriptor_admission,
            "one_active_attempt": True, "evaluation_policy": "DeferredEvaluation",
            "scientific_units_completed": 0, "reports": 0, "resume_authorized": False,
        }
        self.envelope(actual, "simlang/serial/schedule/v1", expected,
                      "complete source-derived serial schedule, all task roles and bounded retention policy")
        return {"execution": execution, "units": unit_rows, "roles": roles, "resources": resource_plan,
                "expected_schedule": expected}

    @staticmethod
    def task_rows(plan, accepted, unit=None, usable=True):
        rows = []
        for role in plan["roles"]:
            if unit is not None and role["unit_index"] != unit:
                continue
            status, outcome, applicability, reason, commit = "RegisteredPending", None, "Unavailable", "NotExecuted", None
            if role["role"] == "Declaration":
                status, applicability, reason = "VerifiedDeclaration", "DeclarationOnly", None
            elif role["role"] == "Evaluation":
                status, reason = "DeferredEvaluation", "EvaluationIsOutsideThisProducerIncrement"
            elif role["task_identity"] in accepted:
                entry = accepted[role["task_identity"]]
                status, outcome = "Committed", entry["outcome"]
                applicability = "Held" if not usable else "Unavailable" if outcome == "NumericalUnavailable" else "RequiresExactLiveConsumerGrant"
                if outcome == "NumericalUnavailable":
                    result = entry["cut"]["descriptor"]["accepted_result"]["result"]
                    reason = {"code": result["code"], "reason": result["reason"]}
                else:
                    reason = None
                commit = entry["cut"]["identity"]
            rows.append({**role, "state": status, "outcome": outcome, "current_usability": applicability,
                         "reason": reason, "commit_identity": commit})
        return rows

    @staticmethod
    def partition_counts(plan, accepted, reconciled_units):
        generators = sum(row["role"] == "Generator" and row["task_identity"] in accepted for row in plan["roles"])
        consumers = sum(row["role"] == "Consumer" and row["task_identity"] in accepted for row in plan["roles"])
        return {"acknowledged_step_dispositions": len(accepted), "registered_tasks": len(plan["roles"]),
                "verified_declarations": sum(row["role"] == "Declaration" for row in plan["roles"]),
                "committed_generator_tasks": generators, "committed_consumer_tasks": consumers,
                "committed_task_versions": len(accepted), "unresolved_dispatch_tasks": 0,
                "acknowledged_committed_task_versions": len(accepted), "additional_publication_unconfirmed": False,
                "registered_pending_tasks": len(plan["execution"]) - len(accepted),
                "deferred_evaluation_tasks": sum(row["role"] == "Evaluation" for row in plan["roles"]),
                "producer_units_reconciled": reconciled_units, "scientific_units_completed": 0,
                "evaluation_tasks_completed": 0, "contributions": 0, "reports": 0}

    def generator_candidate(self, name, common, ctx, begin, candidate, ordinal, frozen):
        """Reconstruct governed invocation, exact primitive packet and typed sample."""
        p, preparation, registration = common["p"], common["preparation"], common["registration"]
        task = ctx["generator_task"]
        td, parameters, effect = task["descriptor"], task["generator_parameters"], task["effect"]["descriptor"]
        n = parameters["count"]
        mean, variance = float(Fraction(parameters["mean"])), float(Fraction(parameters["variance"]))
        c = self.envelope(candidate, "simlang/invocation/generator-candidate/v1")
        invocation_record = c["invocation"]
        expected_i = {
            "schema": "SimLang-ScopedGeneratorInvocation-v1",
            "profile": "source-bound-generator-invocation-qualification-v1",
            "authority": "opaque_live_begin_consumption", "preparation_identity": preparation["identity"],
            "registration_identity": registration["identity"],
            "root_reservation_identity": common["bundle"]["root_reservation"]["identity"],
            "begin_identity": begin["identity"], "task_identity": task["identity"], "task": task,
            "epoch": 1, "generation": 1, "attempt": 1, "begin_event_ordinal": ordinal,
            "result_port": td["node"]["outputs"][0], "mean_binary64": bits(mean), "variance_binary64": bits(variance),
            "normal_profile": "normal-cosine-two-uniform-candidate-v0.1", "primitive_budget": 2 * n,
            "primitive_words_consumed": 0, "scientific_admission": False, "scientific_units_committed": 0,
            "accepted_parent_authority": False, "production_dispatch_authorized": False, "resume_authorized": False,
        }
        for field in ("source", "scientific_plan", "execution_request", "report_request", "source_inspection_binding",
                      "occurrence_label", "engine_version", "engine_build", "reference_commit", "book_commit",
                      "numerical_profile", "conversion_profile", "backend", "workers", "source_store_request",
                      "store_mapping", "store_profile"):
            expected_i[field] = p[field]
        self.envelope(invocation_record, "simlang/invocation/scoped/v1", expected_i,
                      "exact serial invocation retains source, unit, original assignment and global BEGIN")
        packet = c["primitive_packet"]
        expected, _ = expected_vector({"seed": effect["seed"], "slot": effect["slot"], "offset": 0, "count": 2 * n})
        expected_packet = {
            "schema": "SimLang-Invocation-PrimitivePacket-v1", "invocation_identity": invocation_record["identity"],
            "effect_identity": task["effect"]["identity"], "task_identity": task["identity"],
            "begin_identity": begin["identity"], "address_token": effect["address_token"],
            "slot": effect["slot"], "seed": effect["seed"], "budget": 2 * n,
            "contract": effect["contract"], "backend": effect["backend"], "allocator": effect["allocator"],
            "start": expected["start"], "end": expected["end"], "numerators": expected["numerators"],
            "uniform_bits": expected["uniform_bits"], "steps": 2 * n, "offset_start": 0,
            "offset_end": 2 * n, "complete": True, "production_cursor_ownership": False,
        }
        q = self.envelope(packet, "simlang/invocation/primitive-packet/v1", expected_packet,
                          "independent exact original unit primitive packet and successor")
        require(q["start"] == effect["cursor_start"], "original registered cursor is never redrawn or reallocated")
        self.packet_word_checks += 2 * n
        require(len(c["outputs"]) == 1, "one original generator sample output")
        port = c["outputs"][0]
        o = port["descriptor"]
        require(o["status"] == "Available" and o["code"] is None and len(o["value_bits"]) == n,
                "complete source-sized sample has typed available result")
        self.envelope(port, "simlang/invocation/result-port/v1", {
            "schema": "SimLang-GeneratorCandidate-Port-v1", "task_identity": task["identity"],
            "producer": td["logical_node"], "name": td["node"]["outputs"][0]["name"],
            "type": td["node"]["outputs"][0]["type"], "count": n, "status": "Available", "code": None,
            "value_bits": o["value_bits"], "primitive_identity": packet["identity"],
            "normal_profile": "normal-cosine-two-uniform-candidate-v0.1",
            "transformation_profile": effect["contract"], "source_generator_type": parameters["type"],
            "origin": "governed_generator_invocation", "observed_projection": False, "accepted_parent_authority": False,
        }, "exact original generator port and private origin")
        scale = max(abs(mean), math.sqrt(variance))
        for index, actual in enumerate(o["value_bits"]):
            require(actual != "8000000000000000", "canonical sample zero")
            u1, u2 = (number(v) for v in expected["uniform_bits"][2 * index:2 * index + 2])
            value = mean + math.sqrt(variance) * (math.sqrt(-2.0 * math.log(u1)) * math.cos((2.0 * math.pi) * u2))
            self.compare_sample(actual, bits(0.0 if value == 0.0 else value), scale, name + "/sample/" + str(index))
        self.exact(c, {
            "schema": "SimLang-GovernedGeneratorCandidate-v1", "profile": expected_i["profile"],
            "invocation_identity": invocation_record["identity"], "invocation": invocation_record,
            "begin_identity": begin["identity"], "registration_identity": registration["identity"],
            "task_identity": task["identity"], "primitive_packet": packet, "outputs": [port],
            "primitive_words_consumed": 2 * n, "numeric_candidates": 1, "method_invocations": 0,
            "scientific_admission": False, "scientific_units_committed": 0, "production_dispatch_authorized": False,
            "accepted_parent_authority": False, "public_release_authorized": False, "attempt_unresolved": True,
        }, "complete serial generator candidate remains unadmitted evidence")
        eligibility = sealed("simlang/invocation/eligibility/v1", {
            "schema": "SimLang-GeneratorCandidateEligibility-v1", "status": "EligibleCandidateAtCheckedLiveCut",
            "profile": expected_i["profile"], "candidate_identity": candidate["identity"], "candidate": candidate,
            "invocation_identity": invocation_record["identity"], "begin_identity": begin["identity"],
            "registration_identity": registration["identity"],
            "root_reservation_identity": common["bundle"]["root_reservation"]["identity"],
            "checked_event_ordinal": ordinal,
            "eligibility_basis": "qualified_internal_construction_private_candidate_seal_and_exact_live_context",
            "historical_snapshot_only": True, "current_applicability_authority": False,
            "independent_numerical_verification": False, "verification_primitive_steps": 0, "verification_transform_calls": 0,
            "scientific_admission": False, "scientific_units_committed": 0, "accepted_parent_authority": False,
            "production_dispatch_authorized": False, "public_release_authorized": False, "resume_authorized": False,
            "attempt_unresolved": True, "eligibility_receipt_durable": False,
        })
        if frozen is not None:
            fixture = next(row for row in self.reference["fixtures"] if row["id"] == frozen)
            require(sha(common["source"]) == fixture["source_sha256"], "R comparison requires unchanged primary source")
            row = next(unit for unit in fixture["units"] if factor_key(unit["factors"]) ==
                       factor_key(ctx["scenario"]["factors"]) and unit["replicate"] == ctx["replicate"])
            require(row["slot"] == effect["slot"], "exact original R slot crosswalk")
            for field in ("seed", "start", "end", "numerators", "uniform_bits", "steps", "offset_start", "offset_end"):
                require(q[field] == row["primitive"][field], "exact R primitive packet " + field)
            reference_port = row["observation"]
            require(reference_port["status"] == "Available" and reference_port["code"] is None and
                    reference_port["name"] == o["name"] and len(reference_port["value_bits"]) == n,
                    "exact R observation extent and status")
            for index, (actual, reference_bits) in enumerate(zip(o["value_bits"], reference_port["value_bits"])):
                self.compare_sample(actual, reference_bits, scale, name + "/R/" + str(index))
                self.frozen_sample_checks += 1
            self.source_crosswalk.append({"case": name, "fixture": frozen, "slot": effect["slot"],
                                          "replicate": ctx["replicate"], "native_scenario": td["scenario"],
                                          "R_scenario": row["scenario_origin_id"],
                                          "native_candidate": candidate["identity"],
                                          "R_observation": reference_port["identity"]})
        return eligibility

    def generator_begin(self, actual, common, ctx, schedule, predecessor, ordinal):
        task = ctx["generator_task"]
        expected = {
            "schema": "SimLang-Occurrence-BEGIN-v1", "event": "BEGIN",
            "profile": "source-bound-generator-begin-qualification-v1",
            "registration_identity": common["registration"]["identity"],
            "preparation_identity": common["preparation"]["identity"],
            "occurrence_label": common["label"], "generation": 1, "epoch": 1,
            "event_ordinal": ordinal, "attempt": 1, "task_identity": task["identity"], "task": task,
            "status": "Open", "durability_profile": "trusted-linux-local-process-loss-v1",
            "acknowledgement_contract": "complete_file_sync_then_directory_sync_then_live_handle",
            "runtime_ready": False, "dispatch_authorized": False, "invocation_authorized": False,
            "scientific_admission": False, "scientific_units_committed": 0, "primitive_words_consumed": 0,
            "numeric_candidates": 0, "public_release_authorized": False,
            "serial_context": {"schedule_identity": schedule["identity"], "unit_index": ctx["ordinal"],
                               "record_prefix": f"UNIT-{ctx['ordinal']:06}-", "predecessor": predecessor},
        }
        self.envelope(actual, "simlang/occurrence/begin/v1", expected,
                      "exact serial generator BEGIN source unit, shared registration and original predecessor")

    @staticmethod
    def source_counts(units):
        return {"studies": 1, "units": len(units), "registered_tasks": sum(len(u["registered"]) for u in units),
                "declaration_tasks": sum(len(u["declarations"]) for u in units), "generator_tasks": len(units),
                "consumer_tasks": sum(len(u["roster"]) for u in units),
                "deferred_evaluation_tasks": sum(len(u["evaluations"]) for u in units),
                "sampled_scalars": sum(u["generator_task"]["generator_parameters"]["count"] for u in units),
                "primitive_words": sum(u["generator_task"]["effect"]["descriptor"]["budget"] for u in units),
                "declared_method_invocations": sum(len(u["scenario"]["methods"]) for u in units),
                "role_outputs": sum(sum(t["kind"] == "output" for t in u["roster"]) for u in units),
                "scalar_and_interval_endpoint_comparisons": sum(
                    sum(2 if t["type"].get("base") == "Interval" or t["type"].get("domain") == "Interval"
                        else 1 for t in u["roster"] if t["kind"] == "output") for u in units)}

    def generator_cut(self, common, begin, candidate_bytes, eligibility, ordinal, prefix):
        snapshot = {"prepared_json": json.dumps(common["preparation"]),
                    "registration_json": json.dumps(common["registration"]), "begin_json": json.dumps(begin),
                    "candidate_json": candidate_bytes.decode(), "eligibility_json": json.dumps(eligibility)}
        request, cut, _ = generator.Harness.expected_objects(self, snapshot)
        payload = dict(request["descriptor"]["payload"], file=prefix + "CANDIDATE.json")
        rd = dict(request["descriptor"], payload=payload, expected_event_ordinal=ordinal)
        request = sealed("simlang/commitment/request/v1", rd)
        cd = cut["descriptor"]
        receipt = sealed("simlang/commitment/admitted-receipt/v1",
                         dict(cd["receipt"]["descriptor"], request_identity=request["identity"], payload=payload))
        event = sealed("simlang/commitment/event/v1",
                       dict(cd["event"]["descriptor"], event_ordinal=ordinal + 1,
                            request_identity=request["identity"], receipt_identity=receipt["identity"], payload=payload))
        cd.update(authoritative_record=prefix + "COMMIT.json", request=request, payload=payload,
                  receipt=receipt, event=event, event_ordinal=ordinal + 1, event_tip=event["identity"])
        cd["request_index"][0].update(request_identity=request["identity"], receipt_identity=receipt["identity"],
                                      event_identity=event["identity"])
        cd["accepted_index"][0].update(receipt_identity=receipt["identity"], event_identity=event["identity"])
        cd["applicability_index"][0]["receipt_identity"] = receipt["identity"]
        cd["attempt"]["request_identity"] = request["identity"]
        return request, sealed("simlang/commitment/cut/v1", cd)

    def consumer_begin(self, actual, ctx, task, parent, previous_tip, ordinal, inputs):
        expected = {
            "schema": "SimLang-Consumer-BEGIN-v1", "profile": consumer.PROFILE, "event": "BEGIN",
            "event_ordinal": ordinal, "predecessor": previous_tip,
            "registration_identity": ctx["registration"]["identity"],
            "root_identity": ctx["registration"]["descriptor"]["root_reservation"]["identity"],
            "parent_generator_commit": parent["identity"], "task_identity": task["task"]["identity"],
            "task": task, "attempt": 1, "inputs": inputs, "status": "Open", "primitive_words_authorized": 0,
            "scientific_admission": False, "attempt_unresolved": True,
        }
        self.envelope(actual, "simlang/consumer/begin/v1", expected,
                      "serial consumer BEGIN exact source, input grant, unit, ordinal and predecessor")
        for witness in inputs:
            self.envelope(witness, "simlang/consumer/input/v1")

    def consumer_cut(self, task, parent, begin, candidate, candidate_bytes, index, ordinal, prefix):
        request, cut = consumer.Harness.expected_request_cut(self, task, parent, begin, candidate,
                                                           candidate_bytes, index)
        descriptor = cut["descriptor"]
        descriptor["event_ordinal"] = ordinal
        descriptor["payload"]["file"] = prefix + f"CONSUMER-{index:06}-CANDIDATE.json"
        return request, sealed("simlang/consumer/commit/v1", descriptor)

    def step_evidence(self, actual, task_identity, unit, cursor, schedule, request, cut,
                      invocation_record, eligibility):
        require(set(actual) == {"request_json", "native_request_json", "task_identity", "unit_index",
                                "invocation_json", "eligibility_json", "commit_identity"},
                "complete immutable original serial step ledger entry")
        self.exact(loads(actual["request_json"]), {
            "schema": "SimLang-SerialStepRequest-v1", "schedule_identity": schedule["identity"],
            "cursor": cursor, "task_identity": task_identity}, "exact one-based source task selection at the shared schedule")
        self.exact(loads(actual["native_request_json"]), request, "exact retained original native commitment request")
        self.exact(loads(actual["invocation_json"]), invocation_record, "original scoped invocation retained in its original frame")
        self.exact(loads(actual["eligibility_json"]), eligibility, "original candidate eligibility retained in its original frame")
        require(actual["task_identity"] == task_identity and actual["unit_index"] == unit and
                actual["commit_identity"] == cut["identity"], "exact accepted native cut belongs to the selected original task")

    def frame_progress(self, ctx, begin, candidate, request, parent, rows, actual):
        n = ctx["generator_task"]["generator_parameters"]["count"]
        packet = candidate["descriptor"]["primitive_packet"]
        invocation_progress = {
            "schema": "SimLang-Invocation-Progress-v1", "phase": "GeneratorTaskCommitted",
            "attempt_unresolved": False, "progress_durable": False,
            "invocations_issued": 1, "invocations_started": 1, "primitive_words_consumed": 2 * n,
            "primitive_consumption_known": True, "primitive_words_may_have_been_consumed": True,
            "normal_transform_calls": n, "numeric_candidates_returned": 1,
            "verification_primitive_steps": 0, "verification_transform_calls": 0, "method_invocations": 0,
            "scientific_admissions": 1, "scientific_commits": 1, "reports": 0, "recovered_executions": 0,
            "invocation_identity": candidate["descriptor"]["invocation_identity"],
            "candidate_identity": candidate["identity"], "primitive_packet": packet, "hold_reason": None,
            "production_dispatch_authorized": False, "resume_authorized": False,
        }
        commitment_progress = generator.Harness.expected_progress(request, parent, True, 1, 0)
        accepted = sorted(rows, key=lambda row: row["task"]["task"]["descriptor"]["logical_node"])
        consumer_progress = {
            "schema": "SimLang-ConsumerProgress-v1", "profile": consumer.PROFILE, "state": "Idle",
            "begin_records": len(rows), "begin_records_meaning": "acknowledged_durable_begins",
            "acknowledged_committed_task_versions": len(rows), "unconfirmed_additional_transition": 0,
            "consumer_invocations": len(rows),
            "method_invocations": len({row["task"]["method_owner"] for row in rows if row["task"]["method_owner"] is not None}),
            "observation_invocations": sum(row["task"]["kind"] == "observation" for row in rows),
            "candidates_produced": len(rows), "committed_task_versions": len(rows),
            "scientific_admissions": len(rows), "scientific_commits": len(rows),
            "publication_unconfirmed": False, "attempt_unresolved": False, "exact_replays": 0, "resolution_calls": 0,
            "primitive_words_consumed": 0, "normal_transformations": 0, "scientific_units_completed": 0,
            "reports": 0, "recovered_executions": 0, "reason": None, "active_begin": None,
            "accepted_tasks": [{"task_identity": row["task"]["task"]["identity"],
                                "logical_node": row["task"]["task"]["descriptor"]["logical_node"],
                                "commit_identity": row["cut"]["identity"], "result": row["result"]} for row in accepted],
        }
        expected = {"serial_context": begin["descriptor"]["serial_context"],
                    "begin_ordinal": begin["descriptor"]["event_ordinal"],
                    "generator_task": ctx["generator_task"]["identity"], "begin_records": 1,
                    "invocation_progress": invocation_progress, "commitment_progress": commitment_progress,
                    "consumer_progress": consumer_progress}
        self.exact(actual, expected, "every retained original frame preserves exact actual generator and consumer work")
        return expected

    def inspect_output(self, name, output, source, root, label, frozen=None, account=True, source_bytes=None):
        require(set(output) == {"schema", "status", "completed_cut", "prepared_json", "registration_json",
                                "schedule_json", "audit_json", "reconciliation_json", "repeated_calls",
                                "expected_refusals_json", "discarded_returned_acknowledgement_steps", "qualification_only",
                                "production_dispatch_authorized", "scientific_units_completed", "reports", "resume_authorized"},
                "complete development-only serial evidence fields")
        require(output["schema"] == "SimLang-Native-SerialDriver-v1" and output["qualification_only"] is True,
                "development-only serial driver schema")
        require(output["production_dispatch_authorized"] is False and output["resume_authorized"] is False and
                output["scientific_units_completed"] == output["reports"] == 0,
                "serial producer work grants no scientific-unit completion, report or recovery")
        common = self.registration(output, source, root, label, account=account, source_bytes=source_bytes)
        store = common["store"]
        units = self.original_units(common)
        schedule_bytes = self.private_file(store / "SCHEDULE.json")
        require(output["schedule_json"].encode() == schedule_bytes, "exact original synchronized schedule bytes")
        schedule = loads(schedule_bytes)
        plan = self.schedule(common, units, schedule)
        audit = loads(output["audit_json"])
        steps = audit["steps"]
        require(isinstance(steps, list) and len(steps) <= len(plan["execution"]), "bounded accepted execution prefix")
        require([step["task_identity"] for step in steps] == plan["execution"][:len(steps)],
                "every actual task belongs to the exact canonical prefix of the original complete roster")
        expected_files = {"OWNER.json", "REGISTRATION.json", "SCHEDULE.json"}
        accepted, frames, unit_cuts, expected_frames, event_rows = {}, [], [], [], []
        work = {field: 0 for field in WORK_KEYS}
        ordinal, tip, cursor = 0, schedule["identity"], 0
        for ctx in units:
            if cursor == len(steps):
                break
            require(len(unit_cuts) + 1 == ctx["ordinal"], "a new unit cannot replace an incomplete original frame")
            prefix = f"UNIT-{ctx['ordinal']:06}-"
            generator_files = {stage: prefix + stage + ".json" for stage in ("BEGIN", "CANDIDATE", "COMMIT")}
            raw = {stage: self.private_file(store / filename) for stage, filename in generator_files.items()}
            begin, candidate, parent = (loads(raw[stage]) for stage in ("BEGIN", "CANDIDATE", "COMMIT"))
            self.generator_begin(begin, common, ctx, schedule, tip, ordinal + 1)
            eligibility = self.generator_candidate(name + "/" + prefix, common, ctx, begin, candidate, ordinal + 1, frozen)
            request, expected_parent = self.generator_cut(common, begin, raw["CANDIDATE"], eligibility, ordinal + 1, prefix)
            self.check_cut(parent, expected_parent)
            self.step_evidence(steps[cursor], ctx["generator_task"]["identity"], ctx["ordinal"], cursor + 1,
                               schedule, request, parent, candidate["descriptor"]["invocation"], eligibility)
            ctx["generator_candidate"] = candidate
            expected_files.update(generator_files.values())
            event_rows += [{"ordinal": ordinal + 1, "identity": begin["identity"], "predecessor": tip, "kind": "generator_BEGIN"},
                           {"ordinal": ordinal + 2, "identity": parent["descriptor"]["event_tip"],
                            "predecessor": begin["identity"], "kind": "generator_COMMIT"}]
            ordinal, tip, cursor = ordinal + 2, parent["descriptor"]["event_tip"], cursor + 1
            accepted[ctx["generator_task"]["identity"]] = {"cut": parent, "outcome": "Available", "bytes": raw["COMMIT"]}
            n = ctx["generator_task"]["generator_parameters"]["count"]
            work["generator_invocations"] += 1
            work["primitive_words_consumed"] += 2 * n
            work["normal_transformations"] += n
            work["sampled_scalars"] += n
            work["available_results_committed"] += 1
            rows, local_accepted = [], {}
            for index, task in enumerate(ctx["roster"], 1):
                if cursor == len(steps):
                    break
                files = {stage: prefix + f"CONSUMER-{index:06}-" + stage + ".json"
                         for stage in ("BEGIN", "CANDIDATE", "COMMIT")}
                raw_consumer = {stage: self.private_file(store / filename) for stage, filename in files.items()}
                cb, cc, cut = (loads(raw_consumer[stage]) for stage in ("BEGIN", "CANDIDATE", "COMMIT"))
                inputs = self.expected_inputs(ctx, task, parent, local_accepted)
                self.consumer_begin(cb, ctx, task, parent, tip, ordinal + 1, inputs)
                result = self.check_candidate(cc, ctx, task, parent, cb, inputs)
                crequest, expected_cut = self.consumer_cut(task, parent, cb, cc, raw_consumer["CANDIDATE"], index, ordinal + 2, prefix)
                self.envelope(cut, "simlang/consumer/commit/v1", expected_cut["descriptor"],
                              "exact serial consumer committed task, payload, predecessor and typed outcome")
                cinvocation = {"schema": "SimLang-ScopedConsumerInvocation-v1", "begin": cb, "task": task,
                               "inputs": inputs, "dispatch_authorized": True, "primitive_words_authorized": 0}
                celigibility = sealed("simlang/consumer/eligibility/v1", {
                    "schema": "SimLang-ConsumerEligibility-v1", "candidate_identity": cc["identity"],
                    "begin_identity": cb["identity"], "task_identity": task["task"]["identity"],
                    "eligible_at_this_cut": True, "scientific_admission": False})
                self.step_evidence(steps[cursor], task["task"]["identity"], ctx["ordinal"], cursor + 1,
                                   schedule, crequest, cut, cinvocation, celigibility)
                event_rows += [{"ordinal": ordinal + 1, "identity": cb["identity"], "predecessor": tip, "kind": "consumer_BEGIN"},
                               {"ordinal": ordinal + 2, "identity": cut["identity"], "predecessor": cb["identity"], "kind": "consumer_COMMIT"}]
                ordinal, tip, cursor = ordinal + 2, cut["identity"], cursor + 1
                row = {"task": task, "begin": cb, "inputs": inputs, "candidate": cc,
                       "request": crequest, "cut": cut, "result": result}
                rows.append(row)
                local_accepted[task["task"]["descriptor"]["logical_node"]] = row
                accepted[task["task"]["identity"]] = {"cut": cut, "outcome": result["status"], "bytes": raw_consumer["COMMIT"]}
                expected_files.update(files.values())
                work["consumer_invocations"] += 1
                work["observation_invocations"] += int(task["kind"] == "observation")
                work["role_outputs_committed"] += int(task["kind"] == "output")
                work["available_results_committed"] += int(result["status"] == "Available")
                work["unavailable_results_committed"] += int(result["status"] == "NumericalUnavailable")
            work["declared_method_invocations"] += len({row["task"]["method_owner"] for row in rows if row["task"]["method_owner"] is not None})
            require(len(audit["frames"]) > len(frames), "every actual unit retains its original frame progress")
            expected_frames.append(self.frame_progress(ctx, begin, candidate, request, parent, rows, audit["frames"][len(frames)]))
            reconciliation_path = store / (prefix + "RECONCILIATION.json")
            unit_cut = None
            if reconciliation_path.exists():
                require(len(rows) == len(ctx["roster"]), "unit reconciliation follows every original producer task")
                unit_cut = loads(self.private_file(reconciliation_path))
                expected_reconciliation = {
                    "schema": "SimLang-Serial-UnitReconciliation-v1", "profile": PROFILE,
                    "schedule_identity": schedule["identity"], "registration_identity": common["registration"]["identity"],
                    "unit_index": ctx["ordinal"], "scenario": ctx["scenario"]["identity"], "replicate": ctx["replicate"],
                    "event_ordinal": ordinal + 1, "predecessor": tip,
                    "status": "ProducerPhaseCompleteEvaluationDeferred", "tasks": self.task_rows(plan, accepted, ctx["ordinal"]),
                    "all_executable_unit_tasks_reconciled": True, "scientific_units_completed": 0,
                    "evaluation_tasks_completed": 0, "contributions": 0, "reports": 0, "resume_authorized": False,
                }
                self.envelope(unit_cut, "simlang/serial/unit-reconciliation/v1", expected_reconciliation,
                              "unit cut reconciles every original task and leaves evaluations explicitly deferred")
                event_rows.append({"ordinal": ordinal + 1, "identity": unit_cut["identity"], "predecessor": tip, "kind": "unit_reconciliation"})
                ordinal, tip = ordinal + 1, unit_cut["identity"]
                unit_cuts.append(unit_cut)
                work["unit_reconciliations"] += 1
                expected_files.add(reconciliation_path.name)
            frames.append({"context": ctx, "generator_begin": begin, "generator_request": request,
                           "parent": parent, "rows": rows, "reconciliation": unit_cut,
                           "primary": self.compare_frozen(ctx, rows, frozen)})
        require(cursor == len(steps) and len(audit["frames"]) == len(frames), "complete accepted prefix and retained frame inventory")
        counts = self.partition_counts(plan, accepted, len(unit_cuts))
        reconciliation = None
        final_path = store / "SERIAL-RECONCILIATION.json"
        if output["reconciliation_json"] is not None:
            require(len(accepted) == len(plan["execution"]) and len(unit_cuts) == len(units),
                    "final producer reconciliation requires the complete original roster")
            final_bytes = self.private_file(final_path)
            require(final_bytes == output["reconciliation_json"].encode(), "final reconciliation preserves exact original bytes")
            reconciliation = loads(final_bytes)
            expected_final = {
                "schema": "SimLang-Serial-Reconciliation-v1", "profile": PROFILE,
                "schedule_identity": schedule["identity"], "registration_identity": common["registration"]["identity"],
                "event_ordinal": ordinal + 1, "predecessor": tip,
                "status": "CompleteProducerRosterReconciledEvaluationDeferred",
                "unit_reconciliations": [cut["identity"] for cut in unit_cuts], "tasks": self.task_rows(plan, accepted),
                "counts": counts, "all_executable_tasks_reconciled": True,
                "scientific_units_completed": 0, "evaluation_tasks_completed": 0, "contributions": 0,
                "reports": 0, "resume_authorized": False,
            }
            self.envelope(reconciliation, "simlang/serial/reconciliation/v1", expected_final,
                          "complete original task partition preserves deferred evaluation and denies report completion")
            event_rows.append({"ordinal": ordinal + 1, "identity": reconciliation["identity"], "predecessor": tip, "kind": "serial_reconciliation"})
            ordinal, tip = ordinal + 1, reconciliation["identity"]
            work["serial_reconciliations"] = 1
            expected_files.add(final_path.name)
        require({path.name for path in store.iterdir()} == expected_files,
                "exact original serial files: no omitted frame, orphan, unrelated occurrence, pending write or duplicate")
        actual_bytes = len(self.private_file(root / "ROOT.json")) + sum(len(self.private_file(store / filename)) for filename in expected_files)
        require(actual_bytes <= plan["resources"]["history_byte_upper_bound"] and len(expected_files) + 1 <=
                plan["resources"]["retained_record_demand"], "actual complete retained files fit the admitted resource plan")
        require([row["ordinal"] for row in event_rows] == list(range(1, ordinal + 1)),
                "global append-only execution and reconciliation order has no gap or replacement")
        expected_predecessor = schedule["identity"]
        for event in event_rows:
            require(event["predecessor"] == expected_predecessor, "every global event has its exact original predecessor")
            expected_predecessor = event["identity"]
        require(expected_predecessor == tip, "global tip is the complete authenticated original prefix")
        for field in ("begin_records", "candidates_produced", "requests_prepared", "commit_events_published", "committed_task_versions"):
            work[field] = len(accepted)
        inspected = {"common": common, "units": units, "schedule": schedule, "plan": plan, "accepted": accepted,
                     "frames": frames, "unit_cuts": unit_cuts, "reconciliation": reconciliation,
                     "completed_serial": reconciliation is not None, "work": work, "audit": audit,
                     "expected_frames": expected_frames, "counts": counts, "actual_bytes": actual_bytes,
                     "ordinal": ordinal, "tip": tip, "event_rows": event_rows, "output": output}
        self.check_serial_audit(inspected)
        if account:
            require(not any(row["case"] == name for row in self.serial_work), "one physical-work row per original serial child")
            self.serial_work.append({"case": name, **work, "status": output["status"],
                                     "current_access_held": False, "registered_units": len(units),
                                     "registered_tasks": len(plan["roles"]), "final_event_ordinal": ordinal,
                                     "retained_history_bytes": actual_bytes})
            self.retained_records.append({"case": name, "registration_identity": common["registration"]["identity"],
                                          "schedule_identity": schedule["identity"], "event_tip": tip,
                                          "regular_records": len(expected_files) + 1, "bytes": actual_bytes,
                                          "all_original_files_verified": True, "events": event_rows})
        return inspected

    def check_serial_audit(self, inspected):
        output, audit, work = inspected["output"], inspected["audit"], inspected["work"]
        plan, accepted = inspected["plan"], inspected["accepted"]
        status_cuts = {
            "Registered": "schedule", "ExpectedRefusals": "schedule",
            "StoppedAfterTask": "task", "StoppedAfterUnit": "unit_reconciliation",
            "ProcessExitAfterTask": "task", "ProcessExitAfterUnit": "unit_reconciliation",
            "HoldingBeforeNextUnit": "unit_reconciliation", "HoldingBeforeReconciliation": "all_unit_reconciliations",
            "ProducerStudyReconciled": "serial_reconciliation",
        }
        require(output["status"] in status_cuts and output["completed_cut"] == status_cuts[output["status"]],
                "honest completed driver boundary")
        require((output["status"] == "ProducerStudyReconciled") == inspected["completed_serial"],
                "stopped or held producer prefixes never imply final reconciliation")
        if output["status"] in ("Registered", "ExpectedRefusals"):
            require(not accepted and not inspected["frames"] and inspected["ordinal"] == 0,
                    "registered-only boundary consumes no producer work")
        if output["status"] == "HoldingBeforeReconciliation":
            require(len(accepted) == len(plan["execution"]) and len(inspected["unit_cuts"]) == len(inspected["units"]),
                    "before-final hold retains every completed original producer frame")
        for call in output["repeated_calls"]:
            require(set(call) == {"kind", "request_json", "unit_index", "disposition_json"},
                    "actual repeated call records its exact selection and returned bytes")
            kind = call["kind"]
            if kind in ("step_replay", "resolve"):
                require(call["unit_index"] is None, "step replay/resolution has only its original opaque selection")
                request = loads(call["request_json"])
                require(set(request) == {"schema", "schedule_identity", "cursor", "task_identity"} and
                        request["schema"] == "SimLang-SerialStepRequest-v1" and
                        request["schedule_identity"] == inspected["schedule"]["identity"] and
                        isinstance(request["cursor"], int) and 1 <= request["cursor"] <= len(accepted) and
                        plan["execution"][request["cursor"] - 1] == request["task_identity"],
                        "late exact step call selects its original schedule, task and cursor")
                expected_bytes = accepted[request["task_identity"]]["bytes"]
                work["exact_replays" if kind == "step_replay" else "resolution_calls"] += 1
            elif kind == "unit_reconciliation":
                unit = call["unit_index"]
                require(call["request_json"] is None and isinstance(unit, int) and 1 <= unit <= len(inspected["unit_cuts"]),
                        "late unit reconciliation selects an original reconciled unit")
                expected_bytes = self.private_file(inspected["common"]["store"] / f"UNIT-{unit:06}-RECONCILIATION.json")
                work["completion_replays"] += 1
            elif kind == "final_reconciliation":
                require(call["request_json"] is None and call["unit_index"] is None and inspected["completed_serial"],
                        "late final reconciliation requires the original final cut")
                expected_bytes = self.private_file(inspected["common"]["store"] / "SERIAL-RECONCILIATION.json")
                work["completion_replays"] += 1
            else:
                raise AssertionError("unknown repeated serial call kind")
            require(call["disposition_json"].encode() == expected_bytes,
                    "historical exact call returns byte-identical original disposition after descendants")
        discarded = output["discarded_returned_acknowledgement_steps"]
        require(isinstance(discarded, list) and len(discarded) == len(set(discarded)) and
                all(type(cursor) is int and 1 <= cursor <= len(accepted) for cursor in discarded),
                "discarded actually returned acknowledgement names an original completed step")
        for cursor in discarded:
            require(all(any(call["kind"] == kind and call["request_json"] is not None and
                            loads(call["request_json"])["cursor"] == cursor for call in output["repeated_calls"])
                        for kind in ("step_replay", "resolve")),
                    "discarded returned acknowledgement is resolved by exact original replay and resolution")
        work["discarded_returned_acknowledgements"] = len(discarded)
        expected = {
            "schema": "SimLang-Serial-Audit-v1", "profile": PROFILE,
            "schedule_identity": inspected["schedule"]["identity"], "current_access_verified": True,
            "event_ordinal": inspected["ordinal"], "event_tip": inspected["tip"],
            "frames": inspected["expected_frames"], "steps": audit["steps"],
            "counts": inspected["counts"], "tasks": self.task_rows(plan, accepted),
            "unresolved_step_task": None, "unresolved_step_reason": None,
            "primitive_words_consumed": work["primitive_words_consumed"],
            "normal_transform_calls": work["normal_transformations"], "generator_invocations": work["generator_invocations"],
            "native_generator_committed_task_versions": work["generator_invocations"],
            "native_consumer_committed_task_versions": work["consumer_invocations"],
            "consumer_invocations": work["consumer_invocations"], "method_invocations": work["declared_method_invocations"],
            "consumer_primitive_words_consumed": 0, "consumer_normal_transformations": 0,
            "retained_history_bytes": inspected["actual_bytes"], "exact_step_replays": work["exact_replays"],
            "resolution_calls": work["resolution_calls"], "completion_replays": work["completion_replays"],
            "scientific_units_completed": 0, "reports": 0, "recovered_executions": 0, "resume_authorized": False,
        }
        self.exact(audit, expected, "complete live serial audit independently accounts for every original frame and task")
        counts = inspected["counts"]
        require(counts["registered_tasks"] == counts["verified_declarations"] + counts["committed_task_versions"] +
                counts["registered_pending_tasks"] + counts["unresolved_dispatch_tasks"] + counts["deferred_evaluation_tasks"],
                "full explicit task partition reconciles exactly to the original registered roster")
        refusals = [loads(value) for value in output["expected_refusals_json"]]
        require(bool(refusals) == (output["status"] == "ExpectedRefusals"), "only exercised typed refusals are exported")
        for error in refusals:
            require(error["code"] in ("SERIAL_TASK_SCOPE", "SERIAL_TASK_ORDER"), "exact refused unknown/nonproducer/future task gate")
            self.inspect_diagnostic(error, inspected)

    def inspect_diagnostic(self, error, inspected):
        require(set(error) == {"schema", "status", "stage", "code", "message", "store_accessed", "audit",
                               "native_diagnostic_json",
                               "primitive_words_consumed", "scientific_units_completed", "reports", "resume_authorized"},
                "complete retained serial diagnostic fields")
        require(error["schema"] == "SimLang-SerialDiagnostic-v1" and error["status"] == "Refused" and
                error["stage"] == "serial_study" and error["store_accessed"] is True and
                isinstance(error["code"], str) and error["code"] and isinstance(error["message"], str) and
                0 < len(error["message"].encode()) <= 8192, "typed bounded serial refusal preserves original scope")
        prior, now = inspected["audit"], error["audit"]
        native = loads(error["native_diagnostic_json"]) if error["native_diagnostic_json"] is not None else None
        if native is not None:
            require(native["status"] == "Refused" and native["code"] == error["code"] and
                    native["message"] == error["message"], "serial diagnostic preserves exact upstream refusal identity and reason")
            require(native.get("current_access_authorized", False) is False and
                    native.get("scientific_units_completed", 0) == native.get("scientific_units_committed", 0) ==
                    native.get("reports", 0) == 0, "retained native refusal grants no current or whole-unit authority")
            if "invocation_progress" in native and native["invocation_progress"] is not None:
                require(now["frames"], "native invocation diagnostic belongs to a retained current frame")
                self.exact(native["invocation_progress"], now["frames"][-1]["invocation_progress"],
                           "upstream diagnostic preserves exact current-frame invocation work")
            if "commitment_progress" in native and native["commitment_progress"] is not None:
                self.exact(native["commitment_progress"], now["frames"][-1]["commitment_progress"],
                           "upstream diagnostic preserves exact current-frame commitment work")
            if "consumer_progress" in native and native["consumer_progress"] is not None:
                self.exact(native["consumer_progress"], now["frames"][-1]["consumer_progress"],
                           "upstream diagnostic preserves exact current-frame consumer work")
        require(now["current_access_verified"] is False and error["resume_authorized"] is False and
                error["primitive_words_consumed"] == prior["primitive_words_consumed"] and
                error["scientific_units_completed"] == error["reports"] == 0,
                "refusal preserves actual work while withholding current authority")
        for field in ("schema", "profile", "schedule_identity", "event_ordinal", "event_tip", "steps", "counts",
                      "unresolved_step_task", "unresolved_step_reason", "native_generator_committed_task_versions",
                      "native_consumer_committed_task_versions",
                      "primitive_words_consumed", "normal_transform_calls", "generator_invocations", "consumer_invocations",
                      "method_invocations", "consumer_primitive_words_consumed", "consumer_normal_transformations",
                      "retained_history_bytes", "exact_step_replays", "resolution_calls", "completion_replays",
                      "scientific_units_completed", "reports", "recovered_executions", "resume_authorized"):
            self.exact(now[field], prior[field], "custody/refusal preserves complete old and current work: " + field)
        self.exact(now["tasks"], self.task_rows(inspected["plan"], inspected["accepted"], usable=False),
                   "held complete task partition preserves original outcomes and pending/deferred reasons")
        require(len(now["frames"]) == len(prior["frames"]), "no original frame disappears on refusal")
        for earlier, current in zip(prior["frames"], now["frames"]):
            for field in ("serial_context", "begin_ordinal", "generator_task", "begin_records"):
                self.exact(current[field], earlier[field], "refusal retains original frame identity: " + field)
            for section, fields in (
                    ("invocation_progress", ("invocations_issued", "invocations_started", "primitive_words_consumed",
                                             "normal_transform_calls", "numeric_candidates_returned", "scientific_admissions", "scientific_commits")),
                    ("commitment_progress", ("requests_prepared", "commit_calls", "resolution_calls", "publication_attempts",
                                             "payload_records_synced", "committed_task_versions", "resolved_attempts")),
                    ("consumer_progress", ("begin_records", "consumer_invocations", "method_invocations", "observation_invocations",
                                           "candidates_produced", "committed_task_versions", "scientific_admissions", "scientific_commits",
                                           "primitive_words_consumed", "normal_transformations", "accepted_tasks"))):
                for field in fields:
                    self.exact(current[section][field], earlier[section][field],
                               "refusal retains earlier and current frame physical/scientific work: " + section + "/" + field)

    def retain(self, name, argv, stdout, stderr, returncode, elapsed, before, root, extras=None):
        # Preserve actual raw work before any semantic assertion can fail. This is
        # an inventory count, not a substitute for the independent semantic pass.
        extras = dict(extras or {})
        record_counts = {"generator_begin_files": 0, "generator_candidate_files": 0,
                         "generator_commit_files": 0, "consumer_begin_files": 0,
                         "consumer_candidate_files": 0, "consumer_commit_files": 0,
                         "unit_reconciliation_files": 0, "serial_reconciliation_files": 0}
        for path in root.rglob("*.json"):
            name_parts = re.fullmatch(r"UNIT-[0-9]{6}-(?:(CONSUMER)-[0-9]{6}-)?(BEGIN|CANDIDATE|COMMIT|RECONCILIATION)\.json", path.name)
            if name_parts:
                kind, stage = name_parts.groups()
                field = "unit_reconciliation_files" if stage == "RECONCILIATION" else \
                    ("consumer_" if kind else "generator_") + stage.lower() + "_files"
                record_counts[field] += 1
            elif path.name == "SERIAL-RECONCILIATION.json":
                record_counts["serial_reconciliation_files"] += 1
        extras["raw_durable_record_counts_not_yet_semantically_verified"] = record_counts
        return invocation.Harness.retain(self, name, argv, stdout, stderr, returncode, elapsed, before, root, extras)

    def run(self, name, source, root, mode="run", steps=None, study=None, expected=0, code=None,
            unchanged=False, label=None, frozen=None):
        self.budget()
        label = label or name
        argv = [str(self.binary), mode, str(source), str(root), label]
        if study is not None:
            argv += ["--study", str(study)]
        if steps is not None:
            argv += ["--steps", str(steps)]
        before, start = inventory(root), time.monotonic()
        timeout = self.profile["resource_limits"]["child_timeout_seconds"]
        try:
            result = subprocess.run(argv, cwd=self.cwd, env=self.environment, capture_output=True,
                                    timeout=timeout, check=False)
        except subprocess.TimeoutExpired as error:
            self.retain(name, argv, error.stdout or b"", error.stderr or b"", None,
                        time.monotonic() - start, before, root,
                        {"timed_out": True, "timeout_seconds": timeout,
                         "termination": "subprocess.run terminated and waited; return code unavailable"})
            raise AssertionError(name + ": serial process timeout") from error
        record = self.retain(name, argv, result.stdout, result.stderr, result.returncode,
                             time.monotonic() - start, before, root)
        require(result.returncode == expected,
                f"{name}: expected exit {expected}, got {result.returncode}: {result.stderr.decode(errors='replace')}")
        inspected = None
        if expected != 2:
            require(result.stderr == b"", "normal or actual process-exit boundary has empty stderr")
            output = loads(result.stdout)
            inspected = self.inspect_output(name, output, source, root, label, frozen=frozen)
        else:
            require(result.stdout == b"", "early refusal does not emit successful study evidence")
            output = loads(result.stderr)
            if code is not None:
                require(output.get("code") == code,
                        f"{name}: expected refusal {code}, observed {output.get('code')}")
            if str(root) in self.registered_sources and unchanged:
                self.reopened_roots.add(str(root))
        if unchanged:
            require(before == record["root_inventory_after"], "refusal preserves the complete prior root inventory")
        self.cases.append({"name": name, "mode": mode, "returncode": expected,
                           "code": output.get("code"), "status": "PASS"})
        return output, inspected

    def semantic_mutation(self, name, original, domain, mutate, inspect):
        altered = copy.deepcopy(original)
        mutate(altered["descriptor"])
        altered = sealed(domain, altered["descriptor"])
        path = self.output / "mutations" / (name + ".json")
        write_json(path, altered)
        try:
            inspect(altered)
        except AssertionError as error:
            require("independent serial identity" not in str(error),
                    "rehashing control is refused by semantics, not its correctly recomputed outer identity")
            self.mutations.append({"case": name, "status": "REFUSED", "reason": str(error),
                                   "hashes_recomputed": True, "native_execution": False,
                                   "evidence_sha256": sha(path)})
        else:
            raise AssertionError("rehashed semantic mutation accepted: " + name)

    def hold_corruption(self, name, source, root, mode, target, steps=None, replace=False):
        self.budget()
        argv = [str(self.binary), mode, str(source), str(root), name]
        if steps is not None:
            argv += ["--steps", str(steps)]
        before, start = inventory(root), time.monotonic()
        child = subprocess.Popen(argv, cwd=self.cwd, env=self.environment, stdin=subprocess.PIPE,
                                 stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        first, stdout, stderr, extras = b"", b"", b"", {}
        try:
            first = invocation.Harness.first_line(self, child)
            output = loads(first)
            inspected = self.inspect_output(name, output, source, root, name)
            extras["root_inventory_at_completed_boundary"] = inventory(root)
            paths = list(root.rglob(target))
            require(len(paths) == 1, "one original retained record selected for live control")
            path = paths[0]
            original = path.read_bytes()
            (self.output / "processes" / (name + ".before.json")).write_bytes(original)
            original_stamp = stamp(path)
            if replace:
                replacement = path.with_suffix(".replacement")
                replacement.write_bytes(original)
                replacement.chmod(0o600)
                replacement.replace(path)
                require(stamp(path) != original_stamp, "replacement control actually changes original inode custody")
            else:
                path.write_bytes(original + b" ")
            extras["deliberate_live_mutation"] = {
                "path": str(path), "before_sha256": sha_bytes(original), "after_sha256": sha(path),
                "before_identity": original_stamp, "after_identity": stamp(path),
                "mutation": "replace with identical bytes in another inode" if replace else "append one whitespace byte",
            }
            changed_inventory = inventory(root)
            stdout, stderr = child.communicate(input=b"\n", timeout=self.profile["resource_limits"]["child_timeout_seconds"])
            extras["changed_inventory_preserved_without_new_dispatch"] = inventory(root) == changed_inventory
            extras["changed_evidence_preserved"] = path.read_bytes() == (original if replace else original + b" ")
        except Exception as error:
            child.kill()
            tail, errors = child.communicate()
            stdout += tail
            stderr += errors
            extras.update(aborted=True, abort_reason=str(error))
            self.retain(name, argv, first + stdout, stderr, child.returncode,
                        time.monotonic() - start, before, root, extras)
            raise
        self.retain(name, argv, first + stdout, stderr, child.returncode,
                    time.monotonic() - start, before, root, extras)
        require(child.returncode == 2 and stdout == b"" and extras["changed_evidence_preserved"] and
                extras["changed_inventory_preserved_without_new_dispatch"],
                "live custody failure preserves all completed frames and permits no new task or reconciliation")
        error = loads(stderr)
        self.inspect_diagnostic(error, inspected)
        row = next(row for row in self.serial_work if row["case"] == name)
        row.update(current_access_held=True, refusal_code=error["code"])
        self.cases.append({"name": name, "mode": mode, "returncode": 2, "code": error["code"], "status": "PASS"})

    def descriptor_limit_control(self, source):
        """Exercise a real reachable OS descriptor limit before reserving a store."""
        self.budget()
        name = "retained_descriptor_capacity_refusal"
        root = self.root(name)
        argv = [str(self.binary), "register", str(source), str(root), name]
        before, start = inventory(root), time.monotonic()
        soft, hard = resource.getrlimit(resource.RLIMIT_NOFILE)
        limited = min(64, hard) if hard != resource.RLIM_INFINITY else 64

        def constrain():
            resource.setrlimit(resource.RLIMIT_NOFILE, (limited, hard))

        result = subprocess.run(argv, cwd=self.cwd, env=self.environment, capture_output=True,
                                timeout=self.profile["resource_limits"]["child_timeout_seconds"], preexec_fn=constrain)
        record = self.retain(name, argv, result.stdout, result.stderr, result.returncode,
                             time.monotonic() - start, before, root,
                             {"child_rlimit_nofile_soft": limited, "parent_soft_limit_unchanged":
                              resource.getrlimit(resource.RLIMIT_NOFILE)[0] == soft})
        require(result.returncode == 2 and result.stdout == b"" and record["root_inventory_after"] == before,
                "insufficient actual descriptor capacity refuses complete study before store mutation")
        error = loads(result.stderr)
        require(error["code"] == "SERIAL_DESCRIPTOR_LIMIT", "descriptor admission reaches the typed serial resource gate")
        self.cases.append({"name": name, "mode": "register", "returncode": 2,
                           "code": error["code"], "status": "PASS"})

    def immutable_source_control(self, source_text, baseline):
        self.budget()
        name = "source_path_edit_preserves_original_binding"
        source = self.source(name, source_text)
        original = source.read_bytes()
        root = self.root(name)
        argv = [str(self.binary), "hold-before-next-unit", str(source), str(root), name, "--steps", "2"]
        before, start = inventory(root), time.monotonic()
        child = subprocess.Popen(argv, cwd=self.cwd, env=self.environment, stdin=subprocess.PIPE,
                                 stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        first, stdout, stderr, extras = b"", b"", b"", {}
        try:
            first = invocation.Harness.first_line(self, child)
            prefix_output = loads(first)
            prefix = self.inspect_output(name, prefix_output, source, root, name, account=False)
            require(len(prefix["unit_cuts"]) == 2, "source mutation occurs after two complete original producer frames")
            changed = original.replace(b"m = mean(X)", b"m = mean(X) + 100", 1)
            require(changed != original, "source isolation control changes actual declared arithmetic")
            before_path = self.output / "processes" / (name + ".source-before.sl")
            after_path = self.output / "processes" / (name + ".source-after.sl")
            before_path.write_bytes(original)
            source.write_bytes(changed)
            after_path.write_bytes(changed)
            extras.update(root_inventory_at_completed_boundary=inventory(root),
                          source_mutation={"path": str(source), "before_sha256": sha_bytes(original),
                                           "after_sha256": sha_bytes(changed), "boundary_event_ordinal": prefix["ordinal"],
                                           "boundary_event_tip": prefix["tip"], "completed_units": 2},
                          boundary_work=prefix["work"])
            stdout, stderr = child.communicate(input=b"\n", timeout=self.profile["resource_limits"]["child_timeout_seconds"])
        except Exception as error:
            child.kill()
            tail, errors = child.communicate()
            stdout += tail
            stderr += errors
            extras.update(aborted=True, abort_reason=str(error))
            self.retain(name, argv, first + stdout, stderr, child.returncode, time.monotonic() - start, before, root, extras)
            raise
        self.retain(name, argv, first + stdout, stderr, child.returncode, time.monotonic() - start, before, root, extras)
        require(child.returncode == 0 and stderr == b"" and source.read_bytes() == changed,
                "original live occurrence completes under its immutable retained source after external path edit")
        final_output = loads(stdout)
        for field in ("prepared_json", "registration_json", "schedule_json"):
            require(final_output[field] == prefix_output[field], "external path edit cannot replace original bound source or schedule")
        final = self.inspect_output(name, final_output, source, root, name, source_bytes=original)
        require(final["completed_serial"] and len(final["frames"]) == len(baseline["frames"]),
                "complete original source scope survives a changed external pathname")
        for expected, actual in zip(baseline["frames"], final["frames"]):
            self.exact(actual["context"]["generator_candidate"]["descriptor"]["primitive_packet"]["descriptor"]["numerators"],
                       expected["context"]["generator_candidate"]["descriptor"]["primitive_packet"]["descriptor"]["numerators"],
                       "source isolation preserves every original primitive assignment and word")
            a = [row["result"] for row in actual["rows"] if row["task"]["kind"] == "output"]
            b = [row["result"] for row in expected["rows"] if row["task"]["kind"] == "output"]
            self.exact(a, b, "original source arithmetic, not changed-path arithmetic, governs all later outputs")
        self.cases.append({"name": name, "mode": "hold-before-next-unit", "returncode": 0, "status": "PASS",
                           "original_source_isolation": True, "source_path_changed_after_completed_units": 2})

    def primary_and_source_controls(self):
        mean = self.repo / "native/examples/SampleMeanDemo.sl"
        normal = self.repo / "native/examples/NormalLocationAndVariance.sl"
        reference = {row["id"]: row for row in self.reference["fixtures"]}
        baseline = None
        primary_counts = {field: 0 for field in self.profile["primary_counts"]}
        for fixture, source in (("sample_mean", mean), ("normal_location_variance", normal)):
            require(sha(source) == reference[fixture]["source_sha256"], "unchanged source-matched R primary corpus")
            _, inspected = self.run(fixture + "_complete_study", source, self.root(fixture + "_complete_study"),
                                    frozen=fixture)
            require(inspected["completed_serial"] and len(inspected["frames"]) == len(inspected["units"]),
                    "primary is one complete retained producer study, not unrelated selected-unit invocations")
            counts = self.source_counts(inspected["units"])
            for field in primary_counts:
                primary_counts[field] += counts[field]
            self.primary_studies.append({"fixture": fixture, "source_sha256": sha(source),
                                         "registration_identity": inspected["common"]["registration"]["identity"],
                                         "schedule_identity": inspected["schedule"]["identity"],
                                         "counts": counts,
                                         "unit_comparisons": [frame["primary"] for frame in inspected["frames"]]})
            if fixture == "sample_mean":
                baseline = inspected
        self.exact(primary_counts, self.profile["primary_counts"], "complete independently reconstructed primary corpus counts")
        require(self.frozen_sample_checks == primary_counts["sampled_scalars"] and
                len(self.output_comparisons) == primary_counts["scalar_and_interval_endpoint_comparisons"],
                "every original primary sample and role scalar/endpoint has an unchanged-gate R comparison")

        def outputs(inspected):
            return {(frame["context"]["ordinal"], row["task"]["name"]): row["result"]
                    for frame in inspected["frames"] for row in frame["rows"] if row["task"]["kind"] == "output"}

        def samples(inspected):
            return {frame["context"]["ordinal"]:
                    frame["context"]["generator_candidate"]["descriptor"]["outputs"][0]["descriptor"]["value_bits"]
                    for frame in inspected["frames"]}

        source_text = mean.read_text()
        original_outputs, original_samples = outputs(baseline), samples(baseline)
        variants = {
            "renamed_generic_method": source_text.replace("SampleMean {", "ArithmeticEstimator {")
                .replace("= SampleMean(", "= ArithmeticEstimator("),
            "changed_generic_body": source_text.replace("m = mean(X)", "m = mean(X) + 1", 1),
            "literal_generic_input": source_text.replace("n = context.n", "n = 4"),
        }
        for name, text in variants.items():
            source = self.source(name, text)
            _, result = self.run(name, source, self.root(name))
            require(result["completed_serial"] and samples(result) == original_samples,
                    "changed method declaration keeps every original assigned sample")
            values = outputs(result)
            require(set(values) == set(original_outputs), "changed-source control keeps the exact role-output scope")
            for key_value, value in values.items():
                original = original_outputs[key_value]["value"]["bits"]
                expected = bits(number(original) + 1) if name == "changed_generic_body" else original
                require(value["status"] == "Available" and value["value"]["bits"] == expected,
                        "generic checked source body, name and literal binding govern every unit output")

        constant_text = source_text.replace("    input n : ℕ₊\n    input X : ℝ(n)\n", "")
        constant_text = constant_text.replace("    m = mean(X)\n", "")
        constant_text = constant_text.replace("output estimate : Estimate(T) = m", "output estimate : Estimate(T) = 0")
        constant_text = constant_text.replace("        n = context.n,\n        X = observed.X,\n", "")
        constant = self.source("constant_no_input_method", constant_text)
        _, result = self.run("constant_no_input_method", constant, self.root("constant_no_input_method"))
        require(result["completed_serial"] and len(result["frames"]) == 4 and
                all(len(frame["rows"]) == 2 for frame in result["frames"]) and
                all(value["status"] == "Available" and value["value"]["bits"] == bits(0)
                    for value in outputs(result).values()),
                "no-input source method produces zero without introducing target-truth numeric operands")

        sibling_text = source_text.replace("m = mean(X)", "m = mean(X)\n    d = m - m\n    se = sqrt(1 / (d^2))")
        sibling_text = sibling_text.replace("output estimate : Estimate(T) = m",
            "output estimate : Estimate(T) = m\n    output standard_error : StandardError(T) = se")
        sibling = self.source("unavailable_independent_sibling", sibling_text)
        _, result = self.run("unavailable_independent_sibling", sibling, self.root("unavailable_independent_sibling"))
        require(result["completed_serial"] and samples(result) == original_samples,
                "typed numerical unavailability allows all unrelated unit work to continue")
        for (unit, name), value in outputs(result).items():
            if name == "estimate":
                require(value["status"] == "Available" and value["value"]["bits"] ==
                        original_outputs[(unit, "estimate")]["value"]["bits"],
                        "available estimate sibling survives unavailable standard error")
            else:
                require(name == "standard_error" and value["status"] == "NumericalUnavailable" and
                        value["code"] == "ZERO_DIVISOR", "numerical unavailability retains its exact source reason")
        self.unavailable_control = result

        associated_text = source_text.replace("m = mean(X)", "m = mean(X)\n    d = m - m")
        associated_text = associated_text.replace("output estimate : Estimate(T) = m",
            "output estimate : Estimate(T) = m / d\n    output standard_error : StandardError(T) = sqrt(1)")
        associated = self.source("unavailable_same_fit_estimate", associated_text)
        _, result = self.run("unavailable_same_fit_estimate", associated, self.root("unavailable_same_fit_estimate"))
        require(result["completed_serial"] and all(value["status"] == "NumericalUnavailable" and
                value["code"] == "ZERO_DIVISOR" for value in outputs(result).values()),
                "standard error cannot erase the unavailable estimate of its own distinguished fit")
        return mean, normal, baseline, primary_counts

    def semantic_controls(self, inspected):
        common, units, schedule, plan = (inspected[field] for field in ("common", "units", "schedule", "plan"))
        mutations = {
            "schedule_missing_original_unit": lambda d: d["units"].pop(),
            "schedule_duplicate_original_unit": lambda d: d["units"].__setitem__(1, copy.deepcopy(d["units"][0])),
            "schedule_reordered_original_units": lambda d: d["units"].reverse(),
            "schedule_wrong_original_task": lambda d: d["execution_order"].__setitem__(0, d["execution_order"][-1]),
            "schedule_omitted_evaluation_role": lambda d: d["task_roles"].__setitem__(
                next(i for i, row in enumerate(d["task_roles"]) if row["role"] == "Evaluation"),
                copy.deepcopy(next(row for row in d["task_roles"] if row["role"] == "Declaration"))),
            "schedule_wrong_registration": lambda d: d.__setitem__("registration_identity", "0" * 64),
            "schedule_unbounded_retention": lambda d: d["resource_plan"].__setitem__("retained_record_demand", 1),
            "schedule_wrong_predecessor": lambda d: d.__setitem__("predecessor", "0" * 64),
            "schedule_multiple_active_attempts": lambda d: d.__setitem__("one_active_attempt", False),
        }
        for name, mutate in mutations.items():
            self.semantic_mutation(name, schedule, "simlang/serial/schedule/v1", mutate,
                                   lambda altered: self.schedule(common, units, altered))

        def altered_task_unit(d):
            task = d["tasks"][0]
            task["descriptor"]["replicate"] += 1
            task["identity"] = sha_bytes(canonical_bytes("simlang/occurrence/task/v1", task["descriptor"]))

        for name, mutate in {
                "registered_roster_truncated": lambda d: d["tasks"].pop(),
                "registered_wrong_original_source": lambda d: d.__setitem__("source", "0" * 64),
                "registered_rehashed_wrong_unit": altered_task_unit}.items():
            self.semantic_mutation(name, common["preparation"], "simlang/occurrence/preparation/v1", mutate,
                lambda altered: self.begin_inspector.preparation(altered, common["source"].read_bytes(),
                                                                str(common["source"]), common["label"]))
        first, later = inspected["frames"][:2]
        for name, mutate in {
                "generator_wrong_original_unit": lambda d: d.update(task_identity=later["context"]["generator_task"]["identity"],
                                                                      task=later["context"]["generator_task"]),
                "generator_wrong_shared_registration": lambda d: d.__setitem__("registration_identity", "0" * 64),
                "generator_wrong_global_ordinal": lambda d: d.__setitem__("event_ordinal", 2),
                "generator_wrong_schedule": lambda d: d["serial_context"].__setitem__("schedule_identity", "0" * 64)}.items():
            self.semantic_mutation(name, first["generator_begin"], "simlang/occurrence/begin/v1", mutate,
                lambda altered: self.generator_begin(altered, common, first["context"], schedule, schedule["identity"], 1))
        self.semantic_mutation("later_generator_skips_unit_reconciliation", later["generator_begin"],
            "simlang/occurrence/begin/v1", lambda d: d["serial_context"].__setitem__("predecessor", first["parent"]["identity"]),
            lambda altered: self.generator_begin(altered, common, later["context"], schedule,
                first["reconciliation"]["identity"], first["reconciliation"]["descriptor"]["event_ordinal"] + 1))
        row = first["rows"][0]
        for name, mutate in {
                "consumer_wrong_parent_unit": lambda d: d.__setitem__("parent_generator_commit", later["parent"]["identity"]),
                "consumer_wrong_global_predecessor": lambda d: d.__setitem__("predecessor", first["parent"]["identity"]),
                "consumer_wrong_attempt": lambda d: d.__setitem__("attempt", 2)}.items():
            self.semantic_mutation(name, row["begin"], "simlang/consumer/begin/v1", mutate,
                lambda altered: self.consumer_begin(altered, first["context"], row["task"], first["parent"],
                                                     first["parent"]["descriptor"]["event_tip"], 3, row["inputs"]))

        def wrong_input(d):
            witness = d["inputs"][0]["descriptor"]
            witness["value"]["value"]["value_bits"][0] = bits(123)
            d["inputs"][0] = sealed("simlang/consumer/input/v1", witness)

        self.semantic_mutation("consumer_rehashed_wrong_source_operand", row["candidate"],
            "simlang/consumer/candidate/v1", wrong_input,
            lambda altered: self.check_candidate(altered, first["context"], row["task"], first["parent"], row["begin"], row["inputs"]))
        for name, mutate in {
                "consumer_changed_committed_task_version": lambda d: d.__setitem__("task_version", "r2"),
                "consumer_changed_payload_locator": lambda d: d["payload"].__setitem__("file", "UNIT-000002-CONSUMER-000001-CANDIDATE.json"),
                "consumer_fabricated_whole_unit_completion": lambda d: d.__setitem__("scientific_units_completed", 1),
                "consumer_fabricated_current_authority": lambda d: d.__setitem__("current_applicability_authority", True)}.items():
            self.semantic_mutation(name, row["cut"], "simlang/consumer/commit/v1", mutate,
                lambda altered: self.envelope(altered, "simlang/consumer/commit/v1", row["cut"]["descriptor"],
                                               "exact original committed consumer semantics"))
        final = inspected["reconciliation"]
        for name, mutate in {
                "reconciliation_omitted_original_task": lambda d: d["tasks"].pop(),
                "reconciliation_wrong_deferred_reason": lambda d: next(row for row in d["tasks"] if row["role"] == "Evaluation").__setitem__("reason", "NotExecuted"),
                "reconciliation_false_evaluation_completion": lambda d: d.__setitem__("evaluation_tasks_completed", 1),
                "reconciliation_false_scientific_completion": lambda d: d.__setitem__("scientific_units_completed", len(units)),
                "reconciliation_wrong_unit_cut": lambda d: d["unit_reconciliations"].__setitem__(0, d["unit_reconciliations"][-1]),
                "reconciliation_false_recovery": lambda d: d.__setitem__("resume_authorized", True)}.items():
            self.semantic_mutation(name, final, "simlang/serial/reconciliation/v1", mutate,
                lambda altered: self.envelope(altered, "simlang/serial/reconciliation/v1", final["descriptor"],
                                               "exact complete original task reconciliation semantics"))
        unavailable = self.unavailable_control["reconciliation"]
        for name, mutate in {
                "reconciliation_unavailability_erased": lambda d: next(row for row in d["tasks"] if row["outcome"] == "NumericalUnavailable").update(outcome="Available", reason=None, current_usability="RequiresExactLiveConsumerGrant"),
                "reconciliation_unavailability_reason_changed": lambda d: next(row for row in d["tasks"] if row["outcome"] == "NumericalUnavailable")["reason"].__setitem__("code", "OTHER_FAILURE")}.items():
            self.semantic_mutation(name, unavailable, "simlang/serial/reconciliation/v1", mutate,
                lambda altered: self.envelope(altered, "simlang/serial/reconciliation/v1", unavailable["descriptor"],
                                               "exact complete original typed unavailability and reason"))

    def execute(self):
        mean, normal, baseline, primary_counts = self.primary_and_source_controls()
        self.run("registration_without_dispatch", mean, self.root("registration_without_dispatch"), mode="register")
        for steps in (1, 7, 24):
            name = f"stop_after_task_{steps}"
            _, inspected = self.run(name, mean, self.root(name), mode="stop-after-task", steps=steps)
            require(inspected["work"]["committed_task_versions"] == steps and not inspected["completed_serial"],
                    "explicit task stop preserves the complete requested original prefix")
        for steps in (2, 4):
            name = f"stop_after_unit_{steps}"
            _, inspected = self.run(name, mean, self.root(name), mode="stop-after-unit", steps=steps)
            require(inspected["work"]["unit_reconciliations"] == steps and
                    inspected["work"]["committed_task_versions"] == 6 * steps and not inspected["completed_serial"],
                    "explicit unit stop retains every completed task and does not finalize even a full producer prefix")
        for mode, steps, exit_code in (("exit-after-task", 7, 72), ("exit-after-unit", 2, 73)):
            name = mode.replace("-", "_")
            output, inspected = self.run(name, mean, self.root(name), mode=mode, steps=steps, expected=exit_code)
            require(output["status"] == ("ProcessExitAfterTask" if exit_code == 72 else "ProcessExitAfterUnit") and
                    inspected["work"]["primitive_words_consumed"] > 0 and not inspected["completed_serial"],
                    "actual process exit retains positive completed work without claiming recovery")
        _, replay = self.run("exact_replay_after_later_frames", mean, self.root("exact_replay_after_later_frames"), mode="replay")
        require(replay["work"]["generator_invocations"] == 4 and replay["work"]["consumer_invocations"] == 20 and
                replay["work"]["exact_replays"] == replay["work"]["resolution_calls"] == 2 and
                replay["work"]["completion_replays"] == 2 and replay["work"]["discarded_returned_acknowledgements"] == 2,
                "late exact replay and resolution retain original bytes and execute no additional scientific work")

        for mode, expected_codes in (("unknown-task", ["SERIAL_TASK_SCOPE"]),
                                      ("wrong-scope-task", ["SERIAL_TASK_SCOPE"]),
                                      ("out-of-order", ["SERIAL_TASK_ORDER"]),
                                      ("refuse-task", ["SERIAL_TASK_SCOPE", "SERIAL_TASK_SCOPE", "SERIAL_TASK_ORDER"])):
            name = mode.replace("-", "_")
            output, inspected = self.run(name, mean, self.root(name), mode=mode)
            require([loads(value)["code"] for value in output["expected_refusals_json"]] == expected_codes and
                    inspected["work"]["committed_task_versions"] == inspected["work"]["primitive_words_consumed"] == 0,
                    "invalid original task selection refuses before every BEGIN and primitive")
        for mode in ("refuse-workers", "refuse-backend"):
            name = mode.replace("-", "_")
            self.run(name, mean, self.root(name), mode=mode, expected=2, code="OCCURRENCE_OPTIONS", unchanged=True)
        too_many_units = self.source("seventeen_original_units", mean.read_text().replace("replicates = 4", "replicates = 17"))
        self.run("registered_unit_limit", too_many_units, self.root("registered_unit_limit"),
                 expected=2, code="SERIAL_UNIT_LIMIT", unchanged=True)
        too_many_tasks = self.source("three_hundred_twenty_producers", normal.read_text().replace("replicates = 4", "replicates = 8"))
        self.run("registered_producer_task_limit", too_many_tasks, self.root("registered_producer_task_limit"),
                 expected=2, code="SERIAL_TASK_LIMIT", unchanged=True)
        self.descriptor_limit_control(mean)
        for mode, steps in (("stop-after-task", 25), ("stop-after-unit", 5)):
            name = mode.replace("-", "_") + "_outside_roster"
            self.run(name, mean, self.root(name), mode=mode, steps=steps, expected=2,
                     code="DRIVER_STOP_RANGE", unchanged=True)
        invalid = self.source("invalid_source", "study {\n")
        self.run("invalid_source", invalid, self.root("invalid_source"), expected=2, unchanged=True)
        self.run("missing_source", self.output / "sources/missing.sl", self.root("missing_source"),
                 expected=2, code="SOURCE_IO", unchanged=True)
        self.run("unsupported_import_mode", mean, self.root("unsupported_import_mode"),
                 mode="import-serial", expected=2, code="USAGE", unchanged=True)
        self.run("zero_boundary", mean, self.root("zero_boundary"), mode="stop-after-task", steps=0,
                 expected=2, code="USAGE", unchanged=True)

        self.immutable_source_control(mean.read_text(), baseline)
        controls = (
            ("changed_original_schedule_after_two_units", "hold-before-next-unit", "SCHEDULE.json", False),
            ("changed_shared_registration_after_two_units", "hold-before-next-unit", "REGISTRATION.json", False),
            ("changed_early_generator_after_two_units", "hold-before-next-unit", "UNIT-000001-COMMIT.json", False),
            ("changed_early_consumer_after_two_units", "hold-before-next-unit", "UNIT-000001-CONSUMER-000001-CANDIDATE.json", False),
            ("changed_early_reconciliation_after_two_units", "hold-before-next-unit", "UNIT-000001-RECONCILIATION.json", False),
            ("replaced_original_generator_begin_after_two_units", "hold-before-next-unit", "UNIT-000001-BEGIN.json", True),
            ("replaced_original_consumer_cut_after_two_units", "hold-before-next-unit", "UNIT-000001-CONSUMER-000001-COMMIT.json", True),
            ("changed_current_generator_after_two_units", "hold-before-next-unit", "UNIT-000002-CANDIDATE.json", False),
            ("changed_early_payload_at_complete_prefix", "hold-before-reconciliation", "UNIT-000001-CANDIDATE.json", False),
        )
        for name, mode, target, replace in controls:
            self.hold_corruption(name, mean, self.root(name), mode, target,
                                 steps=2 if mode == "hold-before-next-unit" else None, replace=replace)
        for root, (source, label) in sorted(self.registered_sources.items()):
            self.run(label + "_reopen", source, Path(root), expected=2, code="OCCURRENCE_STORE_EXISTS", unchanged=True, label=label)
        require(self.reopened_roots == self.accounted_roots,
                "every complete, stopped, exited, held and registered-only original occurrence refuses fresh-process reopening")
        self.semantic_controls(baseline)
        totals = {field: sum(row[field] for row in self.serial_work) for field in WORK_KEYS}
        require(totals["consumer_primitive_words"] == totals["consumer_normal_transformations"] ==
                totals["evaluation_invocations"] == totals["scientific_units_completed"] == totals["reports"] == totals["recovered_executions"] == 0,
                "all physical control work preserves deferred and ungranted scientific scope")
        require(inventory(self.cwd) == self.sentinels, "source production-store sentinels remain unchanged")
        for path in self.output.rglob("*"):
            require(not path.is_symlink() and (path.is_file() or path.is_dir()), "publishable evidence is regular files and directories only")
            if path.is_file():
                require(path.stat().st_size <= self.profile["resource_limits"]["retained_regular_file_bytes"], "bounded retained qualification evidence")
        report = {
            "schema": "SimLang-M1-SerialStudy-IndependentVerification-v1", "status": "PASS",
            "binary_sha256": sha(self.binary), "qualification_profile_sha256": sha(HERE / "qualification_profile.json"),
            "verifier_sha256": sha(HERE / "verify_serial_study.py"),
            "frozen_r_reference_sha256": sha(self.reference_path), "frozen_r_compared": True,
            "native_processes": len(self.processes), "native_cases": len(self.cases), "cases": self.cases,
            "primary_counts": primary_counts, "primary_studies": self.primary_studies,
            "all_serial_work": totals, "serial_case_work": self.serial_work, "store_case_work": self.store_work,
            "independent_occurrence_identity_checks": self.begin_inspector.identities,
            "independent_serial_identity_checks": self.serial_identities,
            "independent_generator_commitment_identity_checks": self.commitment_identity_checks,
            "independent_consumer_identity_checks": self.consumer_identity_checks,
            "independent_primitive_word_checks": self.packet_word_checks,
            "independent_sample_checks": self.sample_checks, "frozen_R_sample_comparisons": self.frozen_sample_checks,
            "frozen_R_output_comparisons": len(self.output_comparisons), "output_comparisons": self.output_comparisons,
            "source_crosswalk": self.source_crosswalk, "maximum_sample_absolute_error": self.maximum_sample_error,
            "maximum_output_absolute_errors": self.maximum_output_errors, "semantic_mutation_controls": self.mutations,
            "retained_record_checks": self.retained_records,
            "registered_stores_checked_for_reopen_refusal": len(self.reopened_roots),
            "source_production_store_sentinels_unchanged": True, "isolated_PATH_without_host_runtimes": True,
            "publishable_evidence_regular_files_only": True,
            "process_exit_boundaries": self.profile["fault_claim"]["actual_process_exit_cuts"],
            "native_internal_fault_work_included_in_driver_totals": False,
            "host_power_loss_qualified": False, "reopen_or_recovery_qualified": False,
            "scientific_units_completed": 0, "reports": 0,
            "candidate_children_peak_rss_kib": resource.getrusage(resource.RUSAGE_CHILDREN).ru_maxrss,
            "elapsed_seconds": time.monotonic() - self.started,
        }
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
    repo, binary, reference, output = (path.resolve() for path in (args.repo, args.binary, args.r_reference, args.output))
    require(not output.is_relative_to(repo), "qualification evidence is retained outside the source tree")
    output.mkdir(mode=0o700, parents=True, exist_ok=True)
    require(not any(output.iterdir()), "fresh evidence directory preserves every earlier attempt")
    (output / "verifier_source.py").write_bytes((HERE / "verify_serial_study.py").read_bytes())
    (output / "qualification_profile.json").write_bytes((HERE / "qualification_profile.json").read_bytes())
    harness = None
    try:
        harness = Harness(repo, binary, reference, output, expected_version=args.native_version)
        report = harness.execute()
    except Exception as error:
        failure = {"schema": "SimLang-M1-SerialStudy-IndependentVerification-v1", "status": "FAIL",
                   "error_type": type(error).__name__, "error": str(error),
                   "raw_attempts_preserved": True, "native_version_expected": args.native_version,
                   "binary_sha256": sha(binary) if binary.exists() else None,
                   "verifier_sha256": sha(output / "verifier_source.py"),
                   "qualification_profile_sha256": sha(HERE / "qualification_profile.json")}
        if harness is not None:
            failure.update(native_processes=len(harness.processes), cases=harness.cases,
                           serial_case_work=harness.serial_work, store_case_work=harness.store_work,
                           independently_verified_work_to_failure={field: sum(row[field] for row in harness.serial_work) for field in WORK_KEYS},
                           failed_process_raw_inventory_counts=[{
                               "name": row["name"], "returncode": row["returncode"],
                               "durable_counts": row.get("raw_durable_record_counts_not_yet_semantically_verified")}
                               for row in harness.processes],
                           elapsed_seconds=time.monotonic() - harness.started)
        write_json(output / "verification.json", failure)
        print(json.dumps({"status": "FAIL", "error": str(error), "evidence": str(output)}, separators=(",", ":")), file=sys.stderr)
        return 1
    print(json.dumps({"status": "PASS", "evidence": str(output), "native_processes": report["native_processes"],
                      "primary_counts": report["primary_counts"], "all_serial_work": report["all_serial_work"]}, separators=(",", ":")))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
