#!/usr/bin/env python3
"""Independent source, operand, cohort, snapshot and report qualification.

Original durable records are evidence, never imported native authority.  The
retained producer inspectors are reused at their individual authenticated
boundaries.  This file additionally verifies the complete union of producer,
evaluation, unit-closure, snapshot and report records.
"""
from __future__ import annotations

import argparse
import copy
from fractions import Fraction
import json
import math
import os
from pathlib import Path
import re
import resource
import stat
import struct
import subprocess
import sys
import time

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent / "p6-m1-serial-study"))
import verify_serial_study as serial
from verify_serial_study import consumer, generator, invocation, key, sealed, loads, write_json, inventory, sha, sha_bytes, canonical_bytes, require, number, bits, factor_key
import build_evaluation_cases as projection

VERSION = "0.1.0-dev.9"
PROFILE = "complete-cohort-scalar-evaluation-snapshots-reports-v1"
NUMERICAL_PROFILE = "exact-represented-mean-scaled-error-rmse-closed-membership-v1"
WORK_KEYS = (
    "generator_invocations", "primitive_words_consumed", "normal_transformations", "sampled_scalars",
    "consumer_invocations", "observation_invocations", "declared_method_invocations", "role_outputs_committed",
    "producer_task_commits", "producer_unit_reconciliations", "producer_study_reconciliations",
    "evaluation_begins", "evaluation_invocations", "evaluation_candidates", "evaluation_commits",
    "available_contributions", "unavailable_contributions", "unit_evaluation_closures",
    "available_unit_closures", "unavailable_unit_closures", "snapshots", "reports", "snapshot_aggregate_reductions",
    "evaluation_replays", "closure_replays", "snapshot_replays", "report_replays",
    "report_generator_invocations", "report_consumer_invocations", "report_evaluation_invocations", "report_aggregate_reductions",
    "consumer_primitive_words", "recovered_executions", "original_campaign_units",
)


def decode_vector(text):
    return [] if not text else [None if value == "NA" else projection.number(value) for value in text.split(",")]


def exact_mean(values):
    require(values and all(math.isfinite(x) for x in values), "finite nonempty exact mean cohort")
    result = float(sum((Fraction(x) for x in values), Fraction()) / len(values))
    return 0.0 if result == 0.0 else result


def numeric_case(case):
    """Independent arithmetic; no candidate result participates in expectation."""
    operation = case["operation"]
    declared, recorded = int(case["declared"]), int(case["recorded"])
    truth = projection.number(case["truth_bits"])
    if operation == "coverage":
        lower, upper = decode_vector(case["lower_bits"]), decode_vector(case["upper_bits"])
        require(len(lower) == len(upper) == declared, "complete represented interval cohort")
        values = []
        for a, b in zip(lower, upper):
            require((a is None) == (b is None), "reasoned whole-interval absence")
            if a is None:
                values.append(None)
            else:
                require(math.isfinite(a) and math.isfinite(b) and a <= b, "ordered finite represented interval")
                values.append(int(a <= truth <= b))
    else:
        values = decode_vector(case["values_bits"])
        require(len(values) == declared, "complete represented scalar cohort")
    available = sum(x is not None for x in values)
    result = {"status": "Withheld", "reason": "incomplete_admitted_operands",
              "denominator": None, "value_bits": None, "contributions": None,
              "declared": declared, "recorded": recorded, "eligible": declared, "evaluable": available}
    if operation != "coverage" and recorded < declared:
        result["reason"] = "incomplete_declared_cohort"
    if recorded != declared or available != declared:
        return result
    if operation != "coverage":
        if any(not math.isfinite(x) for x in values):
            result.update(status="NumericalUnavailable", reason="nonfinite_estimate")
            return result
        values = [x - truth for x in values]
        if any(not math.isfinite(x) for x in values):
            result.update(status="NumericalUnavailable", reason="nonfinite_represented_error")
            return result
    if operation == "rmse":
        scale = max(map(abs, values))
        value = 0.0 if scale == 0 else scale * math.sqrt(exact_mean([(x / scale) ** 2 for x in values]))
    else:
        value = exact_mean(values)
    require(math.isfinite(value), "registered component result is finite")
    result.update(status="Available", reason=None, denominator=declared,
                  value_bits=bits(value), contributions=values)
    return result


class Harness(serial.Harness):
    def __init__(self, repo, binary, reference, evaluation_reference, output):
        super().__init__(repo, binary, reference, output, expected_version=VERSION)
        self.eprofile = loads((HERE / "qualification_profile.json").read_bytes())
        self.evaluation_reference_path = evaluation_reference
        self.evaluation_reference = loads(evaluation_reference.read_bytes())
        self.evaluation_work, self.primary_evaluations, self.numeric_comparisons = [], [], []
        self.component_work, self.exit_checks, self.replay_checks, self.scope_checks, self.source_checks = [], [], [], [], []
        self.evaluation_identity_checks = 0
        self.semantic_checks, self.custody_checks, self.snapshot_checks = [], [], []
        self.original_inventory = {}
        self.verify_reference()

    def budget(self):
        require(time.monotonic() - self.started < self.eprofile["resource_limits"]["qualification_timeout_seconds"],
                "evaluation qualification elapsed budget")
        require(len(self.processes) < self.eprofile["resource_limits"]["maximum_processes"], "evaluation process budget")

    def envelope(self, value, domain, expected=None, reason="exact independently reconstructed evidence"):
        result = super().envelope(value, domain, expected, reason)
        if domain.startswith(("simlang/evaluation/", "simlang/snapshot/", "simlang/report/")):
            self.evaluation_identity_checks += 1
        return result

    def verify_reference(self):
        reference = self.evaluation_reference
        require(reference["schema"] == "SimLang-M1-FrozenEvaluationReference-v1", "frozen reduction reference schema")
        require(reference["reference"]["production_commit"] == self.eprofile["reference_commit"] and
                reference["reference"]["version"] == "0.0.0.9214" and
                reference["reference"]["verified_manifest_entries"] == 218 and
                reference["reference"]["verified_R_modules"] == 157 and
                reference["reference"]["digest_version"] == "0.6.39", "unchanged frozen reducer source and dependency identity")
        require(reference["qualification_profile_sha256"] == sha(HERE / "qualification_profile.json"),
                "frozen reducer ran with this preregistered qualification profile")
        rows = projection.build(self.repo, self.reference_path)
        projected = projection.render(rows)
        (self.output / "independently_reconstructed_evaluation_cases.tsv").write_bytes(projected)
        require(reference["evaluation_cases_sha256"] == sha_bytes(projected) and
                reference["r_realization_sha256"] == sha(self.reference_path),
                "entire original source/R operand projection reconstructed independently")
        self.exact(reference["primary_counts"], {"cells": 8, "contributions": 32, "units": 12, "studies": 2},
                   "all original primary cells and units retained in frozen reduction oracle")
        require(reference["component_control_cases"] == 33 and len(reference["results"]) == 41,
                "complete preregistered independent component control inventory")
        require(reference["forbidden_calls"] == [] and reference["global_rng_unchanged"] is True and
                reference["lifecycle_custody_oracle_claimed"] is False,
                "frozen numeric reference has no lifecycle custody or extra dispatch claim")
        self.exact(reference["new_scientific_work"], {"generator_invocations": 0, "primitive_words": 0,
                   "method_invocations": 0, "unit_admissions": 0, "unit_closures": 0,
                   "report_materializations": 0, "original_campaign_units": 0}, "zero added R scientific work")
        self.exact(reference["call_counts"], {"scalar_reductions": 34, "coverage_reductions": 7,
                   "membership_comparisons": 27}, "actual bounded frozen component work")
        self.r_cases = {}
        for row, actual in zip(rows, reference["results"]):
            self.exact(actual["input"], row, "exact original R input and source/role crosswalk for " + row["id"])
            require(actual["id"] == row["id"] and actual["scope"] == row["scope"] and
                    actual["operation"] == row["operation"], "ordered original frozen case identity")
            expected = numeric_case(row)
            for field in ("status", "reason", "denominator", "declared", "recorded", "eligible", "evaluable"):
                self.exact(actual[field], expected[field], "independent frozen disposition " + row["id"] + "/" + field)
            require(actual["uncertainty"] == "NotRequested" and actual["mcse"] is None,
                    "no invented uncertainty from none")
            if expected["value_bits"] is None:
                require(actual["value_bits"] is None, "missing required cohort cannot publish a point value")
            elif row["operation"] == "coverage":
                require(actual["value_bits"] == expected["value_bits"], "exact coverage integer count divided by original denominator")
                self.exact(actual["contributions"], expected["contributions"], "exact represented interval membership")
            if expected["value_bits"] is not None:
                native_value, r_value = number(expected["value_bits"]), number(actual["value_bits"])
                characterized = {entry["id"]: entry for entry in
                    self.eprofile["component_numeric_comparison"]["frozen_R_characterization_only"]}
                if row["id"] in characterized:
                    rule = characterized[row["id"]]
                    require(expected["value_bits"] == rule["expected_native_bits"] and
                            actual["value_bits"] == rule["observed_R_4_5_2_bits"] and
                            expected["value_bits"] != actual["value_bits"],
                            "registered explicit R characterization retains both exact raw results")
                    disposition = "NumericallyDifferent"
                else:
                    rule = self.eprofile["source_metric_comparison"] if row["scope"] == "source_primary" else \
                        self.eprofile["component_numeric_comparison"]["frozen_R"]
                    error = abs(native_value - r_value)
                    allowed = rule["absolute"] + rule["relative"] * abs(r_value)
                    require(error <= allowed, "unchanged frozen numeric comparison gate: " + row["id"])
                    disposition = "WithinRegisteredTolerance"
                self.numeric_comparisons.append({"case": row["id"], "scope": row["scope"],
                    "reference": "frozen_R_reduction_of_original_R_operands", "status": disposition,
                    "native_profile_expected_bits": expected["value_bits"], "frozen_R_bits": actual["value_bits"],
                    "absolute_error": abs(native_value - r_value), "counts_as_R_numeric_parity": disposition != "NumericallyDifferent"})
            self.r_cases[row["id"]] = actual
        (self.output / "r_evaluation_reference.json").write_bytes(self.evaluation_reference_path.read_bytes())

    def retain(self, name, argv, stdout, stderr, returncode, elapsed, before, root, extras=None):
        extras = dict(extras or {})
        new_counts = {field: 0 for field in ("evaluation_begin_files", "evaluation_candidate_files",
            "evaluation_commit_files", "evaluation_closure_files", "snapshot_files", "report_files")}
        for path in root.rglob("*.json"):
            match = re.fullmatch(r"EVALUATION-[0-9]{6}-(BEGIN|CANDIDATE|COMMIT)\.json", path.name)
            if match:
                new_counts["evaluation_" + match[1].lower() + "_files"] += 1
            elif re.fullmatch(r"UNIT-[0-9]{6}-EVALUATION-CLOSURE\.json", path.name):
                new_counts["evaluation_closure_files"] += 1
            elif re.fullmatch(r"SNAPSHOT-[0-9]{6}\.json", path.name):
                new_counts["snapshot_files"] += 1
            elif re.fullmatch(r"REPORT-[0-9]{6}\.json", path.name):
                new_counts["report_files"] += 1
        extras["raw_evaluation_record_counts_not_yet_semantically_verified"] = new_counts
        return super().retain(name, argv, stdout, stderr, returncode, elapsed, before, root, extras)

    def child(self, name, arguments, root, expected=0):
        self.budget()
        argv = [str(self.binary), *map(str, arguments)]
        before, start = inventory(root), time.monotonic()
        try:
            process = subprocess.run(argv, cwd=self.cwd, env=self.environment, capture_output=True,
                                     timeout=self.eprofile["resource_limits"]["child_timeout_seconds"], check=False)
        except subprocess.TimeoutExpired as error:
            self.retain(name, argv, error.stdout or b"", error.stderr or b"", None,
                        time.monotonic() - start, before, root, {"timed_out": True})
            raise AssertionError(name + ": child timeout; raw partial work retained") from error
        record = self.retain(name, argv, process.stdout, process.stderr, process.returncode,
                             time.monotonic() - start, before, root)
        require(process.returncode == expected,
                f"{name}: expected exit {expected}, got {process.returncode}: {process.stderr.decode(errors='replace')}")
        return process, record

    # The following original producer reconstruction preserves the retained
    # serial predicates. Only whole-store inventory accounting is composed with
    # the independently checked new layer; no retained file is hidden or edited.
    def inspect_producers(self, name, output, source, root, label, frozen=None, account=True, source_bytes=None):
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
        work = {field: 0 for field in serial.WORK_KEYS}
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
                    "schema": "SimLang-Serial-UnitReconciliation-v1", "profile": serial.PROFILE,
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
                "schema": "SimLang-Serial-Reconciliation-v1", "profile": serial.PROFILE,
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
        # This component proves every original producer record. The caller must
        # verify the exact full union with every new layer record before PASS.
        require(expected_files <= {path.name for path in store.iterdir()},
                "every original producer file remains in the extended occurrence")
        producer_bytes = len(self.private_file(root / "ROOT.json")) + sum(len(self.private_file(store / filename)) for filename in expected_files)
        actual_bytes = len(self.private_file(root / "ROOT.json")) + sum(len(self.private_file(path)) for path in store.iterdir())
        require(producer_bytes <= plan["resources"]["history_byte_upper_bound"] and len(expected_files) + 1 <=
                plan["resources"]["retained_record_demand"], "unchanged original producer subset fits its complete resource plan")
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
                     "ordinal": ordinal, "tip": tip, "event_rows": event_rows, "output": output,
                     "expected_files": expected_files, "producer_bytes": producer_bytes}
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

    def check_exports(self, inspected):
        output, snapshots, reports, revision = (inspected[k] for k in ("output", "snapshots", "reports", "materialization_revision"))
        boundaries = {"Registered": "registration", "ExpectedRefusals": output["boundary"],
            "PartialSnapshotReported": "evaluation_prefix", "StoppedAfterEvaluation": "evaluation_commit",
            "ProcessExitAfterEvaluation": "evaluation_commit", "HoldingBeforeNextEvaluation": "evaluation_commit",
            "HoldingBeforeSeal": "complete_evaluations", "ProcessExitAfterSnapshot": "snapshot",
            "HoldingAfterSnapshot": "snapshot", "ProcessExitAfterReport": "report", "HoldingAfterReport": "report",
            "ScientificReportIssued": "report"}
        require(output["status"] in boundaries and output["boundary"] == boundaries[output["status"]],
                "honest driver boundary and current completed work")
        for field, objects in (("snapshot_json", snapshots), ("report_json", reports)):
            if objects:
                require(output[field] is not None, "materialized current object is exported")
                self.exact(loads(output[field]), objects[-1], "export preserves its original immutable record")
                filename = f"{'SNAPSHOT' if field == 'snapshot_json' else 'REPORT'}-{len(objects):06}.json"
                require(output[field].encode() == self.private_file(inspected["producer"]["common"]["store"] / filename),
                        "immutable object serialization equals original durable bytes")
            else:
                require(output[field] is None, "no snapshot/report before its durable materialization")
        for prefix in ("", "retained_"):
            raw_report = output[prefix + "report_json"]
            status = output[prefix + "report_status_json"]
            if raw_report is None:
                require(status is None, "no applicability assertion without an original report")
                continue
            report = loads(raw_report)
            matches = [row for row in reports if row["identity"] == report["identity"]]
            require(len(matches) == 1, "export selects one exact original report")
            self.exact(report, matches[0], "retained report cannot be rewritten after later evaluations")
            d = report["descriptor"]
            expected = {"schema": "SimLang-ReportApplicability-v1", "report_identity": report["identity"],
                "snapshot_identity": d["snapshot_identity"], "status": "Current" if d["materialization_revision"] == revision else "Historical",
                "snapshot_materialization_revision": d["materialization_revision"], "current_materialization_revision": revision,
                "current_custody_verified": True, "resume_authorized": False}
            self.exact(loads(status), expected, "current/historical applicability is separately checked at the live owner")
        if output["retained_snapshot_json"] is not None:
            old = loads(output["retained_snapshot_json"])
            matches = [row for row in snapshots if row["identity"] == old["identity"]]
            require(len(matches) == 1 and output["retained_snapshot_bytes_unchanged"] is True and
                    output["retained_report_bytes_unchanged"] is True, "actual opaque old snapshot and report remain immutable")
            self.exact(old, matches[0], "old opaque snapshot retains original sealed selection")
        for raw in output["refusals"]:
            error = loads(raw)
            require(error["status"] == "Refused" and error["resume_authorized"] is False and
                    error["current_access_authorized"] is False, "typed refusal creates no new current authority")
            if error["audit"] is not None:
                expected = {**inspected["audit"], "current_access_verified": False}
                self.exact(error["audit"], expected, "refusal retains the complete actual positive original work")

    def compare_cells_to_r(self, inspected, fixture):
        require(inspected["snapshots"], "primary source produces an immutable snapshot")
        snapshot = inspected["snapshots"][-1]["descriptor"]
        require(snapshot["completion"] == "CompleteEvaluationRoster", "full original primary evaluation roster completed")
        source = next(row for row in self.reference["fixtures"] if row["id"] == fixture)
        require(sha(inspected["source"]) == source["source_sha256"], "complete primary source bytes unchanged")
        scenarios = {ctx["scenario"]["identity"]: ctx["scenario"] for ctx in inspected["producer"]["units"]}
        comparisons = []
        for cell in snapshot["cells"]:
            factors = factor_key(scenarios[cell["scenario"]]["factors"])
            matches = [case for case in self.r_cases.values() if case["scope"] == "source_primary" and
                       case["input"]["fixture"] == fixture and case["input"]["evaluation"] == cell["evaluation_name"] and
                       factor_key(json.loads(case["input"]["factors_json"])) == factors]
            require(len(matches) == 1, "source/name/scenario role crosswalk selects one frozen primary cell")
            r = matches[0]
            require(cell["status"] == r["status"] == "Available" and
                    cell["denominator"] == r["denominator"] == cell["declared_units"] == 4 and
                    cell["known_eligible"] == 4 and cell["unknown_eligibility"] == 0 and
                    cell["uncertainty"] == "NotRequested" and cell["mcse"] is None,
                    "frozen primary exact status, fixed denominator, eligibility and uncertainty")
            native, other = number(cell["value"]["bits"]), number(r["value_bits"])
            rule = self.eprofile["source_metric_comparison"]
            bound = rule["absolute"] + rule["relative"] * abs(other)
            require(abs(native - other) <= bound, "source-matched aggregate passes the unchanged registered R metric gate")
            if cell["operation"] == "coverage":
                membership = [int(number(row["outcome"]["value"]["bits"])) for row in cell["unit_dispositions"]]
                self.exact(membership, r["contributions"], "every original coverage membership is equal, without a tolerance classification")
            comparisons.append({"case": r["id"], "scenario": cell["scenario"], "evaluation": cell["evaluation_name"],
                "native_bits": cell["value"]["bits"], "frozen_R_bits": r["value_bits"],
                "absolute_error": abs(native - other), "bound": bound, "declared": 4, "denominator": 4,
                "uncertainty": "NotRequested", "mcse": None})
        require(len(comparisons) == (2 if fixture == "sample_mean" else 6), "complete original scenario/metric cell inventory")
        self.primary_evaluations.append({"fixture": fixture, "source_sha256": sha(inspected["source"]),
            "registration_identity": inspected["producer"]["common"]["registration"]["identity"],
            "snapshot_identity": inspected["snapshots"][-1]["identity"], "report_identity": inspected["reports"][-1]["identity"],
            "cells": comparisons, "evaluation_commits": len(inspected["accepted"]), "unit_closures": len(inspected["closures"])})

    def run_evaluation(self, name, source, mode="run", evaluations=None, frozen=None, expected=0, root=None):
        root = self.root(name) if root is None else root
        arguments = [mode, source, root, name]
        if evaluations is not None:
            arguments += ["--evaluations", evaluations]
        process, record = self.child(name, arguments, root, expected)
        if expected == 2:
            require(process.stdout == b"", "early refusal has no successful driver evidence")
            error = loads(process.stderr)
            self.cases.append({"name": name, "mode": mode, "returncode": expected, "status": "PASS", "code": error["code"]})
            return error, None
        require(process.stderr == b"", "acknowledged process boundary has empty stderr")
        lines = process.stdout.splitlines()
        require(1 <= len(lines) <= 2, "bounded exact driver boundary evidence")
        output = loads(lines[-1])
        inspected = self.inspect_evaluation(name, output, source, root, name, frozen=frozen)
        if len(lines) == 2:
            initial = loads(lines[0])
            require(mode == "partial-and-final", "ordinary completed run emits one complete boundary")
            require(initial["status"] == "PartialSnapshotReported" and
                    initial["snapshot_json"] == initial["retained_snapshot_json"] == output["retained_snapshot_json"] and
                    initial["report_json"] == initial["retained_report_json"] == output["retained_report_json"],
                    "old opaque snapshot and report bytes survive later evaluations and final publication")
            before, after = loads(initial["audit_json"]), inspected["audit"]
            first_snapshot = loads(initial["snapshot_json"])
            require(before["evaluation_tasks_completed"] == evaluations and
                    first_snapshot["descriptor"]["evaluation_tasks_completed"] == evaluations and
                    before["scientific_units_completed"] == first_snapshot["descriptor"]["scientific_units_completed"],
                    "partial boundary exposes its real contribution and closure counts")
            require(loads(initial["report_status_json"])["status"] == "Current" and
                    loads(output["retained_report_status_json"])["status"] == "Historical" and
                    loads(output["report_status_json"])["status"] == "Current", "old and new report applicability remains explicit")
            self.exact(before["evaluations"], after["evaluations"][:evaluations], "old acknowledged prefix remains identical")
            self.exact(before["unit_closures"], after["unit_closures"][:before["scientific_units_completed"]],
                       "earlier scientific unit closures remain identical")
            require(before["snapshot_aggregate_reductions"] == sum(
                cell["available_contributions"] == cell["declared_units"]
                for sealed in before["snapshots"] for cell in sealed["descriptor"]["cells"]) and
                before["report_aggregate_reductions"] == after["report_aggregate_reductions"] == 0,
                "partial snapshot aggregate arithmetic is counted and report projection adds no reduction")
            for count in ("generator_invocations", "primitive_words_consumed", "consumer_invocations", "method_invocations"):
                require(loads(before["producer_audit_json"])[count] == loads(after["producer_audit_json"])[count],
                        "sealing/reporting and continuation add no producer work")
            self.snapshot_checks.append({"case": name, "partial_evaluations": evaluations,
                "partial_unit_closures": before["scientific_units_completed"],
                "final_evaluations": after["evaluation_tasks_completed"], "final_unit_closures": after["scientific_units_completed"],
                "old_snapshot_identity": first_snapshot["identity"], "new_snapshot_identity": inspected["snapshots"][-1]["identity"],
                "old_snapshot_bytes_unchanged": True, "old_report_bytes_unchanged": True,
                "old_report_applicability": "Historical", "new_report_applicability": "Current",
                "all_original_roles_and_cohort_counts_verified": True})
        self.cases.append({"name": name, "mode": mode, "returncode": expected, "status": "PASS",
                           "evaluations": len(inspected["accepted"]), "units_closed": len(inspected["closures"]),
                           "snapshots": len(inspected["snapshots"]), "reports": len(inspected["reports"])})
        return output, inspected

    def numeric_controls(self):
        for case in projection.control_rows():
            name = case["id"].replace(".", "_")
            root = self.root(name)
            operation, declared, recorded = case["operation"], int(case["declared"]), int(case["recorded"])
            if operation == "coverage":
                values = ",".join("NA" if low == "NA" else low + ":" + high
                                  for low, high in zip(case["lower_bits"].split(","), case["upper_bits"].split(",")))
            else:
                values = case["values_bits"]
            arguments = ["reduce", operation, case["truth_bits"], values, "--recorded", recorded]
            refused_input = case["id"].endswith("_nonfinite_estimate")
            process, record = self.child(name, arguments, root, 2 if refused_input else 0)
            require(record["root_inventory_before"] == record["root_inventory_after"], "pure numerical fixture accesses no occurrence store")
            if refused_input:
                require(process.stdout == b"", "finite-carrier refusal has no available numerical result")
                output = loads(process.stderr)
                require(output["code"] == "EVALUATION_REDUCTION_INPUT" and output["status"] == "Refused" and
                        output["audit"] is None and output["store_accessed"] is False,
                        "nonfinite fixture is outside the native typed finite operand carrier")
                disposition = "ExpectedFiniteCarrierRefusal"
            else:
                require(process.stderr == b"", "deterministic numeric control stderr")
                output = loads(process.stdout)
                expected = numeric_case(case)
                outcomes, available = [], []
                for index, actual in enumerate(output["contributions"]):
                    if index >= recorded:
                        outcome = {"status": "PendingEvaluation", "value": None}
                    elif (case["lower_bits"] if operation == "coverage" else case["values_bits"]).split(",")[index] == "NA":
                        outcome = self.unavailable("FIXTURE_OPERAND_UNAVAILABLE", "explicit absent mandatory operand")
                    else:
                        truth = projection.number(case["truth_bits"])
                        if operation == "coverage":
                            low = projection.number(case["lower_bits"].split(",")[index])
                            high = projection.number(case["upper_bits"].split(",")[index])
                            value = float(low <= truth <= high)
                        else:
                            value = projection.number(case["values_bits"].split(",")[index]) - truth
                        if math.isfinite(value):
                            outcome = self.available(value, actual)
                            available.append(value)
                        else:
                            outcome = self.unavailable("EVALUATION_ERROR_FACTOR_UNAVAILABLE", "operation produced a nonfinite binary64 result")
                    self.exact(actual, outcome, "typed native contribution preserves exact subtraction/membership or reasoned absence")
                    outcomes.append(outcome)
                require(len(outcomes) == declared, "numeric fixture keeps every registered contribution position")
                complete = len(available) == declared
                result = self.available(number(expected["value_bits"]), output["result"]) if complete else None
                native_expected = {"schema": "SimLang-EvaluationTypedFixture-v1", "operation": operation,
                    "numerical_profile": NUMERICAL_PROFILE, "truth_bits": case["truth_bits"], "declared_units": declared,
                    "known_eligible": declared, "recorded": recorded, "pending_evaluations": declared - recorded,
                    "available_contributions": len(available),
                    "unavailable_contributions": sum(o["status"] == "NumericalUnavailable" for o in outcomes),
                    "contributions": outcomes, "status": "Available" if complete else "Withheld",
                    "reason": "CompleteDeclaredEligibleCohort" if complete else "PendingEvaluation" if recorded < declared else "UnavailableMandatoryContribution",
                    "denominator": declared if complete else None, "value_bits": expected["value_bits"] if complete else None,
                    "result": result, "uncertainty": "NotRequested", "mcse": None,
                    "evaluation_invocations": 0, "scientific_units_completed": 0, "scientific_admission": False, "store_accessed": False}
                self.exact(output, native_expected, "exact native numerical profile and fixed-cohort typed component result")
                disposition = "ExactNativeProfileVerified"
            self.cases.append({"name": name, "mode": "reduce", "returncode": process.returncode, "status": "PASS",
                               "control": case["id"], "disposition": disposition})
            self.zero_work(name)
            recorded_operands = 0 if refused_input else recorded
            absent = 0 if refused_input else sum(value == "NA" for value in
                (case["lower_bits"] if operation == "coverage" else case["values_bits"]).split(",")[:recorded])
            self.component_work.append({"case": name, "typed_contribution_checks": recorded_operands,
                "scalar_subtractions": recorded_operands - absent if operation != "coverage" else 0,
                "membership_comparisons": recorded_operands - absent if operation == "coverage" else 0,
                "aggregate_reductions": int(not refused_input and output["status"] == "Available"),
                "finite_carrier_refusals": int(refused_input), "scientific_unit_dispatches": 0})

    def zero_work(self, name):
        require(not any(row["case"] == name for row in self.evaluation_work), "one physical work row per native child")
        self.evaluation_work.append({"case": name, **{field: 0 for field in WORK_KEYS}})

    def scope_refusal(self, name, source, mode, code, evaluations=None, root=None):
        root = self.root(name) if root is None else root
        before = inventory(root)
        error, _ = self.run_evaluation(name, source, mode=mode, evaluations=evaluations, expected=2, root=root)
        require(error["code"] == code, f"{name}: exact pre-effects refusal {code}, observed {error['code']}")
        require(inventory(root) == before, "unsupported request refuses before any new durable record or scientific effect")
        self.zero_work(name)
        self.scope_checks.append({"case": name, "mode": mode, "code": code, "root_unchanged": True,
                                  "new_scientific_dispatches": 0, "retained_preexisting_records": len(before)})

    def source_controls(self, mean, normal):
        mean_text, normal_text = mean.read_text(), normal.read_text()
        renamed = mean_text.replace("SampleMean {", "ArithmeticEstimator {").replace("= SampleMean(", "= ArithmeticEstimator(")
        renamed = renamed.replace("Bias", "SignedError").replace("RMSE", "RootMeanSquareError")
        source = self.source("renamed_method_evaluations", renamed)
        _, result = self.run_evaluation("renamed_method_evaluations", source)
        require({c["evaluation_name"] for c in result["snapshots"][-1]["descriptor"]["cells"]} ==
                {"SignedError", "RootMeanSquareError"}, "generic source metric names govern the new layer")
        self.source_checks.append({"case": "renamed_method_evaluations", "predicate": "source_names_and_generic_method_binding"})
        tables = normal_text.replace("table(LocationBias, VarianceBias, LocationCoverage)",
            "table(LocationCoverage, VarianceBias)\n    table(LocationBias)")
        source = self.source("source_table_order_and_partition", tables)
        _, result = self.run_evaluation("source_table_order_and_partition", source)
        require([t["columns"] for t in result["reports"][-1]["descriptor"]["tables"]] ==
                [["LocationCoverage", "VarianceBias"], ["LocationBias"]], "exact requested table subset/order/partition")
        self.source_checks.append({"case": "source_table_order_and_partition", "predicate": "all_requested_tables_and_exact_column_order"})
        for name, expression, available in (("nonrepresentable_reference", "mu + 1 / 3", False),
                                             ("exact_dyadic_reference", "mu + 1 / 2", True)):
            source = self.source(name, mean_text.replace("location : ℝ = mu", "location : ℝ = " + expression))
            _, result = self.run_evaluation(name, source)
            cells = result["snapshots"][-1]["descriptor"]["cells"]
            require(all(c["status"] == ("Available" if available else "Withheld") and
                        c["available_operands"] == c["declared_units"] == 4 and
                        c["available_references"] == (4 if available else 0) for c in cells),
                    "reference representability is separate from method availability and fixed eligibility")
            if not available:
                require(all(a["contribution"]["code"] == "EVALUATION_REFERENCE_NOT_EXACT" for a in result["accepted"].values()) and
                        all(c["denominator"] is None and c["value"] is None for c in cells),
                        "no rounded one-third is labeled Exact and no primary denominator is fabricated")
            self.source_checks.append({"case": name, "predicate": "exact_represented_source_reference",
                                       "available_reference": available, "units_closed": len(result["closures"])})
        unavailable = normal_text.replace("    m = mean(X)",
            "    raw_m = mean(X)\n    m = raw_m / ((n - 4) + (raw_m - raw_m))", 1)
        source = self.source("unavailable_first_scenario_location", unavailable)
        _, result = self.run_evaluation("unavailable_first_scenario_location", source)
        cells = result["snapshots"][-1]["descriptor"]["cells"]
        scenario_n = {ctx["scenario"]["identity"]: dict(factor_key(ctx["scenario"]["factors"]))["n"]
                      for ctx in result["producer"]["units"]}
        for cell in cells:
            withheld = scenario_n[cell["scenario"]] == 4 and cell["evaluation_name"] != "VarianceBias"
            require(cell["status"] == ("Withheld" if withheld else "Available") and
                    cell["known_eligible"] == cell["declared_units"] == 4 and
                    cell["denominator"] == (None if withheld else 4),
                    "only dependent metric cohorts withhold; independent variance and other scenarios remain available")
        require(sum(c["descriptor"]["status"] == "CompletedWithUnavailable" for c in result["closures"]) == 4 and
                sum(c["descriptor"]["status"] == "CompletedAvailable" for c in result["closures"]) == 4,
                "terminal unavailability closes its original unit without claiming available science")
        self.source_checks.append({"case": "unavailable_first_scenario_location",
                                  "predicate": "exact_dependency_propagation_and_fixed_cohort_withholding", "unavailable_units": 4})
        self.unavailable_evaluation = result

    def scope_controls(self, mean):
        _, registered = self.run_evaluation("registration_without_dispatch", mean, mode="register")
        require(not registered["producer"]["accepted"] and not registered["accepted"] and not registered["snapshots"],
                "registration reserves only its original bounded metadata")
        output, result = self.run_evaluation("incomplete_producers_refuse", mean, mode="incomplete-producers")
        require([loads(x)["code"] for x in output["refusals"]] ==
                ["EVALUATION_PRODUCERS_INCOMPLETE", "EVALUATION_PRODUCERS_INCOMPLETE"] and not result["accepted"],
                "evaluation and sealing both refuse before complete original producer reconciliation")
        self.scope_checks.append({"case": "incomplete_producers_refuse", "codes": ["EVALUATION_PRODUCERS_INCOMPLETE"] * 2})
        output, result = self.run_evaluation("invalid_original_metric_tasks", mean, mode="refuse-task")
        require([loads(x)["code"] for x in output["refusals"]] ==
                ["EVALUATION_TASK_SCOPE", "EVALUATION_TASK_SCOPE", "EVALUATION_TASK_ORDER"] and
                not result["accepted"] and result["producer"]["completed_serial"],
                "unknown/nonmetric/future tasks retain real complete producer work and create no evaluation BEGIN")
        self.scope_checks.append({"case": "invalid_original_metric_tasks",
                                  "codes": ["EVALUATION_TASK_SCOPE", "EVALUATION_TASK_SCOPE", "EVALUATION_TASK_ORDER"]})
        output, _ = self.run_evaluation("serialized_report_is_not_authority", mean, mode="refuse-import")
        require([loads(x)["code"] for x in output["refusals"]] == ["EVALUATION_REPORT_IMPORT_UNAVAILABLE"],
                "a serialized report cannot construct native execution or current-use authority")
        self.scope_checks.append({"case": "serialized_report_is_not_authority", "code": "EVALUATION_REPORT_IMPORT_UNAVAILABLE"})
        for mode in ("refuse-workers", "refuse-backend"):
            self.scope_refusal(mode.replace("-", "_"), mean, mode, "OCCURRENCE_OPTIONS")
        for mode in ("stop-after-evaluation", "exit-after-evaluation", "hold-before-next-evaluation"):
            self.scope_refusal("zero_cut_" + mode.replace("-", "_"), mean, mode, "DRIVER_STOP_RANGE", evaluations=0)
        self.scope_refusal("out_of_roster_cut", mean, "exit-after-evaluation", "DRIVER_STOP_RANGE", evaluations=9)
        text = mean.read_text()
        many_tables = text.replace("    table(Bias, RMSE)", "\n".join(["    table(Bias, RMSE)"] * 17))
        self.scope_refusal("report_table_admission", self.source("report_table_admission", many_tables), "run", "EVALUATION_REPORT_TABLE_LIMIT")
        many_cells = text.replace("n : ℕ₊ = 4", "n : ℕ₊ = [4, 8, 12, 16]")
        many_cells = many_cells.replace("        RMSE = rmse(Average.estimate, uncertainty = none)",
            "        RMSE = rmse(Average.estimate, uncertainty = none)\n        Third = bias(Average.estimate, uncertainty = none)")
        many_cells = many_cells.replace("    table(Bias, RMSE)", "\n".join(["    table(Bias, RMSE, Third)"] * 12))
        self.scope_refusal("report_cell_admission", self.source("report_cell_admission", many_cells), "run", "EVALUATION_REPORT_CELL_LIMIT")
        missing_report = text[:text.index("\nreport ")] + "\n"
        self.scope_refusal("source_report_required", self.source("source_report_required", missing_report), "run", "EVALUATION_REPORT_REQUIRED")

    def exit_controls(self, mean):
        for mode, code, cut in (("exit-after-evaluation", 72, 3), ("exit-after-snapshot", 73, None), ("exit-after-report", 74, None)):
            name = mode.replace("-", "_")
            _, result = self.run_evaluation(name, mean, mode=mode, evaluations=cut, expected=code)
            require(result["producer"]["work"]["generator_invocations"] == 4 and
                    len(result["accepted"]) == (3 if cut is not None else 8) and
                    len(result["closures"]) == (1 if cut is not None else 4),
                    "real process exit retains the full positive producer and acknowledged evaluation prefix")
            self.exit_checks.append({"case": name, "exit_code": code, "evaluation_commits": len(result["accepted"]),
                                     "unit_closures": len(result["closures"]), "snapshots": len(result["snapshots"]),
                                     "reports": len(result["reports"]), "actual_process_exit": True})
            before = inventory(result["root"])
            reopen_name = name + "_fresh_reopen_refused"
            error, _ = self.run_evaluation(reopen_name, mean, root=result["root"], expected=2)
            require(error["code"] == "OCCURRENCE_STORE_EXISTS" and inventory(result["root"]) == before,
                    "fresh owner cannot recover, replay or overwrite the exited original occurrence")
            self.zero_work(reopen_name)

    def scalar_payload(self, value, actual, exact=None):
        value = 0.0 if value == 0.0 else value
        expected = {"kind": "scalar", "bits": bits(value), "display": actual.get("display"), "exact": exact}
        require(isinstance(expected["display"], str) and bits(float(expected["display"])) == bits(value),
                "display round trips to independently computed exact represented scalar")
        if exact is not None:
            expected["conversion_profile"] = "i128-rational-binary64-nearest-even-v1"
            require(Fraction(value) == Fraction(exact), "Exact reference really is exactly represented")
        self.exact(actual, expected, "exact scalar carrier, representation and provenance")
        return expected

    def available(self, value, actual, exact=None):
        expected = {"status": "Available", "code": None, "reason": None,
                    "value": self.scalar_payload(value, actual["value"], exact)}
        self.exact(actual, expected, "independently computed available numerical disposition")
        return expected

    @staticmethod
    def unavailable(code, reason):
        return {"status": "NumericalUnavailable", "code": code, "reason": reason, "value": None}

    def reference_result(self, task, actual):
        exact = Fraction(task["target"]["definition_value"])
        floating = float(exact)
        if not math.isfinite(floating) or Fraction(floating) != exact:
            expected = self.unavailable("EVALUATION_REFERENCE_NOT_EXACT",
                                       "source reference has no exact binary64 representation in this profile")
            self.exact(actual, expected, "nonrepresentable reference is not silently rounded into Exact")
            return expected
        return self.available(floating, actual, task["target"]["definition_value"])

    def task_plan(self, producer, actual_bound):
        common, units, p = producer["common"], producer["units"], producer["common"]["p"]
        document = common["document"]
        tasks = []
        for ctx in units:
            by_node = {t["descriptor"]["logical_node"]: t for t in ctx["registered"]}
            for definition in ctx["scenario"]["evaluations"]:
                self.exact({k: definition[k] for k in ("uncertainty", "population", "denominator_policy", "missing_operands")},
                    {"uncertainty": "none", "population": "eligible", "denominator_policy": "complete_declared_eligible_cohort",
                     "missing_operands": "withhold_point_estimate"}, "exact source registered metric policy")
                logical = key("evaluation", ctx["scenario"]["identity"], definition["name"])
                registered, node = by_node[logical], ctx["nodes"][logical]
                require(node["operation"] == "metric." + definition["operation"] and len(node["inputs"]) == 2,
                        "original metric operation and exact graph inputs")
                operand = next(e for e in node["inputs"] if e["name"] == "operand")
                reference = next(e for e in node["inputs"] if e["name"] == "reference")
                operand_grant, reference_grant = ctx["grants"][operand["grant"]], ctx["grants"][reference["grant"]]
                for edge, grant, purpose in ((operand, operand_grant, "internal"), (reference, reference_grant, "reference")):
                    require(grant["producer"] == edge["producer"] and grant["port"] == edge["port"] and
                            grant["consumer"] == logical and grant["kind"] == edge["required_grant"] == purpose,
                            "exact original role/port/unit consumer grant")
                target = next(t for t in ctx["scenario"]["targets"] if t["identity"] == definition["target"])
                require(operand["type"]["target"] == target["identity"] and
                        operand["type"]["kind"] == ("confidence_set" if definition["operation"] == "coverage" else "estimate"),
                        "same source nominal target and metric operand role")
                require(reference["producer"] == key("target", ctx["scenario"]["identity"], target["name"]) and
                        reference["port"] == "identity" and reference["type"]["target"] == target["identity"],
                        "exact source reference edge, not a numerically equal target substitute")
                revision = sealed("simlang/evaluation/revision/v1", {
                    "scientific_plan": p["scientific_plan"], "scenario": ctx["scenario"]["identity"],
                    "definition": definition, "node": node, "numerical_profile": NUMERICAL_PROFILE})
                tasks.append({"task": registered, "definition": definition, "unit_index": ctx["ordinal"],
                    "scenario": ctx["scenario"]["identity"], "replicate": ctx["replicate"],
                    "operand_task": by_node[operand["producer"]]["identity"], "operand_type": operand["type"],
                    "operand_edge": operand, "reference_edge": reference, "reference_task": by_node[reference["producer"]], "operand_grant": operand_grant,
                    "reference_grant": reference_grant, "target": target, "evaluation_revision": revision,
                    "contribution_key": key("contribution", revision["identity"], ctx["generator_task"]["identity"], "scalar_metric")})
        require(len(tasks) == len({t["task"]["identity"] for t in tasks}) ==
                sum(len(ctx["evaluations"]) for ctx in units) and 0 < len(tasks) <= 128,
                "every original evaluation task appears exactly once without roster truncation")
        report = document["report_request"]
        require(report["request"]["store"] == p["source_store_request"], "source execution/report store binding")
        extra_records = 2 + 3 * len(tasks) + len(units) + 16 + 16
        expected_plan = {"schema": "SimLang-EvaluationPlan-v1", "profile": PROFILE,
            "numerical_profile": NUMERICAL_PROFILE, "preparation_identity": common["preparation"]["identity"],
            "source_identity": p["source"], "scientific_plan_identity": p["scientific_plan"],
            "binding_identity": p["source_inspection_binding"], "report_request_identity": p["report_request"],
            "report_request": report, "snapshot_label": report["request"]["snapshot"],
            "unit_count": len(units), "evaluation_task_count": len(tasks),
            "evaluation_order": [t["task"]["identity"] for t in tasks], "tasks": tasks,
            "uncertainty": "none", "max_snapshots": 16, "max_reports": 16,
            "numerical_limits": {"maximum_contribution_count": 16, "accumulator_limbs": 34, "limb_bits": 64,
                "accumulator_capacity_bits": 2176, "maximum_finite_cohort_sum_bits": 2102,
                "common_dyadic_scale": "2^-1074", "mean_rounding": "nearest_even_of_exact_sum_of_represented_inputs_divided_by_count",
                "zero_policy": "canonical_positive_zero",
                "error_factor_policy": "binary64_subtraction_of_represented_estimate_and_exact_represented_reference",
                "rmse_policy": "max_abs_error_times_sqrt_exact_mean_of_represented_normalized_squares"},
            "additional_retained_records": extra_records, "additional_history_bytes": extra_records * 2 * 1024 * 1024,
            "partial_snapshot_profile": "complete_producers_then_acknowledged_evaluation_prefix", "resume_authorized": False}
        actual_plan = actual_bound["descriptor"]["plan"]
        self.envelope(actual_plan, "simlang/evaluation/plan/v1", expected_plan,
                      "source-derived complete evaluation plan, request and all role/reference grants")
        resources = producer["plan"]["resources"]
        complete_records = resources["retained_record_demand"] + extra_records
        complete_history = resources["history_byte_upper_bound"] + extra_records * 2 * 1024 * 1024
        descriptors = {**producer["schedule"]["descriptor"]["descriptor_admission"],
                       "required_open_descriptors": 4 + complete_records + resources["retained_directory_demand"] + 16}
        require(complete_history <= 3 * 1024 * 1024 * 1024 and
                (descriptors["soft_open_files"] == "unlimited" or int(descriptors["soft_open_files"]) >= descriptors["required_open_descriptors"]),
                "whole producer/evaluation/snapshot/report resource admission precedes ROOT")
        resource_admission = {"producer_resource_plan": resources, "additional_retained_records": extra_records,
            "additional_history_bytes": extra_records * 2 * 1024 * 1024, "complete_retained_records": complete_records,
            "complete_history_byte_upper_bound": complete_history,
            "complete_directory_handles": resources["retained_directory_demand"],
            "descriptor_admission": descriptors, "physical_resource_reservation": False}
        metadata_admission = self.metadata_admission(producer, tasks, report)
        self.envelope(actual_bound, "simlang/evaluation/bound-plan/v1", {
            "schema": "SimLang-BoundEvaluationPlan-v1", "plan": actual_plan, "resource_admission": resource_admission,
            "metadata_admission": metadata_admission},
            "exact complete retained record/descriptor reservation, never truncated on demand")
        return {"tasks": tasks, "plan": actual_bound, "resources": resource_admission, "report": report,
                "expected_plan": expected_plan}

    def metadata_admission(self, producer, tasks, report):
        def size(value):
            return len(json.dumps(value, ensure_ascii=False, separators=(",", ":")).encode())
        scenarios = sorted({task["scenario"] for task in tasks})
        padding_fields = ("population", "denominator_policy", "missing_operands", "declared_units", "known_eligible",
            "known_ineligible", "unknown_eligibility", "available_operands", "available_references", "committed_evaluations",
            "available_contributions", "pending_evaluations", "unavailable_contributions", "missing_mandatory_contributions",
            "status", "reason", "denominator", "value", "uncertainty", "mcse", "nominal_calibration_qualified")
        tables, projected_cells = [], 0
        for index, columns in enumerate(report["request"]["tables"], 1):
            projected_cells += len(columns) * len(scenarios)
            rows = []
            for scenario in scenarios:
                cells = []
                for name in columns:
                    task = next(task for task in tasks if task["scenario"] == scenario and task["definition"]["name"] == name)
                    cells.append({"scenario": scenario, "evaluation_name": name,
                                  "evaluation_revision": task["evaluation_revision"]["identity"],
                                  "operation": task["definition"]["operation"], **{field: "x" * 1024 for field in padding_fields}})
                rows.append({"scenario": scenario, "cells": cells})
            tables.append({"table_index": index, "columns": columns, "rows": rows})
        report_bytes = size({"tables": tables, "source_request": report, "envelope_reservation": "x" * 16384})
        snapshot_bytes = size(self.snapshot_reservation(producer, tasks, report, padding_fields))
        require(len(tables) <= 16 and projected_cells <= 128 and report_bytes <= 2 * 1024 * 1024 and
                snapshot_bytes <= 2 * 1024 * 1024, "complete expanded report/selection/closure shapes fit before any store creation")
        return {"max_report_tables": 16, "max_report_cells": 128, "source_report_tables": len(tables),
                "source_report_cells": projected_cells, "complete_report_projection_byte_upper_bound": report_bytes,
                "complete_snapshot_and_closure_byte_upper_bound": snapshot_bytes, "metadata_record_ceiling": 2 * 1024 * 1024,
                "basis": "expanded_exact_source_public_projection_and_complete_original_source_selection_closure_reservations"}

    def snapshot_reservation(self, producer, tasks, report, padding_fields):
        """Reconstruct the complete source-only reservation, before any values.

        Fixed-width identities, maximal counters and explicit bounded numerical
        outcome reserves replace values; original descriptors and source names
        keep their full size and every repeated selection/projection position.
        """
        zero, maximum = "0" * 64, (1 << 64) - 1
        unavailable = self.unavailable("EVALUATION_NUMERICAL_OUTCOME_RESERVATION", "x" * 1024)
        consumers = {task["task"]["identity"]: task for ctx in producer["units"] for task in ctx["roster"]}

        def event(schema, fields):
            return {"identity": zero, "descriptor": {"schema": schema, "profile": PROFILE,
                "evaluation_plan": zero, "event_ordinal": maximum, "predecessor": zero, **fields}}

        selected, operand_map, commits, groups = [], {}, {}, {}
        for index, task in enumerate(tasks, 1):
            revision = task["evaluation_revision"]["identity"]
            selection = {"operand_task": consumers[task["operand_task"]], "operand_candidate_identity": zero,
                "operand_commit_identity": zero, "operand_port": task["operand_edge"]["port"], "operand_type": task["operand_type"],
                "operand_outcome": unavailable, "operand_grant": task["operand_grant"], "reference_grant": task["reference_grant"],
                "reference_edge": task["reference_edge"], "reference_task": task["reference_task"],
                "reference_target": task["target"], "reference_outcome": unavailable,
                "applicability": "OriginalSameUnitAcknowledgedVersion"}
            selected.append({"selection_key": key("evaluation_binding", revision, str(task["unit_index"])),
                "operand_selection_key": self.operand_key(task), "reference_selection_key": self.reference_key(task),
                "contribution_key": task["contribution_key"], "task_identity": task["task"]["identity"],
                "unit_index": task["unit_index"], "scenario": task["scenario"], "replicate": task["replicate"],
                "evaluation_revision": revision, "evaluation_name": task["definition"]["name"], "operation": task["definition"]["operation"],
                "eligibility": "Eligible", "selection": selection, "disposition": "CommittedNumericalUnavailable",
                "candidate_identity": zero, "commit_identity": zero, "contribution": unavailable})
            common = {"unit_index": task["unit_index"], "scenario": task["scenario"], "replicate": task["replicate"], "outcome": unavailable}
            k = self.operand_key(task)
            operand_map[k] = {"selection_key": k, **common, "role": task["operand_type"]["kind"],
                "producer": task["operand_edge"]["producer"], "port": task["operand_edge"]["port"], "task_identity": task["operand_task"],
                "candidate_identity": zero, "commit_identity": zero, "type": task["operand_type"],
                "applicability": "OriginalSameUnitAcknowledgedVersion"}
            k = self.reference_key(task)
            operand_map[k] = {"selection_key": k, **common, "role": "Reference", "producer": task["reference_edge"]["producer"],
                "port": task["reference_edge"]["port"], "task_identity": task["reference_task"]["identity"],
                "candidate_identity": None, "commit_identity": None, "target_identity": task["target"]["identity"],
                "applicability": "VerifiedSourceDeclarationReference"}
            request = {"owner": zero, "evaluation_plan": zero, "cursor": index, "task_identity": task["task"]["identity"]}
            commits[index] = event("EvaluationCOMMIT", {"request": request, "task_identity": task["task"]["identity"],
                "begin_identity": zero, "candidate_identity": zero, "contribution_key": task["contribution_key"],
                "evaluation_revision": revision, "result": unavailable, "eligibility": "Eligible",
                "materialization_revision": maximum, "acknowledged_original_version": True})
            groups.setdefault(revision, []).append(task)
        closures = []
        for unit in range(1, len(producer["units"]) + 1):
            rows = [{**role, **{name: "x" * 1024 for name in ("state", "outcome", "current_usability", "reason", "commit_identity")}}
                    for role in producer["plan"]["roles"] if role["unit_index"] == unit and role["role"] != "Evaluation"]
            closures.append(event("UnitEvaluationClosure", {"unit_index": unit, "producer_reconciliation_identity": zero,
                "producer_and_declaration_tasks": rows,
                "evaluation_commits": [commits[i] for i, task in enumerate(tasks, 1) if task["unit_index"] == unit],
                "status": "CompletedWithUnavailable", "unavailable_evaluation_tasks": maximum,
                "unavailable_producer_tasks": maximum, "unresolved_attempts": maximum,
                "materialization_revision": maximum, "scientific_units_completed": unit}))
        cells = []
        for revision, group in sorted(groups.items()):
            task = group[0]
            cells.append({"scenario": task["scenario"], "evaluation_name": task["definition"]["name"],
                "evaluation_revision": revision, "operation": task["definition"]["operation"],
                **{name: "x" * 1024 for name in (*padding_fields, "reduction_outcome")},
                "unit_dispositions": [{"unit_index": t["unit_index"], "replicate": t["replicate"],
                    "task_identity": t["task"]["identity"], "contribution_key": t["contribution_key"], "outcome": unavailable} for t in group]})
        return {"operand_map": [operand_map[k] for k in sorted(operand_map)], "selection": selected,
                "cells": cells, "unit_closures": closures, "source_request": report,
                "envelope_and_other_fixed_metadata_reservation": "x" * 65536}

    def operand_selection(self, producer, task, actual):
        rows = {row["task"]["task"]["identity"]: row for frame in producer["frames"] for row in frame["rows"]}
        row = rows[task["operand_task"]]
        operand = {**row["result"], "reason": row["result"].get("reason")}
        reference = self.reference_result(task, actual["reference_outcome"])
        expected = {"operand_task": row["task"], "operand_candidate_identity": row["candidate"]["identity"],
            "operand_commit_identity": row["cut"]["identity"], "operand_port": task["operand_edge"]["port"],
            "operand_type": task["operand_type"], "operand_outcome": operand,
            "operand_grant": task["operand_grant"], "reference_grant": task["reference_grant"],
            "reference_edge": task["reference_edge"], "reference_task": task["reference_task"], "reference_target": task["target"],
            "reference_outcome": reference, "applicability": "OriginalSameUnitAcknowledgedVersion"}
        self.exact(actual, expected, "original same-unit authenticated method operand and exact source reference")
        return expected

    def contribution(self, task, selection, actual):
        operand, reference = selection["operand_outcome"], selection["reference_outcome"]
        if operand["status"] != "Available":
            expected = operand
        elif reference["status"] != "Available":
            expected = reference
        else:
            value, truth = operand["value"], number(reference["value"]["bits"])
            if task["definition"]["operation"] == "coverage":
                require(value["kind"] == "interval" and value["closed"] is True, "coverage is a represented closed interval role")
                low, high = number(value["lower_bits"]), number(value["upper_bits"])
                require(low <= high, "ordered exact represented coverage endpoints")
                return self.available(float(low <= truth <= high), actual)
            require(value["kind"] == "scalar", "point metric requires a typed scalar estimate")
            error = number(value["bits"]) - truth
            if math.isfinite(error):
                return self.available(error, actual)
            expected = self.unavailable("EVALUATION_ERROR_FACTOR_UNAVAILABLE", "operation produced a nonfinite binary64 result")
        self.exact(actual, expected, "reasoned unavailable mandatory contribution, never an imputed zero")
        return expected

    def expected_cells(self, producer, plan, accepted, actual_cells):
        groups = {}
        for task in plan["tasks"]:
            groups.setdefault(task["evaluation_revision"]["identity"], []).append(task)
        require(len(groups) == len(actual_cells), "one cell for every source scenario/evaluation revision")
        expected_cells = []
        for (revision, tasks), actual in zip(sorted(groups.items()), actual_cells):
            values, dispositions = [], []
            operands = references = committed = unavailable = 0
            for task in tasks:
                materialized = accepted.get(task["task"]["identity"])
                operand = next(row for frame in producer["frames"] for row in frame["rows"]
                               if row["task"]["task"]["identity"] == task["operand_task"])
                operands += operand["result"]["status"] == "Available"
                exact = Fraction(task["target"]["definition_value"])
                references += math.isfinite(float(exact)) and Fraction(float(exact)) == exact
                if materialized is None:
                    outcome = {"status": "PendingEvaluation", "code": "EVALUATION_NOT_YET_MATERIALIZED",
                               "reason": "original registered task has not committed", "value": None}
                else:
                    outcome = materialized["contribution"]
                    committed += 1
                    if outcome["status"] == "Available":
                        values.append(number(outcome["value"]["bits"]))
                    else:
                        unavailable += 1
                dispositions.append({"unit_index": task["unit_index"], "replicate": task["replicate"],
                    "task_identity": task["task"]["identity"], "contribution_key": task["contribution_key"], "outcome": outcome})
            full = len(values) == len(tasks)
            operation = tasks[0]["definition"]["operation"]
            if full:
                if operation == "rmse":
                    scale = max(map(abs, values))
                    value = 0.0 if scale == 0 else scale * math.sqrt(exact_mean([(x / scale) ** 2 for x in values]))
                else:
                    value = exact_mean(values)
                reduction = self.available(value, actual["reduction_outcome"])
                status, reason, denominator = "Available", "CompleteDeclaredEligibleCohort", len(tasks)
            else:
                reduction, value, status, denominator = None, None, "Withheld", None
                reason = "PendingEvaluation" if committed < len(tasks) else "UnavailableMandatoryContribution"
            expected = {"scenario": tasks[0]["scenario"], "evaluation_name": tasks[0]["definition"]["name"],
                "evaluation_revision": revision, "operation": operation, "population": "eligible",
                "denominator_policy": "complete_declared_eligible_cohort", "missing_operands": "withhold_point_estimate",
                "declared_units": len(tasks), "known_eligible": len(tasks), "known_ineligible": 0, "unknown_eligibility": 0,
                "available_operands": operands, "available_references": references, "committed_evaluations": committed,
                "available_contributions": len(values), "pending_evaluations": len(tasks) - committed,
                "unavailable_contributions": unavailable, "missing_mandatory_contributions": len(tasks) - len(values),
                "status": status, "reason": reason, "denominator": denominator,
                "value": None if reduction is None else reduction["value"], "reduction_outcome": reduction,
                "uncertainty": "NotRequested", "mcse": None, "unit_dispositions": dispositions,
                "nominal_calibration_qualified": False}
            self.exact(actual, expected, "independent complete fixed-cohort metric cell with every reasoned unit disposition")
            expected_cells.append(expected)
        return expected_cells

    def expected_selection(self, producer, plan, accepted, actual):
        require(len(actual) == len(plan["tasks"]), "complete sealed selection retains every original contribution key")
        expected, physical = [], {}
        for task, row in zip(plan["tasks"], actual):
            selection = self.operand_selection(producer, task, row["selection"])
            key_tuple = (task["unit_index"], task["operand_type"]["kind"], task["operand_edge"]["producer"], task["operand_edge"]["port"])
            selected_version = {name: selection[name] for name in ("operand_task", "operand_candidate_identity",
                "operand_commit_identity", "operand_port", "operand_type", "operand_outcome", "reference_target", "reference_outcome")}
            if key_tuple in physical:
                self.exact(selected_version, physical[key_tuple], "shared original role/port operand cannot select different versions across evaluations")
            physical[key_tuple] = selected_version
            committed = accepted.get(task["task"]["identity"])
            item = {"selection_key": key("evaluation_binding", task["evaluation_revision"]["identity"], str(task["unit_index"])),
                "operand_selection_key": self.operand_key(task), "reference_selection_key": self.reference_key(task),
                "contribution_key": task["contribution_key"], "task_identity": task["task"]["identity"],
                "unit_index": task["unit_index"], "scenario": task["scenario"], "replicate": task["replicate"],
                "evaluation_revision": task["evaluation_revision"]["identity"], "evaluation_name": task["definition"]["name"],
                "operation": task["definition"]["operation"], "eligibility": "Eligible", "selection": selection,
                "disposition": "PendingEvaluation" if committed is None else
                    "CommittedAvailable" if committed["contribution"]["status"] == "Available" else "CommittedNumericalUnavailable",
                "candidate_identity": None if committed is None else committed["candidate"]["identity"],
                "commit_identity": None if committed is None else committed["commit"]["identity"],
                "contribution": None if committed is None else committed["contribution"]}
            self.exact(row, item, "exact immutable revision/unit/role/port selection and materialized contribution status")
            expected.append(item)
        require(len({row["selection_key"] for row in expected}) == len(expected) and
                len({row["contribution_key"] for row in expected}) == len(expected), "no duplicated sealed or contribution keys")
        return expected

    @staticmethod
    def operand_key(task):
        return key("selection", str(task["unit_index"]), task["operand_type"]["kind"],
                   task["operand_edge"]["producer"], task["operand_edge"]["port"])

    @staticmethod
    def reference_key(task):
        return key("selection", str(task["unit_index"]), "Reference", task["reference_edge"]["producer"], task["reference_edge"]["port"])

    def expected_operand_map(self, producer, plan, actual):
        require(len(actual) == len({row["selection_key"] for row in actual}), "sealed M_S has one row per original unit/role/port key")
        by_key = {row["selection_key"]: row for row in actual}
        original = {row["task"]["task"]["identity"]: row for frame in producer["frames"] for row in frame["rows"]}
        expected = {}
        for task in plan["tasks"]:
            row = original[task["operand_task"]]
            key_value = self.operand_key(task)
            entry = {"selection_key": key_value, "unit_index": task["unit_index"], "scenario": task["scenario"],
                "replicate": task["replicate"], "role": task["operand_type"]["kind"], "producer": task["operand_edge"]["producer"],
                "port": task["operand_edge"]["port"], "task_identity": task["operand_task"],
                "candidate_identity": row["candidate"]["identity"], "commit_identity": row["cut"]["identity"],
                "type": task["operand_type"], "outcome": {**row["result"], "reason": row["result"].get("reason")},
                "applicability": "OriginalSameUnitAcknowledgedVersion"}
            if key_value in expected:
                self.exact(expected[key_value], entry, "the same original role cannot select two applicable versions")
            expected[key_value] = entry
            key_value = self.reference_key(task)
            require(key_value in by_key, "every required original source reference is explicitly selected")
            entry = {"selection_key": key_value, "unit_index": task["unit_index"], "scenario": task["scenario"],
                "replicate": task["replicate"], "role": "Reference", "producer": task["reference_edge"]["producer"],
                "port": task["reference_edge"]["port"], "task_identity": task["reference_task"]["identity"],
                "candidate_identity": None, "commit_identity": None, "target_identity": task["target"]["identity"],
                "outcome": self.reference_result(task, by_key[key_value]["outcome"]),
                "applicability": "VerifiedSourceDeclarationReference"}
            if key_value in expected:
                self.exact(expected[key_value], entry, "the same source reference key has one exact or reasoned disposition")
            expected[key_value] = entry
        rows = [expected[k] for k in sorted(expected)]
        self.exact(actual, rows, "complete immutable M_S is independently reconstructed from original committed ports and source declarations")
        return rows

    @staticmethod
    def public_cell(cell):
        return {name: value for name, value in cell.items() if name not in ("unit_dispositions", "reduction_outcome")}

    def report_tables(self, plan, snapshot):
        cells = snapshot["descriptor"]["cells"]
        scenarios = sorted({t["scenario"] for t in plan["tasks"]})
        tables = []
        for index, columns in enumerate(plan["report"]["request"]["tables"], 1):
            require(len(columns) == len(set(columns)), "no duplicate source table columns")
            rows = []
            for scenario in scenarios:
                projected = []
                for column in columns:
                    matches = [cell for cell in cells if cell["scenario"] == scenario and cell["evaluation_name"] == column]
                    require(len(matches) == 1, "source table selects exactly one immutable scenario metric")
                    projected.append(self.public_cell(matches[0]))
                rows.append({"scenario": scenario, "cells": projected})
            tables.append({"table_index": index, "columns": columns, "rows": rows})
        return tables

    def producer_projection(self, output):
        audit = loads(output["producer_audit_json"])
        if output["reconciliation_json"] is not None:
            status, cut = "ProducerStudyReconciled", "serial_reconciliation"
        elif audit["steps"]:
            status, cut = "StoppedAfterTask", "task"
        else:
            status, cut = "Registered", "schedule"
        return {"schema": "SimLang-Native-SerialDriver-v1", "status": status, "completed_cut": cut,
            **{field: output[field] for field in ("prepared_json", "registration_json", "schedule_json", "reconciliation_json")},
            "audit_json": output["producer_audit_json"], "repeated_calls": [], "expected_refusals_json": [],
            "discarded_returned_acknowledgement_steps": [], "qualification_only": True,
            "production_dispatch_authorized": False, "scientific_units_completed": 0, "reports": 0, "resume_authorized": False}

    def inspect_evaluation(self, name, output, source, root, label, frozen=None, account=True):
        fields = {"schema", "native_version", "status", "boundary", "store_path", "prepared_json", "registration_json",
                  "schedule_json", "reconciliation_json", "producer_audit_json", "evaluation_plan_json", "audit_json",
                  "snapshot_json", "report_json", "report_status_json", "retained_snapshot_json", "retained_report_json",
                  "retained_report_status_json", "calls", "refusals"}
        require(fields <= set(output) <= fields | {"retained_snapshot_bytes_unchanged", "retained_report_bytes_unchanged"},
                "complete private evaluation driver evidence surface")
        require(output["schema"] == "SimLang-EvaluationDriver-v1" and output["native_version"] == VERSION,
                "exact development evaluation driver version")
        producer = self.inspect_producers(name + "/producer", self.producer_projection(output), source, root, label,
                                          frozen=frozen, account=account)
        common, store, p = producer["common"], producer["common"]["store"], producer["common"]["p"]
        require(str(store) == output["store_path"], "driver exposes only its original source-selected store")
        raw_plan = self.private_file(store / "EVALUATION-PLAN.json")
        require(raw_plan == output["evaluation_plan_json"].encode(), "exact original bound evaluation plan bytes")
        audit = loads(output["audit_json"])
        plan = self.task_plan(producer, loads(raw_plan))
        self.exact(audit["plan"], plan["plan"], "audit retains original bound plan")
        self.exact(audit["resource_admission"], plan["resources"], "audit retains complete preflight admission")
        expected_files = set(producer["expected_files"]) | {"EVALUATION-PLAN.json"}
        records, evaluations = [], {}

        def file(name, expected):
            raw = self.private_file(store / name)
            require(len(raw) <= 2 * 1024 * 1024, "registered new-layer metadata record ceiling")
            self.exact(loads(raw), expected, "private original file equals its exact retained audit record: " + name)
            expected_files.add(name)
            return expected

        if audit["registration"] is not None:
            records.append(file("EVALUATION-REGISTRATION.json", audit["registration"]))
        for index, row in enumerate(audit["evaluations"], 1):
            require(set(row) == {"request", "begin", "candidate", "commit"}, "complete original evaluation transition evidence")
            for stage in ("BEGIN", "CANDIDATE", "COMMIT"):
                file(f"EVALUATION-{index:06}-{stage}.json", row[stage.lower()])
            records += [row["begin"], row["commit"]]
            require(row["request"]["cursor"] == index, "exact acknowledged evaluation prefix, never arrival order")
            evaluations[index] = row
        for index, row in enumerate(audit["unit_closures"], 1):
            records.append(file(f"UNIT-{index:06}-EVALUATION-CLOSURE.json", row))
        for index, row in enumerate(audit["snapshots"], 1):
            records.append(file(f"SNAPSHOT-{index:06}.json", row))
        for index, row in enumerate(audit["reports"], 1):
            records.append(file(f"REPORT-{index:06}.json", row))
        require({path.name for path in store.iterdir()} == expected_files,
                "complete union: no omitted producer/evaluation/snapshot/report record, orphan, replacement occurrence or extra record")
        total_bytes = len(self.private_file(root / "ROOT.json")) + sum(len(self.private_file(store / name)) for name in expected_files)
        require(total_bytes == producer["actual_bytes"] and total_bytes <= plan["resources"]["complete_history_byte_upper_bound"] and
                len(expected_files) + 1 <= plan["resources"]["complete_retained_records"],
                "every retained record and byte fits the complete pre-admitted plan")
        require(audit["active_attempt"] is None and audit["pending_publication"] is None and
                audit["additional_publication_unconfirmed"] is False and audit["held_reason"] is None,
                "normal inspection cut contains only acknowledged original transitions")
        accepted, closures, snapshots, reports, event_rows = {}, [], [], [], []
        materialization, active, registered = 0, None, False
        ordinal, tip = producer["ordinal"], producer["tip"]
        for record in sorted(records, key=lambda x: x["descriptor"]["event_ordinal"]):
            d = record["descriptor"]
            schema = d["schema"]
            core = {"schema": schema, "profile": PROFILE, "evaluation_plan": plan["plan"]["identity"],
                    "event_ordinal": ordinal + 1, "predecessor": tip}
            require(producer["completed_serial"], "complete original producer reconciliation precedes every evaluation event")
            if schema == "EvaluationRegistration":
                require(not registered and not accepted and active is None, "one evaluation registration at original producer cut")
                extra = {"producer_reconciliation": producer["reconciliation"], "binding_identity": p["source_inspection_binding"],
                    "evaluation_order": [t["task"]["identity"] for t in plan["tasks"]], "unit_count": len(producer["units"]),
                    "evaluation_task_count": len(plan["tasks"]),
                    "partial_snapshot_profile": "complete_producers_then_acknowledged_evaluation_prefix"}
                registered = True
            elif schema == "EvaluationBEGIN":
                require(registered and active is None, "one active acknowledged metric attempt")
                cursor = len(accepted) + 1
                task = plan["tasks"][cursor - 1]
                require(task["unit_index"] <= len(closures) + 1, "every preceding original unit is durably closed")
                request = {"owner": common["registration"]["identity"], "evaluation_plan": plan["plan"]["identity"],
                           "cursor": cursor, "task_identity": task["task"]["identity"]}
                selection = self.operand_selection(producer, task, d["selection"])
                extra = {"request": request, "task_identity": task["task"]["identity"],
                         "evaluation_revision": task["evaluation_revision"]["identity"],
                         "contribution_key": task["contribution_key"], "attempt": 1, "selection": selection}
                row = evaluations[cursor]
                self.exact(row["request"], request, "original opaque request selects exact plan/task/cursor/owner")
                contribution = self.contribution(task, selection, row["candidate"]["descriptor"]["result"])
                candidate = {"schema": "SimLang-EvaluationCandidate-v1", "profile": PROFILE,
                    "numerical_profile": NUMERICAL_PROFILE, "evaluation_plan": plan["plan"]["identity"],
                    "request": request, "begin_identity": record["identity"], "task_identity": task["task"]["identity"],
                    "unit_index": task["unit_index"], "scenario": task["scenario"], "replicate": task["replicate"],
                    "evaluation_revision": task["evaluation_revision"]["identity"], "contribution_key": task["contribution_key"],
                    "contribution_role": "closed_interval_membership" if task["definition"]["operation"] == "coverage" else "signed_error_factor",
                    "selection": selection, "eligibility": "Eligible", "result": contribution,
                    "primitive_words_consumed": 0, "method_invocations": 0}
                self.envelope(row["candidate"], "simlang/evaluation/candidate/v1", candidate,
                              "metric candidate preserves exact source role/reference and independently computed contribution")
                active = {"task": task, "row": row, "contribution": contribution}
            elif schema == "EvaluationCOMMIT":
                require(active is not None, "a durable metric commit requires its exact original BEGIN")
                task, row, contribution = active["task"], active["row"], active["contribution"]
                materialization += 1
                extra = {"request": row["request"], "task_identity": task["task"]["identity"],
                    "begin_identity": row["begin"]["identity"], "candidate_identity": row["candidate"]["identity"],
                    "contribution_key": task["contribution_key"], "evaluation_revision": task["evaluation_revision"]["identity"],
                    "result": contribution, "eligibility": "Eligible", "materialization_revision": materialization,
                    "acknowledged_original_version": True}
                require(task["task"]["identity"] not in accepted, "a contribution key cannot be counted twice")
                accepted[task["task"]["identity"]] = {**row, "task": task, "contribution": contribution}
                active = None
            elif schema == "UnitEvaluationClosure":
                require(registered and active is None, "unit closure has no unresolved attempt")
                unit = len(closures) + 1
                tasks = [task for task in plan["tasks"] if task["unit_index"] == unit]
                require(tasks and all(task["task"]["identity"] in accepted for task in tasks),
                        "unit closure requires every original metric task terminal")
                producer_tasks = [row for row in producer["reconciliation"]["descriptor"]["tasks"]
                                  if row["unit_index"] == unit and row["role"] != "Evaluation"]
                require(all(row["state"] == ("VerifiedDeclaration" if row["role"] == "Declaration" else "Committed")
                            for row in producer_tasks), "unit closure requires every original declaration and producer terminal")
                contributions = [accepted[task["task"]["identity"]] for task in tasks]
                unavailable = sum(row["contribution"]["status"] != "Available" for row in contributions)
                unavailable_producers = sum(row["outcome"] == "NumericalUnavailable" for row in producer_tasks)
                original = producer["units"][unit - 1]["registered"]
                require(len(producer_tasks) + len(tasks) == len(original) and
                        {row["task_identity"] for row in producer_tasks} | {task["task"]["identity"] for task in tasks} ==
                        {task["identity"] for task in original}, "complete disjoint original unit task partition at closure")
                materialization += 1
                extra = {"unit_index": unit, "producer_reconciliation_identity": producer["reconciliation"]["identity"],
                    "producer_and_declaration_tasks": producer_tasks,
                    "evaluation_commits": [row["commit"] for row in contributions],
                    "status": "CompletedWithUnavailable" if unavailable or unavailable_producers else "CompletedAvailable",
                    "unavailable_evaluation_tasks": unavailable, "unavailable_producer_tasks": unavailable_producers,
                    "unresolved_attempts": 0, "materialization_revision": materialization, "scientific_units_completed": unit}
                closures.append(record)
            elif schema == "ImmutableSnapshot":
                require(registered and active is None, "snapshot seals an idle original evaluation prefix")
                pending_unit = len(closures) + 1
                next_tasks = [t for t in plan["tasks"] if t["unit_index"] == pending_unit]
                require(not next_tasks or not all(t["task"]["identity"] in accepted for t in next_tasks),
                        "snapshot cannot skip a required complete-unit closure")
                require(not any(s["descriptor"]["materialization_revision"] == materialization for s in snapshots),
                        "same scientific cut replays its original immutable seal")
                complete = len(accepted) == len(plan["tasks"]) and len(closures) == len(producer["units"])
                extra = {"label": plan["report"]["request"]["snapshot"], "version": len(snapshots) + 1,
                    "materialization_revision": materialization, "report_request_identity": p["report_request"],
                    "source_identity": p["source"], "scientific_plan_identity": p["scientific_plan"],
                    "binding_identity": p["source_inspection_binding"],
                    "operand_map": self.expected_operand_map(producer, plan, d["operand_map"]),
                    "selection": self.expected_selection(producer, plan, accepted, d["selection"]),
                    "cells": self.expected_cells(producer, plan, accepted, d["cells"]), "unit_closures": list(closures),
                    "registered_units": len(producer["units"]), "scientific_units_completed": len(closures),
                    "evaluation_tasks_completed": len(accepted), "registered_evaluation_tasks": len(plan["tasks"]),
                    "completion": "CompleteEvaluationRoster" if complete else "PartialEvaluationPrefix",
                    "selection_policy": "one_original_authenticated_operand_version_per_unit_role_port", "resume_authorized": False}
                snapshots.append(record)
            elif schema == "ScientificReport":
                require(registered and active is None, "report projection invokes no unresolved scientific task")
                selected = [s for s in snapshots if s["identity"] == d["snapshot_identity"]]
                require(len(selected) == 1, "report binds exactly one original immutable snapshot")
                snapshot = selected[0]
                s = snapshot["descriptor"]
                require(not any(r["descriptor"]["snapshot_identity"] == snapshot["identity"] for r in reports),
                        "report repetition cannot mint a second report for the same snapshot")
                extra = {"report_version": len(reports) + 1, "report_request_identity": p["report_request"],
                    "study": plan["report"]["request"]["study"], "snapshot_identity": snapshot["identity"],
                    "snapshot_label": plan["report"]["request"]["snapshot"], "snapshot_version": s["version"],
                    "materialization_revision": s["materialization_revision"], "source_identity": p["source"],
                    "scientific_plan_identity": p["scientific_plan"], "binding_identity": p["source_inspection_binding"],
                    "numerical_profile": NUMERICAL_PROFILE, "tables": self.report_tables(plan, snapshot),
                    "scientific_units_completed": s["scientific_units_completed"], "evaluation_tasks_completed": s["evaluation_tasks_completed"],
                    "completion": s["completion"], "disclosure": "requested_aggregate_cells_and_cohort_counts",
                    "authority": "immutable_historical_record_current_use_requires_original_owner_verification",
                    "nominal_calibration_qualified": False, "resume_authorized": False}
                reports.append(record)
            else:
                raise AssertionError("unregistered evaluation journal record: " + schema)
            self.envelope(record, "simlang/evaluation/" + schema + "/v1", {**core, **extra},
                          "complete source-derived " + schema + " record semantics")
            event_rows.append({"ordinal": ordinal + 1, "identity": record["identity"], "predecessor": tip, "kind": schema})
            ordinal, tip = ordinal + 1, record["identity"]
        require(active is None and len(accepted) == len(evaluations), "all acknowledged evaluation records have one matched commit")
        if not registered:
            ordinal, tip = 0, ""
        expected_audit = {"schema": "SimLang-EvaluationAudit-v1", "profile": PROFILE, "numerical_profile": NUMERICAL_PROFILE,
            "current_access_verified": True, "plan": plan["plan"], "resource_admission": plan["resources"],
            "registration": audit["registration"], "producer_audit_json": audit["producer_audit_json"],
            "evaluations": audit["evaluations"], "active_attempt": None, "pending_publication": None,
            "unit_closures": closures, "snapshots": snapshots, "reports": reports,
            "event_ordinal": ordinal, "event_tip": tip, "materialization_revision": materialization,
            "registered_units": len(producer["units"]), "registered_evaluation_tasks": len(plan["tasks"]),
            "evaluation_begins_acknowledged": len(accepted), "evaluation_invocations": len(accepted),
            "evaluation_candidates_materialized": len(accepted), "evaluation_tasks_completed": len(accepted),
            "acknowledged_contributions": len(accepted),
            "available_contributions": sum(a["contribution"]["status"] == "Available" for a in accepted.values()),
            "committed_evaluation_task_versions": len(accepted), "additional_publication_unconfirmed": False,
            "scientific_units_completed": len(closures), "snapshots_sealed": len(snapshots), "reports_issued": len(reports),
            "snapshot_aggregate_reductions": sum(cell["available_contributions"] == cell["declared_units"]
                for snapshot in snapshots for cell in snapshot["descriptor"]["cells"]),
            "report_aggregate_reductions": 0,
            "exact_evaluation_replays": 0, "exact_snapshot_replays": 0, "exact_report_replays": 0, "exact_unit_closure_replays": 0,
            "evaluation_primitive_words_consumed": 0, "evaluation_method_invocations": 0,
            "retained_history_bytes": total_bytes, "held_reason": None, "resume_authorized": False, "recovered_executions": 0}
        if output["calls"]:
            require(len(output["calls"]) == 4 and accepted and closures and snapshots and reports,
                    "complete actual late replay control inventory")
            targets = [next(iter(accepted.values()))["commit"], closures[0], snapshots[-1], reports[-1]]
            for raw, expected in zip(output["calls"], targets):
                self.exact(loads(raw), expected, "late exact replay returns original disposition bytes and identity")
                path = store / ("EVALUATION-000001-COMMIT.json" if expected is targets[0] else
                    "UNIT-000001-EVALUATION-CLOSURE.json" if expected is targets[1] else
                    f"SNAPSHOT-{len(snapshots):06}.json" if expected is targets[2] else f"REPORT-{len(reports):06}.json")
                require(raw.encode() == self.private_file(path), "late replay is byte-identical original committed record")
            for field in ("exact_evaluation_replays", "exact_snapshot_replays", "exact_report_replays", "exact_unit_closure_replays"):
                expected_audit[field] = 1
        self.exact(audit, expected_audit, "full independent actual-work audit and complete evaluation prefix")
        historical_producer = {**producer["audit"], "current_access_verified": False,
                              "tasks": self.task_rows(producer["plan"], producer["accepted"], usable=False)}
        self.exact(loads(audit["producer_audit_json"]), historical_producer,
                   "new layer retains the exact original producer work without claiming renewed producer authority")
        inspected = {"name": name, "output": output, "producer": producer, "plan": plan, "audit": audit,
                     "accepted": accepted, "closures": closures, "snapshots": snapshots, "reports": reports,
                     "expected_files": expected_files, "bytes": total_bytes, "event_rows": event_rows,
                     "materialization_revision": materialization, "source": source, "root": root, "label": label}
        self.check_exports(inspected)
        if frozen is not None:
            self.compare_cells_to_r(inspected, frozen)
        if account:
            work = {key: 0 for key in WORK_KEYS}
            for field in ("generator_invocations", "primitive_words_consumed", "normal_transformations", "sampled_scalars",
                          "consumer_invocations", "observation_invocations", "declared_method_invocations", "role_outputs_committed"):
                work[field] = producer["work"][field]
            work.update(producer_task_commits=len(producer["accepted"]), producer_unit_reconciliations=len(producer["unit_cuts"]),
                producer_study_reconciliations=int(producer["completed_serial"]), evaluation_begins=len(accepted),
                evaluation_invocations=len(accepted), evaluation_candidates=len(accepted), evaluation_commits=len(accepted),
                available_contributions=expected_audit["available_contributions"],
                unavailable_contributions=len(accepted) - expected_audit["available_contributions"],
                unit_evaluation_closures=len(closures), available_unit_closures=sum(c["descriptor"]["status"] == "CompletedAvailable" for c in closures),
                unavailable_unit_closures=sum(c["descriptor"]["status"] == "CompletedWithUnavailable" for c in closures),
                snapshots=len(snapshots), reports=len(reports), evaluation_replays=expected_audit["exact_evaluation_replays"],
                snapshot_aggregate_reductions=expected_audit["snapshot_aggregate_reductions"],
                closure_replays=expected_audit["exact_unit_closure_replays"], snapshot_replays=expected_audit["exact_snapshot_replays"],
                report_replays=expected_audit["exact_report_replays"])
            self.evaluation_work.append({"case": name, **work})
        return inspected

    def custody_control(self, name, source, mode, target, replace=False):
        self.budget()
        root = self.root(name)
        arguments = [str(self.binary), mode, str(source), str(root), name]
        if mode == "hold-before-next-evaluation":
            arguments += ["--evaluations", "1"]
        before, start = inventory(root), time.monotonic()
        child = subprocess.Popen(arguments, cwd=self.cwd, env=self.environment, stdin=subprocess.PIPE,
                                 stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        initial, stdout, stderr, extras = b"", b"", b"", {}
        try:
            initial = invocation.Harness.first_line(self, child)
            inspected = self.inspect_evaluation(name, loads(initial), source, root, name)
            extras["root_inventory_at_verified_boundary"] = inventory(root)
            paths = list(root.rglob(target))
            require(len(paths) == 1, "one exact original record selected for live custody control")
            path = paths[0]
            original, old_stamp = path.read_bytes(), serial.stamp(path)
            (self.output / "processes" / (name + ".original-record.json")).write_bytes(original)
            if replace:
                replacement = path.with_suffix(".replacement")
                replacement.write_bytes(original)
                replacement.chmod(0o600)
                replacement.replace(path)
                require(serial.stamp(path) != old_stamp, "identical-byte replacement really changes the retained original inode")
            else:
                path.write_bytes(original + b" ")
            extras["deliberate_mutation"] = {"path": str(path), "kind": "identical_bytes_new_inode" if replace else "append_whitespace",
                "original_sha256": sha_bytes(original), "changed_sha256": sha(path), "original_stamp": old_stamp,
                "changed_stamp": serial.stamp(path)}
            changed = inventory(root)
            stdout, stderr = child.communicate(input=b"\n", timeout=self.eprofile["resource_limits"]["child_timeout_seconds"])
            extras["changed_inventory_preserved"] = inventory(root) == changed
        except Exception as error:
            child.kill()
            tail, errors = child.communicate()
            stdout += tail
            stderr += errors
            extras.update(aborted=True, abort_reason=str(error))
            self.retain(name, arguments, initial + stdout, stderr, child.returncode, time.monotonic() - start, before, root, extras)
            raise
        self.retain(name, arguments, initial + stdout, stderr, child.returncode, time.monotonic() - start, before, root, extras)
        require(child.returncode == 2 and stdout == b"" and extras["changed_inventory_preserved"],
                "custody loss refuses new dispatch/seal/report and preserves all original records plus the deliberate mutation")
        error = loads(stderr)
        require(error["status"] == "Refused" and error["current_access_authorized"] is False and
                error["resume_authorized"] is False and isinstance(error["audit"], dict),
                "live original owner returns a reasoned refusal with historical work evidence")
        audit = error["audit"]
        require(audit["current_access_verified"] is False and audit["held_reason"] is not None,
                "current authority remains held after original custody loss")
        for field in ("plan", "registration", "evaluations", "unit_closures", "snapshots", "reports", "event_ordinal",
            "event_tip", "materialization_revision", "registered_units", "registered_evaluation_tasks", "evaluation_begins_acknowledged",
            "evaluation_invocations", "evaluation_candidates_materialized", "evaluation_tasks_completed", "acknowledged_contributions",
            "available_contributions", "committed_evaluation_task_versions", "scientific_units_completed", "snapshots_sealed",
            "reports_issued", "snapshot_aggregate_reductions", "report_aggregate_reductions",
            "evaluation_primitive_words_consumed", "evaluation_method_invocations", "recovered_executions"):
            self.exact(audit[field], inspected["audit"][field], "refusal preserves actual positive work and original immutable history: " + field)
        before_producer = loads(inspected["audit"]["producer_audit_json"])
        after_producer = loads(audit["producer_audit_json"])
        for field in ("generator_invocations", "primitive_words_consumed", "normal_transform_calls", "consumer_invocations",
                      "method_invocations", "native_generator_committed_task_versions", "native_consumer_committed_task_versions",
                      "event_ordinal", "event_tip", "recovered_executions"):
            self.exact(after_producer[field], before_producer[field], "custody refusal does not erase or repeat producer work")
        control = {"case": name, "mode": mode, "record": target, "kind": extras["deliberate_mutation"]["kind"],
            "refusal_code": error["code"], "evaluation_commits_retained": len(inspected["accepted"]),
            "unit_closures_retained": len(inspected["closures"]), "snapshots_retained": len(inspected["snapshots"]),
            "reports_retained": len(inspected["reports"]), "no_later_dispatch_or_publication": True,
            "actual_positive_work_preserved": True}
        self.custody_checks.append(control)
        self.cases.append({"name": name, "mode": mode, "returncode": 2, "status": "PASS", "code": error["code"]})

    def semantic_controls(self, complete, partial):
        plan = complete["plan"]["plan"]["descriptor"]["plan"]
        first = next(iter(complete["accepted"].values()))
        closure = complete["closures"][0]
        unavailable = self.unavailable_evaluation["closures"][0]
        snapshot, report = complete["snapshots"][-1], complete["reports"][-1]
        partial_snapshot, partial_report = partial["snapshots"][0], partial["reports"][0]
        controls = []

        def add(name, original, domain, mutate):
            controls.append((name, original, domain, mutate))

        for name, mutate in {
            "plan_omits_unit_metric": lambda d: d["tasks"].pop(),
            "plan_changes_role": lambda d: d["tasks"][0]["operand_type"].__setitem__("kind", "confidence_set"),
            "plan_changes_reference_target_same_value": lambda d: d["tasks"][0]["target"].__setitem__("identity", "unregistered-same-value-target"),
            "plan_changes_registered_order": lambda d: d["evaluation_order"].reverse(),
            "plan_understates_reservation": lambda d: d.__setitem__("additional_retained_records", 1),
        }.items():
            add(name, plan, "simlang/evaluation/plan/v1", mutate)
        for name, mutate in {
            "begin_wrong_unit": lambda d: d.__setitem__("task_identity", complete["plan"]["tasks"][-1]["task"]["identity"]),
            "begin_wrong_role_port": lambda d: d["selection"].__setitem__("operand_port", "standard_error"),
            "begin_wrong_reference_target": lambda d: d["selection"]["reference_target"].__setitem__("identity", "same-zero-wrong-target"),
            "begin_wrong_selected_version": lambda d: d["selection"].__setitem__("operand_commit_identity", "0" * 64),
        }.items():
            add(name, first["begin"], "simlang/evaluation/EvaluationBEGIN/v1", mutate)
        for name, mutate in {
            "candidate_wrong_contribution": lambda d: d["result"]["value"].update(bits=bits(0), display="0"),
            "candidate_wrong_role": lambda d: d.__setitem__("contribution_role", "closed_interval_membership"),
            "candidate_wrong_unit": lambda d: d.__setitem__("unit_index", 2),
            "candidate_false_eligibility": lambda d: d.__setitem__("eligibility", "Ineligible"),
            "candidate_claims_primitive": lambda d: d.__setitem__("primitive_words_consumed", 1),
        }.items():
            add(name, first["candidate"], "simlang/evaluation/candidate/v1", mutate)
        for name, mutate in {
            "commit_wrong_contribution_key": lambda d: d.__setitem__("contribution_key", "attempt-arrival-1"),
            "commit_wrong_revision": lambda d: d.__setitem__("evaluation_revision", "0" * 64),
            "commit_wrong_candidate": lambda d: d.__setitem__("candidate_identity", "0" * 64),
            "commit_wrong_ordinal": lambda d: d.__setitem__("event_ordinal", d["event_ordinal"] + 1),
        }.items():
            add(name, first["commit"], "simlang/evaluation/EvaluationCOMMIT/v1", mutate)
        for name, original, mutate in (
            ("closure_drops_declaration", closure, lambda d: d["producer_and_declaration_tasks"].pop()),
            ("closure_drops_metric", closure, lambda d: d["evaluation_commits"].pop()),
            ("closure_fabricates_available", unavailable, lambda d: d.update(status="CompletedAvailable", unavailable_evaluation_tasks=0)),
            ("closure_overstates_completed_units", closure, lambda d: d.__setitem__("scientific_units_completed", 4)),
        ):
            add(name, original, "simlang/evaluation/UnitEvaluationClosure/v1", mutate)
        for name, original, mutate in (
            ("snapshot_omits_selection", snapshot, lambda d: d["selection"].pop()),
            ("snapshot_duplicates_key", snapshot, lambda d: d["selection"].append(copy.deepcopy(d["selection"][0]))),
            ("snapshot_omits_operand_map", snapshot, lambda d: d["operand_map"].pop()),
            ("snapshot_substitutes_operand_version", snapshot,
                lambda d: next(row for row in d["operand_map"] if row["role"] != "Reference").__setitem__("commit_identity", "0" * 64)),
            ("snapshot_changes_fixed_eligibility", snapshot, lambda d: d["cells"][0].update(known_eligible=3, unknown_eligibility=1)),
            ("snapshot_survivor_denominator", snapshot, lambda d: d["cells"][0].__setitem__("denominator", 3)),
            ("snapshot_imputes_pending", partial_snapshot,
                lambda d: d["cells"][0].update(status="Available", denominator=1, value={"kind": "scalar", "bits": bits(0), "display": "0", "exact": None})),
            ("snapshot_mints_mcse", snapshot, lambda d: d["cells"][0].__setitem__("mcse", {"bits": bits(0.1)})),
        ):
            add(name, original, "simlang/evaluation/ImmutableSnapshot/v1", mutate)
        for name, original, mutate in (
            ("report_wrong_snapshot", report, lambda d: d.__setitem__("snapshot_identity", "0" * 64)),
            ("report_wrong_request", report, lambda d: d.__setitem__("report_request_identity", "0" * 64)),
            ("report_reorders_columns", report, lambda d: d["tables"][0]["columns"].reverse()),
            ("report_leaks_private_unit_operands", report, lambda d: d.__setitem__("operand_map", snapshot["descriptor"]["operand_map"])),
            ("report_forges_current_authority", report, lambda d: d.__setitem__("authority", "Current")),
            ("report_hides_withheld_cell", partial_report, lambda d: d["tables"][0]["rows"][0]["cells"].pop()),
        ):
            add(name, original, "simlang/evaluation/ScientificReport/v1", mutate)
        require(len(controls) == 36 and len({name for name, *_ in controls}) == 36, "registered semantic control inventory")
        for name, original, domain, mutate in controls:
            # Each original descriptor already passed complete source-derived
            # reconstruction above. Correct outer identities are recomputed;
            # refusal must therefore come from the normative semantic object.
            self.semantic_mutation(name, original, domain, mutate,
                lambda altered, domain=domain, original=original: self.envelope(altered, domain, original["descriptor"],
                    "independently source-reconstructed " + name + " semantics"))

    def execute(self):
        mean, normal = (self.repo / name for name in self.eprofile["primary_sources"])
        primary_counts = {field: 0 for field in self.eprofile["primary_counts"]}
        primary = []
        for fixture, source in (("sample_mean", mean), ("normal_location_variance", normal)):
            _, result = self.run_evaluation(fixture + "_complete_evaluation", source, frozen=fixture)
            counts = self.source_counts(result["producer"]["units"])
            counts["evaluation_tasks"] = counts.pop("deferred_evaluation_tasks")
            counts.update(evaluation_contributions=len(result["accepted"]), unit_evaluation_closures=len(result["closures"]),
                          scenario_metric_cells=len(result["snapshots"][-1]["descriptor"]["cells"]))
            for field in primary_counts:
                primary_counts[field] += counts[field]
            primary.append(result)
        self.exact(primary_counts, self.eprofile["primary_counts"], "complete unchanged primary source roster and all evaluated scientific cells")
        require(self.frozen_sample_checks == 64 and len(self.output_comparisons) == 52,
                "every original primary sample and procedure scalar/endpoint retains its unchanged R comparator")
        self.numeric_controls()
        partial_results = []
        for name, source, count in (("empty_evaluation_prefix", mean, 0), ("one_evaluation_prefix", mean, 1),
                                    ("one_complete_scenario_prefix", normal, 12)):
            _, result = self.run_evaluation(name, source, mode="partial-and-final", evaluations=count)
            partial_results.append(result)
        cells = partial_results[-1]["snapshots"][0]["descriptor"]["cells"]
        require(sum(c["status"] == "Available" for c in cells) == 3 and sum(c["status"] == "Withheld" for c in cells) == 3,
                "complete independent first-scenario metrics can publish while untouched scenario cohorts remain withheld")
        output, replayed = self.run_evaluation("late_exact_replays", mean, mode="replay")
        require(len(output["calls"]) == 4 and len(replayed["accepted"]) == 8 and len(replayed["closures"]) == 4 and
                len(replayed["snapshots"]) == len(replayed["reports"]) == 1,
                "four original opaque replay APIs add no scientific work or new publications")
        self.replay_checks.append({"case": "late_exact_replays", "evaluation_replays": 1, "unit_closure_replays": 1,
                                  "snapshot_replays": 1, "report_replays": 1, "additional_scientific_work": 0})
        self.source_controls(mean, normal)
        self.scope_controls(mean)
        self.exit_controls(mean)
        for mode, corrupt_target, replace_target in (
            ("hold-before-next-evaluation", "UNIT-000001-CANDIDATE.json", "UNIT-000001-BEGIN.json"),
            ("hold-before-seal", "EVALUATION-000001-CANDIDATE.json", "EVALUATION-000001-COMMIT.json"),
            ("hold-after-snapshot", "SNAPSHOT-000001.json", "SNAPSHOT-000001.json"),
            ("hold-after-report", "REPORT-000001.json", "REPORT-000001.json"),
        ):
            self.custody_control(mode.replace("-", "_") + "_corruption", mean, mode, corrupt_target)
            self.custody_control(mode.replace("-", "_") + "_replacement", mean, mode, replace_target, replace=True)
        self.semantic_controls(primary[0], partial_results[1])
        inventory_counts = {"primary_studies": len(self.primary_evaluations), "typed_numeric_controls": len(self.component_work),
            "immutable_snapshot_controls": len(self.snapshot_checks), "custody_controls": len(self.custody_checks),
            "semantic_mutations": len(self.mutations), "process_exit_controls": len(self.exit_checks),
            "reopen_after_exit_controls": sum(case["name"].endswith("_fresh_reopen_refused") for case in self.cases),
            "replay_controls": len(self.replay_checks), "scope_refusal_controls": len(self.scope_checks),
            "registration_controls": 1, "source_controls": len(self.source_checks), "native_processes": len(self.processes)}
        self.exact(inventory_counts, self.eprofile["control_inventory"], "complete exact preregistered control inventory")
        require(len(self.processes) == len(self.cases) == len(self.evaluation_work) and
                {row["case"] for row in self.evaluation_work} == {row["name"] for row in self.processes},
                "every physical native process has one independently attributed work row, including failures and exits")
        totals = {field: sum(row[field] for row in self.evaluation_work) for field in WORK_KEYS}
        for field in ("report_generator_invocations", "report_consumer_invocations", "report_evaluation_invocations", "report_aggregate_reductions",
                      "consumer_primitive_words", "recovered_executions", "original_campaign_units"):
            require(totals[field] == 0, "explicit excluded new effect: " + field)
        require(totals["evaluation_begins"] == totals["evaluation_invocations"] == totals["evaluation_candidates"] ==
                totals["evaluation_commits"] == totals["available_contributions"] + totals["unavailable_contributions"],
                "every actual evaluation invocation has its exact acknowledged original contribution disposition")
        require(totals["unit_evaluation_closures"] == totals["available_unit_closures"] + totals["unavailable_unit_closures"],
                "all terminal unit closure outcomes remain explicitly partitioned")
        component_totals = {field: sum(row[field] for row in self.component_work) for field in self.component_work[0] if field != "case"}
        reference_comparison = {"primary_source_cells": 8, "component_control_dispositions": 33,
            "available_component_numeric_parity": sum(row["scope"] == "reducer_component_control" and row["counts_as_R_numeric_parity"] for row in self.numeric_comparisons),
            "numerically_different_characterizations": sum(not row["counts_as_R_numeric_parity"] for row in self.numeric_comparisons),
            "native_finite_carrier_refusals": component_totals["finite_carrier_refusals"]}
        report = {"schema": "SimLang-M1-EvaluationReports-IndependentVerification-v1", "status": "PASS",
            "native_version_expected": VERSION, "binary_sha256": sha(self.binary),
            "verifier_sha256": sha(HERE / "verify_evaluation_reports.py"),
            "qualification_profile_sha256": sha(HERE / "qualification_profile.json"),
            "r_realization_sha256": sha(self.reference_path), "frozen_reduction_reference_sha256": sha(self.evaluation_reference_path),
            "evaluation_cases_sha256": self.evaluation_reference["evaluation_cases_sha256"], "frozen_r_compared": True,
            "primary_counts": primary_counts, "primary_studies": self.primary_evaluations,
            "primary_operand_map_entries": sum(len(x["snapshots"][-1]["descriptor"]["operand_map"]) for x in primary),
            "native_processes": len(self.processes), "cases": self.cases, "control_inventory": inventory_counts,
            "evaluation_case_work": self.evaluation_work, "all_evaluation_work": totals,
            "typed_numeric_controls": [case for case in self.cases if case["mode"] == "reduce"],
            "registration_controls": [case for case in self.cases if case["name"] == "registration_without_dispatch"],
            "reopen_after_exit_controls": [case for case in self.cases if case["name"].endswith("_fresh_reopen_refused")],
            "numerical_component_case_work": self.component_work, "numerical_component_work": component_totals,
            "frozen_reducer_work": self.evaluation_reference["call_counts"],
            "frozen_r_comparison": reference_comparison, "numeric_comparisons": self.numeric_comparisons,
            "independent_identity_checks": self.serial_identities + self.identity_checks,
            "evaluation_identity_checks": self.evaluation_identity_checks,
            "semantic_mutations": self.mutations, "custody_controls": self.custody_checks,
            "immutable_snapshot_controls": self.snapshot_checks, "process_exit_controls": self.exit_checks,
            "replay_controls": self.replay_checks, "scope_refusal_controls": self.scope_checks, "source_controls": self.source_checks,
            "source_sample_comparisons": self.frozen_sample_checks, "source_role_endpoint_comparisons": len(self.output_comparisons),
            "all_original_source_gates_unchanged": True, "all_attempts_retained": True,
            "original_campaign_units": 0, "public_run_qualified": False, "general_recovery_qualified": False,
            "nominal_coverage_calibration_qualified": False, "new_uncertainty_qualified": False,
            "elapsed_seconds": time.monotonic() - self.started}
        write_json(self.output / "verification.json", report)
        return report


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("repo", "binary", "r-reference", "evaluation-reference", "output"):
        parser.add_argument("--" + name, type=Path, required=True)
    args = parser.parse_args()
    repo, binary, reference, evaluation_reference, output = (value.resolve() for value in
        (args.repo, args.binary, args.r_reference, args.evaluation_reference, args.output))
    require(not output.is_relative_to(repo), "qualification evidence stays outside source checkout")
    output.mkdir(mode=0o700, parents=True, exist_ok=True)
    require(not any(output.iterdir()), "fresh evidence directory preserves every earlier failed attempt")
    for filename in ("verify_evaluation_reports.py", "build_evaluation_cases.py", "qualification_profile.json", "numerical_registration.md"):
        (output / filename).write_bytes((HERE / filename).read_bytes())
    harness = None
    try:
        harness = Harness(repo, binary, reference, evaluation_reference, output)
        report = harness.execute()
    except Exception as error:
        failure = {"schema": "SimLang-M1-EvaluationReports-IndependentVerification-v1", "status": "FAIL",
            "error_type": type(error).__name__, "error": str(error), "all_attempts_retained": True,
            "binary_sha256": sha(binary) if binary.exists() else None,
            "qualification_profile_sha256": sha(HERE / "qualification_profile.json"),
            "r_realization_sha256": sha(reference), "frozen_reduction_reference_sha256": sha(evaluation_reference)}
        if harness is not None:
            failure.update(native_processes=len(harness.processes), cases=harness.cases,
                evaluation_case_work=harness.evaluation_work,
                independently_verified_work_to_failure={field: sum(row[field] for row in harness.evaluation_work) for field in WORK_KEYS},
                raw_process_work=[{"name": row["name"], "returncode": row["returncode"],
                    "producer_records": row.get("raw_durable_record_counts_not_yet_semantically_verified"),
                    "evaluation_records": row.get("raw_evaluation_record_counts_not_yet_semantically_verified")}
                    for row in harness.processes], elapsed_seconds=time.monotonic() - harness.started)
        write_json(output / "verification.json", failure)
        print(json.dumps({"status": "FAIL", "error": str(error), "evidence": str(output)}, separators=(",", ":")), file=sys.stderr)
        return 1
    print(json.dumps({"status": "PASS", "evidence": str(output), "native_processes": report["native_processes"],
                      "primary_counts": report["primary_counts"], "all_evaluation_work": report["all_evaluation_work"]}, separators=(",", ":")))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
