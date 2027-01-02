#!/usr/bin/env python3
"""Independent generator admission, immutable commitment and exact-request checks.

The inspector consumes retained source-derived receipts and process evidence.
It never imports JSON into native authority or reexecutes a committed request.
"""
from __future__ import annotations

import argparse
import copy
import json
import resource
import stat
import subprocess
import sys
import time
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent / "p6-m1-governed-invocation"))
import verify_invocation as invocation
from verify_invocation import loads, write_json, inventory, sha, sha_bytes, canonical_bytes, require

NATIVE_VERSION = "0.1.0-dev.6"
BASE_FILES = {"OWNER.json", "REGISTRATION.json", "BEGIN.json"}
COMMIT_FILES = {"CANDIDATE.json", "COMMIT.json"}
WORK_KEYS = (
    "commit_requests_prepared", "candidate_payload_files_written", "commit_events_published",
    "scientific_admissions", "scientific_task_versions_committed", "attempts_resolved",
    "available_ports_admitted", "unavailable_ports_admitted", "exact_redeliveries_returned",
    "exact_resolutions_returned", "discarded_returned_acknowledgements",
    "commitment_primitive_steps", "commitment_transform_calls", "downstream_method_invocations",
    "whole_scientific_units_completed", "scientific_units_committed", "reports", "recovered_executions",
)


class Harness(invocation.Harness):
    def __init__(self, repo, binary, reference, output, expected_version=NATIVE_VERSION):
        super().__init__(repo, binary, reference, output, expected_version=expected_version)
        self.profile = loads((HERE / "qualification_profile.json").read_bytes())
        for key in ("absolute", "relative", "additional_scale"):
            require(self.profile["source_observation_comparison"][key] == self.normal_rule[key],
                    "unchanged adopted Normal comparison gate")
        self.commitment_work = []
        self.commitment_identity_checks = 0
        self.publication_checks = []
        self.reopened_roots = set()
        self.store_sources = {}

    def persisted(self, source, root, label):
        matches = list(root.rglob("REGISTRATION.json"))
        require(len(matches) == 1, "exactly one registered store")
        store = matches[0].parent
        names = {path.name for path in store.iterdir()}
        require(names in ({"OWNER.json", "REGISTRATION.json"}, BASE_FILES, BASE_FILES | COMMIT_FILES),
                "exact completed-boundary store inventory with no orphan staging or extra publication")
        bundle = {"root_reservation": loads((root / "ROOT.json").read_bytes())}
        for name, field in (("OWNER.json", "owner"), ("REGISTRATION.json", "registration"), ("BEGIN.json", "begin")):
            path = store / name
            if not path.exists():
                bundle[field] = None
                continue
            meta = path.lstat()
            require(stat.S_ISREG(meta.st_mode) and stat.S_IMODE(meta.st_mode) == 0o600 and meta.st_nlink == 1,
                    "private single-link retained record")
            require(meta.st_size <= (1048576 if name == "BEGIN.json" else 2097152), "bounded retained base record")
            bundle[field] = loads(path.read_bytes())
        work = self.begin_inspector.bundle(bundle, source.read_bytes(), str(source), root, label)
        if str(root) not in self.accounted_roots:
            self.accounted_roots.add(str(root))
            self.store_work.append({"case": label, **work})
            self.store_sources[str(root)] = (source, label)
        return bundle

    @staticmethod
    def outer_boundary(output):
        require(set(output) == {"schema", "status", "completed_cut", "invocation_snapshot_json", "request_json",
                              "commitment_json", "replay_json", "resolution_json", "audit_json", "expected_refusals_json",
                              "discarded_returned_acknowledgement", "qualification_only", "production_dispatch_authorized",
                              "whole_scientific_units_completed", "reports", "resume_authorized"},
                "exact commitment development snapshot fields")
        require(output["schema"] == "SimLang-Native-CommitmentDriver-v1" and output["qualification_only"] is True,
                "commitment qualification driver boundary")
        require(output["production_dispatch_authorized"] is False and output["resume_authorized"] is False,
                "commitment snapshot grants no production dispatch or recovery")
        require(output["whole_scientific_units_completed"] == output["reports"] == 0,
                "a generator commitment does not complete a whole scientific unit or report")
        require(type(output["discarded_returned_acknowledgement"]) is bool,
                "explicit discarded returned acknowledgement control")
        cuts = {
            "HoldingBeforeRequest": {"after_eligibility_before_request_preparation"},
            "HoldingBeforeCommit": {"after_request_preparation_before_commit"},
            "HoldingAfterCommit": {"after_completed_commit_before_exact_resolution"},
            "BeforeProcessExit": {"after_completed_request_preparation_before_commit",
                                  "after_completed_commit_before_exact_resolution"},
            "Complete": {"request_prepared_without_commitment", "after_exact_resolution_and_idempotent_redelivery"},
        }
        require(output["status"] in cuts and output["completed_cut"] in cuts[output["status"]],
                "snapshot names an actual completed driver boundary")
        require(isinstance(output["expected_refusals_json"], list), "typed refusal evidence list")

    def new_envelope(self, value, domain):
        require(set(value) == {"identity", "descriptor"}, "exact commitment evidence envelope")
        require(value["identity"] == sha_bytes(canonical_bytes(domain, value["descriptor"])),
                "independent commitment envelope identity: " + domain)
        self.commitment_identity_checks += 1
        return value["descriptor"]

    def inspect_output(self, name, output, source, root, label, selector, replicate, frozen, account=True):
        self.outer_boundary(output)
        prefix = loads(output["invocation_snapshot_json"])
        self.inspect_snapshot(name, prefix, source, root, label, selector, replicate, frozen, account=account)
        return self.inspect_commitment(name, output, prefix, source, root, label, account)

    @staticmethod
    def sealed(domain, descriptor):
        return {"identity": sha_bytes(canonical_bytes(domain, descriptor)), "descriptor": descriptor}

    def expected_objects(self, prefix):
        preparation = loads(prefix["prepared_json"])
        registration = loads(prefix["registration_json"])
        begin = loads(prefix["begin_json"])
        candidate = loads(prefix["candidate_json"])
        eligibility = loads(prefix["eligibility_json"])
        c, t = candidate["descriptor"], begin["descriptor"]["task"]["descriptor"]
        task_identity = begin["descriptor"]["task_identity"]
        root_identity = registration["descriptor"]["root_reservation"]["identity"]
        payload_bytes = prefix["candidate_json"].encode()
        payload = {"file": "CANDIDATE.json", "candidate_identity": candidate["identity"],
                   "bytes": len(payload_bytes), "sha256": sha_bytes(payload_bytes),
                   "schema": "SimLang-GovernedGeneratorCandidate-v1"}
        request = self.sealed("simlang/commitment/request/v1", {
            "schema": "SimLang-GeneratorCommitRequest-v1", "profile": "source-bound-generator-commitment-qualification-v1",
            "preparation_identity": preparation["identity"], "registration_identity": registration["identity"],
            "root_reservation_identity": root_identity, "begin_identity": begin["identity"],
            "candidate_identity": candidate["identity"], "eligibility_identity": eligibility["identity"],
            "invocation_identity": c["invocation_identity"], "task_identity": task_identity,
            "task_revision": t["revision"], "scientific_plan": t["scientific_plan"],
            "scenario": t["scenario"], "replicate": t["replicate"], "logical_node": t["logical_node"],
            "epoch": 1, "generation": 1, "attempt": 1, "expected_event_ordinal": 1,
            "expected_event_tip": begin["identity"], "payload": payload,
            "requires_fresh_live_admission": True, "exact_retransmission_only": True,
            "scientific_admission": False, "scientific_units_committed": 0,
            "production_dispatch_authorized": False, "accepted_parent_authority": False, "resume_authorized": False,
        })
        port = c["outputs"][0]["descriptor"]
        require(port["status"] == "Available", "actual source-driver fixtures have available output; injected unavailable control is separate")
        receipt = self.sealed("simlang/commitment/admitted-receipt/v1", {
            "schema": "SimLang-AdmittedGeneratorReceipt-v1", "profile": request["descriptor"]["profile"],
            "request_identity": request["identity"], "registration_identity": registration["identity"],
            "begin_identity": begin["identity"], "task_identity": task_identity, "task_revision": t["revision"],
            "candidate_identity": candidate["identity"], "payload": payload, "outputs": c["outputs"],
            "port_status": "Available", "available_operand": True, "terminal_scientific_failure": False,
            "scientific_admission": True, "admitted_task_versions": 1, "scientific_units_completed": 0,
            "historical_receipt_only": True, "consumer_use_requires_live_grant_check": True,
            "accepted_parent_authority": False, "public_release_authorized": False, "production_dispatch_authorized": False,
        })
        event = self.sealed("simlang/commitment/event/v1", {
            "schema": "SimLang-GeneratorCommitEvent-v1", "event": "COMMIT", "profile": request["descriptor"]["profile"],
            "event_ordinal": 2, "predecessor": begin["identity"], "registration_identity": registration["identity"],
            "root_reservation_identity": root_identity, "request_identity": request["identity"],
            "receipt_identity": receipt["identity"], "task_identity": task_identity, "task_revision": t["revision"],
            "disposition": "Accepted", "attempt_status": "Completed", "payload": payload,
        })
        cut = self.sealed("simlang/commitment/cut/v1", {
            "schema": "SimLang-GeneratorCommitCut-v1", "profile": request["descriptor"]["profile"],
            "status": "CommittedGeneratorTask", "publication_profile": "single-live-owner-payload-then-atomic-cut-v1",
            "durable_point": "synced_payload_then_synced_cut_atomic_rename_then_directory_sync",
            "authoritative_record": "COMMIT.json", "request": request, "payload": payload,
            "receipt": receipt, "event": event, "event_ordinal": 2, "event_tip": event["identity"],
            "predecessor": begin["identity"],
            "request_index": [{"request_identity": request["identity"], "disposition": "Accepted",
                               "receipt_identity": receipt["identity"], "event_identity": event["identity"]}],
            "accepted_index": [{"task_identity": task_identity, "task_revision": t["revision"],
                                "receipt_identity": receipt["identity"], "event_identity": event["identity"]}],
            "applicability_index": [{"task_identity": task_identity, "task_revision": t["revision"],
                                     "receipt_identity": receipt["identity"], "status": "AdmittedAtCommittedCut",
                                     "port_status": "Available", "available_operand": True,
                                     "consumer_use_requires_live_grant_check": True}],
            "attempt": {"begin_identity": begin["identity"], "request_identity": request["identity"],
                        "attempt": 1, "status": "Completed", "unresolved": False},
            "selection_materialization": {"status": "NotMaterialized", "scope": "all_downstream_evaluation_and_reports",
                                          "authoritative_hold": True},
            "scientific_admissions": 1, "scientific_commits": 1, "committed_task_versions": 1, "resolved_attempts": 1,
            "scientific_units_committed": 0, "scientific_units_completed": 0, "method_invocations": 0,
            "reports": 0, "recovered_executions": 0, "historical_disposition_only": True,
            "current_applicability_authority": False, "accepted_parent_authority": False,
            "public_release_authorized": False, "production_dispatch_authorized": False, "resume_authorized": False,
        })
        return request, cut, payload_bytes

    def check_request(self, actual, expected):
        descriptor = self.new_envelope(actual, "simlang/commitment/request/v1")
        self.begin_inspector.same(descriptor, expected["descriptor"],
                                  "exact request source, candidate, task, prerequisites, payload and no prior admission")

    def check_cut(self, actual, expected):
        cut = self.new_envelope(actual, "simlang/commitment/cut/v1")
        self.check_request(cut["request"], expected["descriptor"]["request"])
        receipt = self.new_envelope(cut["receipt"], "simlang/commitment/admitted-receipt/v1")
        self.begin_inspector.same(receipt, expected["descriptor"]["receipt"]["descriptor"],
                                  "exact admitted generator receipt preserves typed payload and historical authority")
        event = self.new_envelope(cut["event"], "simlang/commitment/event/v1")
        self.begin_inspector.same(event, expected["descriptor"]["event"]["descriptor"],
                                  "exact committed event request, original predecessor, order and attempt completion")
        self.begin_inspector.same(cut, expected["descriptor"],
                                  "one consistent committed cut, exact indices, task counts and downstream holds")

    @staticmethod
    def expected_progress(request, cut, published, commit_calls, resolution_calls, held_reason=None):
        prepared = request is not None
        return {
            "schema": "SimLang-Commitment-Progress-v1",
            "phase": "CommittedHistoryCurrentAccessHeld" if published and held_reason else
                     "CommittedGeneratorTask" if published else "RequestPrepared" if prepared else "NotPrepared",
            "request_identity": request["identity"] if prepared else None,
            "candidate_identity": request["descriptor"]["candidate_identity"] if prepared else None,
            "proposed_cut_identity": cut["identity"] if prepared else None,
            "recorded_cut_identity": cut["identity"] if published else None,
            "requests_prepared": int(prepared), "commit_calls": commit_calls, "resolution_calls": resolution_calls,
            "publication_attempts": int(published), "payload_records_synced": int(published),
            "cut_records_staged": int(published), "rename_calls": int(published), "rename_completed": published,
            "directory_sync_calls": 3 * int(published), "directory_sync_completions": 3 * int(published),
            "commitment_may_be_published": published, "durable_point_established": published,
            "current_commitment_cut_verified": published and held_reason is None,
            "candidate_retained_in_live_intent": prepared, "scientific_admission": published,
            "scientific_admissions": int(published), "scientific_commits": int(published),
            "committed_task_versions": int(published), "resolved_attempts": int(published),
            "available_ports_admitted": int(published), "unavailable_ports_admitted": 0,
            "attempt_unresolved": not published, "scientific_units_committed": 0, "scientific_units_completed": 0,
            "commitment_primitive_words_consumed": 0, "verification_primitive_steps": 0,
            "verification_transform_calls": 0, "method_invocations": 0, "reports": 0, "recovered_executions": 0,
            "hold_reason": held_reason if prepared else None,
            "prior_publication_diagnostic": held_reason if published else None,
            "accepted_parent_authority": False, "production_dispatch_authorized": False,
            "public_release_authorized": False, "resume_authorized": False,
        }

    @staticmethod
    def expected_invocation_progress(prefix, published, held_reason=None):
        progress = copy.deepcopy(loads(prefix["audit_json"])["invocation_progress"])
        if published:
            progress.update(phase="GeneratorTaskCommitted", attempt_unresolved=False,
                            scientific_admissions=1, scientific_commits=1)
        if held_reason is not None:
            progress.update(phase="CommittedHistoryCurrentAccessHeld" if published else "HeldUnresolved",
                            hold_reason=held_reason)
        return progress

    def check_commitment_diagnostic(self, actual, prefix, progress, invocation_progress, code):
        require(isinstance(actual.get("message"), str) and 0 < len(actual["message"].encode()) <= 8192,
                "bounded nonempty refusal message")
        expected = {
            "schema": "SimLang-Native-CommitmentDiagnostic-v1", "status": "Refused",
            "stage": "generator_admission_commitment", "code": code, "message": actual["message"],
            "invocation_progress": invocation_progress, "commitment_progress": progress,
            "primitive_words_consumed": invocation_progress["primitive_words_consumed"],
            "scientific_admissions": progress["scientific_admissions"], "scientific_commits": progress["scientific_commits"],
            "committed_task_versions": progress["committed_task_versions"], "attempt_unresolved": progress["attempt_unresolved"],
            "retained_candidate": loads(prefix["candidate_json"]), "retained_candidate_is_diagnostic_only": True,
            "current_access_authorized": False, "scientific_units_committed": 0, "scientific_units_completed": 0,
            "production_dispatch_authorized": False, "accepted_parent_authority": False,
            "public_release_authorized": False, "resume_authorized": False,
        }
        self.begin_inspector.same(actual, expected, "exact refusal retains original candidate and established work without current authority")

    def inspect_current_audit(self, output, prefix, request, cut, published):
        expected = copy.deepcopy(loads(prefix["audit_json"]))
        invocation_progress = self.expected_invocation_progress(prefix, published)
        expected.update(state="GeneratorTaskCommitted" if published else "OpenAttempt",
                        scientific_admission=published, invocation_progress=invocation_progress)
        complete = output["status"] == "Complete"
        if request is not None:
            _, proposed_cut, _ = self.expected_objects(prefix)
            progress = self.expected_progress(request, proposed_cut, published,
                                              int(published) + int(output["replay_json"] is not None),
                                              int(output["resolution_json"] is not None or complete and not published))
            expected.update(scientific_admissions=int(published), scientific_commits=int(published),
                            committed_task_versions=int(published), attempt_unresolved=not published,
                            commitment_progress=progress, scientific_units_completed=0)
        self.begin_inspector.same(loads(output["audit_json"]), expected,
                                  "exact current live cut accounts for one publication, no repeated effect and task-only completion")
        refusals = [loads(value) for value in output["expected_refusals_json"]]
        require(len(refusals) == (1 if published else 2) if complete else not refusals,
                "only actually exercised pending-resolution and second-BEGIN refusals are reported")
        if not complete:
            return
        if not published:
            self.check_commitment_diagnostic(refusals[0], prefix, progress, invocation_progress, "COMMITMENT_REQUEST_PENDING")
        second = refusals[-1]
        expected_second = {
            "schema": "SimLang-Native-OccurrenceDiagnostic-v1", "status": "Refused", "stage": "occurrence_begin",
            "code": "OCCURRENCE_FURTHER_DISPATCH_UNAVAILABLE" if published else "OCCURRENCE_OPEN_ATTEMPT",
            "message": second["message"], "store_accessed": True, "begin_may_exist": True,
            "runtime_ready": False, "dispatch_authorized": False, "scientific_admission": published,
            "scientific_units_committed": 0, "primitive_words_consumed": invocation_progress["primitive_words_consumed"],
            "invocation_progress": invocation_progress, "commitment_progress": progress, "current_access_authorized": False,
            "scientific_admissions": int(published), "scientific_commits": int(published),
            "committed_task_versions": int(published), "attempt_unresolved": not published,
        }
        self.begin_inspector.same(second, expected_second, "second BEGIN refuses while preserving exact current generator history")

    def inspect_commitment(self, name, output, prefix, source, root, label, account=True):
        expected_request, expected_cut, payload_bytes = self.expected_objects(prefix)
        request = loads(output["request_json"]) if output["request_json"] is not None else None
        if request is not None:
            self.check_request(request, expected_request)
            require(len(output["request_json"].encode()) <= self.profile["record_limits"]["request_bytes"], "request byte bound")
        fields = ("commitment_json", "replay_json", "resolution_json")
        dispositions = {field: loads(output[field]) if output[field] is not None else None for field in fields}
        for value in dispositions.values():
            if value is not None:
                require(request is not None, "a returned disposition requires its exact prepared request")
                self.check_cut(value, expected_cut)
        returned = [output[field] for field in fields if output[field] is not None]
        require(not returned or all(value == returned[0] for value in returned),
                "exact resolution and redelivery return byte-identical original disposition")
        discarded = output["discarded_returned_acknowledgement"]
        if discarded:
            require(output["commitment_json"] is None and output["resolution_json"] is not None and
                    output["replay_json"] is not None and output["status"] == "Complete",
                    "discarded acknowledgement is an explicit completed-result control, not an invented failure")
        preparation = loads(prefix["prepared_json"])
        store = root / preparation["descriptor"]["source_store_request"]
        published = (store / "COMMIT.json").exists()
        require(published == bool(returned), "published committed cut and actual returned evidence correspond")
        if published:
            require(request is not None and set(path.name for path in store.iterdir()) == BASE_FILES | COMMIT_FILES,
                    "one payload and one final event with no surviving pending record")
            for filename, limit in (("CANDIDATE.json", self.profile["record_limits"]["candidate_payload_bytes"]),
                                    ("COMMIT.json", self.profile["record_limits"]["commit_cut_bytes"])):
                info = (store / filename).lstat()
                require(stat.S_ISREG(info.st_mode) and stat.S_IMODE(info.st_mode) == 0o600 and info.st_nlink == 1
                        and info.st_size <= limit, "bounded immutable private publication file: " + filename)
            require((store / "CANDIDATE.json").read_bytes() == payload_bytes,
                    "immutable candidate payload is byte-identical to the original produced candidate")
            require((store / "COMMIT.json").read_bytes() == returned[0].encode(),
                    "all returned dispositions identify the original exact authoritative COMMIT bytes")
            self.check_cut(loads((store / "COMMIT.json").read_bytes()), expected_cut)
        else:
            require(set(path.name for path in store.iterdir()) == BASE_FILES,
                    "precommit request leaves no new durable payload or acceptance record")
        self.inspect_current_audit(output, prefix, request, expected_cut if published else None, published)
        complete = output["status"] == "Complete"
        if request is None:
            require(output["status"] == "HoldingBeforeRequest" and not returned and not output["expected_refusals_json"],
                    "only the actual pre-request held cut lacks a request")
        elif not published:
            require(output["status"] in ("Complete", "HoldingBeforeCommit", "BeforeProcessExit") and not discarded,
                    "prepared request is not a completed scientific commitment")
        if complete and published:
            require(dispositions["replay_json"] is not None and dispositions["resolution_json"] is not None,
                    "complete published case includes exact redelivery and live resolution")
        if not complete:
            require(dispositions["replay_json"] is None and dispositions["resolution_json"] is None,
                    "snapshot before completed redelivery/resolve does not invent those calls")
        if account:
            require(not any(row["case"] == name for row in self.commitment_work), "one physical commitment ledger row per process")
            work = {key: 0 for key in WORK_KEYS}
            work.update(commit_requests_prepared=int(request is not None), candidate_payload_files_written=int(published),
                        commit_events_published=int(published), scientific_admissions=int(published),
                        scientific_task_versions_committed=int(published), attempts_resolved=int(published),
                        available_ports_admitted=int(published), exact_redeliveries_returned=int(dispositions["replay_json"] is not None),
                        exact_resolutions_returned=int(dispositions["resolution_json"] is not None),
                        discarded_returned_acknowledgements=int(discarded))
            self.commitment_work.append({"case": name, **work, "last_observed_boundary": output["completed_cut"],
                                         "current_access_held": False})
            self.publication_checks.append({"case": name, "request_prepared": request is not None,
                                            "payload_and_cut_published": published,
                                            "event_ordinal": 2 if published else 1,
                                            "accepted_task_versions": int(published), "whole_units_completed": 0,
                                            "same_disposition_on_observed_exact_returns": True})
        return expected_request, expected_cut

    def run(self, name, source, root, mode="commit", selector="first-generator", replicate=None,
            expected=0, code=None, unchanged=False, label=None, frozen=None):
        self.budget()
        label = label or name
        argv = [str(self.binary), mode, str(source), str(root), label, selector]
        if replicate is not None:
            argv.append(str(replicate))
        before, start = inventory(root), time.monotonic()
        timeout = self.profile["resource_limits"]["child_timeout_seconds"]
        try:
            process = subprocess.run(argv, cwd=self.cwd, env=self.environment, capture_output=True,
                                     timeout=timeout, check=False)
        except subprocess.TimeoutExpired as error:
            self.retain(name, argv, error.stdout or b"", error.stderr or b"", None,
                        time.monotonic() - start, before, root,
                        {"timed_out": True, "timeout_seconds": timeout,
                         "termination": "subprocess.run terminated and waited; return code unavailable"})
            raise AssertionError(name + ": native process timeout") from error
        record = self.retain(name, argv, process.stdout, process.stderr, process.returncode,
                             time.monotonic() - start, before, root)
        require(process.returncode == expected,
                f"{name}: expected exit {expected}, got {process.returncode}: {process.stderr.decode(errors='replace')}")
        if expected in (0, 77, 78):
            require(process.stderr == b"", "completed/intentional-exit driver stderr is empty")
            output = loads(process.stdout)
            require(output["status"] == ("Complete" if expected == 0 else "BeforeProcessExit"),
                    "honest completed driver boundary")
            self.inspect_output(name, output, source, root, label, selector, replicate, frozen)
        else:
            require(process.stdout == b"", "early refusal has no success snapshot")
            output = loads(process.stderr)
            require(output.get("status") == "Refused", "typed early refusal")
            if code is not None:
                require(output.get("code") == code, f"{name}: expected {code}, got {output.get('code')}")
            if str(root) not in self.accounted_roots and list(root.rglob("REGISTRATION.json")):
                self.persisted(source, root, label)
        if unchanged:
            require(before == record["root_inventory_after"], "refused operation preserves the complete retained inventory")
        if name.endswith("_reopen"):
            require(expected == 2 and unchanged and str(root) in self.accounted_roots,
                    "fresh process cannot reopen or alter a previously retained registered store")
            self.reopened_roots.add(str(root))
        self.cases.append({"name": name, "mode": mode, "returncode": expected,
                           "code": output.get("code"), "status": "PASS"})
        return output

    def inspect_corruption_error(self, name, error, snapshot):
        prefix = loads(snapshot["invocation_snapshot_json"])
        request = loads(snapshot["request_json"]) if snapshot["request_json"] is not None else None
        published = snapshot["commitment_json"] is not None
        _, cut, _ = self.expected_objects(prefix)
        code = "COMMITMENT_RECORD_INTEGRITY" if name in ("corrupt_payload_after_commit", "corrupt_event_after_commit") else "OCCURRENCE_STORE_INTEGRITY"
        progress = self.expected_progress(request, cut, published, int(request is not None), int(published), code)
        invocation_progress = self.expected_invocation_progress(prefix, published, code)
        self.check_commitment_diagnostic(error, prefix, progress, invocation_progress, code)
        require(len(json.dumps(error, separators=(",", ":")).encode()) <= self.profile["record_limits"]["diagnostic_bytes"],
                "bounded retained post-corruption diagnostic")
        row = next(row for row in self.commitment_work if row["case"] == name)
        row.update(current_access_held=True, last_observed_boundary="current_access_refused_after_retained_completed_cut",
                   refusal_code=code)
        invocation_row = next(row for row in self.invocation_work if row["case"] == name)
        invocation_row["last_observed_phase"] = invocation_progress["phase"]

    def hold_corruption(self, name, source, root, mode, target, frozen):
        self.budget()
        argv = [str(self.binary), mode, str(source), str(root), name, "first-generator"]
        before, start = inventory(root), time.monotonic()
        child = subprocess.Popen(argv, cwd=self.cwd, env=self.environment,
                                 stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        initial, stdout, stderr, extras = b"", b"", b"", {}
        try:
            initial = self.first_line(child)
            output = loads(initial)
            expected_phase = {"hold-before-request": "HoldingBeforeRequest", "hold-before-commit": "HoldingBeforeCommit",
                              "hold-after-commit": "HoldingAfterCommit"}[mode]
            require(output["status"] == expected_phase, "exact held commitment boundary")
            self.inspect_output(name, output, source, root, name, "first-generator", None, frozen)
            matches = list(root.rglob(target))
            require(len(matches) == 1, "one exact retained record selected for deliberate corruption")
            path = matches[0]
            original = path.read_bytes()
            (self.output / "processes" / (name + "." + target + ".before.json")).write_bytes(original)
            extras["root_inventory_at_held_cut"] = inventory(root)
            path.write_bytes(original + b" ")
            extras["deliberate_live_mutation"] = {"path": str(path), "mutation": "append one whitespace byte",
                                                  "before_sha256": sha_bytes(original), "after_sha256": sha(path)}
            stdout, stderr = child.communicate(input=b"\n", timeout=30)
            extras["mutation_remains_exact"] = path.read_bytes() == original + b" "
        except Exception as error:
            child.kill()
            tail, errors = child.communicate()
            stdout += tail
            stderr += errors
            extras.update(aborted=True, abort_reason=str(error))
            self.retain(name, argv, initial + stdout, stderr, child.returncode,
                        time.monotonic() - start, before, root, extras)
            raise
        self.retain(name, argv, initial + stdout, stderr, child.returncode,
                    time.monotonic() - start, before, root, extras)
        require(child.returncode == 2 and stdout == b"", "changed live cut refuses with no later success snapshot")
        error = loads(stderr)
        require(error["status"] == "Refused" and extras["mutation_remains_exact"], "typed refusal preserves changed evidence")
        self.inspect_corruption_error(name, error, output)
        self.cases.append({"name": name, "mode": mode, "returncode": 2, "code": error["code"], "status": "PASS"})

    def semantic_controls(self, output, source, root, label):
        prefix = loads(output["invocation_snapshot_json"])
        # Retain the previous scientific/source mutation gates on the captured
        # precommit boundary before adding admission/publication relationships.
        super().semantic_controls(prefix, source, root, label)
        expected_request, expected_cut, _ = self.expected_objects(prefix)
        domains = {
            "SimLang-GeneratorCommitRequest-v1": "simlang/commitment/request/v1",
            "SimLang-AdmittedGeneratorReceipt-v1": "simlang/commitment/admitted-receipt/v1",
            "SimLang-GeneratorCommitEvent-v1": "simlang/commitment/event/v1",
            "SimLang-GeneratorCommitCut-v1": "simlang/commitment/cut/v1",
            "SimLang-GeneratorCandidate-Port-v1": "simlang/invocation/result-port/v1",
        }

        def renew(value):
            if isinstance(value, list):
                for child in value:
                    renew(child)
            elif isinstance(value, dict):
                for key, child in value.items():
                    if key != "identity":
                        renew(child)
                if set(value) == {"identity", "descriptor"}:
                    descriptor = value["descriptor"]
                    require(descriptor["schema"] in domains, "known commitment mutation envelope")
                    value["identity"] = sha_bytes(canonical_bytes(domains[descriptor["schema"]], descriptor))

        def replace(value, before, after):
            if isinstance(value, list):
                for index, child in enumerate(value):
                    value[index] = replace(child, before, after)
            elif isinstance(value, dict):
                for key, child in value.items():
                    value[key] = replace(child, before, after)
            elif value == before:
                return after
            return value

        def valid(value):
            count = 0
            if isinstance(value, list):
                return sum(valid(child) for child in value)
            if isinstance(value, dict):
                count = sum(valid(child) for child in value.values())
                if set(value) == {"identity", "descriptor"}:
                    descriptor = value["descriptor"]
                    require(value["identity"] == sha_bytes(canonical_bytes(domains[descriptor["schema"]], descriptor)),
                            "semantic control retains valid canonical commitment and port identities")
                    count += 1
            return count

        request_reason = "exact request source, candidate, task, prerequisites, payload and no prior admission"
        receipt_reason = "exact admitted generator receipt preserves typed payload and historical authority"
        event_reason = "exact committed event request, original predecessor, order and attempt completion"
        cut_reason = "one consistent committed cut, exact indices, task counts and downstream holds"
        controls = (
            ("request_candidate", request_reason), ("request_task_revision", request_reason),
            ("request_predecessor", request_reason), ("request_scientific_plan", request_reason),
            ("request_payload_digest", request_reason), ("receipt_producer", receipt_reason),
            ("receipt_whole_unit_promotion", receipt_reason), ("event_predecessor", event_reason),
            ("event_ordinal", event_reason), ("request_index", cut_reason),
            ("accepted_index", cut_reason), ("applicability_operand", cut_reason),
            ("attempt_resolution", cut_reason), ("downstream_hold", cut_reason),
            ("public_authority", cut_reason),
        )
        for kind, expected_reason in controls:
            altered = loads(output["commitment_json"])
            cut = altered["descriptor"]
            request, receipt, event = (cut[key]["descriptor"] for key in ("request", "receipt", "event"))
            if kind == "request_candidate":
                request["candidate_identity"] = "0" * 64
            elif kind == "request_task_revision":
                request["task_revision"] = "unregistered-revision"
            elif kind == "request_predecessor":
                request["expected_event_tip"] = "0" * 64
            elif kind == "request_scientific_plan":
                request["scientific_plan"] = "0" * 64
            elif kind == "request_payload_digest":
                request["payload"]["sha256"] = "0" * 64
            elif kind == "receipt_producer":
                receipt["outputs"][0]["descriptor"]["producer"] += "/different-source-producer"
            elif kind == "receipt_whole_unit_promotion":
                receipt["scientific_units_completed"] = 1
            elif kind == "event_predecessor":
                event["predecessor"] = "0" * 64
            elif kind == "event_ordinal":
                event["event_ordinal"] = 3
            elif kind == "request_index":
                cut["request_index"][0]["request_identity"] = "0" * 64
            elif kind == "accepted_index":
                cut["accepted_index"][0]["task_identity"] = "0" * 64
            elif kind == "applicability_operand":
                cut["applicability_index"][0]["available_operand"] = False
            elif kind == "attempt_resolution":
                cut["attempt"]["begin_identity"] = "0" * 64
            elif kind == "downstream_hold":
                cut["selection_materialization"]["authoritative_hold"] = False
            elif kind == "public_authority":
                cut["public_release_authorized"] = True
            # Refresh each dependency in order, including references to changed
            # identities. The intended semantic defect remains despite valid
            # envelope hashes and consistent unaffected foreign references.
            for key in ("request", "receipt", "event"):
                before = cut[key]["identity"]
                renew(cut[key])
                replace(altered, before, cut[key]["identity"])
            renew(altered)
            checked = valid(altered)
            path = self.output / "mutations" / ("commitment_" + kind + ".json")
            write_json(path, altered)
            try:
                self.check_cut(altered, expected_cut)
            except AssertionError as error:
                require(expected_reason in str(error), f"commitment semantic mutation {kind} failed at unintended check: {error}")
                self.mutations.append({"case": "commitment_" + kind, "status": "REFUSED", "reason": str(error),
                                       "enclosing_hashes_recomputed": True, "internally_valid_envelopes_checked": checked,
                                       "native_execution": False, "evidence_sha256": sha(path)})
            else:
                raise AssertionError("commitment semantic mutation unexpectedly accepted: " + kind)
        self.check_request(expected_request, expected_request)

    def execute(self):
        mean = self.repo / "native/examples/SampleMeanDemo.sl"
        normal = self.repo / "native/examples/NormalLocationAndVariance.sl"
        references = {fixture["id"]: fixture for fixture in self.reference["fixtures"]}
        for source, name in ((mean, "sample_mean"), (normal, "normal_location_variance")):
            require(sha(source) == references[name]["source_sha256"], "exact adopted source/R fixture bytes")
        primary = []
        for name, source, selector, replicate, frozen in (
                ("mean_first", mean, "first-generator", 1, "sample_mean"),
                ("mean_last", mean, "last-generator", 4, "sample_mean"),
                ("normal_first", normal, "first-generator", 1, "normal_location_variance"),
                ("normal_last", normal, "last-generator", 4, "normal_location_variance")):
            result = self.run(name, source, self.root(name), selector=selector, replicate=replicate, frozen=frozen)
            primary.append(result)
        repeat = self.run("mean_same_unit_new_occurrence", mean, self.root("mean_same_unit_new_occurrence"),
                          replicate=1, frozen="sample_mean")
        self.same_scientific_input(loads(primary[0]["invocation_snapshot_json"]), loads(repeat["invocation_snapshot_json"]))
        require(loads(primary[0]["request_json"])["identity"] != loads(repeat["request_json"])["identity"],
                "same science under distinct physical occurrences has distinct exact commitment custody")
        source_text = mean.read_text()
        renamed = self.source("renamed_composite", source_text.replace("mu", "location_factor")
                              .replace("v : ℝ₊", "variance_factor : ℝ₊")
                              .replace("Normal(location_factor, v)", "Normal(location_factor + 0, variance_factor * 1)"))
        self.run("renamed_composite", renamed, self.root("renamed_composite"))
        literal = self.source("literal_parameters", source_text.replace("Normal(mu, v) : n", "Normal(0, 1) : 4"))
        self.run("literal_parameters", literal, self.root("literal_parameters"))
        changed = self.source("changed_location", source_text.replace("mu : ℝ = 0", "mu : ℝ = 1.5"))
        self.run("changed_location", changed, self.root("changed_location"))
        self.run("drop_request", mean, self.root("drop_request"), mode="drop-request", frozen="sample_mean")
        self.run("discard_returned_ack", mean, self.root("discard_returned_ack"), mode="discard-ack", frozen="sample_mean")
        for name, mode, expected in (("exit_after_request", "exit-after-request", 77),
                                    ("exit_after_commit", "exit-after-commit", 78)):
            root = self.root(name)
            self.run(name, mean, root, mode=mode, expected=expected, frozen="sample_mean")
            self.run(name + "_reopen", mean, root, expected=2, unchanged=True, label=name)
        for name, mode, target in (
                ("corrupt_before_request", "hold-before-request", "BEGIN.json"),
                ("corrupt_before_commit", "hold-before-commit", "BEGIN.json"),
                ("corrupt_begin_after_commit", "hold-after-commit", "BEGIN.json"),
                ("corrupt_payload_after_commit", "hold-after-commit", "CANDIDATE.json"),
                ("corrupt_event_after_commit", "hold-after-commit", "COMMIT.json")):
            root = self.root(name)
            self.hold_corruption(name, mean, root, mode, target, "sample_mean")
            self.run(name + "_reopen", mean, root, expected=2, unchanged=True, label=name)
        for selector in ("first-observation", "first-method", "unknown"):
            name = "refuse_" + selector
            self.run(name, mean, self.root(name), selector=selector, expected=2,
                     code="OCCURRENCE_TASK_UNKNOWN" if selector == "unknown" else "OCCURRENCE_TASK_DEPENDENCY")
        bad_source = self.source("invalid_source", "study {\n")
        self.run("invalid_source", bad_source, self.root("invalid_source"), expected=2, unchanged=True)
        self.run("missing_source", self.output / "sources/missing.sl", self.root("missing_source"),
                 expected=2, code="SOURCE_IO", unchanged=True)
        large = self.source("large_source", b" " * (1048576 + 1))
        self.run("source_limit", large, self.root("source_limit"), expected=2, code="SOURCE_LIMIT", unchanged=True)
        self.run("unknown_mode", mean, self.root("unknown_mode"), mode="import-commitment", expected=2, code="USAGE", unchanged=True)
        self.run("replicate_argument", mean, self.root("replicate_argument"), replicate="1.5", expected=2,
                 code="ARGUMENT_REPLICATE", unchanged=True)
        self.run("argument_limit", mean, self.root("argument_limit"), label="x" * 8193, expected=2,
                 code="ARGUMENT_LIMIT", unchanged=True)
        self.run("unregistered_replicate", mean, self.root("unregistered_replicate"), replicate=99, expected=2,
                 code="DRIVER_TASK_SELECTION", unchanged=True)
        for root, (source, label) in sorted(self.store_sources.items()):
            if root not in self.reopened_roots:
                self.run(label + "_reopen", source, Path(root), expected=2, unchanged=True, label=label)
        require(self.reopened_roots == self.accounted_roots, "all preserved registered stores refuse fresh-process reopening")
        self.semantic_controls(primary[0], mean, self.output / "stores/mean_first", "mean_first")
        require(inventory(self.cwd) == self.sentinels, "source production-store sentinels unchanged")
        for path in self.output.rglob("*"):
            require(not path.is_symlink() and (path.is_file() or path.is_dir()), "regular publishable evidence inventory")
            if path.is_file():
                require(path.stat().st_size <= self.profile["resource_limits"]["retained_regular_file_bytes"],
                        "bounded retained regular evidence file")
        store_total = {name: sum(row[name] for row in self.store_work) for name in self.store_work[0] if name != "case"}
        commitment_total = {name: sum(row[name] for row in self.commitment_work) for name in WORK_KEYS}
        report = {
            "schema": "SimLang-M1-GeneratorCommitment-IndependentVerification-v1", "status": "PASS",
            "binary_sha256": sha(self.binary), "qualification_profile_sha256": sha(HERE / "qualification_profile.json"),
            "frozen_r_reference_sha256": sha(self.reference_path), "frozen_r_compared": True,
            "native_processes": len(self.processes), "native_cases": len(self.cases), "cases": self.cases,
            "all_new_store_work": store_total, "store_case_work": self.store_work,
            "all_invocation_work": self.total_invocation_work(), "invocation_case_work": self.invocation_work,
            "all_commitment_work": commitment_total, "commitment_case_work": self.commitment_work,
            "independent_occurrence_identity_checks": self.begin_inspector.identities,
            "independent_invocation_identity_checks": self.identity_checks,
            "independent_commitment_identity_checks": self.commitment_identity_checks,
            "independent_primitive_word_checks": self.packet_word_checks,
            "independent_sample_checks": self.sample_checks, "frozen_R_sample_comparisons": self.frozen_sample_checks,
            "maximum_sample_absolute_error": self.maximum_sample_error,
            "R_origin_crosswalk": self.source_crosswalk, "semantic_mutation_controls": self.mutations,
            "publication_checks": self.publication_checks,
            "registered_stores_checked_for_reopen_refusal": len(self.reopened_roots),
            "source_production_store_sentinels_unchanged": True, "isolated_PATH_without_host_runtimes": True,
            "publishable_evidence_regular_files_only": True,
            "process_exit_boundaries": self.profile["fault_claim"]["actual_process_exit_cuts"],
            "discarded_acknowledgement_boundary": "An actually returned acknowledgement is deliberately discarded, then resolved by its same opaque request under the live owner.",
            "internal_publication_and_lost_acknowledgement_faults": "Separate native cfg(test) controls; no external mid-write kill or general recovery claim.",
            "unavailable_port_coverage": "Native cfg(test) completed-transformation fault; actual source-driver cases here produce Available ports.",
            "historical_invocation_snapshot_is_current_commitment_authority": False,
            "accepted_parent_authority": False, "production_dispatch_authorized": False,
            "resume_authorized": False, "host_power_loss_qualified": False,
            "scientific_units_committed": 0, "whole_scientific_units_completed": 0, "reports": 0, "recovered_executions": 0,
            "retained_numerical_and_rng_regression_work_included": False, "native_unit_fault_work_included": False,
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
    parser.add_argument("--evidence-dir", required=True, type=Path)
    parser.add_argument("--native-version", default=NATIVE_VERSION)
    args = parser.parse_args()
    repo, binary, reference, output = (value.resolve() for value in
                                      (args.repo, args.binary, args.r_reference, args.evidence_dir))
    require(not output.is_relative_to(repo), "evidence must be outside source")
    output.mkdir(parents=True, exist_ok=True)
    require(not any(output.iterdir()), "fresh empty evidence directory; retain previous attempts")
    harness = None
    try:
        harness = Harness(repo, binary, reference, output, expected_version=args.native_version)
        report = harness.execute()
    except Exception as error:
        report = {"schema": "SimLang-M1-GeneratorCommitment-IndependentVerification-v1", "status": "FAIL",
                  "error_type": type(error).__name__, "error": str(error), "binary_sha256": sha(binary),
                  "native_processes": len(harness.processes) if harness else 0,
                  "retained_process_records": harness.processes if harness else [],
                  "completed_cases": harness.cases if harness else [],
                  "store_case_work": harness.store_work if harness else [],
                  "invocation_case_work": harness.invocation_work if harness else [],
                  "commitment_case_work": harness.commitment_work if harness else [],
                  "elapsed_seconds": time.monotonic() - harness.started if harness else None}
        write_json(output / "verification.json", report)
        print(json.dumps(report, indent=2))
        return 1
    print(json.dumps({key: report[key] for key in ("status", "native_processes", "native_cases", "all_commitment_work",
                     "independent_commitment_identity_checks", "elapsed_seconds")}, indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
