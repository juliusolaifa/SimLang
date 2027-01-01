#!/usr/bin/env python3
"""Independent exact-effect, numerical and process checks for one governed task.

Checked source plans are the retained compiler boundary. These checks inspect
the new invocation relationships and do not import JSON into runtime authority.
"""
from __future__ import annotations

import argparse
import copy
from fractions import Fraction
import hashlib
import json
import math
import os
from pathlib import Path
import resource
import select
import stat
import struct
import subprocess
import sys
import time

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent / "p6-m1-durable-begin"))
import verify_begin as beginning
from verify_begin import loads, write_json, inventory, sha, sha_bytes, Inspector as BeginInspector
from canonical import canonical_bytes, require
from verify_rng import expected_vector

NATIVE_VERSION = "0.1.0-dev.5"


def bits(value):
    return struct.pack(">d", float(value)).hex()


def number(value):
    require(isinstance(value, str) and len(value) == 16 and value == value.lower(), "canonical binary64 bits")
    result = struct.unpack(">d", bytes.fromhex(value))[0]
    require(math.isfinite(result), "finite binary64 payload")
    return result


def factor_key(values):
    if isinstance(values, dict):
        return tuple(sorted((name, Fraction(value)) for name, value in values.items()))
    return tuple(sorted((item["name"], Fraction(item["value"])) for item in values))


class Harness:
    def __init__(self, repo, binary, reference, output, expected_version=NATIVE_VERSION):
        self.repo, self.binary, self.reference_path, self.output = repo, binary, reference, output
        self.profile = loads((HERE / "qualification_profile.json").read_bytes())
        self.reference = loads(reference.read_bytes())
        require(self.reference["reference"]["production_commit"] == self.profile["reference_commit"] and
                self.reference["reference"]["verified_manifest_entries"] == 218 and
                self.reference["reference"]["verified_R_modules"] == 157, "frozen R source identity")
        require(self.reference["forbidden_calls"] == [] and self.reference["global_rng_unchanged"] is True,
                "retained R oracle boundary")
        self.normal_rule = loads((HERE.parent / "p6-m1-serial-realization/numerical_profile.json").read_bytes())["operations"]["normal"]
        for key in ("absolute", "relative", "additional_scale"):
            require(self.profile["source_observation_comparison"][key] == self.normal_rule[key],
                    "unchanged adopted Normal comparison gate")
        self.begin_inspector = BeginInspector(expected_version)
        self.started = time.monotonic()
        self.processes, self.cases, self.mutations = [], [], []
        self.store_work, self.invocation_work = [], []
        self.accounted_roots = set()
        self.identity_checks = self.packet_word_checks = self.sample_checks = self.frozen_sample_checks = 0
        self.source_crosswalk = []
        self.observations = []
        self.maximum_sample_error = 0.0
        for name in ("stores", "sources", "processes", "mutations", "isolated-cwd"):
            (output / name).mkdir(mode=0o700)
        self.cwd = output / "isolated-cwd"
        for name in ("sample-mean-demo", "m1-normal-location-variance"):
            directory = self.cwd / "results" / name
            directory.mkdir(parents=True)
            (directory / "owner-sentinel.txt").write_text("Existing source store is outside the qualification mapping.\n")
        self.sentinels = inventory(self.cwd)
        self.environment = os.environ.copy()
        self.environment["PATH"] = "/simlang-no-host-runtimes"
        self.environment["LC_ALL"] = "C"

    def root(self, name):
        path = self.output / "stores" / name
        path.mkdir(mode=0o700)
        return path

    def source(self, name, text):
        path = self.output / "sources" / (name + ".sl")
        path.write_bytes(text.encode() if isinstance(text, str) else text)
        return path

    def budget(self):
        require(time.monotonic() - self.started < self.profile["resource_limits"]["qualification_timeout_seconds"],
                "invocation qualification elapsed budget")
        require(len(self.processes) < self.profile["resource_limits"]["maximum_processes"], "invocation process budget")

    def retain(self, name, argv, stdout, stderr, returncode, elapsed, before, root, extras=None):
        record = {"name": name, "argv": argv, "returncode": returncode, "elapsed_seconds": elapsed,
                  "PATH": self.environment["PATH"], "cwd": str(self.cwd), "qualification_root": str(root),
                  "root_inventory_before": before, "stdout_bytes": len(stdout), "stderr_bytes": len(stderr)}
        if extras:
            record.update(extras)
        self.processes.append(record)
        directory = self.output / "processes"
        (directory / (name + ".stdout.jsonl")).write_bytes(stdout)
        (directory / (name + ".stderr.json")).write_bytes(stderr)
        try:
            record["root_inventory_after"] = inventory(root)
            record["source_production_store_sentinels_unchanged"] = inventory(self.cwd) == self.sentinels
        except Exception as error:
            record["post_process_inventory_error"] = str(error)
        write_json(directory / (name + ".process.json"), record)
        require(len(stdout) + len(stderr) <= self.profile["resource_limits"]["child_output_bytes"], "bounded child output")
        require("post_process_inventory_error" not in record, "post-process store inventory")
        require(record["source_production_store_sentinels_unchanged"], "source production stores unchanged")
        return record

    def run(self, name, source, root, mode="eligible", selector="first-generator", replicate=None,
            expected=0, code=None, unchanged=False, label=None, frozen=None):
        self.budget()
        label = label or name
        args = [mode, str(source), str(root), label, selector]
        if replicate is not None:
            args.append(str(replicate))
        argv = [str(self.binary), *args]
        before = inventory(root)
        start = time.monotonic()
        timeout = self.profile["resource_limits"]["child_timeout_seconds"]
        try:
            result = subprocess.run(argv, cwd=self.cwd, env=self.environment, capture_output=True,
                                    timeout=timeout, check=False)
        except subprocess.TimeoutExpired as error:
            self.retain(name, argv, error.stdout or b"", error.stderr or b"", None,
                        time.monotonic() - start, before, root,
                        {"timed_out": True, "timeout_seconds": timeout,
                         "termination": "subprocess.run terminated and waited; return code unavailable"})
            raise AssertionError(name + ": native process timeout") from error
        record = self.retain(name, argv, result.stdout, result.stderr, result.returncode,
                             time.monotonic() - start, before, root)
        require(result.returncode == expected,
                f"{name}: expected exit {expected}, got {result.returncode}: {result.stderr.decode(errors='replace')}")
        output = None
        if expected in (0, 75, 76):
            require(result.stderr == b"", "normal/intentional exit stderr is empty")
            output = loads(result.stdout)
            require(output["status"] == ("Complete" if expected == 0 else "BeforeProcessExit"), "honest driver phase")
            self.inspect_snapshot(name, output, source, root, label, selector, replicate, frozen)
            if expected in (75, 76):
                require(not output["resume_authorized"], "diagnostic exit snapshot cannot authorize recovery")
        else:
            require(result.stdout == b"", "early refusal stdout is empty")
            output = loads(result.stderr)
            if code is not None:
                require(output.get("code") == code, f"{name}: expected refusal {code}, observed {output.get('code')}")
            if list(root.rglob("REGISTRATION.json")):
                self.persisted(source, root, label)
        if unchanged:
            require(before == record["root_inventory_after"], "refused operation preserves full inventory")
        self.cases.append({"name": name, "mode": mode, "returncode": expected,
                           "code": output.get("code") if output else None, "status": "PASS"})
        return output

    def persisted(self, source, root, label):
        matches = list(root.rglob("REGISTRATION.json"))
        require(len(matches) == 1, "exactly one registered store")
        store = matches[0].parent
        require({p.name for p in store.iterdir()} in ({"OWNER.json", "REGISTRATION.json"}, beginning.FILES),
                "no durable candidate, acceptance or report record")
        bundle = {"root_reservation": loads((root / "ROOT.json").read_bytes())}
        for name, field in (("OWNER.json", "owner"), ("REGISTRATION.json", "registration"), ("BEGIN.json", "begin")):
            path = store / name
            if not path.exists():
                bundle[field] = None
                continue
            meta = path.lstat()
            require(stat.S_ISREG(meta.st_mode) and stat.S_IMODE(meta.st_mode) == 0o600 and meta.st_nlink == 1,
                    "private single-link retained record")
            require(meta.st_size <= (1048576 if name == "BEGIN.json" else 2097152), "bounded persisted record")
            bundle[field] = loads(path.read_bytes())
        work = self.begin_inspector.bundle(bundle, source.read_bytes(), str(source), root, label)
        if str(root) not in self.accounted_roots:
            self.accounted_roots.add(str(root))
            self.store_work.append({"case": label, **work})
        return bundle

    @staticmethod
    def output_boundary(output):
        require(output["schema"] == "SimLang-Native-InvocationDriver-v1" and output["qualification_only"] is True,
                "development driver schema and purpose")
        for flag in ("production_dispatch_authorized", "scientific_admission", "resume_authorized"):
            require(output[flag] is False, "ungranted outer authority: " + flag)
        require(output["scientific_commits"] == output["reports"] == 0, "no scientific commitment or report")

    def envelope(self, envelope, domain):
        require(set(envelope) == {"identity", "descriptor"}, "exact invocation evidence envelope")
        expected = sha_bytes(canonical_bytes(domain, envelope["descriptor"]))
        require(envelope["identity"] == expected, "independent envelope identity: " + domain)
        self.identity_checks += 1
        return envelope["descriptor"]

    def compare_sample(self, actual, expected, scale, label):
        a, b = number(actual), number(expected)
        error = abs(a - b)
        bound = self.normal_rule["absolute"] + self.normal_rule["relative"] * max(abs(b), scale)
        require(error <= bound, f"{label}: sample difference {error} exceeds retained Normal gate {bound}")
        self.maximum_sample_error = max(self.maximum_sample_error, error)
        self.sample_checks += 1

    def inspect_snapshot(self, name, output, source, root, label, selector, replicate, frozen, account=True):
        self.output_boundary(output)
        bundle = self.persisted(source, root, label)
        registration = bundle["registration"]
        preparation = registration["descriptor"]["preparation"]
        p = preparation["descriptor"]
        begin = bundle["begin"]
        require(begin is not None, "a scoped invocation requires persisted BEGIN")
        b = begin["descriptor"]
        self.begin_inspector.same(loads(output["prepared_json"]), preparation, "exact exported preparation")
        self.begin_inspector.same(loads(output["registration_json"]), registration, "exact exported registration")
        self.begin_inspector.same(loads(output["begin_json"]), begin, "exact exported historical BEGIN")
        candidates = [task for task in p["tasks"] if task["begin_eligible"] and
                      (replicate is None or task["descriptor"]["replicate"] == replicate)]
        task = candidates[-1] if selector == "last-generator" else candidates[0]
        require(output["selected_task"] == b["task_identity"] == task["identity"], "exact independently selected registered task")
        t = task["descriptor"]
        generator = task["generator_parameters"]
        effect = task["effect"]["descriptor"]
        n = generator["count"]
        mean, variance = float(Fraction(generator["mean"])), float(Fraction(generator["variance"]))
        if source.name in ("renamed_composite.sl", "literal_parameters.sl", "changed_location.sl"):
            expected_mean = Fraction(3, 2) if source.name == "changed_location.sl" else Fraction(0)
            require(Fraction(generator["mean"]) == expected_mean and Fraction(generator["variance"]) == 1 and n == 4,
                    "independent modified-source generator parameters")
        invocation = loads(output["invocation_json"])
        i = self.envelope(invocation, "simlang/invocation/scoped/v1")
        expected_i = {
            "schema": "SimLang-ScopedGeneratorInvocation-v1",
            "profile": "source-bound-generator-invocation-qualification-v1",
            "authority": "opaque_live_begin_consumption", "preparation_identity": preparation["identity"],
            "registration_identity": registration["identity"], "root_reservation_identity": bundle["root_reservation"]["identity"],
            "begin_identity": begin["identity"], "task_identity": task["identity"], "task": task,
            "epoch": 1, "generation": 1, "attempt": 1, "begin_event_ordinal": 1,
            "result_port": t["node"]["outputs"][0], "mean_binary64": bits(mean), "variance_binary64": bits(variance),
            "normal_profile": "normal-cosine-two-uniform-candidate-v0.1", "primitive_budget": 2 * n,
            "primitive_words_consumed": 0, "scientific_admission": False, "scientific_units_committed": 0,
            "accepted_parent_authority": False, "production_dispatch_authorized": False, "resume_authorized": False,
        }
        for key in ("source", "scientific_plan", "execution_request", "report_request", "source_inspection_binding",
                    "occurrence_label", "engine_version", "engine_build", "reference_commit", "book_commit",
                    "numerical_profile", "conversion_profile", "backend", "workers", "source_store_request",
                    "store_mapping", "store_profile"):
            expected_i[key] = p[key]
        self.begin_inspector.same(i, expected_i, "exact governed invocation source, BEGIN, task, input and effect binding")
        candidate = loads(output["candidate_json"]) if output["candidate_json"] is not None else None
        eligibility = loads(output["eligibility_json"]) if output["eligibility_json"] is not None else None
        packet = port = None
        if candidate is not None:
            c = self.envelope(candidate, "simlang/invocation/generator-candidate/v1")
            packet = c["primitive_packet"]
            q = self.envelope(packet, "simlang/invocation/primitive-packet/v1")
            expected, _ = expected_vector({"seed": effect["seed"], "slot": effect["slot"], "offset": 0, "count": 2 * n})
            expected_packet = {
                "schema": "SimLang-Invocation-PrimitivePacket-v1", "invocation_identity": invocation["identity"],
                "effect_identity": task["effect"]["identity"], "task_identity": task["identity"], "begin_identity": begin["identity"],
                "address_token": effect["address_token"], "slot": effect["slot"], "seed": effect["seed"],
                "budget": 2 * n, "contract": effect["contract"], "backend": effect["backend"], "allocator": effect["allocator"],
                "start": expected["start"], "end": expected["end"], "numerators": expected["numerators"],
                "uniform_bits": expected["uniform_bits"], "steps": 2 * n, "offset_start": 0, "offset_end": 2 * n,
                "complete": True, "production_cursor_ownership": False,
            }
            self.begin_inspector.same(q, expected_packet, "independent exact registered primitive packet and successor")
            require(q["start"] == effect["cursor_start"], "registered start matches independent complete packet")
            self.packet_word_checks += 2 * n
            require(len(c["outputs"]) == 1, "one generator output only, no method or cohort realization")
            port = c["outputs"][0]
            o = self.envelope(port, "simlang/invocation/result-port/v1")
            require(o["status"] == "Available" and o["code"] is None and
                    isinstance(o["value_bits"], list) and len(o["value_bits"]) == n,
                    "registered fixture returns exactly one complete available sample")
            expected_port = {
                "schema": "SimLang-GeneratorCandidate-Port-v1", "task_identity": task["identity"],
                "producer": t["logical_node"], "name": t["node"]["outputs"][0]["name"],
                "type": t["node"]["outputs"][0]["type"], "count": n, "status": "Available", "code": None,
                "value_bits": o["value_bits"], "primitive_identity": packet["identity"],
                "normal_profile": "normal-cosine-two-uniform-candidate-v0.1",
                "transformation_profile": effect["contract"], "source_generator_type": generator["type"],
                "origin": "governed_generator_invocation", "observed_projection": False, "accepted_parent_authority": False,
            }
            self.begin_inspector.same(o, expected_port, "exact private generator output port, origin and primitive association")
            scale = max(abs(mean), math.sqrt(variance))
            for index, actual in enumerate(o["value_bits"]):
                require(actual != "8000000000000000", "canonical zero sample payload")
                u1, u2 = (number(x) for x in expected["uniform_bits"][2 * index:2 * index + 2])
                radius = math.sqrt(-2.0 * math.log(u1))
                angle = (2.0 * math.pi) * u2
                z = radius * math.cos(angle)
                value = mean + math.sqrt(variance) * z
                self.compare_sample(actual, bits(0.0 if value == 0.0 else value), scale, name + "/sample/" + str(index))
            expected_candidate = {
                "schema": "SimLang-GovernedGeneratorCandidate-v1", "profile": expected_i["profile"],
                "invocation_identity": invocation["identity"], "invocation": invocation,
                "begin_identity": begin["identity"], "registration_identity": registration["identity"],
                "task_identity": task["identity"], "primitive_packet": packet, "outputs": [port],
                "primitive_words_consumed": 2 * n, "numeric_candidates": 1, "method_invocations": 0,
                "scientific_admission": False, "scientific_units_committed": 0, "production_dispatch_authorized": False,
                "accepted_parent_authority": False, "public_release_authorized": False, "attempt_unresolved": True,
            }
            self.begin_inspector.same(c, expected_candidate, "complete candidate with no promoted scientific authority")
            if frozen is not None:
                document = loads(p["checked_document_json"])
                scenario = next(s for s in document["scientific"]["descriptor"]["scenarios"] if s["identity"] == t["scenario"])
                fixture = next(f for f in self.reference["fixtures"] if f["id"] == frozen)
                row = next(u for u in fixture["units"] if factor_key(u["factors"]) == factor_key(scenario["factors"]) and
                           u["replicate"] == t["replicate"])
                require(row["slot"] == effect["slot"], "exact frozen-R source-unit/replicate slot crosswalk")
                for key in ("seed", "start", "end", "numerators", "uniform_bits", "steps", "offset_start", "offset_end"):
                    require(q[key] == row["primitive"][key], "frozen R packet " + key)
                robs = row["observation"]
                require(robs["status"] == "Available" and robs["code"] is None and robs["name"] == o["name"],
                        "frozen R sample disposition/name")
                require(len(robs["value_bits"]) == n, "frozen R sample extent")
                for index, (a, bvalue) in enumerate(zip(o["value_bits"], robs["value_bits"])):
                    self.compare_sample(a, bvalue, scale, name + "/frozen_R/" + str(index))
                    self.frozen_sample_checks += 1
                self.source_crosswalk.append({"case": name, "fixture": frozen, "native_scenario": t["scenario"],
                                              "R_scenario": row["scenario_origin_id"], "replicate": t["replicate"],
                                              "slot": effect["slot"], "native_candidate": candidate["identity"],
                                              "R_observation": robs["identity"]})
        require(eligibility is None or candidate is not None, "eligibility requires a returned candidate")
        if eligibility is not None:
            e = self.envelope(eligibility, "simlang/invocation/eligibility/v1")
            expected_e = {
                "schema": "SimLang-GeneratorCandidateEligibility-v1", "status": "EligibleCandidateAtCheckedLiveCut",
                "profile": expected_i["profile"], "candidate_identity": candidate["identity"], "candidate": candidate,
                "invocation_identity": invocation["identity"], "begin_identity": begin["identity"],
                "registration_identity": registration["identity"], "root_reservation_identity": bundle["root_reservation"]["identity"],
                "checked_event_ordinal": 1,
                "eligibility_basis": "qualified_internal_construction_private_candidate_seal_and_exact_live_context",
                "historical_snapshot_only": True, "current_applicability_authority": False,
                "independent_numerical_verification": False, "verification_primitive_steps": 0, "verification_transform_calls": 0,
                "scientific_admission": False, "scientific_units_committed": 0, "accepted_parent_authority": False,
                "production_dispatch_authorized": False, "public_release_authorized": False, "resume_authorized": False,
                "attempt_unresolved": True, "eligibility_receipt_durable": False,
            }
            self.begin_inspector.same(e, expected_e, "historical eligibility is exact and grants no admission or current authority")
        words = 2 * n if candidate is not None else 0
        phase, reason = ("EligibilityChecked", None) if eligibility is not None else ("CandidateReturned", None) if candidate is not None else ("InvocationIssued", None)
        if output["status"] == "Complete" and eligibility is None:
            phase = "HeldUnresolved"
            reason = "CandidateDroppedBeforeEligibility" if candidate is not None else "InvocationDroppedBeforeRealization"
        progress = {
            "schema": "SimLang-Invocation-Progress-v1", "phase": phase, "attempt_unresolved": True, "progress_durable": False,
            "invocations_issued": 1, "invocations_started": int(candidate is not None), "primitive_words_consumed": words,
            "primitive_consumption_known": True, "primitive_words_may_have_been_consumed": words != 0,
            "normal_transform_calls": n if candidate is not None else 0, "numeric_candidates_returned": int(candidate is not None),
            "verification_primitive_steps": 0, "verification_transform_calls": 0, "method_invocations": 0,
            "scientific_admissions": 0, "scientific_commits": 0, "reports": 0, "recovered_executions": 0,
            "invocation_identity": invocation["identity"], "candidate_identity": candidate["identity"] if candidate is not None else None,
            "primitive_packet": packet, "hold_reason": reason, "production_dispatch_authorized": False, "resume_authorized": False,
        }
        audit = loads(output["audit_json"])
        expected_audit = {
            "schema": "SimLang-Occurrence-LiveAudit-v1", "status": "VerifiedLiveCut", "registration_identity": registration["identity"],
            "root_reservation_identity": bundle["root_reservation"]["identity"],
            "container_inventories": beginning.container_chain(root, p["source_store_request"]),
            "state": "OpenAttempt", "begin_records": 1, "store_accessed": True, "resume_authorized": False,
            "runtime_ready": False, "dispatch_authorized": False, "scientific_admission": False,
            "scientific_units_committed": 0, "primitive_words_consumed": words, "invocation_progress": progress,
        }
        self.begin_inspector.same(audit, expected_audit, "live audit accounts for exactly one scoped invocation and actual effects")
        if output["expected_refusal_json"] is not None:
            error = loads(output["expected_refusal_json"])
            require(error["code"] == "OCCURRENCE_OPEN_ATTEMPT" and error["begin_may_exist"] is True and
                    error["primitive_words_consumed"] == words and error["invocation_progress"] == progress,
                    "second BEGIN refusal preserves actual held invocation progress")
        if account:
            require(not any(row["case"] == name for row in self.invocation_work), "one physical-work row per native invocation process")
            self.invocation_work.append({"case": name, "task_identity": task["identity"], "scenario": t["scenario"],
                                         "replicate": t["replicate"], "slot": effect["slot"], "sample_count": n,
                                         "invocations_issued": 1, "invocations_started": int(candidate is not None),
                                         "primitive_words_consumed": words, "normal_transform_calls": n if candidate is not None else 0,
                                         "sampled_scalars": n if candidate is not None else 0,
                                         "numeric_candidates_returned": int(candidate is not None),
                                         "eligibility_checks_completed": int(eligibility is not None),
                                         "method_invocations": 0, "scientific_admissions": 0, "scientific_commits": 0,
                                         "reports": 0, "recovered_executions": 0, "last_observed_phase": phase,
                                         "progress_durable": False})

    def inspect_refusal_progress(self, error, snapshot):
        previous = loads(snapshot["audit_json"])["invocation_progress"]
        expected = copy.deepcopy(previous)
        expected.update(phase="HeldUnresolved", hold_reason=error["code"])
        require(error["schema"] == "SimLang-Native-InvocationDiagnostic-v1" and
                error["code"] == "OCCURRENCE_STORE_INTEGRITY" and error["store_accessed"] is True and
                error["begin_may_exist"] is True and error["primitive_words_consumed"] == previous["primitive_words_consumed"],
                "post-corruption refusal retains known completed scientific work")
        self.begin_inspector.same(error["invocation_progress"], expected, "corruption cannot reset or enlarge invocation work")
        for name in ("scientific_admission", "production_dispatch_authorized", "resume_authorized"):
            require(error[name] is False, "refusal grants no authority")
        require(error["scientific_units_committed"] == 0, "refusal is not a scientific commit")
        self.invocation_work[-1]["last_observed_phase"] = "HeldUnresolved"

    def same_scientific_input(self, first, second):
        i1, i2 = loads(first["invocation_json"]), loads(second["invocation_json"])
        c1, c2 = loads(first["candidate_json"]), loads(second["candidate_json"])
        require(i1["identity"] != i2["identity"] and c1["identity"] != c2["identity"], "physical occurrence has distinct invocation/candidate custody")
        a = c1["descriptor"]["primitive_packet"]["descriptor"]
        b = c2["descriptor"]["primitive_packet"]["descriptor"]
        for name in ("address_token", "slot", "seed", "budget", "start", "end", "numerators", "uniform_bits", "steps"):
            require(a[name] == b[name], "occurrence label/store does not choose scientific primitive input")
        require(c1["descriptor"]["outputs"][0]["descriptor"]["value_bits"] == c2["descriptor"]["outputs"][0]["descriptor"]["value_bits"],
                "same scientific unit retains numerical sample across fresh occurrences")

    def total_invocation_work(self):
        keys = ("invocations_issued", "invocations_started", "primitive_words_consumed", "normal_transform_calls",
                "sampled_scalars", "numeric_candidates_returned", "eligibility_checks_completed", "method_invocations",
                "scientific_admissions", "scientific_commits", "reports", "recovered_executions")
        return {key: sum(row[key] for row in self.invocation_work) for key in keys}

    def semantic_controls(self, output, source, root, label):
        domains = {
            "SimLang-Occurrence-Task-v1": "simlang/occurrence/task/v1",
            "SimLang-Occurrence-DeclarationInput-v1": "simlang/occurrence/declaration-input/v1",
            "SimLang-Occurrence-EffectAssignment-v1": "simlang/occurrence/effect-assignment/v1",
            "SimLang-ScopedGeneratorInvocation-v1": "simlang/invocation/scoped/v1",
            "SimLang-Invocation-PrimitivePacket-v1": "simlang/invocation/primitive-packet/v1",
            "SimLang-GeneratorCandidate-Port-v1": "simlang/invocation/result-port/v1",
            "SimLang-GovernedGeneratorCandidate-v1": "simlang/invocation/generator-candidate/v1",
            "SimLang-GeneratorCandidateEligibility-v1": "simlang/invocation/eligibility/v1",
        }

        def renew(value):
            if isinstance(value, list):
                for child in value:
                    renew(child)
            elif isinstance(value, dict):
                for key, child in value.items():
                    if key != "identity":
                        renew(child)
                if "identity" in value and "descriptor" in value:
                    descriptor = value["descriptor"]
                    require(descriptor["schema"] in domains, "known mutation envelope schema")
                    value["identity"] = sha_bytes(canonical_bytes(domains[descriptor["schema"]], descriptor))

        def valid_envelopes(value):
            count = 0
            if isinstance(value, list):
                return sum(valid_envelopes(child) for child in value)
            if isinstance(value, dict):
                count = sum(valid_envelopes(child) for child in value.values())
                if "identity" in value and "descriptor" in value:
                    descriptor = value["descriptor"]
                    require(value["identity"] == sha_bytes(canonical_bytes(domains[descriptor["schema"]], descriptor)),
                            "rehashed semantic control has internally valid envelope identity")
                    count += 1
            return count

        controls = (
            ("declaration_value", "exact governed invocation"),
            ("wrong_effect_slot", "exact governed invocation"),
            ("wrong_unit", "exact governed invocation"),
            ("primitive_word", "independent exact registered primitive packet"),
            ("sample_value", "sample difference"),
            ("port_producer", "exact private generator output"),
            ("promoted_admission", "complete candidate with no promoted scientific authority"),
            ("eligibility_candidate", "historical eligibility is exact"),
        )
        for kind, expected_reason in controls:
            altered = copy.deepcopy(output)
            invocation = loads(altered["invocation_json"])
            candidate = loads(altered["candidate_json"])
            eligibility = loads(altered["eligibility_json"])
            i, c, e = invocation["descriptor"], candidate["descriptor"], eligibility["descriptor"]
            packet = c["primitive_packet"]
            port = c["outputs"][0]
            if kind == "declaration_value":
                i["task"]["input_witnesses"][0]["descriptor"]["exact_value"] = "999/1"
            elif kind == "wrong_effect_slot":
                i["task"]["effect"]["descriptor"]["slot"] += 1
            elif kind == "wrong_unit":
                i["task"]["descriptor"]["replicate"] += 1
            elif kind == "primitive_word":
                packet["descriptor"]["numerators"][0] += 1
            elif kind == "sample_value":
                port["descriptor"]["value_bits"][0] = bits(1000000.0)
            elif kind == "port_producer":
                port["descriptor"]["producer"] += "/different-source-producer"
            elif kind == "promoted_admission":
                c["scientific_admission"] = True
            renew(invocation)
            i["task_identity"] = i["task"]["identity"]
            renew(invocation)
            c["invocation"] = copy.deepcopy(invocation)
            c["invocation_identity"] = invocation["identity"]
            c["task_identity"] = i["task_identity"]
            packet["descriptor"]["invocation_identity"] = invocation["identity"]
            packet["descriptor"]["task_identity"] = i["task_identity"]
            packet["descriptor"]["effect_identity"] = i["task"]["effect"]["identity"]
            renew(packet)
            port["descriptor"]["primitive_identity"] = packet["identity"]
            port["descriptor"]["task_identity"] = i["task_identity"]
            renew(port)
            renew(candidate)
            e["candidate"] = copy.deepcopy(candidate)
            e["candidate_identity"] = candidate["identity"] if kind != "eligibility_candidate" else "0" * 64
            e["invocation_identity"] = invocation["identity"]
            renew(eligibility)
            audit = loads(altered["audit_json"])
            audit["invocation_progress"]["invocation_identity"] = invocation["identity"]
            audit["invocation_progress"]["candidate_identity"] = candidate["identity"]
            audit["invocation_progress"]["primitive_packet"] = copy.deepcopy(packet)
            count = sum(valid_envelopes(value) for value in (invocation, candidate, eligibility, audit))
            for key, value in (("invocation_json", invocation), ("candidate_json", candidate),
                               ("eligibility_json", eligibility), ("audit_json", audit)):
                altered[key] = json.dumps(value, separators=(",", ":"), ensure_ascii=False)
            write_json(self.output / "mutations" / (kind + ".json"), altered)
            try:
                self.inspect_snapshot("mutation_" + kind, altered, source, root, label,
                                      "first-generator", 1, None, account=False)
            except AssertionError as error:
                require(expected_reason in str(error), f"semantic mutation {kind} failed at unintended check: {error}")
                self.mutations.append({"case": kind, "status": "REFUSED", "reason": str(error),
                                       "enclosing_hashes_recomputed": True, "internally_valid_envelopes_checked": count,
                                       "native_execution": False})
            else:
                raise AssertionError("semantic mutation unexpectedly accepted: " + kind)

    def first_line(self, process):
        buffer = bytearray()
        deadline = time.monotonic() + 15
        while b"\n" not in buffer:
            remaining = deadline - time.monotonic()
            require(remaining > 0, "held process readiness timeout")
            ready, _, _ = select.select([process.stdout], [], [], remaining)
            require(ready, "held process did not emit readiness snapshot")
            chunk = os.read(process.stdout.fileno(), 65536)
            require(chunk, "held process closed before readiness snapshot")
            buffer.extend(chunk)
            require(len(buffer) <= self.profile["resource_limits"]["child_output_bytes"], "bounded held snapshot")
        require(buffer.count(b"\n") == 1, "one paused snapshot before release")
        return bytes(buffer)

    def hold_corruption(self, name, source, root, mode, frozen):
        self.budget()
        argv = [str(self.binary), mode, str(source), str(root), name, "first-generator"]
        before = inventory(root)
        start = time.monotonic()
        process = subprocess.Popen(argv, cwd=self.cwd, env=self.environment,
                                   stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        initial, stdout, stderr = b"", b"", b""
        extras = {}
        try:
            initial = self.first_line(process)
            output = loads(initial)
            require(output["status"] == ("HoldingBeforeRealize" if mode == "hold-invocation" else "HoldingBeforeSubmit"),
                    "exact paused boundary")
            self.inspect_snapshot(name, output, source, root, name, "first-generator", None, frozen)
            begin_file = next(root.rglob("BEGIN.json"))
            original = begin_file.read_bytes()
            (self.output / "processes" / (name + ".BEGIN.before.json")).write_bytes(original)
            begin_file.write_bytes(original + b" ")
            extras["deliberate_live_mutation"] = {"path": str(begin_file), "mutation": "append one whitespace byte",
                                                  "before_sha256": sha_bytes(original), "after_sha256": sha(begin_file)}
            stdout, stderr = process.communicate(input=b"\n", timeout=30)
            extras["mutation_remains_exact"] = begin_file.read_bytes() == original + b" "
        except Exception as error:
            process.kill()
            tail, errors = process.communicate()
            stdout += tail
            stderr += errors
            extras["aborted"] = True
            extras["abort_reason"] = str(error)
            self.retain(name, argv, initial + stdout, stderr, process.returncode,
                        time.monotonic() - start, before, root, extras)
            raise
        self.retain(name, argv, initial + stdout, stderr, process.returncode,
                    time.monotonic() - start, before, root, extras)
        require(process.returncode == 2 and stdout == b"", "corrupted live cut refuses without a later success receipt")
        error = loads(stderr)
        require(error["status"] == "Refused" and extras["mutation_remains_exact"], "typed refusal preserves corrupted evidence")
        self.inspect_refusal_progress(error, output)
        self.cases.append({"name": name, "mode": mode, "returncode": 2, "code": error["code"], "status": "PASS"})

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
            output = self.run(name, source, self.root(name), selector=selector, replicate=replicate, frozen=frozen)
            primary.append((name, output))
        repeat = self.run("mean_same_unit_new_occurrence", mean, self.root("mean_same_unit_new_occurrence"),
                          replicate=1, frozen="sample_mean")
        self.same_scientific_input(primary[0][1], repeat)

        source_text = mean.read_text()
        renamed = self.source("renamed_composite", source_text.replace("mu", "location_factor")
                              .replace("v : ℝ₊", "variance_factor : ℝ₊")
                              .replace("Normal(location_factor, v)", "Normal(location_factor + 0, variance_factor * 1)"))
        self.run("renamed_composite", renamed, self.root("renamed_composite"))
        literal = self.source("literal_parameters", source_text.replace("Normal(mu, v) : n", "Normal(0, 1) : 4"))
        self.run("literal_parameters", literal, self.root("literal_parameters"))
        changed = self.source("changed_location", source_text.replace("mu : ℝ = 0", "mu : ℝ = 1.5"))
        self.run("changed_location", changed, self.root("changed_location"))
        self.run("candidate_pending", mean, self.root("candidate_pending"), mode="candidate", frozen="sample_mean")
        self.run("drop_invocation", mean, self.root("drop_invocation"), mode="drop-invocation", frozen="sample_mean")
        self.run("drop_candidate", mean, self.root("drop_candidate"), mode="drop-candidate", frozen="sample_mean")
        for name, mode, expected in (("process_after_preparation", "exit-after-invocation-prepared", 75),
                                    ("process_after_candidate", "exit-after-candidate", 76)):
            root = self.root(name)
            self.run(name, mean, root, mode=mode, expected=expected, frozen="sample_mean")
            self.run(name + "_reopen", mean, root, expected=2, unchanged=True, label=name)
        for name, mode in (("corrupt_before_effects", "hold-invocation"),
                           ("corrupt_after_effects", "hold-candidate")):
            root = self.root(name)
            self.hold_corruption(name, mean, root, mode, "sample_mean")
            self.run(name + "_reopen", mean, root, expected=2, unchanged=True, label=name)
        for selector in ("first-observation", "first-method", "unknown"):
            name = "refuse_" + selector
            self.run(name, mean, self.root(name), selector=selector, expected=2)
        bad_source = self.source("invalid_source", "study {\n")
        self.run("invalid_source", bad_source, self.root("invalid_source"), expected=2, unchanged=True)
        missing = self.output / "sources/missing.sl"
        self.run("missing_source", missing, self.root("missing_source"), expected=2, code="SOURCE_IO", unchanged=True)
        large = self.source("large_source", b" " * (1048576 + 1))
        self.run("source_limit", large, self.root("source_limit"), expected=2, code="SOURCE_LIMIT", unchanged=True)
        self.run("unknown_mode", mean, self.root("unknown_mode"), mode="import-receipt", expected=2, code="USAGE", unchanged=True)
        self.run("replicate_argument", mean, self.root("replicate_argument"), replicate="1.5", expected=2,
                 code="ARGUMENT_REPLICATE", unchanged=True)
        self.run("argument_limit", mean, self.root("argument_limit"), label="x" * 8193, expected=2,
                 code="ARGUMENT_LIMIT", unchanged=True)
        self.run("unregistered_replicate", mean, self.root("unregistered_replicate"), replicate=99, expected=2,
                 code="DRIVER_TASK_SELECTION", unchanged=True)

        self.semantic_controls(primary[0][1], mean, self.output / "stores/mean_first", "mean_first")
        require(inventory(self.cwd) == self.sentinels, "original source store sentinels and full directory inventory unchanged")
        for path in self.output.rglob("*"):
            require(not path.is_symlink() and (path.is_file() or path.is_dir()), "regular publishable evidence inventory")
        store_total = {name: sum(row[name] for row in self.store_work)
                       for name in self.store_work[0] if name != "case"}
        invocation_total = self.total_invocation_work()
        report = {
            "schema": "SimLang-M1-GovernedInvocation-IndependentVerification-v1", "status": "PASS",
            "binary_sha256": sha(self.binary), "qualification_profile_sha256": sha(HERE / "qualification_profile.json"),
            "frozen_r_reference_sha256": sha(self.reference_path), "frozen_r_compared": True,
            "native_processes": len(self.processes), "native_cases": len(self.cases), "cases": self.cases,
            "all_new_store_work": store_total, "store_case_work": self.store_work,
            "all_invocation_work": invocation_total, "invocation_case_work": self.invocation_work,
            "independent_occurrence_identity_checks": self.begin_inspector.identities,
            "independent_invocation_identity_checks": self.identity_checks,
            "independent_primitive_word_checks": self.packet_word_checks,
            "independent_sample_checks": self.sample_checks, "frozen_R_sample_comparisons": self.frozen_sample_checks,
            "maximum_sample_absolute_error": self.maximum_sample_error,
            "R_origin_crosswalk": self.source_crosswalk, "semantic_mutation_controls": self.mutations,
            "source_production_store_sentinels_unchanged": True, "isolated_PATH_without_host_runtimes": True,
            "publishable_evidence_regular_files_only": True,
            "process_exit_boundaries": ["after_scoped_invocation_preparation_before_effects", "after_candidate_snapshot_before_eligibility"],
            "exit_snapshot_authority": "Process diagnostic of completed API calls only; persisted BEGIN cannot reconstruct current work or authorize resume.",
            "earlier_partial_effect_faults": "separate native cfg(test) controls; no external partial-packet kill coverage claimed",
            "eligibility_boundary": "Trusted construction and current live binding recheck; independent trace/numerical comparisons are in this inspector.",
            "source_boundary": "Qualified checked-plan-to-occurrence-and-invocation verification, not a second general source compiler or arbitrary archive authenticity proof.",
            "scientific_admissions": 0, "scientific_commits": 0, "reports": 0, "recovered_executions": 0,
            "production_dispatch_authorized": False, "resume_authorized": False, "host_power_loss_qualified": False,
            "retained_numerical_and_rng_regression_work_included": False, "native_unit_fault_work_included": False,
            "candidate_children_peak_rss_kib": resource.getrusage(resource.RUSAGE_CHILDREN).ru_maxrss,
            "elapsed_seconds": time.monotonic() - self.started,
        }
        write_json(self.output / "verification.json", report)
        return report


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--repo", type=Path, required=True)
    parser.add_argument("--binary", type=Path, required=True)
    parser.add_argument("--r-reference", type=Path, required=True)
    parser.add_argument("--evidence-dir", type=Path, required=True)
    parser.add_argument("--native-version", default=NATIVE_VERSION)
    args = parser.parse_args()
    repo, binary, reference, output = (value.resolve() for value in
                                      (args.repo, args.binary, args.r_reference, args.evidence_dir))
    require(not output.is_relative_to(repo), "evidence must be outside source")
    output.mkdir(parents=True, exist_ok=True)
    require(not any(output.iterdir()), "fresh empty evidence directory; retain previous attempts")
    harness = None
    try:
        harness = Harness(repo, binary, reference, output, args.native_version)
        report = harness.execute()
    except Exception as error:
        report = {"schema": "SimLang-M1-GovernedInvocation-IndependentVerification-v1", "status": "FAIL",
                  "error_type": type(error).__name__, "error": str(error), "binary_sha256": sha(binary),
                  "native_processes": len(harness.processes) if harness else 0,
                  "retained_process_records": harness.processes if harness else [],
                  "completed_cases": harness.cases if harness else [],
                  "store_case_work": harness.store_work if harness else [],
                  "invocation_case_work": harness.invocation_work if harness else [],
                  "elapsed_seconds": time.monotonic() - harness.started if harness else None}
        write_json(output / "verification.json", report)
        print(json.dumps(report, indent=2))
        return 1
    print(json.dumps({key: report[key] for key in ("status", "native_processes", "native_cases", "all_invocation_work",
                     "independent_invocation_identity_checks", "independent_primitive_word_checks", "elapsed_seconds")}, indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
