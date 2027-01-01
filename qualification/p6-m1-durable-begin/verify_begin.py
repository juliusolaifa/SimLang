#!/usr/bin/env python3
"""Independent source, occurrence, persisted-BEGIN and process-boundary checks.

This is a retained-evidence and development-driver qualification harness. It
does not import serialized records into runtime authority or grant recovery.
"""
from __future__ import annotations

import argparse
import copy
import fcntl
from fractions import Fraction
import hashlib
import json
import os
from pathlib import Path
import resource
import select
import stat
import subprocess
import sys
import time

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent / "p6-m1-checked-plans"))
from canonical import canonical_bytes, require
from verify_checked import verify_document, keyed
sys.path.insert(0, str(HERE.parent / "p6-m1-native-entry"))
from verify_rng import expected_vector

PROFILE = "source-bound-generator-begin-qualification-v1"
STORE_PROFILE = "trusted-linux-local-process-loss-v1"
MAPPING = "qualification-relative-store-v1"
DOMAIN = "simlang/occurrence/"
FILES = {"OWNER.json", "REGISTRATION.json", "BEGIN.json"}


def sha_bytes(data):
    return hashlib.sha256(data).hexdigest()


def sha(path):
    return sha_bytes(Path(path).read_bytes())


def pairs(items):
    value = {}
    for key, child in items:
        require(key not in value, "duplicate JSON field")
        value[key] = child
    return value


def loads(data):
    return json.loads(data, object_pairs_hook=pairs,
                      parse_constant=lambda value: (_ for _ in ()).throw(AssertionError("nonfinite JSON")))


def write_json(path, value):
    Path(path).write_text(json.dumps(value, indent=2, ensure_ascii=False, allow_nan=False) + "\n")


def key(role, *parts):
    return "|".join(f"{len(part.encode('utf-8'))}:{part}" for part in (role, *parts))


def identity(domain, descriptor):
    return sha_bytes(canonical_bytes(DOMAIN + domain + "/v1", descriptor))


def enveloped(domain, descriptor):
    return {"identity": identity(domain, descriptor), "descriptor": descriptor}


def stamp(path):
    value = Path(path).stat(follow_symlinks=False)
    return {"device": str(value.st_dev), "inode": str(value.st_ino)}


def container_chain(root, logical_store):
    require(isinstance(logical_store, str) and 0 < len(logical_store.encode("utf-8")) <= 4096 and
            "\0" not in logical_store, "bounded nonempty source-store text")
    parts = logical_store.split("/")
    require(len(parts) <= 32 and all(part not in ("", ".", "..", "ROOT.json") for part in parts) and
            not Path(logical_store).is_absolute() and Path(logical_store).as_posix() == logical_store,
            "exact supported store components")
    result = []
    for index in range(len(parts)):
        path = root.joinpath(*parts[:index])
        entries = sorted((["ROOT.json"] if index == 0 else []) + [parts[index]], key=lambda s: s.encode())
        meta = path.lstat()
        require(stat.S_ISDIR(meta.st_mode) and stat.S_IMODE(meta.st_mode) == 0o700, "private regular container")
        require(sorted(p.name for p in path.iterdir()) == entries, "exact root/container inventory")
        result.append({"ordinal": index, "relative_component": None if index == 0 else parts[index - 1],
                       "identity": stamp(path), "role": "qualification_root" if index == 0 else "source_store_container",
                       "entries": entries})
    return result


def inventory(root):
    root = Path(root)
    if not root.exists():
        return {}
    result = {}
    for current, directories, files in os.walk(root, followlinks=False):
        for name in sorted(directories + files):
            path = Path(current) / name
            info = path.lstat()
            item = {"mode": oct(stat.S_IMODE(info.st_mode)), "inode": str(info.st_ino),
                    "device": str(info.st_dev), "links": info.st_nlink}
            if stat.S_ISLNK(info.st_mode):
                item.update(kind="symlink", target=os.readlink(path))
            elif stat.S_ISDIR(info.st_mode):
                item.update(kind="directory")
            elif stat.S_ISREG(info.st_mode):
                require(info.st_size <= 16777216, "bounded retained store file")
                item.update(kind="file", bytes=info.st_size, sha256=sha(path))
            else:
                item.update(kind="special")
            result[str(path.relative_to(root))] = item
    return result


def scoped_nodes(scenario):
    sid = scenario["identity"]
    result = {key("factor", sid, f["name"]) for f in scenario["factors"]}
    result.add(scenario["generator"]["producer"])
    result.update(v["projection"] for v in scenario["observed"])
    result.update(key("target", sid, t["name"]) for t in scenario["targets"])
    for method in scenario["methods"]:
        owner = method["owner"]
        result.update(key("input", owner, item["name"]) for item in method["inputs"])
        result.update(key("literal", owner, item["name"]) for item in method["inputs"]
                      if item["source"]["form"] == "literal")
        result.update(key("local", owner, item["name"]) for item in method["locals"])
        result.update(key("output", owner, item["name"]) for item in method["ports"])
    result.update(key("evaluation", sid, e["name"]) for e in scenario["evaluations"])
    return result


class Inspector:
    def __init__(self, expected_version="0.1.0-dev.4"):
        self.expected_version = expected_version
        self.identities = 0
        self.task_rows = 0
        self.input_witnesses = 0
        self.initial_cursor_checks = 0
        self.cursor_cache = {}

    def same(self, actual, expected, reason):
        require(canonical_bytes("simlang/qualification/comparison/v1", actual) ==
                canonical_bytes("simlang/qualification/comparison/v1", expected), reason)

    def envelope(self, value, domain, expected=None, extra=()):
        require(set(value) == {"identity", "descriptor", *extra}, f"{domain} envelope fields")
        require(value["identity"] == identity(domain, value["descriptor"]),
                f"independent {domain} descriptor identity")
        if expected is not None:
            self.same(value["descriptor"], expected, f"exact source-derived {domain} descriptor")
        self.identities += 1
        return value["descriptor"]

    def effect(self, document, scenario, replicate, slot, capacity):
        science = document["scientific"]["descriptor"]
        generator = scenario["generator"]
        seed = int(Fraction(science["replication"]["seed"]))
        cache_key = seed, slot
        if cache_key not in self.cursor_cache:
            expected, _ = expected_vector({"seed": seed, "slot": slot, "offset": 0, "count": 0})
            self.cursor_cache[cache_key] = expected["start"]
        component = key("local", generator["producer"], generator["name"])
        address = ["SimLang-I5A-address-v0.1", science["namespace"], scenario["name"],
                   str(replicate), "data", component, "0"]
        token = "".join(f"{len(v.encode('utf-8'))}:{v}" for v in address)
        self.initial_cursor_checks += 1
        return {"schema": "SimLang-Occurrence-EffectAssignment-v1", "namespace": science["namespace"],
                "seed": seed, "capacity": capacity,
                "scientific_plan": document["identities"]["scientific"]["sha256"],
                "scenario": scenario["identity"], "scenario_name": scenario["name"],
                "replicate": replicate, "role": "data", "component": component, "path": [],
                "address_token": token, "slot": slot, "budget": 2 * generator["count"],
                "contract": "normal-cosine-two-word-candidate-v1",
                "allocator": "append-only-full-stream-r1", "backend": "R-explicit-MRG32k3a-R-init-r1",
                "cursor_used": 0, "cursor_start": self.cursor_cache[cache_key],
                "primitive_words_consumed": 0, "production_cursor_ownership": False}

    def preparation(self, preparation, raw, locator, label, parameters=None):
        p = self.envelope(preparation, "preparation")
        document = loads(p["checked_document_json"])
        verify_document(document, raw, locator)
        science = document["scientific"]["descriptor"]
        nodes, grants = keyed(science["graph"]["nodes"], "id"), keyed(science["graph"]["grants"], "id")
        scenarios = sorted(science["scenarios"], key=lambda s: s["identity"].encode("utf-8"))
        replicates = int(Fraction(science["replication"]["replicates"]))
        units = replicates * len(scenarios)
        require(0 < units <= 64 and len(nodes) * replicates <= 4096, "complete bounded roster")
        if parameters is not None:
            actual = [(s["generator"]["mean"], s["generator"]["variance"], s["generator"]["count"])
                      for s in scenarios]
            require(actual == parameters, "independent fixture generator parameters")
        expected_tasks = []
        covered = set()
        ids = document["identities"]
        for index, scenario in enumerate(scenarios):
            local_nodes = scoped_nodes(scenario)
            require(not covered.intersection(local_nodes), "unambiguous scenario task scope")
            covered.update(local_nodes)
            factor_map = {key("factor", scenario["identity"], f["name"]): f for f in scenario["factors"]}
            for replicate in range(1, replicates + 1):
                slot = index * replicates + replicate - 1
                for node_id in sorted(local_nodes, key=lambda v: v.encode("utf-8")):
                    node = nodes[node_id]
                    descriptor = {"schema": "SimLang-Occurrence-Task-v1", "scientific_plan": ids["scientific"]["sha256"],
                                  "scenario": scenario["identity"], "replicate": replicate,
                                  "logical_node": node_id, "revision": node["revision"],
                                  "operation": node["operation"], "node": node}
                    task = enveloped("task", descriptor)
                    eligible = node_id == scenario["generator"]["producer"] and node["operation"] == "Normal.sample"
                    witnesses = []
                    if eligible:
                        for edge in node["inputs"]:
                            producer = nodes[edge["producer"]]
                            factor = factor_map[edge["producer"]]
                            grant = grants[edge["grant"]]
                            require(producer["operation"] == "design_literal" and producer["inputs"] == [],
                                    "declaration input has no unadmitted runtime parent")
                            require(producer["outputs"] == [{"name": edge["port"], "type": edge["type"]}],
                                    "exact declaration producer port and type")
                            require((grant["producer"], grant["port"], grant["consumer"], grant["kind"])
                                    == (edge["producer"], edge["port"], node_id, "internal")
                                    and edge["required_grant"] == "internal", "exact consumer-specific declaration grant")
                            witness = {"schema": "SimLang-Occurrence-DeclarationInput-v1",
                                       "source": ids["source"]["sha256"], "scientific_plan": ids["scientific"]["sha256"],
                                       "scenario": scenario["identity"], "replicate": replicate,
                                       "consumer_task": task["identity"], "edge": edge, "producer_node": producer,
                                       "factor": factor, "exact_value": factor["value"], "grant": grant,
                                       "purpose": "generator_internal_parameter", "origin": "verified_source_declaration",
                                       "scientific_result_admission": False, "public_release_authorized": False}
                            witnesses.append(enveloped("declaration-input", witness))
                        effect = enveloped("effect-assignment", self.effect(document, scenario, replicate, slot, units))
                    else:
                        effect = None
                    task.update(begin_eligible=eligible,
                                readiness="ExactDeclarationInputsMatched" if eligible else "OutsideInitialGeneratorBeginScope",
                                input_witnesses=witnesses,
                                generator_parameters=scenario["generator"] if eligible else None,
                                effect=effect, runtime_ready=False, dispatch_authorized=False)
                    expected_tasks.append(task)
        require(covered == set(nodes), "complete source task templates with no omitted node")
        require(len(p["tasks"]) == len(expected_tasks), "complete instantiated task inventory")
        for actual, expected in zip(p["tasks"], expected_tasks):
            self.envelope(actual, "task", expected["descriptor"],
                          extra=("begin_eligible", "readiness", "input_witnesses", "generator_parameters", "effect", "runtime_ready", "dispatch_authorized"))
            self.same(actual, expected, "exact registered task, readiness, declaration evidence and assigned effect")
            for witness, expected_witness in zip(actual["input_witnesses"], expected["input_witnesses"]):
                self.envelope(witness, "declaration-input", expected_witness["descriptor"])
                self.input_witnesses += 1
            if actual["effect"] is not None:
                self.envelope(actual["effect"], "effect-assignment", expected["effect"]["descriptor"])
            self.task_rows += 1
        expected_preparation = {
            "schema": "SimLang-Occurrence-Preparation-v1", "profile": PROFILE, "occurrence_label": label,
            "epoch": 1, "generation": 1, "source": ids["source"]["sha256"],
            "scientific_plan": ids["scientific"]["sha256"], "execution_request": ids["execution_request"]["sha256"],
            "report_request": ids["report_request"]["sha256"], "source_inspection_binding": ids["binding"]["sha256"],
            "source_inspection_binding_verified_for_runtime": False, "backend": "serial", "workers": 1,
            "source_store_request": document["execution_request"]["request"]["store"],
            "store_mapping": MAPPING, "store_profile": STORE_PROFILE,
            "engine_version": document["binding"]["engine"]["version"],
            "engine_build": document["binding"]["engine"]["build_commit"],
            "reference_commit": "ee38b7f630baa7f152c7fde92af88762432a3879",
            "book_commit": "4bf25f870b01f627a5acda1436beddf816824083",
            "numerical_profile": "source-bound-normal-candidate-qualification-v1",
            "conversion_profile": "i128-rational-binary64-nearest-even-v1",
            "checked_document_json": p["checked_document_json"], "unit_count": units,
            "registered_assignment_count": units, "task_count": len(expected_tasks), "tasks": expected_tasks,
            "primitive_words_consumed": 0, "numeric_candidates": 0, "store_accessed": False,
            "runtime_ready": False, "dispatch_authorized": False, "scientific_admission": False,
            "scientific_units_committed": 0}
        self.same(p, expected_preparation, "complete occurrence preparation authority and scope")
        require(p["engine_version"] == self.expected_version, "native increment version")
        return document, p

    def bundle(self, bundle, raw, locator, root, label, parameters=None):
        root_reservation, owner, registration, begin = (bundle["root_reservation"], bundle["owner"],
                                                       bundle["registration"], bundle.get("begin"))
        r = self.envelope(registration, "registration")
        preparation = r["preparation"]
        document, p = self.preparation(preparation, raw, locator, label, parameters)
        store = root / p["source_store_request"]
        require(root.is_absolute() and not root.is_symlink() and not store.is_symlink(), "explicit regular store mapping")
        for directory in (root, store):
            require(stat.S_IMODE(directory.stat().st_mode) == 0o700, "private directory mode")
        require(root.resolve() == root, "canonical qualification root")
        for ancestor in root.parents:
            require(not (ancestor / "ROOT.json").exists() and not (ancestor / "ROOT.json").is_symlink(),
                    "no overlapping ancestor reservation")
        self.envelope(root_reservation, "root-owner", {
            "schema": "SimLang-Occurrence-RootOwner-v1", "preparation_identity": preparation["identity"],
            "source_execution_request": p["execution_request"], "source_store_request": p["source_store_request"],
            "qualification_root": str(root), "root_identity": stamp(root), "mapping": MAPPING, "profile": STORE_PROFILE,
            "ownership_scope": "one_occurrence_per_fresh_qualification_root",
            "ownership": "create_new_root_reservation_and_kernel_lock", "record_state": "ReservedForFreshOccurrence",
            "generation": 1, "existing_root_must_be_empty": True, "stale_marker_reuse": False,
            "resume_authorized": False, "production_dispatch_authorized": False})
        chain = container_chain(root, p["source_store_request"])
        store_descriptor = {"mapping": MAPPING, "purpose": "qualification_only", "qualification_root": str(root),
                            "source_store_request": p["source_store_request"], "resolved_store": str(store),
                            "root_identity": stamp(root), "root_reservation_identity": root_reservation["identity"],
                            "root_reservation_file_identity": stamp(root / "ROOT.json"), "container_chain": chain,
                            "store_identity": stamp(store), "profile": STORE_PROFILE,
                            "hostile_path_races_supported": False, "power_loss_qualified": False, "resume_authorized": False}
        self.envelope(owner, "owner", {"schema": "SimLang-Occurrence-Owner-v1", "preparation_identity": preparation["identity"],
                      "store": store_descriptor, "generation": 1,
                      "ownership": "fresh_directory_exclusive_live_handle_and_kernel_lock"})
        expected_registration = {
            "schema": "SimLang-Occurrence-Registration-v1", "profile": PROFILE, "preparation": preparation,
            "store": store_descriptor, "root_reservation": root_reservation,
            "owner_identity": owner["identity"], "owner_file_identity": stamp(store / "OWNER.json"),
            "epoch": 1, "generation": 1, "event_ordinal": 0, "status": "RegisteredNoAttempt",
            "begin_binding_verified": True, "runtime_binding_verified": False, "runtime_ready": False,
            "dispatch_authorized": False, "invocation_authorized": False, "scientific_admission": False,
            "scientific_units_committed": 0, "store_accessed": True, "primitive_words_consumed": 0,
            "numeric_candidates": 0, "public_release_authorized": False}
        self.same(r, expected_registration, "registration binds exact source, store, owned file and beginning-only authority")
        if begin is not None:
            b = self.envelope(begin, "begin")
            task = next((t for t in p["tasks"] if t["identity"] == b["task_identity"]), None)
            require(task is not None and task["begin_eligible"] is True, "BEGIN exact eligible registered task")
            expected_begin = {
                "schema": "SimLang-Occurrence-BEGIN-v1", "event": "BEGIN", "profile": PROFILE,
                "registration_identity": registration["identity"], "preparation_identity": preparation["identity"],
                "occurrence_label": label, "generation": 1, "epoch": 1, "event_ordinal": 1, "attempt": 1,
                "task_identity": task["identity"], "task": task, "status": "Open", "durability_profile": STORE_PROFILE,
                "acknowledgement_contract": "complete_file_sync_then_directory_sync_then_live_handle",
                "runtime_ready": False, "dispatch_authorized": False, "invocation_authorized": False,
                "scientific_admission": False, "scientific_units_committed": 0, "primitive_words_consumed": 0,
                "numeric_candidates": 0, "public_release_authorized": False}
            self.same(b, expected_begin, "BEGIN exact authoritative predecessor, task, scope, attempt and unavailable dispatch")
        return {"root_reservations": 1, "source_store_containers_created": len(chain) - 1,
                "source_store_directories_created": 1, "regular_records_published": 3 + int(begin is not None),
                "units_registered": p["unit_count"], "tasks_registered": p["task_count"],
                "assignments_registered": p["registered_assignment_count"], "registration_events": 1,
                "begin_events": int(begin is not None), "primitive_words_consumed": 0, "numeric_candidates": 0,
                "method_invocations": 0, "scientific_admissions": 0, "scientific_commits": 0, "reports": 0}


class Harness:
    def __init__(self, repo, binary, output, expected_version="0.1.0-dev.4"):
        self.repo, self.binary, self.output = repo, binary, output
        self.profile = loads((HERE / "qualification_profile.json").read_bytes())
        self.started = time.monotonic()
        self.inspector = Inspector(expected_version)
        self.processes, self.cases, self.mutations = [], [], []
        self.accounted_roots = set()
        self.work = []
        for name in ("stores", "sources", "processes", "mutations", "isolated-cwd"):
            (output / name).mkdir(mode=0o700)
        self.cwd = output / "isolated-cwd"
        for name in ("sample-mean-demo", "m1-normal-location-variance"):
            directory = self.cwd / "results" / name
            directory.mkdir(parents=True)
            (directory / "owner-sentinel.txt").write_text("Original source store must remain unchanged.\n")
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
                "BEGIN qualification elapsed budget")
        require(len(self.processes) < self.profile["resource_limits"]["maximum_processes"], "BEGIN process budget")

    def retain(self, name, argv, stdout, stderr, returncode, elapsed, before, root, extras=None):
        record = {"name": name, "argv": argv, "returncode": returncode, "elapsed_seconds": elapsed,
                  "PATH": self.environment["PATH"], "cwd": str(self.cwd), "qualification_root": str(root),
                  "root_inventory_before": before, "stdout_bytes": len(stdout), "stderr_bytes": len(stderr)}
        if extras:
            record.update(extras)
        # Count the launched process before retention or inspection can fail.
        self.processes.append(record)
        process_dir = self.output / "processes"
        (process_dir / (name + ".stdout.jsonl")).write_bytes(stdout)
        (process_dir / (name + ".stderr.json")).write_bytes(stderr)
        try:
            record["root_inventory_after"] = inventory(root)
            record["source_production_store_sentinels_unchanged"] = inventory(self.cwd) == self.sentinels
        except Exception as error:
            record["post_process_inventory_error"] = str(error)
        write_json(process_dir / (name + ".process.json"), record)
        require(len(stdout) + len(stderr) <= self.profile["resource_limits"]["child_output_bytes"], "driver output bound")
        require("post_process_inventory_error" not in record, "post-process inventory inspection failed")
        require(record["source_production_store_sentinels_unchanged"], "source production stores are unchanged")
        return record

    def run(self, name, source, root, mode="begin", selector="first-generator", replicate=None,
            expected=0, code=None, unchanged=False, label=None):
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
                         "termination": "subprocess.run terminated and waited; child return code unavailable in TimeoutExpired"})
            self.cases.append({"name": name, "mode": mode, "status": "FAIL", "reason": "child timeout"})
            raise AssertionError(f"{name}: native child exceeded {timeout} seconds") from error
        record = self.retain(name, argv, result.stdout, result.stderr, result.returncode,
                             time.monotonic() - start, before, root)
        require(result.returncode == expected, f"{name}: expected exit {expected}, got {result.returncode}: {result.stderr.decode(errors='replace')}")
        if expected == 0:
            require(result.stderr == b"", f"{name}: success stderr must be empty")
            output = loads(result.stdout)
            require(output["status"] == "Complete", "complete driver receipt")
            self.output_boundary(output)
        elif expected in (73, 74):
            require(result.stdout == result.stderr == b"", "deliberate process exit before client receipt")
            output = None
        else:
            require(result.stdout == b"", f"{name}: refusal stdout must be empty")
            output = loads(result.stderr)
            require(output["status"] == "Refused", "typed driver refusal")
            if code is not None:
                require(output["code"] == code, f"{name}: exact refusal code {output.get('code')} != {code}")
        if unchanged:
            require(before == record["root_inventory_after"], f"{name}: refusal preserves complete store inventory")
        self.cases.append({"name": name, "mode": mode, "returncode": expected,
                           "code": output.get("code") if output else None, "status": "PASS"})
        return output

    @staticmethod
    def output_boundary(output):
        require(output["schema"] == "SimLang-Native-BeginDriver-v1" and output["qualification_only"] is True,
                "qualification driver schema and purpose")
        require(output["production_dispatch_authorized"] is False, "no production dispatch grant")
        for name in ("primitive_words_consumed", "numeric_candidates", "method_invocations", "scientific_admissions", "scientific_commits", "reports"):
            require(type(output[name]) is int and output[name] == 0, f"zero lifecycle fixture work: {name}")

    def persisted(self, source, root, label, output=None, parameters=None, account=True):
        matches = list(root.rglob("REGISTRATION.json"))
        require(len(matches) == 1, "exactly one fresh registration file")
        directory = matches[0].parent
        names = {p.name for p in directory.iterdir()}
        require(names in ({"OWNER.json", "REGISTRATION.json"}, FILES), "exact retained store inventory")
        bundle = {}
        root_file = root / "ROOT.json"
        root_meta = root_file.lstat()
        require(stat.S_ISREG(root_meta.st_mode) and stat.S_IMODE(root_meta.st_mode) == 0o600 and
                root_meta.st_nlink == 1 and root_meta.st_size <= 16384, "bounded private single-link root reservation")
        bundle["root_reservation"] = loads(root_file.read_bytes())
        for name, field in (("OWNER.json", "owner"), ("REGISTRATION.json", "registration"), ("BEGIN.json", "begin")):
            if name not in names:
                bundle[field] = None
                continue
            path = directory / name
            meta = path.lstat()
            require(stat.S_ISREG(meta.st_mode) and stat.S_IMODE(meta.st_mode) == 0o600 and meta.st_nlink == 1,
                    "private single-link regular record")
            require(meta.st_size <= (1048576 if name == "BEGIN.json" else 2097152), "persisted record byte ceiling")
            bundle[field] = loads(path.read_bytes())
        counts = self.inspector.bundle(bundle, source.read_bytes(), str(source), root, label, parameters)
        if output is not None:
            require(loads(output["registration_json"]) == bundle["registration"], "driver registration matches persisted bytes")
            require(output["registration_json"].encode() == matches[0].read_bytes(), "exact registration bytes in client receipt")
            require(loads(output["prepared_json"]) == bundle["registration"]["descriptor"]["preparation"], "prepared receipt retained in registration")
            expected_begin = loads(output["begin_json"]) if output["begin_json"] is not None else None
            require(expected_begin == bundle["begin"], "driver BEGIN matches persisted record")
            if bundle["begin"] is not None:
                require(output["begin_json"].encode() == (directory / "BEGIN.json").read_bytes(), "exact BEGIN client bytes")
            if output["audit_json"] is not None:
                audit = loads(output["audit_json"])
                expected_audit = {"schema": "SimLang-Occurrence-LiveAudit-v1", "status": "VerifiedLiveCut",
                                  "registration_identity": bundle["registration"]["identity"],
                                  "root_reservation_identity": bundle["root_reservation"]["identity"],
                                  "container_inventories": container_chain(root, bundle["registration"]["descriptor"]["store"]["source_store_request"]),
                                  "state": "OpenAttempt" if bundle["begin"] else "Registered",
                                  "begin_records": int(bundle["begin"] is not None), "store_accessed": True,
                                  "resume_authorized": False, "runtime_ready": False, "dispatch_authorized": False,
                                  "scientific_admission": False, "scientific_units_committed": 0, "primitive_words_consumed": 0}
                self.inspector.same(audit, expected_audit, "live audit is exact and grants no resume")
        if account and str(root) not in self.accounted_roots:
            self.accounted_roots.add(str(root))
            self.work.append({"case": label, **counts})
        return bundle

    def first_line(self, process, buffer):
        deadline = time.monotonic() + 15
        while b"\n" not in buffer:
            left = deadline - time.monotonic()
            require(left > 0, "native holder readiness timeout")
            ready, _, _ = select.select([process.stdout], [], [], left)
            require(ready, "native holder did not publish its bounded readiness receipt")
            data = os.read(process.stdout.fileno(), 65536)
            require(data, "native holder exited before readiness")
            buffer.extend(data)
            require(len(buffer) <= 33554432, "holder output byte bound")
        require(buffer.endswith(b"\n") and buffer.count(b"\n") == 1, "one holder readiness line")
        return bytes(buffer)

    def holder(self, source, name, mutate=False, nested_source=None):
        self.budget()
        root = self.root(name)
        mode = "hold-begin" if mutate else "hold"
        argv = [str(self.binary), mode, str(source), str(root), name]
        before = inventory(root)
        start = time.monotonic()
        process = subprocess.Popen(argv, cwd=self.cwd, env=self.environment, stdout=subprocess.PIPE,
                                   stderr=subprocess.PIPE, stdin=subprocess.PIPE, bufsize=0)
        first = b""
        first_buffer = bytearray()
        retained = False
        try:
            first = self.first_line(process, first_buffer)
            held = loads(first)
            self.output_boundary(held)
            require(held["status"] == "Holding", "live store holder")
            bundle = self.persisted(source, root, name, held)
            store = Path(bundle["registration"]["descriptor"]["store"]["resolved_store"])
            if mutate:
                target = store / "BEGIN.json"
                original = target.read_bytes()
                (self.output / "processes" / (name + ".original-BEGIN.json")).write_bytes(original)
                target.write_bytes(original + b" ")
                expected_exit = 2
                extra = {"controlled_live_byte_corruption": True, "original_begin_sha256": sha_bytes(original),
                         "corrupted_begin_sha256": sha(target)}
            else:
                locks = {"qualification_root": root / "ROOT.json", "source_store_owner": store / "OWNER.json"}
                lock_results = {}
                for role, path in locks.items():
                    with path.open("rb") as lock_file:
                        try:
                            fcntl.flock(lock_file, fcntl.LOCK_EX | fcntl.LOCK_NB)
                        except BlockingIOError:
                            blocked = True
                        else:
                            fcntl.flock(lock_file, fcntl.LOCK_UN)
                            blocked = False
                    require(blocked, f"actual native-held {role} flock blocks independent exclusive lock")
                    lock_results[role] = "REFUSED"
                self.run(name + "-second-creator", source, root, mode="register", expected=2,
                         code="OCCURRENCE_STORE_EXISTS", unchanged=True, label="competing-owner")
                if nested_source is not None:
                    original_inventory = inventory(root)
                    self.run(name + "-nested-source", nested_source, root, mode="register", expected=2,
                             code="OCCURRENCE_ROOT_OVERLAP", unchanged=True)
                    self.run(name + "-store-as-root", nested_source, store, mode="register", expected=2,
                             code="OCCURRENCE_ROOT_OVERLAP", unchanged=True)
                    require(inventory(root) == original_inventory, "overlap refusals preserve the complete original occurrence")
                expected_exit = 0
                extra = {"independent_flock_while_native_alive": lock_results, "fresh_second_creator": "REFUSED",
                         "nested_source_and_store_as_root_refused": nested_source is not None}
            process.stdin.write(b"\n")
            process.stdin.flush()
            tail, stderr = process.communicate(timeout=20)
            retained = True
            self.retain(name, argv, first + tail, stderr, process.returncode, time.monotonic() - start, before, root, extra)
            require(process.returncode == expected_exit, "holder completion or corruption refusal exit")
            if mutate:
                require(tail == b"" and loads(stderr)["code"] == "OCCURRENCE_STORE_INTEGRITY", "live audit detects exact-byte corruption")
            else:
                require(stderr == b"", "successful holder empty stderr")
                complete = loads(tail)
                self.output_boundary(complete)
                self.persisted(source, root, name, complete, account=False)
                released = {}
                for role, path in locks.items():
                    with path.open("rb") as lock_file:
                        fcntl.flock(lock_file, fcntl.LOCK_EX | fcntl.LOCK_NB)
                        fcntl.flock(lock_file, fcntl.LOCK_UN)
                    released[role] = "ACQUIRED_AND_RELEASED"
                extra["independent_flock_after_native_exit"] = released
                write_json(self.output / "processes" / (name + ".lock-result.json"), extra)
            self.cases.append({"name": name, "mode": mode, "returncode": expected_exit, "status": "PASS", **extra})
        finally:
            if not retained:
                if process.poll() is None:
                    process.kill()
                tail, stderr = process.communicate(timeout=5)
                self.retain(name + "-aborted", argv, bytes(first_buffer) + tail, stderr, process.returncode,
                             time.monotonic() - start, before, root, {"verification_aborted_holder": True})

    def mutations_of(self, original, source, root, label):
        selected = original["begin"]["descriptor"]["task_identity"]
        cases = ("declaration_value", "wrong_producer", "wrong_grant", "wrong_replicate",
                 "wrong_assignment", "wrong_inspection_binding", "wrong_store_mapping")
        for name in cases:
            bundle = copy.deepcopy(original)
            prep = bundle["registration"]["descriptor"]["preparation"]
            task = next(t for t in prep["descriptor"]["tasks"] if t["identity"] == selected)
            if name == "declaration_value":
                task["input_witnesses"][0]["descriptor"]["exact_value"] = "17/1"
                task["input_witnesses"][0]["descriptor"]["factor"]["value"] = "17/1"
            elif name == "wrong_producer":
                task["input_witnesses"][0]["descriptor"]["edge"]["producer"] = "foreign-equal-valued-producer"
            elif name == "wrong_grant":
                task["input_witnesses"][0]["descriptor"]["grant"]["consumer"] = "another-consumer"
            elif name == "wrong_replicate":
                task["descriptor"]["replicate"] = 99
                task["effect"]["descriptor"]["replicate"] = 99
            elif name == "wrong_assignment":
                task["effect"]["descriptor"]["slot"] += 1
            elif name == "wrong_inspection_binding":
                prep["descriptor"]["source_inspection_binding"] = "0" * 64
            elif name == "wrong_store_mapping":
                for value in (bundle["owner"]["descriptor"]["store"], bundle["registration"]["descriptor"]["store"]):
                    value["source_store_request"] = "results/another-store"
            task["identity"] = identity("task", task["descriptor"])
            for witness in task["input_witnesses"]:
                witness["descriptor"]["consumer_task"] = task["identity"]
                witness["identity"] = identity("declaration-input", witness["descriptor"])
            task["effect"]["identity"] = identity("effect-assignment", task["effect"]["descriptor"])
            prep["identity"] = identity("preparation", prep["descriptor"])
            bundle["root_reservation"]["descriptor"]["preparation_identity"] = prep["identity"]
            bundle["root_reservation"]["identity"] = identity("root-owner", bundle["root_reservation"]["descriptor"])
            for store_value in (bundle["owner"]["descriptor"]["store"], bundle["registration"]["descriptor"]["store"]):
                store_value["root_reservation_identity"] = bundle["root_reservation"]["identity"]
            bundle["owner"]["descriptor"]["preparation_identity"] = prep["identity"]
            bundle["owner"]["identity"] = identity("owner", bundle["owner"]["descriptor"])
            bundle["registration"]["descriptor"]["root_reservation"] = copy.deepcopy(bundle["root_reservation"])
            bundle["registration"]["descriptor"]["owner_identity"] = bundle["owner"]["identity"]
            bundle["registration"]["identity"] = identity("registration", bundle["registration"]["descriptor"])
            b = bundle["begin"]["descriptor"]
            b.update(task=copy.deepcopy(task), task_identity=task["identity"],
                     preparation_identity=prep["identity"], registration_identity=bundle["registration"]["identity"])
            bundle["begin"]["identity"] = identity("begin", b)
            integrity_items = [("root-owner", bundle["root_reservation"]), ("owner", bundle["owner"]),
                               ("registration", bundle["registration"]), ("preparation", prep),
                               ("begin", bundle["begin"]), ("task", b["task"]),
                               ("root-owner", bundle["registration"]["descriptor"]["root_reservation"])]
            for registered in prep["descriptor"]["tasks"]:
                integrity_items.append(("task", registered))
                integrity_items.extend(("declaration-input", witness) for witness in registered["input_witnesses"])
                if registered["effect"] is not None:
                    integrity_items.append(("effect-assignment", registered["effect"]))
            for domain, envelope in integrity_items:
                require(envelope["identity"] == identity(domain, envelope["descriptor"]),
                        "mutation must have internally consistent envelope hashes before semantic refusal")
            write_json(self.output / "mutations" / (name + ".json"), bundle)
            try:
                Inspector().bundle(bundle, source.read_bytes(), str(source), root, label)
            except AssertionError as error:
                record = {"case": name, "status": "REFUSED", "reason": str(error),
                          "enclosing_hashes_recomputed": True, "internally_valid_envelopes_checked": len(integrity_items),
                          "native_execution": False}
            else:
                raise AssertionError("semantic mutation unexpectedly accepted: " + name)
            self.mutations.append(record)
            write_json(self.output / "mutations" / (name + ".result.json"), record)

    def execute(self):
        sample = self.repo / "native/examples/SampleMeanDemo.sl"
        normal = self.repo / "native/examples/NormalLocationAndVariance.sl"
        base_text = sample.read_text()
        primary = []
        for name, source, selector, parameters in (
                ("sample_mean", sample, "first-generator", [("0/1", "1/1", 4)]),
                ("normal_location_variance", normal, "last-generator", [("0/1", "4/1", 4), ("0/1", "4/1", 8)])):
            root = self.root(name)
            output = self.run(name, source, root, selector=selector)
            bundle = self.persisted(source, root, name, output, parameters)
            primary.append(copy.deepcopy(self.work[-1]))
            self.run(name + "-reopen", source, root, expected=2, code="OCCURRENCE_STORE_EXISTS", unchanged=True)
            if name == "sample_mean":
                self.mutations_of(bundle, source, root, name)
                self.run("serialized_registration_as_source", root / "results/sample-mean-demo/REGISTRATION.json",
                         self.root("serialized_registration_as_source"), expected=2, unchanged=True)
        root = self.root("register_only")
        output = self.run("register_only", sample, root, mode="register")
        self.persisted(sample, root, "register_only", output)
        require(not list(root.rglob("BEGIN.json")), "registration alone records no BEGIN")
        composite = base_text.replace("mu : ℝ = 0", "center : ℝ = 1\n        shift : ℝ = 2")
        composite = composite.replace("v : ℝ₊ = 1", "scale : ℝ₊ = 2")
        composite = composite.replace("Normal(mu, v)", "Normal(center + shift, scale^2)")
        composite = composite.replace("location : ℝ = mu", "location : ℝ = center + shift")
        for name, text, parameters in (
                ("composite_parameters", composite, [("3/1", "4/1", 4)]),
                ("literal_parameters", base_text.replace("Normal(mu, v) : n", "Normal(0, 1) : 4"), [("0/1", "1/1", 4)])):
            source = self.source(name, text)
            root = self.root(name)
            output = self.run(name, source, root)
            self.persisted(source, root, name, output, parameters)
        for selector, code in (("first-observation", "OCCURRENCE_TASK_DEPENDENCY"),
                               ("first-method", "OCCURRENCE_TASK_DEPENDENCY"),
                               ("unknown", "OCCURRENCE_TASK_UNKNOWN")):
            name = "refuse_" + selector
            root = self.root(name)
            self.run(name, sample, root, selector=selector, expected=2, code=code)
            bundle = self.persisted(sample, root, name)
            require(bundle["begin"] is None, "unready task must not acquire BEGIN")
        root = self.root("second_begin")
        self.run("second_begin", sample, root, mode="double-begin", expected=2, code="OCCURRENCE_OPEN_ATTEMPT")
        self.persisted(sample, root, "second_begin")
        for mode in ("refuse-workers", "refuse-backend", "refuse-epoch", "refuse-generation"):
            self.run(mode, sample, self.root(mode), mode=mode, expected=2, code="OCCURRENCE_OPTIONS", unchanged=True)
        self.run("overlong_argument", sample, self.root("overlong_argument"), label="x" * 8193,
                 expected=2, code="ARGUMENT_LIMIT", unchanged=True)
        for replicate in (0, 5):
            name = "refuse_replicate_" + str(replicate)
            self.run(name, sample, self.root(name), replicate=replicate, expected=2,
                     code="DRIVER_TASK_SELECTION", unchanged=True)
        for name, replacement in (("absolute_store", "/tmp/SimLang-must-not-open"),
                                  ("parent_store", "../SimLang-must-not-open"),
                                  ("dot_store", "results/./sample-mean-demo")):
            source = self.source(name, base_text.replace("results/sample-mean-demo", replacement))
            self.run(name, source, self.root(name), expected=2, code="OCCURRENCE_STORE_PATH", unchanged=True)
        oversized = self.source("too_many_units", base_text.replace("replicates = 4", "replicates = 65"))
        self.run("too_many_units", oversized, self.root("too_many_units"), expected=2,
                 code="REALIZATION_RESOURCE_LIMIT", unchanged=True)
        bad = self.source("bad_source", "this is not a SimLang program\n")
        self.run("bad_source", bad, self.root("bad_source"), expected=2, unchanged=True)
        large = self.source("large_source", b" " * (1048576 + 1))
        self.run("large_source", large, self.root("large_source"), expected=2, code="SOURCE_LIMIT", unchanged=True)
        fifo = self.output / "sources/source_fifo"
        os.mkfifo(fifo, 0o600)
        fifo_stat = fifo.lstat()
        fifo_receipt = {"path": str(fifo), "kind": "FIFO", "mode": oct(stat.S_IMODE(fifo_stat.st_mode)),
                        "device": str(fifo_stat.st_dev), "inode": str(fifo_stat.st_ino),
                        "native_test_completed": False, "synthetic_object_removed_for_archive": False}
        try:
            self.run("fifo_source", fifo, self.root("fifo_source"), expected=2, code="SOURCE_IO", unchanged=True)
            fifo_receipt["native_test_completed"] = True
        finally:
            fifo.unlink()
            fifo_receipt["synthetic_object_removed_for_archive"] = True
            write_json(self.output / "sources/source_fifo.fixture.json", fifo_receipt)
        for name, preexisting in (("existing_empty", False), ("existing_owner", True)):
            root = self.root(name)
            target = root / "results/sample-mean-demo"
            target.mkdir(parents=True, mode=0o700)
            target.parent.chmod(0o700)
            if preexisting:
                (target / "owner-sentinel.txt").write_text("Existing data must not be changed.\n")
            self.run(name, sample, root, expected=2, code="OCCURRENCE_STORE_EXISTS", unchanged=True)
        root = self.root("nonprivate_root")
        root.chmod(0o755)
        self.run("nonprivate_root", sample, root, expected=2, code="OCCURRENCE_STORE_DIRECTORY", unchanged=True)
        root = self.root("symlink_parent")
        target = self.root("symlink_target")
        (target / "unrelated-sentinel.txt").write_text("No writes may traverse the symlink.\n")
        target_before = inventory(target)
        alias = root / "results"
        alias.symlink_to(target, target_is_directory=True)
        alias_before = inventory(root)
        cleanup = {"synthetic_alias": str(alias), "target": str(target), "alias_inventory_before": alias_before,
                   "target_inventory_before": target_before, "native_test_completed": False,
                   "synthetic_alias_removed_for_archive": False}
        try:
            self.run("symlink_parent", sample, root, expected=2, code="OCCURRENCE_ROOT_NOT_EMPTY", unchanged=True)
            require(inventory(target) == target_before, "symlink destination is unchanged")
            cleanup["native_test_completed"] = True
        finally:
            alias.unlink()
            cleanup.update(synthetic_alias_removed_for_archive=True, alias_inventory_after=inventory(root),
                           target_inventory_after=inventory(target))
            write_json(self.output / "processes/symlink_parent.archive-cleanup.json", cleanup)
        for name, mode, exit_code in (("process_after_registration", "crash-after-register", 73),
                                     ("process_after_begin", "crash-after-begin", 74)):
            root = self.root(name)
            self.run(name, sample, root, mode=mode, expected=exit_code)
            bundle = self.persisted(sample, root, name)
            require((bundle["begin"] is not None) == (exit_code == 74), "exact process-exit boundary")
            self.run(name + "-resume-refused", sample, root, expected=2,
                     code="OCCURRENCE_STORE_EXISTS", unchanged=True)
        outer = self.source("outer_store", base_text.replace("results/sample-mean-demo", "results"))
        nested = self.source("nested_store", base_text.replace("results/sample-mean-demo", "results/child"))
        self.holder(outer, "ownership_contention", nested_source=nested)
        self.holder(sample, "live_corruption", mutate=True)
        require(all(stat.S_ISREG(path.lstat().st_mode) or stat.S_ISDIR(path.lstat().st_mode)
                    for path in self.output.rglob("*")), "publishable evidence has no symlinks or special objects")
        totals = {key: sum(row[key] for row in self.work) for key in self.work[0] if key != "case"}
        report = {"schema": "SimLang-M1-DurableBegin-IndependentVerification-v1", "status": "PASS",
                  "binary_sha256": sha(self.binary), "qualification_profile_sha256": sha(HERE / "qualification_profile.json"),
                  "primary_source_cases": primary, "all_new_store_work": totals, "case_work": self.work,
                  "work_accounting_scope": "This BEGIN harness: successful native root/store registrations and BEGIN events. Python fixture setup, native unit-test fault stores and retained numerical/RNG regression work are separate.",
                  "checked_source_trust_boundary": "Qualified in-process checker and exact binary custody; this inspector independently checks new occurrence relationships, not a second general source compiler or archive authenticity.",
                  "native_processes": len(self.processes), "native_cases": len(self.cases), "cases": self.cases,
                  "independent_identity_checks": self.inspector.identities,
                  "independent_task_rows_checked": self.inspector.task_rows,
                  "independent_declaration_witnesses_checked": self.inspector.input_witnesses,
                  "independent_initial_cursor_checks": self.inspector.initial_cursor_checks,
                  "unique_reference_initial_cursors": len(self.inspector.cursor_cache),
                  "semantic_mutation_controls": self.mutations,
                  "source_production_store_sentinels_unchanged": inventory(self.cwd) == self.sentinels,
                  "isolated_PATH_without_host_runtimes": True, "actual_flock_contention": True,
                  "synthetic_special_objects_recorded_then_removed": True,
                  "publishable_evidence_regular_files_only": True,
                  "process_exit_boundaries": ["after_registration_before_BEGIN", "after_durable_BEGIN_before_client_receipt"],
                  "earlier_publication_faults": "separate native cfg(test) controls; not claimed as external process-kill coverage",
                  "host_power_loss_qualified": False, "resume_authorized": False, "production_dispatch_authorized": False,
                  "recovered_executions": 0, "retained_numerical_regression_work_included": False,
                  "candidate_children_peak_rss_kib": resource.getrusage(resource.RUSAGE_CHILDREN).ru_maxrss,
                  "elapsed_seconds": time.monotonic() - self.started}
        write_json(self.output / "verification.json", report)
        return report


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--repo", required=True, type=Path)
    parser.add_argument("--binary", required=True, type=Path)
    parser.add_argument("--evidence-dir", required=True, type=Path)
    parser.add_argument("--native-version", default="0.1.0-dev.4")
    args = parser.parse_args()
    root, binary, output = args.repo.resolve(), args.binary.resolve(), args.evidence_dir.resolve()
    output.mkdir(parents=True, exist_ok=True)
    require(not any(output.iterdir()), "new empty evidence directory required; retain previous attempts")
    harness = None
    try:
        harness = Harness(root, binary, output, args.native_version)
        report = harness.execute()
    except Exception as error:
        report = {"schema": "SimLang-M1-DurableBegin-IndependentVerification-v1", "status": "FAIL",
                  "error": str(error), "error_type": type(error).__name__, "binary_sha256": sha(binary),
                  "native_processes": len(harness.processes) if harness else 0,
                  "retained_process_records": harness.processes if harness else [],
                  "completed_cases": harness.cases if harness else [],
                  "elapsed_seconds": time.monotonic() - harness.started if harness else None}
        write_json(output / "verification.json", report)
        print(json.dumps(report, indent=2))
        return 1
    print(json.dumps({key: report[key] for key in ("status", "native_processes", "native_cases", "all_new_store_work",
                     "independent_identity_checks", "independent_initial_cursor_checks", "elapsed_seconds")}, indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
