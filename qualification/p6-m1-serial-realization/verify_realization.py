#!/usr/bin/env python3
"""Independent source, typed receipt, frozen R and numerical boundary verifier."""
from __future__ import annotations

import argparse
import copy
import csv
from fractions import Fraction
import hashlib
import json
import math
import os
from pathlib import Path
import resource
import struct
import subprocess
import sys
import tempfile
import time

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent / "p6-m1-checked-plans"))
from canonical import canonical_bytes, require
from verify_checked import verify_document, keyed


def sha(path):
    return hashlib.sha256(Path(path).read_bytes()).hexdigest()


def read_json(path):
    return json.loads(Path(path).read_text(encoding="utf-8"))


def write_json(path, value):
    Path(path).write_text(json.dumps(value, indent=2, ensure_ascii=False, allow_nan=False) + "\n", encoding="utf-8")


def bits(value):
    return struct.pack(">d", float(value)).hex()


def number(value):
    require(isinstance(value, str) and len(value) == 16 and value == value.lower(), "canonical binary64 bits")
    return struct.unpack(">d", bytes.fromhex(value))[0]


def key(role, *parts):
    return "|".join(f"{len(part.encode('utf-8'))}:{part}" for part in (role, *parts))


def factor_key(values):
    if isinstance(values, dict):
        return tuple(sorted((name, Fraction(value)) for name, value in values.items()))
    return tuple(sorted((item["name"], Fraction(item["value"])) for item in values))


class Verification:
    def __init__(self, root, binary, output, profile):
        self.root, self.binary, self.output, self.profile = root, binary, output, profile
        self.maxima = {}
        self.identity_checks = 0
        self.calls = 0
        self.source_counts = []
        self.crosswalk = []
        self.candidate_numeric = []
        self.analytic_checks = 0
        self.default_R_diagnostics = {"compared": 0, "outside_registered_numeric_gate": 0,
            "maximum_normalized_error": 0.0, "maximum_relative_error": 0.0, "worst_case": None,
            "outside_cases": [], "all_default_R_cases_pass_claim": False}
        self.started = time.monotonic()
        self.sandbox = tempfile.TemporaryDirectory(prefix="isolated-driver-", dir=output)
        self.cwd = Path(self.sandbox.name)
        for store in ("sample-mean-demo", "m1-normal-location-variance"):
            folder = self.cwd / "results" / store
            folder.mkdir(parents=True)
            (folder / "owner-sentinel.txt").write_text("Existing owner store: qualification must leave it untouched.\n")
        self.before = self.inventory()

    def inventory(self):
        return {str(path.relative_to(self.cwd)): ("dir" if path.is_dir() else sha(path))
                for path in self.cwd.rglob("*")}

    def run(self, args, label, expected=(0,)):
        require(time.monotonic() - self.started < self.profile["resource_limits"]["qualification_timeout_seconds"],
                "qualification elapsed budget")
        environment = os.environ.copy()
        environment["PATH"] = "/simlang-no-host-runtimes"
        environment["LC_ALL"] = "C"
        start = time.monotonic()
        completed = subprocess.run([str(self.binary), *map(str, args)], cwd=self.cwd,
            env=environment, capture_output=True, timeout=60, check=False)
        self.calls += 1
        require(len(completed.stdout) + len(completed.stderr) <= 33554432, "candidate output byte ceiling")
        (self.output / f"{label}.stdout.json").write_bytes(completed.stdout)
        (self.output / f"{label}.stderr.txt").write_bytes(completed.stderr)
        write_json(self.output / f"{label}.process.json", {
            "argv": [str(self.binary), *map(str, args)], "returncode": completed.returncode,
            "elapsed_seconds": time.monotonic() - start, "PATH": environment["PATH"],
            "isolated_cwd": True, "store_and_directory_inventory_unchanged": self.inventory() == self.before})
        require(self.inventory() == self.before, "no store or directory mutation by qualification driver")
        require(completed.returncode in expected, f"{label}: unexpected exit {completed.returncode}: {completed.stderr.decode(errors='replace')}")
        raw = completed.stdout if completed.stdout.strip() else completed.stderr
        return json.loads(raw)

    def identity(self, value, domain):
        descriptor = {name: field for name, field in value.items() if name != "identity"}
        expected = hashlib.sha256(canonical_bytes(domain, descriptor)).hexdigest()
        require(value.get("identity") == expected, f"independent identity {domain}")
        self.identity_checks += 1

    def compare(self, operation, candidate_bits, reference_bits, label, scale=0.0):
        candidate, reference = number(candidate_bits), number(reference_bits)
        require(math.isfinite(candidate) and math.isfinite(reference), f"{label}: finite comparison")
        rule = self.profile["operations"][operation]
        bound = rule["absolute"] + rule["relative"] * max(abs(reference), scale)
        error = abs(candidate - reference)
        ratio = error / bound if bound else (0.0 if error == 0 else math.inf)
        observed = self.maxima.setdefault(operation, {"count": 0, "maximum_normalized_error": 0.0,
            "maximum_absolute_error": 0.0, "maximum_absolute_error_case": None, "worst_case": None})
        observed["count"] += 1
        if error > observed["maximum_absolute_error"]:
            observed.update(maximum_absolute_error=error, maximum_absolute_error_case=label)
        if ratio > observed["maximum_normalized_error"]:
            observed.update(maximum_normalized_error=ratio, worst_case=label)
        require(error <= bound, f"{label}: {operation} difference {error:.17g} exceeds preregistered bound {bound:.17g}")

    def receipt(self, candidate, raw, locator):
        require(candidate["schema"] == "SimLang-Native-QualificationRealization-v0.1" and
                candidate["status"] == "CandidatesRealized", "qualification receipt schema/status")
        for flag in ("runtime_ready", "dispatch_authorized", "scientific_admission", "production_scientific_execution",
                     "store_accessed", "committed"):
            require(candidate[flag] is False, f"ungranted boundary {flag}")
        require(candidate["qualification_computation_started"] is True, "explicit qualification computation")
        require(candidate["profiles"] == self.profile["candidate_profiles"], "exact preregistered candidate profiles")
        document = json.loads(candidate["checked_document_json"])
        verify_document(document, raw, locator)
        for name, identity in candidate["identities"].items():
            require(identity == document["identities"][name]["sha256"], "checked/realization identity binding")
        science = document["scientific"]["descriptor"]
        scenarios = keyed(science["scenarios"])
        nodes = keyed(science["graph"]["nodes"], "id")
        grants = keyed(science["graph"]["grants"], "id")
        seen = set()
        for unit in candidate["units"]:
            self.identity(unit, "simlang/qualification/unit/v1")
            row = scenarios[unit["scenario"]]
            require(unit["scenario_identity"] == row["identity"] and unit["factors"] == row["factors"], "unit exact source row")
            require(unit["scientific_admission"] is False and unit["committed"] is False, "raw unit only")
            logical = unit["scenario_identity"], unit["replicate"]
            require(logical not in seen, "unique logical qualification unit")
            seen.add(logical)
            a, p, obs = unit["assignment"], unit["primitive"], unit["observation"]
            self.identity(a, "simlang/qualification/assignment/v1")
            self.identity(p, "simlang/qualification/primitive-packet/v1")
            self.identity(obs, "simlang/qualification/observation/v1")
            generator = row["generator"]
            require(a["namespace"] == science["namespace"] and a["scenario"] == unit["scenario"] and
                    a["replicate"] == unit["replicate"] and a["role"] == "data" and a["path"] == [], "full source assignment")
            require(a["component"] == key("local", generator["producer"], generator["name"]), "exact generator-local component")
            parts = ["SimLang-I5A-address-v0.1", a["namespace"], a["scenario"], str(a["replicate"]), "data", a["component"], "0"]
            require(a["token"] == "".join(f"{len(x.encode('utf-8'))}:{x}" for x in parts), "independent UTF-8 address framing")
            require(a["slot"] == unit["slot"] == p["slot"] and p["address_token"] == a["token"], "slot/packet/assignment association")
            require(a["production_ownership"] is False and a["binding"] == candidate["identities"]["binding"], "qualification assignment authority")
            require(a["budget"] == p["budget"] == p["steps"] == 2 * generator["count"] and
                    p["offset_start"] == 0 and p["offset_end"] == p["steps"], "fixed packet accounting")
            require(p["seed"] == int(Fraction(science["replication"]["seed"])), "source seed")
            require(obs["producer"] == generator["producer"] and obs["projection"] == row["observed"][0]["projection"]
                    and obs["name"] == generator["name"] and obs["type"] == generator["type"], "observation producer/shape")
            require(obs["assignment_identity"] == a["identity"] and obs["primitive_identity"] == p["identity"], "sample primitive custody")
            require(obs["source_binding"] == candidate["identities"]["binding"] and
                    obs["scientific_plan"] == candidate["identities"]["scientific"], "sample source binding")
            require(obs["count"] == generator["count"] and obs["rounded"] is True, "sample extent and approximate evidence")
            for param in ("mean", "variance"):
                require(obs[param]["exact"] == generator[param] and
                        obs[param]["bits"] == bits(float(Fraction(generator[param]))), "exact/represented law premise")
            methods = keyed(row["methods"])
            require(keyed(unit["methods"]).keys() == methods.keys(), "source-declared invocation inventory")
            for method in unit["methods"]:
                self.identity(method, "simlang/qualification/method-candidates/v1")
                declared = methods[method["name"]]
                require(method["owner"] == declared["owner"] and method["definition"] == declared["definition"], "source method definition")
                require(method["targets"] == declared["targets"] and method["observation_identity"] == obs["identity"], "nominal target and shared observation")
                require(method["scientific_admission"] is False and method["dispatch_authorized"] is False, "unadmitted method")
                inv = method["invocation"]
                self.identity(inv, "simlang/qualification/invocation/v1")
                require(method["invocation_identity"] == inv["identity"] and inv["source_binding"] == candidate["identities"]["binding"]
                        and inv["logical_node"] == method["owner"] and inv["scenario"] == unit["scenario_identity"]
                        and inv["replicate"] == unit["replicate"] and inv["observation_identity"] == obs["identity"], "exact invocation association")
                require(inv["operation_identity"] == hashlib.sha256(canonical_bytes(
                    "simlang/qualification/method-operation/v1", declared)).hexdigest(), "source-declared operation identity")
                declared_inputs = keyed(declared["inputs"])
                require(keyed(method["inputs"]).keys() == declared_inputs.keys(), "exact input inventory")
                for item in method["inputs"]:
                    self.identity(item, "simlang/qualification/input/v1")
                    original = declared_inputs[item["name"]]
                    node = nodes[key("input", method["owner"], item["name"])]
                    edge = node["inputs"][0]
                    grant = grants[item["grant"]]
                    require(item["source_identity"] == original["source_identity"] and item["type"] == original["expected"], "input source/carrier")
                    require(item["consumer"] == node["id"] and item["grant"] == edge["grant"] and
                            item["required_grant"] == edge["required_grant"] and
                            (grant["producer"], grant["port"], grant["consumer"], grant["kind"]) ==
                            (edge["producer"], edge["port"], node["id"], edge["required_grant"]), "exact information grant")
                    if original["source"]["form"] == "observed":
                        require(item["source_receipt"] == obs["identity"] and item["value"] is None, "shared observed version without duplicate value")
                    else:
                        require(item["status"] == "Available" and item["code"] is None, "exact source input disposition")
                        expected_value = original["actual_value"]
                        if isinstance(expected_value, bool):
                            require(item["value"] == {"kind": "boolean", "value": expected_value}, "exact Boolean source input")
                        else:
                            require(item["value"]["kind"] == "scalar" and item["value"]["exact"] == expected_value and
                                item["value"]["bits"] == bits(float(Fraction(expected_value))) and
                                item["value"]["conversion_profile"] == self.profile["candidate_profiles"]["conversion"],
                                "exact source input payload and nearest-even conversion")
                        input_identity = {"binding": candidate["identities"]["binding"], "scenario": unit["scenario_identity"],
                            "source_identity": original["source_identity"], "value": expected_value}
                        require(item["source_receipt"] == hashlib.sha256(canonical_bytes(
                            "simlang/qualification/exact-input/v1", input_identity)).hexdigest(), "exact source input receipt derivation")
                    require(item["invocation_identity"] == inv["identity"], "input invocation custody")
                declared_locals = keyed(declared["locals"])
                require(keyed(method["locals"]).keys() == declared_locals.keys(), "source local inventory")
                for local in method["locals"]:
                    self.identity(local, "simlang/qualification/local/v1")
                    require(local["expression"] == declared_locals[local["name"]]["expression"] and
                            local["type"] == declared_locals[local["name"]]["type"] and
                            local["invocation_identity"] == inv["identity"], "source local body/custody")
                ports = keyed(declared["ports"])
                actual_ports = keyed(method["outputs"])
                require(actual_ports.keys() == ports.keys(), "source output inventory")
                for port in method["outputs"]:
                    self.identity(port, "simlang/qualification/role-candidate/v1")
                    original = ports[port["name"]]
                    require(port["producer"] == key("output", method["owner"], port["name"]), "exact output producer")
                    for field in ("role", "target", "target_name", "standard_error_for", "type"):
                        require(port[field] == original[field], f"exact output {field}")
                    require(port["checked_dependencies"] == nodes[port["producer"]]["inputs"], "checked output dependency closure")
                    require(port["scientific_admission"] is False and port["committed"] is False and
                            port["nominal_level"] is None, "no promoted scientific role or confidence metadata")
                    require(port["observation_identity"] == obs["identity"] and port["invocation_identity"] == inv["identity"], "output shared observation/invocation")
                    if port["role"] == "StandardError":
                        association = port["standard_error_for"]
                        matched = [o for o in method["outputs"] if o["producer"] == association["producer"] and o["name"] == association["port"]]
                        require(len(matched) == 1 and matched[0]["role"] == "Estimate" and matched[0]["target"] == port["target"], "SE exact estimate association")
        require(len(seen) == document["counts"]["units"], "complete source cohort")
        top = {"identities": candidate["identities"], "profile": candidate["profiles"]["realization"],
               "numerical_profile": candidate["profiles"]["numerical"], "units": [u["identity"] for u in candidate["units"]]}
        require(candidate["identity"] == hashlib.sha256(canonical_bytes("simlang/qualification/realization/v1", top)).hexdigest(), "independent aggregate receipt identity")
        self.identity_checks += 1
        expected_counts = {
            "qualification_units": len(candidate["units"]), "observation_batches": len(candidate["units"]),
            "sampled_scalars": sum(u["observation"]["count"] for u in candidate["units"]),
            "primitive_words": sum(u["primitive"]["steps"] for u in candidate["units"]),
            "stream_assignments": len(candidate["units"]),
            "method_invocations": sum(len(u["methods"]) for u in candidate["units"]),
            "role_candidates": sum(len(m["outputs"]) for u in candidate["units"] for m in u["methods"]),
            "available_role_candidates": sum(o["status"] == "Available" for u in candidate["units"] for m in u["methods"] for o in m["outputs"]),
            "unavailable_role_candidates": sum(o["status"] == "Unavailable" for u in candidate["units"] for m in u["methods"] for o in m["outputs"]),
            "admitted_scientific_units": 0, "committed_scientific_units": 0, "durable_events": 0, "stores": 0}
        require(candidate["counts"] == expected_counts, "independent total work and no-admission accounting")
        return document

    def provenance_tamper_controls(self, candidate, raw, locator):
        def renew(value, domain):
            value["identity"] = hashlib.sha256(canonical_bytes(domain,
                {k: v for k, v in value.items() if k != "identity"})).hexdigest()
        def containers(value):
            unit = value["units"][0]
            method = unit["methods"][0]
            renew(method, "simlang/qualification/method-candidates/v1")
            renew(unit, "simlang/qualification/unit/v1")
            material = {"identities": value["identities"], "profile": value["profiles"]["realization"],
                "numerical_profile": value["profiles"]["numerical"], "units": [u["identity"] for u in value["units"]]}
            value["identity"] = hashlib.sha256(canonical_bytes("simlang/qualification/realization/v1", material)).hexdigest()
        controls = []
        for kind, expected in (("input_payload", "exact source input payload"),
                               ("input_receipt", "exact source input receipt derivation"),
                               ("operation_identity", "source-declared operation identity")):
            altered = copy.deepcopy(candidate)
            method = altered["units"][0]["methods"][0]
            if kind == "operation_identity":
                method["invocation"]["operation_identity"] = "0" * 64
                renew(method["invocation"], "simlang/qualification/invocation/v1")
                method["invocation_identity"] = method["invocation"]["identity"]
            else:
                item = next(i for i in method["inputs"] if i["value"] is not None)
                if kind == "input_payload":
                    item["value"]["exact"] = "5/1"
                    item["value"]["bits"] = bits(5)
                    item["value"]["display"] = "5"
                else:
                    item["source_receipt"] = "0" * 64
                renew(item, "simlang/qualification/input/v1")
            containers(altered)
            try:
                self.receipt(altered, raw, locator)
            except AssertionError as error:
                require(expected in str(error), "tamper rejected by intended semantic check, not stale hashes")
                controls.append({"case": kind, "status": "REFUSED", "reason": str(error), "hashes_recomputed": True})
            else:
                raise AssertionError("provenance tamper was accepted: " + kind)
        return controls

    def compare_fixture(self, candidate, frozen):
        native = {(factor_key(u["factors"]), u["replicate"]): u for u in candidate["units"]}
        reference = {(factor_key(u["factors"]), u["replicate"]): u for u in frozen["units"]}
        require(len(native) == len(candidate["units"]) and native.keys() == reference.keys(), "explicit complete origin unit crosswalk")
        for logical, unit in native.items():
            other = reference[logical]
            require(unit["slot"] == other["slot"], "mapped canonical row/replicate slot")
            for field in ("seed", "start", "end", "numerators", "uniform_bits", "steps", "offset_start", "offset_end"):
                require(unit["primitive"][field] == other["primitive"][field], f"exact frozen primitive {field}")
            for field in ("replicate", "role", "path", "budget", "slot"):
                require(unit["assignment"][field] == other["assignment"][field], f"mapped frozen assignment {field}")
            obs, robs = unit["observation"], other["observation"]
            require((obs["status"], obs["code"], obs["name"]) == (robs["status"], robs["code"], robs["name"]), "frozen observation disposition")
            require(len(obs["value_bits"]) == len(robs["value_bits"]), "frozen observation shape")
            scale = max(abs(number(obs["mean"]["bits"])), math.sqrt(number(obs["variance"]["bits"])))
            for index, (a, b) in enumerate(zip(obs["value_bits"], robs["value_bits"])):
                self.compare("normal", a, b, f"{frozen['id']}/slot{unit['slot']}/observation{index}", scale)
            expected_methods = keyed(other["methods"])
            require(keyed(unit["methods"]).keys() == expected_methods.keys(), "frozen method invocation roster")
            for method in unit["methods"]:
                rmethod = expected_methods[method["name"]]
                require(method["definition"] == rmethod["definition"] and rmethod["observation_identity"] == robs["identity"], "frozen method source and shared producer")
                rports = keyed(rmethod["outputs"])
                require(keyed(method["outputs"]).keys() == rports.keys(), "frozen raw output inventory")
                for port in method["outputs"]:
                    rport = rports[port["name"]]
                    require((port["role"], port["target_name"], port["status"], port["code"]) ==
                            (rport["role"], rport["target"], rport["status"], rport["code"]), "frozen exact role/target/status")
                    require(rport["producer"] == method["name"] and rport["observation_identity"] == robs["identity"], "frozen producer observation association")
                    if port["role"] == "StandardError":
                        require(rport["standard_error_for"] == {"producer": method["name"], "output": port["standard_error_for"]["port"]}, "frozen standard-error association")
                    if port["status"] == "Available":
                        value, rvalue = port["value"], rport["value"]
                        require(value["kind"] == rvalue["kind"], "frozen candidate carrier")
                        label = f"{frozen['id']}/slot{unit['slot']}/{method['name']}/{port['name']}"
                        if value["kind"] == "scalar":
                            self.compare("source_scalar_output", value["bits"], rvalue["bits"], label)
                        else:
                            require(number(value["lower_bits"]) <= number(value["upper_bits"]), "represented interval order")
                            for endpoint in ("lower_bits", "upper_bits"):
                                self.compare("source_interval_endpoint", value[endpoint], rvalue[endpoint], label + "/" + endpoint)
            self.crosswalk.append({"fixture": frozen["id"], "factors": {n: str(v) for n, v in logical[0]},
                "replicate": logical[1], "native_scenario": unit["scenario_identity"], "R_scenario": other["scenario_origin_id"],
                "native_observation": obs["identity"], "R_observation": robs["identity"], "slot": unit["slot"]})

    def numeric(self, cases, reference):
        expected = keyed(reference, "id")
        values = {}
        for row in cases:
            args = row["args_bits"].split(",") if row["args_bits"] else []
            invocation = ["--numeric", row["operation"]]
            if row["operation"] == "sd":
                invocation.append(row["rounded"])
            invocation += args
            candidate = self.run(invocation, "numeric-" + row["id"], expected=(0, 2))
            rrow = expected[row["id"]]
            require(rrow["operation"] == row["operation"] and rrow["inputs"] == args, "frozen numeric input identity")
            require(candidate["op"] == row["operation"] and candidate["inputs"] == invocation[2:] and candidate["scientific_admission"] is False, "native exact numeric invocation")
            if row["expectation"] == "refusal":
                require(candidate["status"] == "Unavailable" and candidate["code"] == row["code"] and candidate["bits"] is None, f"{row['id']}: exact declared refusal")
                require(rrow["result"]["code"] == row["code"] and rrow["result"]["status"] in ("Unavailable", "ProfileRefusal"), "independent R result or explicit narrower profile refusal")
            else:
                require(candidate["status"] == rrow["result"]["status"] == "Available" and candidate["code"] is None, f"{row['id']}: available numeric disposition")
                if row["operation"] == "mean":
                    require(candidate["bits"] == rrow["result"]["bits"], f"{row['id']}: exact ordered mean on identical represented inputs")
                else:
                    operands = list(map(number, args))
                    if row["operation"] == "sd":
                        deviations = [x - operands[0] for x in operands]
                        scale = max(map(abs, deviations if all(map(math.isfinite, deviations)) else operands))
                    else:
                        scale = max(abs(operands[0]), math.sqrt(operands[1])) if row["operation"] == "normal" else 0.0
                    self.compare(row["operation"], candidate["bits"], rrow["result"]["bits"], row["id"], scale)
                if row["operation"] == "student-t":
                    df, p = map(number, args)
                    value = number(candidate["bits"])
                    comparator = rrow["comparator"]
                    require(comparator["kind"] == "frozen_R_direct_small_tail_exact_symmetry" and
                            comparator["input_df_bits"] == args[0] and comparator["input_probability_bits"] == args[1],
                            "explicit Student reference formulation and target")
                    tail = p if p <= .5 else 1-p
                    require(comparator["evaluated_probability_bits"] == bits(tail) and
                            comparator["output_sign"] == (-1 if p > .5 else 1), "exact Student small-tail transformation")
                    if p > .5:
                        require(Fraction(tail) == 1-Fraction(p), "exact represented complement")
                    raw_reference = number(rrow["default_R_result"]["bits"])
                    raw_error = abs(value - raw_reference)
                    rule = self.profile["operations"]["student-t"]
                    raw_bound = rule["absolute"] + rule["relative"] * abs(raw_reference)
                    diagnostic = self.default_R_diagnostics
                    diagnostic["compared"] += 1
                    diagnostic["outside_registered_numeric_gate"] += raw_error > raw_bound
                    if raw_error > raw_bound:
                        diagnostic["outside_cases"].append({"id": row["id"], "df_bits": args[0], "p_bits": args[1],
                            "default_R_bits": rrow["default_R_result"]["bits"], "native_bits": candidate["bits"],
                            "relative_discrepancy": raw_error/abs(raw_reference) if raw_reference else 0.0})
                    raw_ratio = raw_error/raw_bound
                    if raw_ratio > diagnostic["maximum_normalized_error"]:
                        diagnostic.update(maximum_normalized_error=raw_ratio,
                            maximum_relative_error=raw_error/abs(raw_reference) if raw_reference else 0.0,
                            worst_case=row["id"])
                    require((value == 0 and p == .5) or (value != 0 and ((value > 0) == (p > .5))), "exact Student median/nonmedian sign decision")
                    values[df, p] = candidate["bits"]
                    if df == 1.0:
                        tail = min(p, 1-p)
                        analytic = 0.0 if p == .5 else math.copysign(1/math.tan(math.pi*tail), p-.5)
                        self.compare("student-t", candidate["bits"], bits(analytic), row["id"] + "/independent-cauchy")
                        self.analytic_checks += 1
                    if df == 2.0:
                        analytic = (2*p - 1) / math.sqrt(2*p*(1-p))
                        self.compare("student-t", candidate["bits"], bits(analytic), row["id"] + "/independent-df2")
                        self.analytic_checks += 1
            self.candidate_numeric.append({"id": row["id"], "result": candidate})
        for df in sorted({df for df, _ in values}):
            sequence = sorted((p, number(value)) for (d, p), value in values.items() if d == df)
            require(all(a[1] < b[1] for a, b in zip(sequence, sequence[1:])), "strict Student probability monotonicity")
            self.analytic_checks += len(sequence) - 1
        for (df, p), value in values.items():
            partner = values.get((df, 1-p))
            if p < .5 and partner is not None and Fraction(p) + Fraction(1-p) == 1:
                self.compare("student-t", value, bits(-number(partner)), f"student-symmetry/{df}/{p}")
                self.analytic_checks += 1


def exact_cases():
    values = [Fraction(0), Fraction(1), Fraction(-1), Fraction(1, 10), Fraction(-1, 10), Fraction(1, 3),
              Fraction(9007199254740993), Fraction(9007199254740995), Fraction(-9007199254740993),
              Fraction(2**53 + 1, 2**53), Fraction(2**53 + 3, 2**53),
              Fraction(-(2**53 + 1), 2**53), Fraction(-(2**53 + 3), 2**53),
              Fraction(10**38 - 1), Fraction(1, 10**38 - 1), Fraction(2**126 - 1, 2**125 + 1)]
    return [f"{v.numerator}/{v.denominator}" for v in values]


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--repo-root", required=True, type=Path)
    parser.add_argument("--binary", required=True, type=Path)
    parser.add_argument("--r-reference", required=True, type=Path)
    parser.add_argument("--output-dir", required=True, type=Path)
    args = parser.parse_args()
    args.repo_root, args.binary, args.output_dir = args.repo_root.resolve(), args.binary.resolve(), args.output_dir.resolve()
    args.output_dir.mkdir(parents=True, exist_ok=True)
    profile = read_json(HERE / "numerical_profile.json")
    frozen = read_json(args.r_reference)
    require(frozen["schema"] == "SimLang-P6-M1-FrozenSerialRealization-v1", "complete frozen comparator")
    require(frozen["numerical_profile_sha256"] == sha(HERE / "numerical_profile.json") and
            frozen["numeric_cases_sha256"] == sha(HERE / "numeric_cases.tsv"), "preregistered profile/case custody")
    require(frozen["global_rng_unchanged"] is True and frozen["forbidden_calls"] == [], "frozen effect boundaries")
    require(frozen["reference"]["version"] == "0.0.0.9214" and frozen["reference"]["verified_manifest_entries"] == 218
            and frozen["reference"]["verified_R_modules"] == 157, "immutable R source custody")
    verification = Verification(args.repo_root, args.binary, args.output_dir, profile)
    summary = {"status": "FAIL", "frozen_r_compared": False, "numerical_profile_sha256": sha(HERE / "numerical_profile.json"),
               "numeric_cases_sha256": sha(HERE / "numeric_cases.tsv"), "binary_sha256": sha(args.binary)}
    try:
        primary = []
        for fixture in frozen["fixtures"]:
            path = args.repo_root / "native" / "examples" / (fixture["study"] + ".sl")
            require(sha(path) == fixture["source_sha256"], "frozen/native identical source bytes")
            candidate = verification.run([path, fixture["study"]], fixture["id"] + "-primary")
            verification.receipt(candidate, path.read_bytes(), str(path))
            verification.compare_fixture(candidate, fixture)
            repeat = verification.run([path, fixture["study"]], fixture["id"] + "-repeat")
            require(repeat == candidate, "native same-profile deterministic full receipt replay")
            primary.append(candidate)
        baseline_path = args.repo_root / "native" / "examples" / "SampleMeanDemo.sl"
        provenance_controls = verification.provenance_tamper_controls(primary[0], baseline_path.read_bytes(), str(baseline_path))
        # A changed executable body must affect the bound plan and output, while
        # reusing the same deterministic primitive positions in this fixture.
        sample = args.repo_root / "native" / "examples" / "SampleMeanDemo.sl"
        altered_bytes = sample.read_bytes().replace(b"m = mean(X)", b"m = mean(X) + 1", 1)
        require(altered_bytes != sample.read_bytes(), "source control mutation anchor")
        altered_path = args.output_dir / "SampleMeanPlusOne.sl"
        altered_path.write_bytes(altered_bytes)
        changed = verification.run([altered_path, "SampleMeanDemo"], "changed-body")
        verification.receipt(changed, altered_bytes, str(altered_path))
        baseline = primary[0]
        require(all(changed["identities"][name] != baseline["identities"][name] for name in ("source", "scientific", "binding")), "changed source/science/binding identities")
        for unit, old in zip(changed["units"], baseline["units"]):
            require(unit["primitive"]["numerators"] == old["primitive"]["numerators"] and unit["observation"]["value_bits"] == old["observation"]["value_bits"], "body-only change preserves generated operands")
            actual = unit["methods"][0]["outputs"][0]["value"]["bits"]
            expected = bits(number(old["methods"][0]["outputs"][0]["value"]["bits"]) + 1)
            verification.compare("source_scalar_output", actual, expected, "changed-body/slot" + str(unit["slot"]))
        with (HERE / "numeric_cases.tsv").open(newline="", encoding="utf-8") as stream:
            cases = list(csv.DictReader(stream, delimiter="\t"))
        verification.numeric(cases, frozen["numeric"])
        conversions = []
        for index, rational in enumerate(exact_cases()):
            candidate = verification.run(["--numeric", "exact", rational], f"exact-{index:02d}")
            require(candidate["status"] == "Available" and candidate["bits"] == bits(float(Fraction(rational))), "independent rational nearest-even conversion")
            conversions.append({"rational": rational, "bits": candidate["bits"]})
        require(frozen["primary_fixture_counts"] == {"units": 12, "normal_scalars": 64, "primitive_words": 128,
            "method_invocations": 20, "raw_role_candidates": 44, "scientific_admissions": 0, "scientific_commits": 0}, "primary frozen work accounting")
        require(sum(c["counts"]["qualification_units"] for c in primary) == 12 and
                sum(c["counts"]["sampled_scalars"] for c in primary) == 64 and
                sum(c["counts"]["primitive_words"] for c in primary) == 128 and
                sum(c["counts"]["method_invocations"] for c in primary) == 20 and
                sum(c["counts"]["role_candidates"] for c in primary) == 44, "primary native work accounting")
        peak = resource.getrusage(resource.RUSAGE_CHILDREN).ru_maxrss
        require(peak <= profile["resource_limits"]["peak_rss_kib_ceiling"], "candidate child peak RSS ceiling")
        summary.update(status="PASS", frozen_r_compared=True,
            primary_fixture_counts_per_backend=frozen["primary_fixture_counts"],
            auxiliary_native_replays={"same_source_repeats": 2, "units": 12, "normal_scalars": 64,
                "primitive_words": 128, "method_invocations": 20, "raw_role_candidates": 44},
            auxiliary_native_source_controls={"changed_body": 1, "units": changed["counts"]["qualification_units"],
                "normal_scalars": changed["counts"]["sampled_scalars"], "primitive_words": changed["counts"]["primitive_words"],
                "method_invocations": changed["counts"]["method_invocations"], "raw_role_candidates": changed["counts"]["role_candidates"]},
            numeric_probe_counts={"total": len(cases), "available": sum(r["expectation"] == "available" for r in cases),
                "refused": sum(r["expectation"] == "refusal" for r in cases), "primitive_words": 0},
            exact_conversion_probe_count=len(conversions), independent_analytic_checks=verification.analytic_checks,
            semantic_provenance_tamper_controls=provenance_controls,
            independent_identity_checks=verification.identity_checks, max_numeric_discrepancies=verification.maxima,
            default_R_Student_diagnostics=verification.default_R_diagnostics,
            candidate_child_peak_rss_kib=peak, isolated_path_without_host_runtimes=True,
            stores_and_isolated_directory_unchanged=True, scientific_admissions=0, scientific_commits=0,
            total_driver_processes=verification.calls, elapsed_seconds=time.monotonic() - verification.started)
        write_json(args.output_dir / "origin_crosswalk.json", verification.crosswalk)
        write_json(args.output_dir / "numeric_results.json", verification.candidate_numeric)
        write_json(args.output_dir / "exact_conversion_results.json", conversions)
    except Exception as error:
        summary.update(error=str(error), total_driver_processes=verification.calls,
                       max_numeric_discrepancies=verification.maxima,
                       elapsed_seconds=time.monotonic() - verification.started)
        raise
    finally:
        write_json(args.output_dir / "verification.json", summary)
        verification.sandbox.cleanup()
    print("PASS serial numerical candidate qualification: 12 primary units per backend; 128 primary words per backend;"
          f" {len(cases)} numerical controls; {len(conversions)} exact conversions; zero scientific admissions/commits")


if __name__ == "__main__":
    main()
