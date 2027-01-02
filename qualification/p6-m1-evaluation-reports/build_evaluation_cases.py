#!/usr/bin/env python3
"""Project original frozen-R operands into preregistered reducer cases.

This projection performs no scientific execution.  Primary operands come only
from the current qualification run's original, source-matched R realization.
The independent evaluator checks this complete TSV byte for byte before using
the separately executed frozen reduction oracle.
"""
from __future__ import annotations

import argparse
from fractions import Fraction
import hashlib
import json
import math
from pathlib import Path
import re
import struct
import sys

HERE = Path(__file__).resolve().parent
FIELDS = (
    "id", "scope", "operation", "fixture", "study", "evaluation", "producer", "port",
    "role", "target", "source_sha256", "r_realization_sha256", "scenario_origin_id",
    "factors_json", "operand_bindings_json", "declared", "recorded", "values_bits",
    "lower_bits", "upper_bits", "truth_bits", "expected_status", "expected_reason", "purpose",
)
SOURCES = (
    ("sample_mean", "SampleMeanDemo", "native/examples/SampleMeanDemo.sl",
     "1e4959115afe504b25c37d77521c146d5d57edcce54bfa3b73a46aa54a6ebbf0", 4, 2),
    ("normal_location_variance", "NormalLocationAndVariance", "native/examples/NormalLocationAndVariance.sl",
     "8a84aa63ec9a1102fdae0d721007283159adda904abab56b46f3d2ef17ce8182", 8, 3),
)


def need(condition, reason):
    if not condition:
        raise ValueError(reason)


def digest(data):
    return hashlib.sha256(data).hexdigest()


def bits(value):
    return struct.pack(">d", float(value)).hex()


def number(value):
    return struct.unpack(">d", bytes.fromhex(value))[0]


def compact(value):
    return json.dumps(value, sort_keys=True, ensure_ascii=False, separators=(",", ":"))


def vector(values):
    return ",".join("NA" if value is None else bits(value) for value in values)


def source_contract(source, study):
    """Read the bounded primary syntax independently of candidate checked JSON."""
    text = source.decode("utf-8")
    need(len(re.findall(r"\bstudy\s+" + re.escape(study) + r"\s*\{", text)) == 1,
         "one original primary study")
    blocks = re.findall(r"\bevaluate\s*\{([^{}]*)\}", text, flags=re.S)
    need(len(blocks) == 1, "one original primary evaluation block")
    pattern = re.compile(r"\s*(\w+)\s*=\s*(bias|rmse|coverage)\(\s*(\w+)\.(\w+)\s*,\s*uncertainty\s*=\s*none\s*\)\s*")
    evaluations = []
    for line in blocks[0].strip().splitlines():
        match = pattern.fullmatch(line)
        need(match is not None, "entire primary evaluation line is the registered source profile")
        name, operation, producer, port = match.groups()
        evaluations.append({"name": name, "operation": operation, "producer": producer, "port": port})
    target_blocks = re.findall(r"\btargets\s*\{([^{}]*)\}", text, flags=re.S)
    need(len(target_blocks) == 1, "one original target block")
    targets = {}
    for line in target_blocks[0].strip().splitlines():
        match = re.fullmatch(r"\s*(\w+)\s*:\s*[^=]+?\s*=\s*(\w+)\s*", line)
        need(match is not None and match[1] not in targets, "exact primary target binding")
        targets[match[1]] = match[2]
    instances = {}
    for match in re.finditer(r"\bmethod\s+(\w+)\s*=\s*(\w+)\(([^)]*)\)", text, flags=re.S):
        target = re.findall(r"\bT\s*=\s*targets\.(\w+)", match[3])
        need(len(target) == 1 and match[1] not in instances, "exact source method target")
        instances[match[1]] = {"definition": match[2], "target": target[0]}
    report = re.findall(r"\breport\s+" + re.escape(study) + r"\s*\{([^{}]*)\}", text, flags=re.S)
    need(len(report) == 1, "one primary report request")
    tables = re.findall(r"\btable\(([^)]*)\)", report[0])
    need(len(tables) == 1 and [x.strip() for x in tables[0].split(",")] ==
         [x["name"] for x in evaluations], "original report asks for every source evaluation in order")
    return evaluations, targets, instances


def primary_rows(repo, reference_path):
    raw = reference_path.read_bytes()
    reference = json.loads(raw)
    need(reference["reference"]["version"] == "0.0.0.9214" and
         reference["reference"]["production_commit"] == "ee38b7f630baa7f152c7fde92af88762432a3879",
         "frozen original R reference identity")
    need(reference["global_rng_unchanged"] is True and reference["forbidden_calls"] == [],
         "original R realization has no forbidden or ambient RNG calls")
    fixtures = {f["id"]: f for f in reference["fixtures"]}
    need(len(fixtures) == len(reference["fixtures"]) == 2, "complete original primary fixture set")
    projected = []
    contribution_count = 0
    for fixture_id, study, relative, expected_sha, unit_count, metric_count in SOURCES:
        source = (repo / relative).read_bytes()
        need(digest(source) == expected_sha, "unchanged complete primary source: " + relative)
        evaluations, targets, instances = source_contract(source, study)
        need(len(evaluations) == metric_count, "all original named evaluations retained")
        fixture = fixtures[fixture_id]
        need(fixture["study"] == study and fixture["source_sha256"] == expected_sha and
             len(fixture["units"]) == unit_count and fixture["scientific_admissions"] == 0 and
             fixture["scientific_commits"] == 0, "original R fixture identity and complete units")
        scenarios = {}
        for unit in fixture["units"]:
            factor_key = compact(unit["factors"])
            scenarios.setdefault(factor_key, []).append(unit)
        for index, (factor_key, units) in enumerate(sorted(scenarios.items()), 1):
            units.sort(key=lambda u: u["replicate"])
            need([u["replicate"] for u in units] == [1, 2, 3, 4], "complete original four-replicate cohort")
            scenario = units[0]["scenario_origin_id"]
            need(all(u["scenario_origin_id"] == scenario for u in units), "one original scenario per cohort")
            for evaluation in evaluations:
                instance = instances[evaluation["producer"]]
                target = instance["target"]
                exact_truth = Fraction(units[0]["factors"][targets[target]])
                truth = float(exact_truth)
                need(math.isfinite(truth) and Fraction(truth) == exact_truth,
                     "original reference is exactly represented, never rounded into Exact")
                values, lowers, uppers, bindings = [], [], [], []
                role = "ConfidenceSet" if evaluation["operation"] == "coverage" else "Estimate"
                for unit in units:
                    methods = [m for m in unit["methods"] if m["name"] == evaluation["producer"]]
                    need(len(methods) == 1 and methods[0]["definition"] == instance["definition"],
                         "source-matched original method definition")
                    outputs = [o for o in methods[0]["outputs"] if o["name"] == evaluation["port"]]
                    need(len(outputs) == 1, "unique original named role output")
                    output = outputs[0]
                    need(output["producer"] == evaluation["producer"] and output["target"] == target and
                         output["role"] == role and output["status"] == "Available" and output["code"] is None,
                         "original role, target and available disposition match source")
                    value = output["value"]
                    if role == "Estimate":
                        need(value["kind"] == "scalar", "scalar Estimate operand")
                        values.append(value["bits"])
                    else:
                        need(value["kind"] == "interval", "represented ConfidenceSet operand")
                        lowers.append(value["lower_bits"])
                        uppers.append(value["upper_bits"])
                    bindings.append({
                        "replicate": unit["replicate"], "slot": unit["slot"],
                        "observation_identity": output["observation_identity"],
                        "origin_receipt_sha256": output["origin_receipt_sha256"],
                        "producer": output["producer"], "port": output["name"],
                        "role": output["role"], "target": output["target"],
                    })
                row = {field: "" for field in FIELDS}
                row.update(id=f"primary.{fixture_id}.{index}.{evaluation['name']}", scope="source_primary",
                           operation=evaluation["operation"], fixture=fixture_id, study=study,
                           evaluation=evaluation["name"], producer=evaluation["producer"],
                           port=evaluation["port"], role=role, target=target, source_sha256=expected_sha,
                           r_realization_sha256=digest(raw), scenario_origin_id=scenario,
                           factors_json=factor_key, operand_bindings_json=compact(bindings),
                           declared="4", recorded="4", values_bits=",".join(values),
                           lower_bits=",".join(lowers), upper_bits=",".join(uppers),
                           truth_bits=bits(truth), expected_status="Available",
                           purpose="complete unchanged source cohort and exact original R role operands")
                projected.append(row)
                contribution_count += len(units)
    need(len(projected) == 8 and contribution_count == 32, "all eight primary cells and 32 contributions")
    return projected


def control_rows():
    """Fixed component controls; these do not add source campaign units."""
    result = []

    def add(name, operation, values, truth=0.0, *, recorded=None, intervals=None,
            status="Available", reason="", purpose=""):
        if intervals is not None:
            declared = len(intervals)
            lowers = [None if x is None else x[0] for x in intervals]
            uppers = [None if x is None else x[1] for x in intervals]
            value_bits, lower_bits, upper_bits = "", vector(lowers), vector(uppers)
        else:
            declared = len(values)
            value_bits, lower_bits, upper_bits = vector(values), "", ""
        row = {field: "" for field in FIELDS}
        row.update(id="control." + name, scope="reducer_component_control", operation=operation,
                   declared=str(declared), recorded=str(declared if recorded is None else recorded),
                   values_bits=value_bits, lower_bits=lower_bits, upper_bits=upper_bits,
                   truth_bits=bits(truth), expected_status=status, expected_reason=reason, purpose=purpose)
        result.append(row)

    for operation in ("bias", "rmse"):
        add(operation + "_exact_zero", operation, [4.0] * 4, 4.0, purpose="zero error and canonical finite zero")
        add(operation + "_signed", operation, [-2.0, -1.0, 1.0, 2.0], purpose="signed represented error factors")
        add(operation + "_offset", operation, [4.0, 5.0, 3.0, 6.0], 4.0, purpose="subtract exact truth before reduction")
        add(operation + "_pending", operation, [1.0, 2.0, None, None], recorded=2,
            status="Withheld", reason="incomplete_declared_cohort", purpose="pending registered units retain fixed denominator")
        add(operation + "_missing", operation, [1.0, None, 3.0, 4.0],
            status="Withheld", reason="incomplete_admitted_operands", purpose="terminal unavailable role never becomes zero or a dropped unit")
        add(operation + "_empty_prefix", operation, [None] * 4, recorded=0,
            status="Withheld", reason="incomplete_declared_cohort", purpose="empty evaluation prefix remains an explicit four-unit cohort")
        add(operation + "_error_overflow", operation, [sys.float_info.max], -sys.float_info.max,
            status="NumericalUnavailable", reason="nonfinite_represented_error", purpose="finite operands can have unavailable represented subtraction")
        add(operation + "_nonfinite_estimate", operation, [math.inf],
            status="NumericalUnavailable", reason="nonfinite_estimate", purpose="unavailable input is not an available metric")
    add("bias_ordered_cancellation", "bias", [1e16, 1.0, -1e16],
        purpose="frozen metric mean is distinct from source-method left-fold mean")
    add("bias_large_finite", "bias", [1e308, 1e308], purpose="available mean despite a naive overflowing intermediate sum")
    add("bias_large_cancel", "bias", [1e308, -1e308, 3.0, -3.0], purpose="finite cancellation of extreme signed errors")
    add("bias_subnormal", "bias", [2.0**-1074, 2.0**-1074], purpose="retain representable subnormal mean")
    add("bias_tie_even_lower", "bias", [1.0, math.nextafter(1.0, 2.0)], purpose="nearest-even mean at a normal midpoint")
    add("bias_tie_even_upper", "bias", [math.nextafter(1.0, 2.0), 1.0 + 2.0**-51], purpose="nearest-even chooses the upper even significand")
    add("bias_subnormal_tie_zero", "bias", [0.0, 2.0**-1074], purpose="nearest-even midpoint can round a finite mean to zero")
    add("bias_subnormal_tie_even", "bias", [2.0**-1074, 2.0**-1073], purpose="nearest-even subnormal midpoint")
    add("rmse_square_overflow", "rmse", [1e308, -1e308], purpose="scaled error factors avoid overflowing staged squares")
    add("rmse_square_underflow", "rmse", [1e-308, -1e-308], purpose="scaled error factors avoid underflowing staged squares")
    add("rmse_subnormal", "rmse", [2.0**-1074, -(2.0**-1074)], purpose="retain representable subnormal RMSE")
    add("rmse_mixed_scale", "rmse", [1e200, 1e-200, -1e200, -1e-200], purpose="fixed cohort, including all small and large error factors")
    small = 2.0**-1074
    add("coverage_boundaries", "coverage", [], intervals=[(-1, 0), (0, 1), (0, 0), (-small, small),
        (small, 1), (-1, -small), (-1, math.nextafter(0.0, -1.0)), (math.nextafter(0.0, 1.0), 1)],
        purpose="inclusive exact represented endpoints, singleton, just-inside and just-outside membership")
    add("coverage_nonzero_boundaries", "coverage", [], 1.0,
        intervals=[(0, 1), (1, 2), (1, 1), (math.nextafter(1.0, 0.0), math.nextafter(1.0, 2.0)),
                   (math.nextafter(1.0, 2.0), 2), (0, math.nextafter(1.0, 0.0))],
        purpose="membership category is exact, never a tolerance comparison")
    add("coverage_pending", "coverage", [], intervals=[(-1, 1), (1, 2), None, None], recorded=2,
        status="Withheld", reason="incomplete_admitted_operands", purpose="unknown contributions are absent, not noncoverage")
    add("coverage_missing", "coverage", [], intervals=[(-1, 1), None, (0, 0), (1, 2)],
        status="Withheld", reason="incomplete_admitted_operands", purpose="complete recorded cohort still requires every eligible interval")
    add("coverage_empty_prefix", "coverage", [], intervals=[None] * 4, recorded=0,
        status="Withheld", reason="incomplete_admitted_operands", purpose="registered denominator cannot collapse to surviving intervals")
    need(len(result) == 33 and len({x["id"] for x in result}) == len(result), "fixed independent reducer control inventory")
    return result


def render(rows):
    # Quoting is deliberately disabled: embedded JSON quotes are literal TSV
    # bytes, while tabs/newlines are refused rather than silently escaped.
    lines = ["\t".join(FIELDS)]
    for row in rows:
        need(set(row) == set(FIELDS), "exact projected case columns")
        need(all(isinstance(value, str) and not any(c in value for c in "\t\r\n")
                 for value in row.values()), "one canonical TSV line per case")
        lines.append("\t".join(row[field] for field in FIELDS))
    return ("\n".join(lines) + "\n").encode("utf-8")


def build(repo, reference_path):
    return primary_rows(repo, reference_path) + control_rows()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--repo", type=Path, required=True)
    parser.add_argument("--r-reference", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    rows = build(args.repo.resolve(), args.r_reference.resolve())
    data = render(rows)
    args.output.parent.mkdir(parents=True, exist_ok=True)
    args.output.write_bytes(data)
    print(json.dumps({"schema": "SimLang-M1-EvaluationCaseProjection-v1", "cases": len(rows),
                      "source_primary_cells": 8, "source_primary_contributions": 32,
                      "component_control_cases": 33, "sha256": digest(data),
                      "new_generator_invocations": 0, "new_method_invocations": 0}, sort_keys=True))


if __name__ == "__main__":
    main()
