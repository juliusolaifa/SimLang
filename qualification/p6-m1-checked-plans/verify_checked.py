#!/usr/bin/env python3
"""Independent frozen-R projection, source binding, graph and identity checks."""

from __future__ import annotations

import argparse
import copy
from collections import deque
from fractions import Fraction
import hashlib
import json
from pathlib import Path
import re
import subprocess
import sys

from canonical import canonical_bytes, decode, require, verify_identity


def keyed(values, field="name"):
    result = {item[field]: item for item in values}
    require(len(result) == len(values), f"duplicate {field}")
    return result


def exact(value: str) -> Fraction:
    require(isinstance(value, str) and re.fullmatch(r"0|-?[1-9][0-9]*", value.split("/")[0])
            is not None, "exact scalar numerator")
    require(re.fullmatch(r"(?:0|-?[1-9][0-9]*)/[1-9][0-9]*", value) is not None,
            "normalized exact scalar spelling")
    result = Fraction(value)
    require(value == f"{result.numerator}/{result.denominator}", "reduced exact scalar")
    return result


def represented_type(value):
    # A native Interval is an explicit closed-interval representation candidate.
    # This comparison makes no nominal level or procedure-calibration assertion.
    if value.get("domain") == "Interval":
        require(value == {"kind": "scalar", "domain": "Interval", "shape": []},
                "native interval carrier")
        return {"kind": "closed_interval", "element": "Real", "shape": []}
    if value.get("kind") == "set":
        require(value.get("element") == {"kind": "scalar", "domain": "Real", "shape": []},
                "frozen confidence carrier")
        return {"kind": "closed_interval", "element": "Real", "shape": []}
    return value


def verify_graph(graph):
    nodes = keyed(graph["nodes"], "id")
    grants = keyed(graph["grants"], "id")
    require(nodes, "nonempty plan graph")
    ports = {}
    for node in nodes.values():
        require(node["realized"] is False, "unrealized graph node")
        for port in node["outputs"]:
            key = node["id"], port["name"]
            require(key not in ports, "unique producer port")
            ports[key] = port["type"]
            require(set(port["type"]) == {"kind", "carrier", "domain", "target", "shape"},
                    "complete graph type")
            require(all(type(n) is int and n >= 0 for n in port["type"]["shape"]),
                    "exact graph shape")
    used = []
    edges = set()
    input_count = 0
    for consumer, node in nodes.items():
        keyed(node["inputs"])
        for item in node["inputs"]:
            producer = item["producer"], item["port"]
            require(producer in ports, "closed producer reference")
            require(ports[producer] == item["type"], "exact input carrier/role/target/shape")
            require(item["grant"] in grants, "required explicit information grant")
            grant = grants[item["grant"]]
            require((grant["producer"], grant["port"], grant["consumer"], grant["kind"])
                    == (*producer, consumer, item["required_grant"]), "exact grant binding")
            require(grant["kind"] in {"public", "observed", "internal", "reference"},
                    "bounded information policy")
            used.append(item["grant"])
            edges.add((producer[0], consumer))
            input_count += 1
    require(set(used) == set(grants) and len(used) == len(grants), "exact used grant inventory")
    incoming = {node: 0 for node in nodes}
    outgoing = {node: set() for node in nodes}
    for producer, consumer in edges:
        require(producer in nodes and consumer in nodes, "closed dependency graph")
        outgoing[producer].add(consumer)
        incoming[consumer] += 1
    ready = deque(node for node, count in incoming.items() if count == 0)
    visited = []
    while ready:
        node = ready.popleft()
        visited.append(node)
        for consumer in outgoing[node]:
            incoming[consumer] -= 1
            if incoming[consumer] == 0:
                ready.append(consumer)
    require(len(visited) == len(nodes), "acyclic scientific prerequisites")
    return len(nodes), input_count


def verify_document(document, raw: bytes, locator: str, status="PlanVerified"):
    require(document["schema"] == "SimLang-Native-CheckedPlan-v0.1", "checked document schema")
    require(document["status"] == status and document["purpose"] == "inspection", "inspection purpose")
    for flag in ("scientific_typing", "plan_verified"):
        require(document[flag] is True, f"verified static flag {flag}")
    for flag in ("plan_ready", "runtime_ready", "dispatch_authorized", "scientific_execution",
                 "scientific_admission", "scientific_work_started", "store_accessed"):
        require(document[flag] is False, f"static authority boundary {flag}")
    require(document["randomization_words_consumed"] == 0, "zero primitive draws")
    source = document["source"]
    require(source["text"].encode("utf-8") == raw and source["byte_length"] == len(raw),
            "exact original source custody")
    require(source["raw_sha256"] == hashlib.sha256(raw).hexdigest(), "raw source SHA-256")
    require(source["locator"] == locator and source["role"] == "module", "source provenance")
    identities = document["identities"]
    require(set(identities) == {"source", "scientific", "binding", "execution_request", "report_request"},
            "separate source, scientific, request and binding identities")
    verify_identity(identities["source"], "simlang/source/v1", {
        "role": "module", "selected_study": source["selected_study"], "bytes": raw})
    verify_identity(identities["scientific"], "simlang/scientific-plan/v1", document["scientific"])
    verify_identity(identities["binding"], "simlang/operational-binding/v1", document["binding"])
    for name, domain in (("execution_request", "simlang/execution-request/v1"),
                         ("report_request", "simlang/report-request/v1")):
        verify_identity(identities[name], domain, document[name])
        require(document[name]["scientific_plan_id"] == identities["scientific"]["sha256"],
                f"{name} scientific identity binding")
    binding = document["binding"]
    require(binding["scientific_plan_id"] == identities["scientific"]["sha256"]
            and binding["source_id"] == identities["source"]["sha256"], "aggregate identity bindings")
    require(binding["runtime_binding_verified"] is False, "no runtime binding claim")
    for name, request in (("execution_request", "execution"), ("report_request", "reporting")):
        require(document[name]["request"] == binding[request], "retained operational request")
    if binding["execution"] is not None:
        require(binding["execution"]["store_opened"] is False
                and binding["execution"]["dispatch_authorized"] is False, "unopened execution store")
    if binding["reporting"] is not None:
        require(binding["reporting"]["snapshot_materialized"] is False, "unmaterialized report")
    science = document["scientific"]["descriptor"]
    require(science["study"] == source["selected_study"] == document["scientific"]["study"],
            "selected study binding")
    for flag in ("scientific_admission", "runtime_ready", "dispatch_authorized", "values_realized"):
        require(science[flag] is False, f"unrealized scientific descriptor {flag}")
    graph_nodes, graph_edges = verify_graph(science["graph"])
    counts = document["counts"]
    require(counts["nodes"] == graph_nodes and counts["edges"] == graph_edges, "independent graph counts")
    require(counts["scenarios"] == len(science["scenarios"]), "complete scenario inventory")
    replication = science["replication"]
    replicates = exact(replication["replicates"])
    require(replicates.denominator == 1 and counts["replicates"] == replicates,
            "exact fixed replication count")
    require(counts["units"] == counts["scenarios"] * replicates, "complete planned scientific population")
    require(replication["unit_realization"] == "pending", "unrealized planned units")
    graph = science["graph"]
    require(graph["scope"] == "per_scenario_task_templates"
            and graph["replicate_index_first"] == "1"
            and int(graph["replicate_index_last"]) == replicates
            and graph["task_identity_components"] == ["scientific_plan_id", "scenario", "replicate", "logical_node"]
            and graph["runtime_tasks_instantiated"] is False,
            "complete replication lifting without runtime task instantiation")
    graph_by_id = keyed(graph["nodes"], "id")
    total_words = 0
    for scenario in science["scenarios"]:
        factors = keyed(scenario["factors"])
        for factor in factors.values():
            if isinstance(factor["value"], str):
                exact(factor["value"])
        generator = scenario["generator"]
        require(generator["law"] == "Normal" and generator["words_consumed"] == 0
                and generator["realization"] == "pending", "static registered Normal draw")
        require(int(generator["words_per_unit"]) == 2 * generator["count"],
                "Normal primitive budget obligation")
        total_words += int(generator["words_per_unit"]) * replicates
        observations = keyed(scenario["observed"])
        targets = keyed(scenario["targets"])
        require(len({target["identity"] for target in targets.values()}) == len(targets),
                "nominally distinct target identities")
        for target in targets.values():
            require(target["truth_realized"] is False, "unrealized target truth")
            exact(target["definition_value"])
        methods = keyed(scenario["methods"])
        require(len(methods) == counts["methods"], "complete source method roster")
        owners = {method["owner"] for method in methods.values()}
        require(len(owners) == len(methods), "distinct logical method owners")
        for method in methods.values():
            require(method["scientific_admission"] is False and method["dispatch_authorized"] is False,
                    "unadmitted method candidate")
            for item in method["inputs"]:
                origin = item["source"]
                if origin["form"] == "observed":
                    observation = observations[origin["name"]]
                    require(item["source_identity"] == {"producer": observation["projection"],
                                                           "port": observation["name"]},
                            "exact shared observation producer")
                if origin["form"] == "context":
                    factor = factors[origin["name"]]
                    require(factor["public"] is True and factor["truth_bearing"] is False,
                            "explicit non-truth public input grant")
                require(item["realized_observation"] is False, "unrealized method input")
            for local in method["locals"]:
                require(local["value"] is None, "no method-local realization")
            for port in method["ports"]:
                require(port["target"] == targets[port["target_name"]]["identity"],
                        "exact scientific target identity")
                require(port["admitted"] is False and port["value"] is None
                        and port["nominal_level"] is None, "no inferred scientific admission or level")
                if port["role"] == "ConfidenceSet":
                    require(any(obligation["code"] == "CONFIDENCE_PROCEDURE_AND_NOMINAL_LEVEL"
                                and obligation["scope"] == method["owner"]
                                and obligation["status"] == "pending_qualification"
                                for obligation in science["obligations"]), "pending confidence procedure evidence")
                if port["role"] == "StandardError":
                    association = port["standard_error_for"]
                    estimate_node = graph_by_id[association["producer"]]
                    estimate_port = keyed(estimate_node["outputs"])[association["port"]]
                    require(estimate_port["type"]["kind"] == "estimate"
                            and estimate_port["type"]["target"] == port["target"],
                            "standard error binds exact estimate role and target")
                    se_nodes = [node for node in graph["nodes"]
                                if any(output["name"] == port["name"]
                                       and output["type"]["kind"] == "standard_error"
                                       and output["type"]["target"] == port["target"]
                                       for output in node["outputs"])
                                and any(item["name"] == "@estimated_output"
                                        and item["producer"] == association["producer"]
                                        and item["port"] == association["port"]
                                        and item["type"] == estimate_port["type"]
                                        and item["required_grant"] == "internal"
                                        for item in node["inputs"])]
                    require(len(se_nodes) == 1, "exact standard-error association edge")
            for evaluation in scenario["evaluations"]:
                require(evaluation["value"] is None and evaluation["scientific_admission"] is False,
                        "no metric realization or admission")
    require(int(counts["primitive_word_obligations"]) == total_words,
            "independent full primitive budget arithmetic")


def compare_reference(document, reference):
    science = document["scientific"]["descriptor"]
    require(science["study"] == reference["study"], "frozen selected study")
    require(exact(science["replication"]["seed"]) == reference["replication"]["seed"], "frozen seed")
    require(exact(science["replication"]["replicates"]) == reference["replication"]["replicates"],
            "frozen replication")
    require(document["counts"]["units"] == reference["planned_units"], "frozen cohort arithmetic")
    require(int(document["counts"]["primitive_word_obligations"]) == reference["primitive_words_bound"],
            "frozen registered sampler obligation")
    native_rows = {tuple(sorted((factor["name"], exact(factor["value"])) for factor in row["factors"])): row
                   for row in science["scenarios"]}
    frozen_rows = {tuple(sorted((name, Fraction(value)) for name, value in row["factors"].items())): row
                   for row in reference["scenarios"]}
    require(native_rows.keys() == frozen_rows.keys(), "exact frozen scenario premises")
    for row_key, native in native_rows.items():
        frozen = frozen_rows[row_key]
        native_factors = keyed(native["factors"])
        for factor in reference["factors"]:
            actual = native_factors[factor["name"]]
            require(actual["type"] == factor["type"] and actual["public"] == factor["public"],
                    "frozen factor types/public projections")
        require({item["name"]: item["type"] for item in native["observed"]}
                == {item["name"]: item["type"] for item in frozen["observed"]}, "frozen observed shapes")
        native_targets = keyed(native["targets"])
        require(native_targets.keys() == keyed(reference["targets"]).keys(), "frozen target names")
        for target in reference["targets"]:
            require(native_targets[target["name"]]["type"] == target["type"], "frozen target carrier")
        native_methods, frozen_methods = keyed(native["methods"]), keyed(frozen["methods"])
        require(native_methods.keys() == frozen_methods.keys(), "generic frozen method roster")
        for name, method in native_methods.items():
            expected = frozen_methods[name]
            require(method["definition"] == expected["definition"], "source-declared generic definition")
            actual_inputs, expected_inputs = keyed(method["inputs"]), keyed(expected["inputs"])
            require(actual_inputs.keys() == expected_inputs.keys(), "frozen method formal inputs")
            for formal, item in actual_inputs.items():
                frozen_input = expected_inputs[formal]
                require(item["expected"] == frozen_input["expected"]
                        and item["actual_type"] == frozen_input["actual"], "frozen method type/shape")
                require(item["source"]["form"] == frozen_input["source_form"]
                        and item["source"].get("name") == frozen_input["source_name"], "frozen source binding")
            require({item["formal"]: item["name"] for item in method["targets"]}
                    == {item["name"]: item["target"] for item in expected["targets"]}, "frozen nominal target bindings")
            ports, frozen_ports = keyed(method["ports"]), keyed(expected["ports"])
            require(ports.keys() == frozen_ports.keys(), "frozen output port inventory")
            for name, port in ports.items():
                expected_port = frozen_ports[name]
                require(port["role"] == expected_port["role"]
                        and port["target_name"] == expected_port["target"], "frozen scientific role/target")
                require(represented_type(port["type"]) == represented_type(expected_port["type"]),
                        "frozen scientific role carrier")
        actual_metrics = {(item["name"], item["operation"], item["producer"], item["output"],
                           item["target_name"], item["uncertainty"]) for item in native["evaluations"]}
        frozen_metrics = {(item["name"], item["operation"], item["producer"], item["output"],
                           item["target"], item["uncertainty"]) for item in reference["evaluations"]}
        require(actual_metrics == frozen_metrics, "frozen typed evaluation requests")


class Suite:
    def __init__(self, executable: Path, output: Path):
        self.executable = str(executable.resolve())
        self.directory = output.parent / "checked-cases"
        require(not self.directory.exists(), "preserve prior case evidence; choose a fresh output directory")
        self.directory.mkdir(parents=True)
        self.sources = self.directory / "sources"
        self.sources.mkdir()
        self.working = self.directory / "empty-working-directory"
        self.working.mkdir()
        self.results = []

    def call(self, name, raw, *, command="plan", study=None, success=True, code=None, syntax=False):
        source = self.sources / f"{name}.sl"
        source.write_bytes(raw)
        args = [self.executable, command]
        if syntax:
            args.append("--syntax-only")
        args.append(str(source))
        if study is not None:
            args.extend(["--study", study])
        result = subprocess.run(args, cwd=self.working, env={"PATH": "/simlang-no-host-runtimes", "LANG": "C.UTF-8"},
                                capture_output=True, timeout=30)
        (self.directory / f"{name}.stdout").write_bytes(result.stdout)
        (self.directory / f"{name}.stderr").write_bytes(result.stderr)
        require(not list(self.working.iterdir()), "static commands created files or stores")
        if success:
            require(result.returncode == 0 and not result.stderr, f"{name}: expected success, got {result.stderr!r}")
            document = json.loads(result.stdout)
            if not syntax:
                verify_document(document, raw, str(source), "Checked" if command == "check" else "PlanVerified")
            self.results.append({"name": name, "status": "PASS", "command": command, "exit": 0})
            return document
        require(not result.stdout and result.returncode in (3, 4), f"{name}: expected structured static refusal")
        diagnostic = json.loads(result.stderr)
        require(diagnostic["status"] == "Refused" and diagnostic["dispatch_authorized"] is False,
                f"{name}: refusal authority boundary")
        for flag in ("scientific_work_started", "scientific_typing", "plan_ready", "runtime_ready",
                     "scientific_execution", "scientific_admission"):
            if flag in diagnostic:
                require(diagnostic[flag] is False, f"{name}: refusal flag {flag}")
        require(result.returncode == (4 if diagnostic["stage"] == "capability" else 3), "typed refusal exit mapping")
        if code is not None:
            require(diagnostic["code"] == code, f"{name}: expected {code}, got {diagnostic['code']}")
        self.results.append({"name": name, "status": "EXPECTED_REFUSAL", "command": command,
                             "exit": result.returncode, "code": diagnostic["code"]})
        return diagnostic


def identity(document, name="scientific"):
    return document["identities"][name]["sha256"]


def mutate(raw: bytes, before: str, after: str) -> bytes:
    text = raw.decode("utf-8")
    require(before in text, f"missing mutation anchor {before}")
    return text.replace(before, after).encode("utf-8")


def run(args):
    reference = json.loads(args.reference.read_bytes())
    require(reference["schema"] == "SimLang-P6-M1-frozen-checked-oracle-v1", "frozen oracle schema")
    require(reference["reference"]["production_commit"] == "ee38b7f630baa7f152c7fde92af88762432a3879"
            and reference["reference"]["verified_R_modules"] == 157
            and reference["reference"]["verified_manifest_entries"] == 218, "frozen source custody")
    require(reference["runtime_calls"] == [] and reference["rng_state_unchanged"] is True,
            "frozen static runtime sentinels")
    for field in ("rng_assignments", "primitive_draws", "scientific_units_executed", "fits_executed", "result_stores_created"):
        require(reference[field] == 0, f"frozen zero-work evidence {field}")
    suite = Suite(args.executable, args.output)
    base = {}
    sources = {}
    positives = negatives = 0
    for case in reference["cases"]:
        raw = bytes.fromhex(case["source_hex"])
        require(hashlib.sha256(raw).hexdigest() == case["source_sha256"], "frozen source case custody")
        sources[case["id"]] = raw
        document = suite.call(case["id"], raw, study=case["study"], success=case["expected_success"])
        if case["expected_success"]:
            require(case["reference"]["ok"] is True, "actual frozen positive")
            compare_reference(document, case["reference"]["projection"])
            base[case["id"]] = document
            positives += 1
        else:
            require(case["reference"]["ok"] is False, "actual frozen refusal")
            negatives += 1
    sample, normal = sources["sample_mean"], sources["normal_location_variance"]
    first = base["sample_mean"]
    invariants = []

    def invariant(name, condition):
        require(condition, name)
        invariants.append(name)

    copied = suite.call("copied_locator", sample)
    invariant("locator_excluded_from_all_identities", copied["identities"] == first["identities"])
    checked = suite.call("check_matches_plan", sample, command="check")
    invariant("check_and_plan_share_verified_identities", checked["identities"] == first["identities"])
    equivalent = {
        "comment_layout": b"# Independent source custody control\n\n" + sample,
        "crlf_layout": sample.replace(b"\n", b"\r\n"),
        "exact_literal_spelling": mutate(mutate(mutate(sample, "n : ℕ₊ = 4", "n : ℕ₊ = 4.00"),
                                                   "mu : ℝ = 0", "mu : ℝ = 0e0"), "v : ℝ₊ = 1", "v : ℝ₊ = 1.000"),
        "store_path": mutate(sample, '"results/sample-mean-demo"', '"results/another-store"'),
        "snapshot_label": mutate(sample, 'snapshot = "sample-mean-demo"', 'snapshot = "another-snapshot"'),
        "report_order": mutate(sample, "table(Bias, RMSE)", "table(RMSE, Bias)"),
    }
    variants = {}
    for name, raw in equivalent.items():
        result = suite.call(name, raw)
        variants[name] = result
        invariant(name + "_preserves_scientific_identity", identity(result) == identity(first))
        invariant(name + "_retains_distinct_raw_custody", identity(result, "source") != identity(first, "source"))
        invariant(name + "_changes_aggregate_binding", identity(result, "binding") != identity(first, "binding"))
    for name in ("comment_layout", "crlf_layout", "exact_literal_spelling"):
        invariant(name + "_preserves_request_identities", all(identity(variants[name], request) == identity(first, request)
                   for request in ("execution_request", "report_request")))
    invariant("report_change_preserves_execution_request", identity(variants["snapshot_label"], "execution_request")
              == identity(first, "execution_request"))
    invariant("report_change_alters_report_request", identity(variants["snapshot_label"], "report_request")
              != identity(first, "report_request"))
    no_execute = mutate(sample, 'execute SampleMeanDemo {\n    backend = serial\n    store = "results/sample-mean-demo"\n}\n', "")
    removed_execution = suite.call("removed_execution_request", no_execute)
    invariant("execution_change_preserves_report_request", identity(removed_execution, "report_request")
              == identity(first, "report_request") and identity(removed_execution, "execution_request")
              != identity(first, "execution_request"))
    for name, raw in {
        "changed_seed": mutate(sample, "seed = 2026", "seed = 2027"),
        "changed_replication": mutate(sample, "replicates = 4", "replicates = 5"),
        "changed_target_key": mutate(sample, "location", "estimand"),
        "changed_sample_owner": mutate(mutate(mutate(sample, "X ~ Normal", "Y ~ Normal"),
                                                       "observe(X)", "observe(Y)"), "X = observed.X", "X = observed.Y"),
    }.items():
        result = suite.call(name, raw)
        invariant(name + "_changes_scientific_identity", identity(result) != identity(first))
    reordered = suite.call("design_level_order", mutate(normal, "[4, 8]", "[8, 4]"))
    rows = reordered["scientific"]["descriptor"]["scenarios"]
    invariant("finite_design_order_preserved", [exact(keyed(row["factors"])["n"]["value"]) for row in rows] == [8, 4])
    invariant("design_order_changes_scientific_identity", identity(reordered) != identity(base["normal_location_variance"]))

    exact_source = mutate(sample, "location : ℝ = mu", "location : ℝ = 0.1 + 0.2")
    exact_plan = suite.call("exact_decimal_arithmetic", exact_source)
    target = exact_plan["scientific"]["descriptor"]["scenarios"][0]["targets"][0]
    invariant("decimal_arithmetic_is_exact", exact(target["definition_value"]) == Fraction(3, 10))
    equal_targets = mutate(sample, "location : ℝ = mu", "location : ℝ = mu\n        other : ℝ = mu")
    target_plan = suite.call("equal_value_distinct_targets", equal_targets)
    targets = target_plan["scientific"]["descriptor"]["scenarios"][0]["targets"]
    invariant("equal_values_do_not_merge_targets", len(targets) == 2
              and targets[0]["definition_value"] == targets[1]["definition_value"]
              and targets[0]["identity"] != targets[1]["identity"])
    second_study = sample.decode("utf-8").split("study SampleMeanDemo", 1)[1]
    multi = sample + ("\nstudy SampleMeanOther" + second_study.replace("SampleMeanDemo", "SampleMeanOther")).encode("utf-8")
    selected = suite.call("explicit_study_selection", multi, study="SampleMeanDemo")
    other = suite.call("alternate_study_selection", multi, study="SampleMeanOther")
    invariant("unselected_study_does_not_change_selected_science", identity(selected) == identity(first))
    invariant("selected_study_changes_scientific_identity", identity(selected) != identity(other))
    suite.call("ambiguous_study", multi, success=False, code="STUDY_SELECTION")
    suite.call("absent_selected_study", sample, study="Absent", success=False, code="STUDY_SELECTION")
    grouped = suite.call("grouped_formal_target", mutate(sample, "Estimate(T)", "Estimate((T))"))
    invariant("grouped_target_resolves_same_nominal_key",
              grouped["scientific"]["descriptor"]["scenarios"][0]["methods"][0]["ports"][0]["target"]
              == first["scientific"]["descriptor"]["scenarios"][0]["methods"][0]["ports"][0]["target"])
    for seed in (0, 2147483647):
        seeded = suite.call(f"seed_boundary_{seed}", mutate(sample, "seed = 2026", f"seed = {seed}"))
        invariant(f"seed_boundary_{seed}_exact_and_unallocated",
                  exact(seeded["scientific"]["descriptor"]["replication"]["seed"]) == seed
                  and seeded["randomization_words_consumed"] == 0)
    scoped_mean = mutate(mutate(mutate(sample, "mu : ℝ = 0", "mean : ℝ = 0"),
                                "Normal(mu, v)", "Normal(mean, v)"),
                         "location : ℝ = mu", "location : ℝ = mean")
    suite.call("design_name_does_not_shadow_method_scope", scoped_mean)
    role_namespace = mutate(mutate(mutate(sample, "input X : ℝ(n)", "input Estimate : ℝ(n)"),
                                   "mean(X)", "mean(Estimate)"),
                            "X = observed.X", "Estimate = observed.X")
    suite.call("ordinary_input_does_not_shadow_role_namespace", role_namespace)
    target_namespace = mutate(mutate(mutate(sample, "target T : ℝ", "target mean : ℝ"),
                                     "Estimate(T)", "Estimate(mean)"),
                              "T = targets.location", "mean = targets.location")
    suite.call("target_identity_does_not_shadow_mathematical_operation", target_namespace)
    refusals = {
        "ambient_method_context": (mutate(sample, "m = mean(X)", "m = mean(X) + context.mu"), "AMBIENT_SOURCE"),
        "duplicate_formal": (mutate(sample, "input n : ℕ₊", "input n : ℕ₊\n    input n : ℕ₊"), "DUPLICATE_FORMAL"),
        "wrong_target_carrier": (mutate(sample, "target T : ℝ", "target T : ℝ₊"), "TARGET_CARRIER"),
        "boolean_estimate": (mutate(sample, "Estimate(T) = m", "Estimate(T) = true"), "ESTIMATE_CARRIER"),
        "se_before_estimate": (mutate(sample, "output estimate :", "output standard_error : StandardError(T) = sd(X)\n    output estimate :"), "SE_ASSOCIATION"),
        "request_unknown_study": (mutate(sample, "execute SampleMeanDemo", "execute MissingStudy"), "REQUEST_STUDY"),
        "request_store_mismatch": (mutate(sample, 'report SampleMeanDemo {\n    store = "results/sample-mean-demo"',
                                           'report SampleMeanDemo {\n    store = "results/mismatch"'), "REQUEST_STORE_MISMATCH"),
        "report_unknown_metric": (mutate(sample, "table(Bias, RMSE)", "table(Bias, AbsentMetric)"), "REPORT_EVALUATION"),
        "duplicate_request": (sample + b'\nexecute SampleMeanDemo { backend = serial\n store = "other"\n}\n', "DUPLICATE_REQUEST"),
        "zero_denominator": (mutate(sample, "location : ℝ = mu", "location : ℝ = 1 / 0"), "DOMAIN_VIOLATION"),
        "too_many_declared_units": (mutate(normal, "replicates = 4", "replicates = 600000"), "PLAN_UNIT_LIMIT"),
        "seed_above_reference_profile": (mutate(sample, "seed = 2026", "seed = 2147483648"), "SEED_PROFILE"),
        "fractional_seed": (mutate(sample, "seed = 2026", "seed = 1.5"), "SEED_PROFILE"),
        "negative_seed": (mutate(sample, "seed = 2026", "seed = -1"), "SEED_PROFILE"),
        "local_shadows_mathematical_operation": (mutate(sample, "m = mean(X)", "mean = 3\n    m = mean(X)"), "SHADOWED_OPERATION"),
        "formal_shadows_mathematical_operation": (
            mutate(mutate(mutate(sample, "input X : ℝ(n)", "input mean : ℝ(n)"),
                          "mean(X)", "mean(mean)"), "X = observed.X", "mean = observed.X"), "SHADOWED_OPERATION"),
        "design_shadows_generator_operation": (
            mutate(mutate(mutate(sample, "mu : ℝ = 0", "Normal : ℝ = 0"),
                          "Normal(mu, v)", "Normal(Normal, v)"),
                   "location : ℝ = mu", "location : ℝ = Normal"), "SHADOWED_OPERATION"),
    }
    for role in ("Estimate", "StandardError", "ConfidenceSet"):
        source = sample if role == "Estimate" else normal
        for expression in ("unknown.T", "targets.T"):
            refusals[f"{role.lower()}_rejects_{expression.replace('.', '_')}"] = (
                mutate(source, f"{role}(T)", f"{role}({expression})"), "OUTPUT_TARGET")
    truth = mutate(mutate(mutate(sample, "input n : ℕ₊", "input n : ℕ₊\n    input theta : ℝ"),
                          "public(n)", "public(n, mu)"), "n = context.n,", "n = context.n,\n        theta = context.mu,")
    refusals["truth_bearing_public_input"] = (truth, "TRUTH_ACCESS")
    for name, (raw, code) in refusals.items():
        suite.call(name, raw, success=False, code=code)
    suite.call("execution_still_unavailable", sample, command="run", success=False, code="NATIVE_EXECUTION_UNAVAILABLE")
    suite.call("syntax_only_remains_structural", sources["unknown_local"], command="check", syntax=True)

    # Deliberately corrupt retained evidence to establish that the independent
    # verifier is sensitive to a lying digest and a missing graph prerequisite.
    corrupted = copy.deepcopy(first)
    corrupted["identities"]["scientific"]["sha256"] = "0" * 64
    try:
        verify_document(corrupted, sample, first["source"]["locator"])
    except AssertionError:
        invariants.append("independent_verifier_rejects_false_digest")
    else:
        raise AssertionError("false identity digest accepted")
    graph = copy.deepcopy(first["scientific"]["descriptor"]["graph"])
    next(node for node in graph["nodes"] if node["inputs"])["inputs"][0]["producer"] = "absent"
    try:
        verify_graph(graph)
    except AssertionError:
        invariants.append("independent_verifier_rejects_dangling_prerequisite")
    else:
        raise AssertionError("dangling prerequisite accepted")
    for value in (None, False, 0, -7, "é", b"\x00\xff", [1, "1"], {"b": 2, "a": 1}, Fraction(3, 10)):
        encoded = canonical_bytes("qualification/format/v1", value)
        require(decode(encoded) == ("qualification/format/v1", value), "independent canonical format exercise")
    report = {
        "schema": "SimLang-P6-M1-checked-verification-v1", "status": "PASS",
        "frozen_r_compared": True, "frozen_reference_version": "0.0.0.9214",
        "oracle_routes": ["common_probability", "registered_m1"],
        "frozen_positive_cases": positives, "frozen_refusal_cases": negatives,
        "native_cases": len(suite.results), "identity_invariants": invariants,
        "native_results": suite.results,
        "independent_services": ["Python Fraction", "Python hashlib SHA-256", "independent canonical encoder/decoder",
                                 "independent graph closure/types/grants/topological check"],
        "confidence_scope": "typed closed-interval candidate; frozen registered procedure metadata is not transferred into native qualification",
        "scientific_identity_scope": "native schema; historical R identity digests are not compared",
        "rng_assignments": 0, "primitive_draws": 0, "scientific_units_executed": 0,
        "fits_executed": 0, "result_stores_created": 0,
    }
    args.output.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
    print(f"Checked-plan qualification PASS: {positives} frozen positives, {negatives} frozen refusals, "
          f"{len(suite.results)} native cases, {len(invariants)} identity/integrity invariants")


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--reference", type=Path, required=True)
    parser.add_argument("--executable", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    args.output.parent.mkdir(parents=True, exist_ok=True)
    try:
        run(args)
    except Exception as error:
        args.output.write_text(json.dumps({"schema": "SimLang-P6-M1-checked-verification-v1",
                                          "status": "FAIL", "error": str(error)}, indent=2) + "\n")
        raise


if __name__ == "__main__":
    main()
