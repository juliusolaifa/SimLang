"""Independent target and information checks using the exact frozen modules."""

import argparse
import hashlib
import itertools
import json
from pathlib import Path
import subprocess

FROZEN = "ee38b7f630baa7f152c7fde92af88762432a3879"
A3 = "qualification/a3-r1/A3_RegressionAndCountModel.siml"
A4 = "qualification/a4/A4_StatisticalInference.siml"
SOURCE_HASHES = {
    A3: "23b43775af5b72f029ba8fa7fd69968d8c20ad0321789dccad6a4b1651372443",
    A4: "3c9a739ed77a61c672107975e6fbed1d5a1ae8fe8d66b3498c016752b4ea573e",
}
parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("--binary", type=Path, required=True)
parser.add_argument("--evidence", type=Path, required=True)
args = parser.parse_args()
args.evidence.mkdir(parents=True, exist_ok=True)
checks = 0


def require(condition, statement):
    global checks
    checks += 1
    if not condition:
        print(f"FAIL {checks} {statement}", flush=True)
        raise AssertionError(statement)
    print(f"PASS {checks} {statement}")


def invoke(label, source, mode="--targets-only"):
    path = args.evidence / f"{label}.siml"
    path.write_bytes(source)
    command = [str(args.binary.resolve()), "check"]
    if mode:
        command.append(mode)
    result = subprocess.run(command + [str(path)], capture_output=True, check=False)
    (args.evidence / f"{label}.stdout").write_bytes(result.stdout)
    (args.evidence / f"{label}.stderr").write_bytes(result.stderr)
    return result


def accept(label, source):
    result = invoke(label, source)
    require(result.returncode == 0, f"{label} native check {result.stderr.decode()}")
    return json.loads(result.stdout)


def refuse(label, source, code, mode="--targets-only"):
    result = invoke(label, source, mode)
    require(result.returncode in (3, 4), f"{label} refused before dispatch")
    detail = json.loads(result.stderr)
    require(detail["code"] == code, f"{label} {code} {detail}")


sources = {}
all_targets = set()
for name, path in [("A3", A3), ("A4", A4)]:
    source = subprocess.check_output(["git", "show", f"{FROZEN}:{path}"])
    sources[name] = source
    require(source == Path(path).read_bytes(), f"{name} frozen source bytes")
    require(hashlib.sha256(source).hexdigest() == SOURCE_HASHES[path], f"{name} frozen SHA-256")
    envelope = accept(name, source)
    require(envelope["source_sha256"] == SOURCE_HASHES[path], f"{name} native source identity")
    require(envelope["inspection_only"] and not envelope["dispatch_authorized"]
            and not envelope["scientific_admission"], f"{name} inspection has no admission")
    study = envelope["descriptor"]
    nodes = {node["id"]: node for node in study["graph"]["nodes"]}
    # The first declared factor varies fastest in both retained R rosters.
    roster = [(n, model, slope) for slope, model, n in
              itertools.product(("0/1", "1/2"), ("1/1", "2/1"), ("20/1", "40/1"))]
    require(len(study["scenarios"]) == 8, f"{name} retains all eight design rows")
    require(study["graph"]["replicate_index_last"] == "4", f"{name} retains four replications")
    for index, (scenario, (n, model, slope)) in enumerate(zip(study["scenarios"], roster), 1):
        label = f"{name} row {index}"
        factors = {factor["name"]: factor for factor in scenario["factors"]}
        require([factors[key]["value"] for key in ("n", "model", "beta0", "beta1")]
                == [n, model, "1/2", slope], f"{label} ordered design")
        targets = {target["name"]: target for target in scenario["targets"]}
        require(set(targets) == ({"coefficients"} if name == "A3"
                else {"coefficients", "slope", "null_slope"}), f"{label} complete targets")
        coefficients = targets["coefficients"]
        require(coefficients["type"] == {"kind": "array", "domain": "Real", "shape": [2]},
                f"{label} coefficient carrier")
        require(coefficients["definition_value"] == ["1/2", slope], f"{label} exact reference")
        contract = coefficients["statistical_contract"]
        family, link = ("Gaussian", "identity") if model == "1/1" else ("Poisson", "log")
        require(contract["role"] == "regression_coefficients"
                and (contract["family"], contract["link"]) == (family, link), f"{label} family and link")
        require(contract["generator"] == scenario["generator"]["producer"], f"{label} generator identity")
        require(contract["coordinates"] == [{"coordinate": "intercept", "factor": "beta0"},
                                          {"coordinate": "slope", "factor": "beta1"}],
                f"{label} coefficient order")
        if name == "A4":
            hypo = targets["null_slope"]
            require(targets["slope"]["definition_value"] == slope, f"{label} scalar parameter")
            require(hypo["type"] == {"kind": "scalar", "domain": "Hypothesis", "shape": []},
                    f"{label} nominal hypothesis carrier")
            require(hypo["definition_value"] is (slope == "0/1")
                    and hypo["statistical_contract"]["null_value"] == "0/1", f"{label} exact null semantics")
            require(hypo["statistical_contract"]["parameter_target"] == targets["slope"]["identity"],
                    f"{label} null binds actual slope parameter")
        for target in targets.values():
            target_id = target["identity"]
            require(target_id not in all_targets and scenario["identity"] in target_id,
                    f"{label} unique scoped {target['name']}")
            require(not target["truth_realized"], f"{label} static target only")
            all_targets.add(target_id)
        for method in scenario["methods"]:
            require(not method["outputs_checked"], f"{label} no method output checked")
            require(len(method["output_roles"]) == (2 if name == "A3" else 10),
                    f"{label} every declared output has a role")
            for role in method["output_roles"]:
                target_name = {"Estimate": "coefficients", "StandardError": "coefficients",
                               "ConfidenceSet": "slope", "PValue": "null_slope",
                               "TestDecision": "null_slope"}[role["role"]]
                require(role["target"] == targets[target_name]["identity"] and not role["expression_checked"],
                        f"{label} {role['port']} has the exact declared role and nominal target")
            require([(i["source"]["form"], i["source"]["name"]) for i in method["inputs"]]
                    == [("context", "n"), ("context", "model"), ("observed", "x"), ("observed", "y")],
                    f"{label} received authorized inputs only")
            for binding in method["targets"]:
                target = targets[binding["name"]]
                require(binding["identity"] == target["identity"]
                        and binding["carrier"] == target["type"]
                        and binding["use"] == "descriptive_only"
                        and "definition_value" not in binding, f"{label} method target is identity-only")
                matching = [node for node in nodes.values()
                            if node["operation"] == "bind_target_identity"
                            and method["owner"] in node["id"]
                            and node["outputs"][0]["type"]["target"] == binding["identity"]]
                require(len(matching) == 1, f"{label} target has one scoped graph binding")
                edge, = matching[0]["inputs"]
                require(edge["required_grant"] == "reference"
                        and nodes[edge["producer"]]["operation"] == "target_definition"
                        and edge["type"]["target"] == binding["identity"],
                        f"{label} graph grant binds exact target definition")
    require(all(not scenario["evaluations"] for scenario in study["scenarios"]),
            f"{name} target inspection creates no evaluation tasks")

a3, a4 = sources["A3"], sources["A4"]
refuse("dimension", a3.replace("ℝ(2)".encode(), "ℝ(3)".encode()), "TARGET_PROFILE")
refuse("reversed", a3.replace(b"vector([beta0, beta1])", b"vector([beta1, beta0])"), "TARGET_COORDINATES")
refuse("coordinate-alias", a3.replace(b"vector([beta0, beta1])", b"vector([beta0, beta0])"), "TARGET_COORDINATES")
refuse("unsupported-constructor", a3.replace(b"vector([beta0, beta1])", b"matrix([beta0, beta1])"),
       "TARGET_COORDINATES")
refuse("model-literal", a3.replace(b"model = context.model", b"model = 1"), "TARGET_MODEL_BINDING")
refuse("wrong-carrier", a4.replace(b"coefficients = targets.coefficients", b"coefficients = targets.slope"),
       "TARGET_CARRIER")
refuse("wrong-output-role", a4.replace(b"PValue(null_slope)", b"PValue(slope)"), "OUTPUT_TARGET_ROLE")
refuse("wrong-coefficient-projection", a3.replace(b"coefficients(fit)", b'coefficient_coordinate(fit, "slope")'),
       "ESTIMATE_CARRIER", None)
refuse("private-value", a3.replace(b"x = observed.x", b"x = context.beta0"), "PRIVATE_CONTEXT")
refuse("wrong-observation", a3.replace(b"x = observed.x", b"x = observed.y"), "TARGET_MODEL_BINDING")
refuse("protected-target-value", a4.replace(b"alpha = 0.05", b"alpha = null_slope"), "TARGET_VALUE")
refuse("other-null", a4.replace(b"beta1 == 0", b"beta1 == 1"), "HYPOTHESIS_PROFILE")
refuse("wrong-null-coordinate", a4.replace(b"beta1 == 0", b"beta0 == 0"), "HYPOTHESIS_PROFILE")
refuse("wrong-slope-reference", a4.replace("slope : ℝ = beta1".encode(), "slope : ℝ = beta0".encode()),
       "HYPOTHESIS_TARGET")

revised = accept("revised-source", a3 + b"\n# Different source revision\n")
first = json.loads((args.evidence / "A3.stdout").read_bytes())
require(revised["source_sha256"] != first["source_sha256"]
        and revised["descriptor"]["scenarios"][0]["targets"][0]["identity"]
        != first["descriptor"]["scenarios"][0]["targets"][0]["identity"],
        "equal values under changed bytes retain distinct structured identities")
print(f"S3D1 PASS {checks} assertions. Scientific units, fits, and RNG transitions: zero.")
