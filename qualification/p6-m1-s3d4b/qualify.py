"""Verify the frozen A3 metric contract with a bounded native pilot."""
import argparse
import importlib.util
import json
import math
from pathlib import Path
import subprocess

HERE = Path(__file__).resolve().parent
SPEC = importlib.util.spec_from_file_location("governed_fits", HERE.parent / "p6-m1-s3b/qualify.py")
fits = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(fits)
q, rows = fits.q, fits.rows
ORIGINAL = HERE.parent / "a3-r1/A3_RegressionAndCountModel.siml"
STORE = "results/a3-regression-and-count"
LABEL = "bounded-structured-a3-evidence"


def close(actual, expected, label):
    q.require(math.isclose(actual, expected, rel_tol=2e-8, abs_tol=2e-10),
              f"{label}: {actual} differs from {expected}")


def components(value):
    if value["kind"] == "scalar":
        return [q.bits(value["bits"])]
    if value["kind"] == "ordered_regression_vector":
        q.require(value["coordinates"] == ["intercept", "slope"], "wrong bias coordinate ordering")
        return [q.bits(word) for word in value["value_bits"]]
    q.require(value["kind"] == "ordered_regression_symmetric_matrix"
              and value["coordinates"] == ["intercept", "slope"], "wrong MSE carrier")
    entries = [[q.bits(word) for word in row] for row in value["value_bits"]]
    q.require(entries[0][1] == entries[1][0], "MSE entries are not symmetric")
    return [entries[0][0], entries[0][1], entries[1][1]]


def moment(rows):
    return [math.fsum(axis) / len(axis) for axis in zip(*rows, strict=True)]


def uncertainty(rows):
    return [math.sqrt(math.fsum((value - centre)**2 for value in axis) / ((len(axis)-1)*len(axis)))
            for axis, centre in zip(zip(*rows, strict=True), moment(rows), strict=True)]


def oracle(errors):
    values, ses = {}, {}
    for model, population in errors.items():
        values[model + "Bias"] = moment(population)
        ses[model + "BiasMCSE"] = uncertainty(population)
        squares = [(a*a, a*b, b*b) for a,b in population]
        values[model + "MSE"] = moment(squares)
        ses[model + "MSEMCSE"] = uncertainty(squares)
        risk_rows = [(a+c,) for a,_,c in squares]
        root = math.sqrt(moment(risk_rows)[0])
        values[model + "RMSE"] = [root]
        ses[model + "RMSEMCSE"] = [uncertainty(risk_rows)[0] / (2 * root)]
        values[model + "Failure"] = [0.0]
    pairs = [(a[0]-b[0],a[1]-b[1]) for a,b in zip(errors["Full"], errors["Restricted"], strict=True)]
    values["BiasDifference"] = moment(pairs)
    ses["BiasDifferenceMCSE"] = uncertainty(pairs)
    return values | ses


def verify(root, result):
    q.require(result.returncode == 0 and not result.stderr, f"native structured pilot refused: {result.stderr!r}")
    store = root / STORE
    report, = store.glob("REPORT-*.json")
    q.require(report.read_bytes() + b"\n" == result.stdout, "report does not match the immutable native record")
    desc = rows.read(report)
    q.require(desc["scientific_units_completed"] == 4, "not all pilot units closed")
    cohorts = {}
    fits_found = 0
    for unit in rows.read(store / "SCHEDULE.json")["units"]:
        prefix = unit["record_prefix"]
        receipt = rows.read(store / f"{prefix}CANDIDATE.json")
        model = receipt["invocation"]["descriptor"]["task"]["generator_parameters"]["row_model"]
        y = [q.bits(word) for word in receipt["outputs"][0]["descriptor"]["value_bits"]]
        gauss = model == "1/1"
        cohort = cohorts.setdefault(unit["scenario"], (gauss, {"Full": [], "Restricted": []}))
        estimators = {}
        for path in store.glob(prefix + "CONSUMER-*-CANDIDATE.json"):
            datum = rows.read(path)
            if datum["task"]["kind"] == "output" and datum["task"]["name"] == "point":
                owner = datum["task"]["method_owner"]
                method = "Restricted" if owner.endswith("Restricted") else "Full"
                q.require(method not in estimators, "one estimator appears twice")
                actual = [q.bits(word) for word in datum["result"]["value"]["value_bits"]]
                expected, _ = fits.independent_fit(y, gauss, method == "Full")
                for position, (a,b) in enumerate(zip(actual, expected, strict=True)):
                    close(a,b,f"{method} estimate {position}")
                estimators[method] = [a - .5 for a in actual]
        q.require(set(estimators) == {"Full", "Restricted"}, "missing original projection")
        for method, error in estimators.items():
            cohort[1][method].append(error)
            fits_found += 1
    q.require(fits_found == 8 and len(list(store.glob("EVALUATION-*-COMMIT.json"))) == 8,
              "shared original output evidence count differs")
    for row in desc["tables"][0]["rows"]:
        gauss, errors = cohorts[row["scenario"]]
        expected = oracle(errors) if gauss else {"FullFailure": [0.0], "RestrictedFailure": [0.0]}
        q.require(len(row["cells"]) == 16, "the frozen report requests were not all preserved")
        for cell in row["cells"]:
            name = cell["evaluation_name"]
            if name not in expected:
                q.require(cell["status"] == "Withheld" and cell["value"] is None
                          and cell["denominator"] is None
                          and cell["reason"] in {"unconditional_finite_estimator_not_defined",
                                                 "no_registered_structured_uncertainty_model"},
                          f"undefined Poisson performance admitted: {name}")
                continue
            q.require(cell["status"] == "Available" and cell["denominator"] == 2,
                      f"wrong cohort disposition for {name}")
            for a,b in zip(components(cell["value"]),expected[name],strict=True):
                close(a,b,name)
            q.require(cell["target"] and all(link["commit_identity"]
                      for group in cell["contribution_commits"] for link in group), "missing original custody")
    rows.verify_chain(store)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("binary", "driver", "evidence"):
        parser.add_argument("--" + name, type=Path, required=True)
    args = parser.parse_args()
    binary, driver, evidence = (p.resolve() for p in (args.binary, args.driver, args.evidence))
    evidence.mkdir()
    original = ORIGINAL.read_text()
    planned = q.cli(binary, evidence, "plan", str(ORIGINAL.resolve()), name="frozen-a3")
    q.require(planned.returncode == 0, f"unchanged original A3 did not pass checking: {planned.stderr!r}")
    roster = json.loads(planned.stdout)
    q.require(roster["counts"]["units"] == 32 and roster["counts"]["primitive_word_obligations"] == "1440",
              "frozen scientific roster changed")
    original_admission = subprocess.run(
        [driver, ORIGINAL.resolve(), evidence / "held-original", LABEL, "admission"],
        capture_output=True, check=False, timeout=30,
    )
    (evidence / "frozen-a3-resource.stdout").write_bytes(original_admission.stdout)
    (evidence / "frozen-a3-resource.stderr").write_bytes(original_admission.stderr)
    q.require(original_admission.returncode == 0, f"frozen roster preflight refused: {original_admission.stderr!r}")
    q.require(not (evidence / "held-original").exists(), "resource preflight dispatched original science")
    fixture = original.replace("n : ℕ₊ = [20, 40]", "n : ℕ₊ = 20").replace(
        "beta1 : ℝ = [0, 0.5]", "beta1 : ℝ = 0.5"
    ).replace("replicates = 4", "replicates = 2")
    source = evidence / "bounded-a3-pilot.sl"
    source.write_text(fixture)
    for label, old, new, code, exit_code in [
        ("pair-op", "paired_difference(FullBias, RestrictedBias)", "paired_difference(FullMSE, RestrictedBias)", "EVALUATION_PAIRED_COHORT", 3),
        ("pair-identity", "paired_difference(FullBias, RestrictedBias)", "paired_difference(FullBias, FullBias)", "EVALUATION_PAIRED_COHORT", 3),
        ("unknown-mcse", "mcse(FullBias)", "mcse(FullFailure)", "UNCERTAINTY_PROFILE", 4),
    ]:
        q.require(old in fixture, "negative control requires a changed source")
        changed = evidence / f"{label}.sl"
        changed.write_text(fixture.replace(old, new, 1))
        q.refusal(q.cli(binary, evidence, "check", str(changed), name=label), code, exit_code)
    root = evidence / "fresh-pilot"
    result = q.cli(binary, evidence, "run", "--fresh", str(source), "--root", str(root),
                   "--occurrence", LABEL, name="pilot")
    verify(root, result)
    print(f"S3D4B PASS {q.CHECKS} independent assertions; four bounded native units; eight fits; no frozen A3 units dispatched")


if __name__ == "__main__":
    main()
