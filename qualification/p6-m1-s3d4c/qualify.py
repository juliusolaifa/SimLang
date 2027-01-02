"""Independent retained-fit and zero-slope inference checks."""
import argparse
import importlib.util
import json
import math
from decimal import Decimal, localcontext
from pathlib import Path
import subprocess

HERE = Path(__file__).resolve().parent
spec = importlib.util.spec_from_file_location("governed_fits", HERE.parent / "p6-m1-s3b/qualify.py")
fits = importlib.util.module_from_spec(spec)
spec.loader.exec_module(fits)
q, rows = fits.q, fits.rows

ORIGINAL = HERE.parent / "a4/A4_StatisticalInference.siml"
STORE = "results/a4-statistical-inference"
LABEL = "bounded-native-a4-inference"


def student(z, df):
    # u=t/sqrt(t*t+df) turns the density into a polynomial in u
    # for each registered even residual degree of freedom.
    k = df // 2 - 1
    with localcontext() as ctx:
        ctx.prec = 65
        arguments = [Decimal((-1)**j * math.comb(k, j)) / Decimal(2*j+1)
                     for j in range(k + 1)]
        magnitude = Decimal(abs(z))
        u = magnitude / (magnitude*magnitude + df).sqrt()
        central = sum(value*u**(2*j+1) for j, value in enumerate(arguments))
        return float(1 - central/sum(arguments))


def quantile(df):
    lo, hi = 0., 5.
    for _ in range(70):
        mid = (lo + hi) / 2
        if student(mid, df) > 0.05:
            lo = mid
        else:
            hi = mid
    return (lo + hi) / 2


def comparable(actual, expected, explanation):
    q.require(math.isclose(actual, expected, rel_tol=2e-8, abs_tol=2e-11),
              f"{explanation}: expected {expected:.15g}, got {actual:.15g}")


def verify(store):
    words = fit_count = 0
    units = rows.read(store / "SCHEDULE.json")["units"]
    q.require(len(units) == 4, "expected four bounded scientific units")
    for unit in units:
        prefix = unit["record_prefix"]
        generated = rows.read(store / (prefix + "CANDIDATE.json"))
        generator = generated["invocation"]["descriptor"]["task"]
        gauss = generator["generator_parameters"]["row_model"] == "1/1"
        y = [q.bits(word) for word in generated["outputs"][0]["descriptor"]["value_bits"]]
        n = len(y)
        q.require(n in {20, 40}, "registered observed rows")
        words += generated["primitive_packet"]["descriptor"]["steps"]
        point, se = fits.independent_fit(y, gauss, True)
        z = point[1] / se
        normal = math.erfc(abs(z) / math.sqrt(2))
        outcomes = {
            "wald_probability": normal, "wald_decision": normal < .05,
            "wald_interval": [point[1] - 1.959963984540054 * se, point[1] + 1.959963984540054 * se],
        }
        if gauss:
            prob = student(z, n - 2)
            critical = quantile(n - 2)
            outcomes |= {"student_probability": prob, "student_decision": prob < .05,
                         "student_interval": [point[1] - critical * se, point[1] + critical * se]}
        else:
            left, right = sum(y[:n//2]), sum(y[n//2:])
            t = (left + right) / 2
            lr = 2 * (left * math.log(left/t) + right * math.log(right/t))
            prob = math.erfc(math.sqrt(lr/2))
            outcomes |= {"lr_probability": prob, "lr_decision": lr > 3.841458820694124}
        fit_ids = {}
        fit_operands = {}
        actual = {}
        for path in sorted(store.glob(prefix + "CONSUMER-*-CANDIDATE.json")):
            candidate = rows.envelope(path)
            result = candidate["descriptor"]
            task, value = result["task"], result["result"]
            commit = rows.envelope(path.with_name(path.name.replace("-CANDIDATE", "-COMMIT")))
            q.require(commit["descriptor"]["payload"]["sha256"] == q.sha(path.read_bytes()),
                      "candidate authenticated at original immutable cut")
            if value["status"] == "Available" and value["value"]["kind"] == "registered_regression_fit":
                fit_ids[task["name"]] = commit["identity"]
                fit_operands[task["name"]] = {
                    witness["descriptor"]["edge"]["name"]: witness["descriptor"]["provenance"]["identity"]
                    for witness in result["inputs"]
                }
                fit_count += 1
            if task["kind"] == "output":
                actual[task["name"]] = result
        q.require(set(fit_ids) == ({"full"} if gauss else {"full", "restricted"}),
                  "must realize only applicable distinct fit producers")
        if not gauss:
            q.require(fit_operands["full"] == fit_operands["restricted"]
                      and set(fit_operands["full"]) == {"model", "x", "y"},
                      "Poisson fits must use the same authenticated model and observed inputs")
            decision_inputs = {
                witness["descriptor"]["edge"]["name"]: witness["descriptor"]["provenance"]["identity"]
                for witness in actual["lr_decision"]["inputs"]
            }
            q.require(decision_inputs["full"] == fit_ids["full"]
                      and decision_inputs["restricted"] == fit_ids["restricted"]
                      and decision_inputs["y"] == fit_operands["full"]["y"],
                      "certified decision did not consume the two original fit commitments and their observed response")
        q.require(set(actual) == {"point", "model_se"} | set(outcomes),
                  "inactive inference outputs may not enter the event ledger")
        for name, expected in outcomes.items():
            item = actual[name]
            result = item["result"]
            q.require(result["status"] == "Available", f"{name} is unexpectedly unavailable")
            value = result["value"]
            if type(expected) is bool:
                q.require(value["kind"] == "boolean" and value["value"] is expected, name)
            elif type(expected) is list:
                for key, bound in zip(("lower_bits", "upper_bits"), expected, strict=True):
                    comparable(q.bits(value[key]), bound, name)
            else:
                comparable(q.bits(value["bits"]), expected, name)
            target_id = item["task"]["declaration"]["target"]
            q.require(("null_slope" if not name.endswith("_interval") else "slope") in target_id, "role target")
    q.require(fit_count == 6 and words == 180, "wrong budget for four bounded fits/row-law occurrences")
    rows.verify_chain(store)


def main():
    args = argparse.ArgumentParser(description=__doc__)
    for name in ("binary", "driver", "evidence"):
        args.add_argument("--" + name, type=Path, required=True)
    opts = args.parse_args()
    binary, driver, evidence = (p.resolve() for p in (opts.binary, opts.driver, opts.evidence))
    evidence.mkdir()
    original = ORIGINAL.read_text()
    frozen = q.cli(binary, evidence, "check", str(ORIGINAL.resolve()), name="original-a4")
    q.refusal(frozen, "EVALUATION_ARGUMENT", 3)
    start = original.index("    evaluate {")
    stop = original.index("    replication {", start)
    fixture = (original[:start] + "    evaluate { WaldCoverage = coverage(Inference.wald_interval, uncertainty = none) }\n"
               + original[stop:])
    fixture = fixture.replace("beta1 : ℝ = [0, 0.5]", "beta1 : ℝ = 0.5").replace("replicates = 4", "replicates = 1")
    report = fixture.index("    table(")
    fixture = fixture[:report] + "    table(WaldCoverage)\n}\n"
    source = evidence / "bounded-a4-inference.sl"
    source.write_text(fixture)
    for label, before, after, code in [
        ("mismatched-lr", "likelihood_ratio_statistic(full, restricted)", "likelihood_ratio_statistic(full, full)", "FIT_LIKELIHOOD_ASSOCIATION"),
        ("unmatched-slope-se", 'standard_error_coordinate(full, "slope")', 'standard_error_coordinate(full, "intercept")', "FIT_INFERENCE_PROFILE"),
        ("wrong-residual-df", "StudentT(df), -abs(z)", "StudentT(n), -abs(z)", "FIT_INFERENCE_PROFILE"),
        ("wrong-threshold", "alpha = 0.05", "alpha = 0.10", "FIT_INFERENCE_PROFILE"),
        ("wrong-target", "PValue(null_slope)", "PValue(slope)", "OUTPUT_TARGET_ROLE"),
        ("wrong-guard", "if(model == 2, p_lr < alpha", "if(model == 1, p_lr < alpha", "FIT_INFERENCE_PROFILE"),
    ]:
        q.require(before in fixture, f"fixture lacks {label}")
        negative = evidence / f"{label}.sl"
        negative.write_text(fixture.replace(before, after, 1))
        q.refusal(q.cli(binary, evidence, "check", str(negative), name=label), code, 3)
    root = evidence / "native"
    admission = subprocess.run([driver, source, root, LABEL, "admission"], capture_output=True,
                               check=False, timeout=30)
    (evidence / "resource-admission.stdout").write_bytes(admission.stdout)
    (evidence / "resource-admission.stderr").write_bytes(admission.stderr)
    q.require(admission.returncode == 0 and not root.exists(),
              f"bounded inference reservation failed: {admission.stderr!r}")
    result = subprocess.run([
        "/usr/bin/time", "-v", "-o", evidence / "native.time",
        binary, "run", "--fresh", source, "--root", root, "--occurrence", LABEL,
    ], capture_output=True, check=False, timeout=90, env={"PATH": "/simlang-no-host-runtimes"})
    (evidence / "native.stdout").write_bytes(result.stdout)
    (evidence / "native.stderr").write_bytes(result.stderr)
    q.require(result.returncode == 0 and not result.stderr, f"bounded native result refused: {result.stderr!r}")
    verify(root / STORE)
    print(f"S3D4C PASS {q.CHECKS} independent assertions. Four bounded units, six fits, 180 primitive words.")


if __name__ == "__main__":
    main()
