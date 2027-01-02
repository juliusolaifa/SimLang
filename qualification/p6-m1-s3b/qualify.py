"""Independently check source-authorized native fit receipts and recovery."""
import argparse
import importlib.util
import json
import math
from pathlib import Path
import select
import signal
import subprocess

HERE = Path(__file__).resolve().parent
spec = importlib.util.spec_from_file_location("ordered_qualification", HERE.parent / "p6-m1-s3a/qualify.py")
rows = importlib.util.module_from_spec(spec)
spec.loader.exec_module(rows)
q = rows.q
STORE = "results/governed-regression"
LABEL = "governed-regression-qualification"


def close(value, expected):
    return abs(value - expected) <= 2e-8 * max(1.0, abs(expected))


def independent_fit(y, gaussian, full):
    half = len(y)//2
    left, right = map(math.fsum, (y[:half], y[half:]))
    if gaussian:
        if full:
            low, high = left/half, right/half
            point = [(low+high)/2, (high-low)/2]
        else:
            center = (left+right)/len(y)
            low = high = center
            point = [center, 0.0]
        sum_sq = math.fsum((value - (low if i < half else high))**2 for i,value in enumerate(y))
        se = math.sqrt(sum_sq / (len(y) * (len(y) - (2 if full else 1))))
    elif full:
        low, high = math.log(left/half), math.log(right/half)
        point = [(low+high)/2, (high-low)/2]
        se = math.sqrt((1/left+1/right)/4)
    else:
        point = [math.log((left+right)/len(y)), 0.0]
        se = math.sqrt(1/(left+right))
    return point, se


def verify(root, proc, n):
    q.require(proc.returncode == 0 and not proc.stderr, f"fit CLI failed: {proc.stderr!r}")
    store = root / STORE
    report_path, = store.glob("REPORT-*.json")
    q.require(proc.stdout == report_path.read_bytes() + b"\n", "report bytes differ from immutable artifact")
    report = rows.read(report_path)
    q.require(report["scientific_units_completed"] == 2, "failed to finish both scientific units")
    actual = []
    slope_by_scenario = {}
    cases = set()
    for unit in rows.read(store / "SCHEDULE.json")["units"]:
        prefix = unit["record_prefix"]
        generator = rows.read(store / (prefix + "CANDIDATE.json"))
        task = generator["invocation"]["descriptor"]["task"]
        model_code = int(task["generator_parameters"]["row_model"].split("/")[0])
        cases.add(model_code)
        y = [q.bits(word) for word in generator["outputs"][0]["descriptor"]["value_bits"]]
        q.require(len(y) == n, "wrong observed response length")
        raw_commits = {p.name: rows.envelope(p) for p in store.glob(prefix+"CONSUMER-*-COMMIT.json")}
        observed = {}
        method_inputs = {}
        fit_candidates = {}
        role_values = {}
        for path in sorted(store.glob(prefix+"CONSUMER-*-CANDIDATE.json")):
            envelope = rows.envelope(path)
            data = envelope["descriptor"]
            result = data["result"]
            q.require(result["status"] == "Available", "unexpected completed consumer failure")
            committed = raw_commits[path.name.replace("-CANDIDATE", "-COMMIT")]
            q.require(committed["descriptor"]["payload"]["identity"] == envelope["identity"] and
                      committed["descriptor"]["payload"]["sha256"] == q.sha(path.read_bytes()),
                      "fit/observation candidate lost its original commit payload")
            task = data["task"]
            value = result["value"]
            if task["kind"] == "observation":
                observed[task["name"]] = (committed["identity"], value["value_bits"])
            elif task["kind"] == "input":
                proof, = data["inputs"]
                if task["name"] in {"x", "y"}:
                    q.require(proof["descriptor"]["provenance"]["identity"] == observed[task["name"]][0],
                              "observed input lacks its exact committed producer")
                method_inputs[task["name"]] = committed["identity"]
            elif value["kind"] == "registered_regression_fit":
                q.require(len(data["inputs"]) == 3 and
                          {p["descriptor"]["provenance"]["identity"] for p in data["inputs"]}
                          == {method_inputs[name] for name in ("model", "x", "y")}, "fit data/model producer mismatch")
                fit_candidates[task["name"]] = value
            elif task["kind"] == "output":
                role_values[task["name"]] = value["bits"]
        q.require([q.bits(word) for word in observed["x"][1]] == [-1]*(n//2)+[1]*(n//2)
                  and [q.bits(word) for word in observed["y"][1]] == y, "scientific observation projection differs")
        q.require(set(fit_candidates) == {"full", "restricted"}, "exactly two explicit fit tasks required")
        for key, fit in fit_candidates.items():
            full = key == "full"
            gaussian = model_code == 1
            point, se = independent_fit(y, gaussian, full)
            q.require(fit["status"] == "Available" and fit["rows"] == n
                      and fit["model_rank"] == (2 if full else 1) and fit["residual_df"] == n-fit["model_rank"]
                      and fit["family"] == ("gaussian_identity" if gaussian else "poisson_log")
                      and fit["model"] == ("full" if full else "intercept_only"), "wrong fit type, rank or status")
            for i, (name, term) in enumerate(zip(["intercept","slope"], fit["coefficients"], strict=True)):
                estimated = full or i == 0
                q.require(term["coordinate"] == name and term["estimated"] is estimated,
                          "wrong scientific coefficient coordinate identity")
                q.require(close(q.bits(term["bits"]),point[i]), "independent coefficient comparison failed")
                q.require(role_values[f"{key}_{name}"] == term["bits"],
                          "declared estimate received another fit or coordinate")
                if estimated:
                    q.require(close(q.bits(term["se_bits"]),se), "independent statistical SE comparison failed")
                    se_name = f"{key}_{name}_se" if full else "restricted_intercept_se"
                    q.require(role_values[se_name] == term["se_bits"],
                              "declared SE received another fit or coordinate")
                else:
                    q.require(term["bits"] == "0000000000000000" and term["se_bits"] is None,
                              "structurally fixed slope became an estimated coordinate")
        slope_by_scenario[unit["scenario"]] = q.bits(role_values["full_slope"])
        actual.append((unit["generator_task"], generator["primitive_packet"]["descriptor"]["address_token"],
                       observed["x"][1], observed["y"][1], fit_candidates, role_values))
    q.require(cases == {1,2} and len(actual) == 2, "missing model family")
    for report_row in report["tables"][0]["rows"]:
        full, restricted = report_row["cells"]
        q.require(full["denominator"] == restricted["denominator"] == 1 and
                  full["status"] == restricted["status"] == "Available"
                  and close(q.bits(full["value"]["bits"]), slope_by_scenario[report_row["scenario"]]-.5)
                  and q.bits(restricted["value"]["bits"]) == -.5,
                  "wrong native scalar report value or denominator")
    rows.verify_chain(store)
    return actual, report["tables"]


def main():
    parser = argparse.ArgumentParser()
    for key in ["binary", "driver", "evidence"]:
        parser.add_argument("--"+key, required=True, type=Path)
    args = parser.parse_args()
    binary, driver, evidence = (item.resolve() for item in (args.binary,args.driver,args.evidence))
    evidence.mkdir()
    frozen = (HERE/"GovernedRegression.sl").read_text()
    originals = {}
    for n in [20,40]:
        source = evidence/f"fit-{n}.sl"
        source.write_text(frozen.replace("n : ℕ₊ = 20",f"n : ℕ₊ = {n}"))
        root = evidence/f"fit-{n}"
        proc = q.cli(binary,evidence,"run",str(source),"--root",str(root),"--occurrence",LABEL,name=f"fit-{n}")
        originals[n] = verify(root,proc,n)
    for key, old,new,code in [
        ("formula",'RFormula("y ~ x")','RFormula("y ~ x + z")',"FIT_MODEL_PROFILE"),
        ("swapped-observed","data(x, y)","data(y, x)","FIT_OBSERVATION_SCOPE"),
        ("wrong-model","model = context.model","model = context.n","FIT_OBSERVATION_SCOPE"),
        ("wrong-SE-fit",'standard_error_coordinate(full, "slope")',
            'standard_error_coordinate(restricted, "slope")',"FIT_SE_ASSOCIATION"),
        ("wrong-SE-axis",'standard_error_coordinate(full, "slope")',
            'standard_error_coordinate(full, "intercept")',"FIT_SE_ASSOCIATION"),
        ("unregistered-fit-confidence", '    output full_slope_se :',
            '    output unchecked : ConfidenceSet(FullSlope) = interval(coefficient_coordinate(full, "slope") - 1, '
            'coefficient_coordinate(full, "slope") + 1)\n    output full_slope_se :',
            "FIT_INFERENCE_PROFILE"),
    ]:
        q.require(old in frozen,"negative control does not change the fixture")
        source = evidence/f"refuse-{key}.sl"
        source.write_text(frozen.replace(old,new))
        root = evidence/f"refuse-{key}"
        proc = q.cli(binary,evidence,"run",str(source),"--root",str(root),"--occurrence",LABEL,name=f"refuse-{key}")
        q.refusal(proc,code,3)
        q.require(not root.exists(),"invalid model or custody entered an occurrence")
    original = evidence/"fit-20.sl"
    root = evidence/"recovered"
    root.mkdir(mode=0o700)
    with (evidence/"holder.stderr").open("wb") as errors:
        proc = subprocess.Popen([driver,original,root,LABEL,"producer"],stdout=subprocess.PIPE,stderr=errors,
                                env={"PATH":"/simlang-no-host-runtimes"})
        try:
            q.require(bool(select.select([proc.stdout],[],[],45)[0]),"no ready original fit frontier")
            line = proc.stdout.readline()
            q.require(bool(line),"original fit fixture stopped before the cut")
            (evidence/"holder.stdout").write_bytes(line)
            before = q.inventory(root)
            q.require(len(list((root/STORE).glob("UNIT-??????-COMMIT.json"))) == 1, "unexpected fit recovery cut")
        finally:
            if proc.poll() is None:
                proc.kill()
            proc.wait(timeout=10)
    (evidence/"holder.exit").write_text(f"{proc.returncode}\n")
    q.require(proc.returncode == -signal.SIGKILL and before == q.inventory(root),"retained fit frontier changed")
    run = ["run","--recover",str(original),"--root",str(root),"--occurrence",LABEL]
    recovered = q.cli(binary,evidence,*run,name="recovered")
    q.require(verify(root,recovered,20) == originals[20],"recovered fit or report differs scientifically")
    after = q.inventory(root)
    q.require(all(after[path] == identity for path,identity in before.items()),"retained fit bytes were replaced")
    completed = q.cli(binary,evidence,*run,name="completed")
    q.require(completed.returncode == 0 and completed.stdout == recovered.stdout,"fit report bytes changed")
    completed_inventory = q.inventory(root)
    q.require(len(set(completed_inventory)-set(after)) == 2
              and all(completed_inventory[path] == value for path,value in after.items()),
              "completed fit recovery published new scientific work")
    duplicate = q.cli(binary,evidence,*run,name="repeat")
    q.require(duplicate.returncode == 0 and duplicate.stdout == completed.stdout
              and q.inventory(root) == completed_inventory,"repeated complete fit recovery wrote evidence")
    result = dict(assertions=q.CHECKS, units=6, responses=160, primitive_words=240,
                  governed_fits=12, evaluation_contributions=12, retained_initial_fits=2,
                  completed_recovery_additional_fits=0)
    (evidence/"qualification.json").write_text(json.dumps(result,indent=2)+"\n")
    print(f"PASS S3B independent assertions: {q.CHECKS}; 12 governed fit tasks and actual SIGKILL recovery")


if __name__ == "__main__":
    main()
