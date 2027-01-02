"""Verify registered source slope confidence and complete cohort custody."""
import argparse
import importlib.util
import json
from pathlib import Path
import select
import signal
import subprocess

HERE = Path(__file__).resolve().parent
spec = importlib.util.spec_from_file_location("governed_fit_reference", HERE.parent / "p6-m1-s3b/qualify.py")
fits = importlib.util.module_from_spec(spec)
spec.loader.exec_module(fits)
rows = fits.rows
q = fits.q
STORE = "results/fitted-slope-intervals"
LABEL = "fitted-slope-qualification"
STUDENT = {20: 2.10092204024104, 40: 2.024394163911972}


def verify(root, output, gaussian):
    q.require(output.returncode == 0 and not output.stderr, f"native interval CLI failed: {output.stderr!r}")
    store = root / STORE
    path, = store.glob("REPORT-*.json")
    q.require(path.read_bytes()+b"\n" == output.stdout, "published report differs from original bytes")
    report = rows.read(path)
    q.require(report["scientific_units_completed"] == 2, "incomplete registered interval roster")
    cells = {}
    retained = []
    for unit in rows.read(store/"SCHEDULE.json")["units"]:
        prefix = unit["record_prefix"]
        generator = rows.read(store / f"{prefix}CANDIDATE.json")
        observations = generator["outputs"][0]["descriptor"]["value_bits"]
        y = [q.bits(bits) for bits in observations]
        n = len(y)
        point, se = fits.independent_fit(y,gaussian,True)
        values = {}
        admitted_fit = None
        fit_count = 0
        for candidate_path in sorted(store.glob(prefix+"CONSUMER-*-CANDIDATE.json")):
            envelope = rows.envelope(candidate_path)
            candidate = envelope["descriptor"]
            task = candidate["task"]
            value = candidate["result"]["value"]
            q.require(candidate["result"]["status"] == "Available", "unexpected fitted procedure outcome")
            if value["kind"] == "registered_regression_fit":
                fit_count += 1
                admitted_fit = rows.envelope(candidate_path.with_name(candidate_path.name.replace("-CANDIDATE","-COMMIT")))
                q.require(admitted_fit["descriptor"]["payload"]["identity"] == envelope["identity"] and
                          value["residual_df"] == n-2, "wrong committed fit or residual rank")
            if task["kind"] != "output":
                continue
            name = task["name"]
            q.require(name in (["student","wald"] if gaussian else ["wald"]) and value["closed"],
                      "interval applicability or carrier was changed")
            declaration = task["declaration"]
            q.require(declaration["nominal_level"] == "19/20" and
                      declaration["expression"]["tag"] == "registered_fit_interval" and
                      declaration["expression"]["procedure"] == name,
                      "confidence evidence lacks the registered source and level")
            fit_inputs = [i["descriptor"] for i in candidate["inputs"] if i["descriptor"]["edge"]["name"] == "fitted"]
            proof, = fit_inputs
            q.require(admitted_fit is not None and proof["provenance"]["identity"] == admitted_fit["identity"],
                      "confidence set does not bind its exact fit receipt")
            reference = STUDENT[n] if name == "student" else 1.959963984540054
            endpoints = [q.bits(value["lower_bits"]),q.bits(value["upper_bits"])]
            expected = [point[1]-reference*se,point[1]+reference*se]
            q.require(all(abs(a-b) <= 5e-8 * max(1,abs(b)) for a,b in zip(endpoints,expected,strict=True)),
                      "interval endpoints disagree with independent grouped fit and quantile")
            q.require((endpoints[0] <= .5 <= endpoints[1]) == (expected[0] <= .5 <= expected[1]),
                      "inclusive coverage differs independently")
            values[name] = value
        q.require(fit_count == 1 and len(values) == (2 if gaussian else 1),
                  "interval procedures refitted or omitted a registered fit")
        cells[unit["scenario"]] = {name: q.bits(value["lower_bits"]) <= .5 <= q.bits(value["upper_bits"])
                                  for name,value in values.items()}
        retained.append((unit["generator_task"],observations,values))
    for row in report["tables"][0]["rows"]:
        for cell in row["cells"]:
            name = "wald" if cell["evaluation_name"] == "WaldCoverage" else "student"
            q.require(cell["status"] == "Available" and cell["denominator"] == 1 and
                      q.bits(cell["value"]["bits"]) == int(cells[row["scenario"]][name]),
                      "wrong confidence report cohort or coverage membership")
    rows.verify_chain(store)
    return retained, report["tables"]


def main():
    p = argparse.ArgumentParser()
    for term in ("binary","driver","evidence"):
        p.add_argument("--"+term,type=Path,required=True)
    args = p.parse_args()
    binary,driver,evidence = (item.resolve() for item in (args.binary,args.driver,args.evidence))
    evidence.mkdir()
    original = (HERE/"FittedSlopeIntervals.sl").read_text()
    begin,end = original.split("    # STUDENT_START\n")
    _,end = end.split("    # STUDENT_END\n")
    poisson = (begin+end).replace("model : ℕ₊ = 1","model : ℕ₊ = 2")
    poisson = poisson.replace("        StudentCoverage = coverage(Native.student, uncertainty = none)\n","")
    poisson = poisson.replace("WaldCoverage, StudentCoverage", "WaldCoverage")
    parity = {}
    for name,text in [("gaussian",original),("poisson",poisson)]:
        source = evidence/(name+".sl")
        source.write_text(text)
        result = q.cli(binary,evidence,"run",str(source),"--root",str(evidence/name),"--occurrence",LABEL,name=name)
        parity[name] = verify(evidence/name,result,name=="gaussian")
    controls = {
        "target": original.replace("theta : ℝ = beta1","theta : ℝ = beta0"),
        "level": original.replace("0.975","0.95"),
        "student-poisson": original.replace("model : ℕ₊ = 1","model : ℕ₊ = 2"),
        "wrong-axis": original.replace('standard_error_coordinate(fitted, "slope")',
                                       'standard_error_coordinate(fitted, "intercept")'),
        "equal-rank-foreign-fit": original.replace("    output wald",
          '    other = stats::regression(RFormula("y ~ x"), data = data(x, y), model = model)\n    output wald'
          ).replace("residual_degrees_of_freedom(fitted)", "residual_degrees_of_freedom(other)"),
    }
    for name,text in controls.items():
        q.require(text != original, "confidence negative control did not change its source")
        source = evidence/(name+".sl")
        source.write_text(text)
        root = evidence/name
        proc = q.cli(binary,evidence,"run",str(source),"--root",str(root),"--occurrence",LABEL,name=name)
        q.refusal(proc,"FIT_INFERENCE_PROFILE",3)
        q.require(not root.exists(),"unregistered inference started a scientific occurrence")
    source = evidence/"gaussian.sl"
    root = evidence/"recovered"
    root.mkdir(mode=0o700)
    with (evidence/"holder.stderr").open("wb") as error:
        child = subprocess.Popen([driver,source,root,LABEL,"producer"],stdout=subprocess.PIPE,stderr=error,
                                 env={"PATH":"/simlang-no-host-runtimes"})
        try:
            q.require(bool(select.select([child.stdout],[],[],45)[0]),"no durable fitted confidence cut")
            ready = child.stdout.readline()
            q.require(bool(ready),"failed to reach durable fitted confidence cut")
            (evidence/"holder.stdout").write_bytes(ready)
            before = q.inventory(root)
        finally:
            if child.poll() is None:
                child.kill()
            child.wait(timeout=10)
    (evidence/"holder.exit").write_text(f"{child.returncode}\n")
    q.require(child.returncode == -signal.SIGKILL and q.inventory(root) == before,
              "process loss did not preserve original fitted confidence evidence")
    run = ["run","--recover",str(source),"--root",str(root),"--occurrence",LABEL]
    recovered = q.cli(binary,evidence,*run,name="recovered")
    q.require(verify(root,recovered,True) == parity["gaussian"], "fitted interval recovery differs scientifically")
    after = q.inventory(root)
    q.require(all(after[name] == identity for name,identity in before.items()),"original fit or interval was rewritten")
    report = q.cli(binary,evidence,*run,name="complete")
    q.require(report.returncode == 0 and report.stdout == recovered.stdout, "completed report lost its original identity")
    complete = q.inventory(root)
    q.require(len(set(complete)-set(after)) == 2 and all(complete[name] == value for name,value in after.items()),
              "completed interval recovery appended scientific records")
    repeat = q.cli(binary,evidence,*run,name="repeat")
    q.require(repeat.returncode == 0 and repeat.stdout == recovered.stdout
              and q.inventory(root) == complete, "repeated recovery changed completed confidence evidence")
    result = dict(assertions=q.CHECKS, units=6, responses=180, primitive_words=300,
                  governed_fits=6, coverage_contributions=10)
    (evidence/"qualification.json").write_text(json.dumps(result,indent=2)+"\n")
    print(f"PASS S3C fitted confidence assertions: {q.CHECKS}; 10 native coverage contributions")


if __name__ == "__main__":
    main()
