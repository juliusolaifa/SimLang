"""Independently verify all original A4 report requests with bounded custody."""
import argparse
from collections import defaultdict
import importlib.util
import json
import math
from pathlib import Path
import select
import signal
import statistics
import subprocess
import sys
import time

HERE = Path(__file__).resolve().parent
spec = importlib.util.spec_from_file_location("source_inference", HERE.parent / "p6-m1-s3d4c/qualify.py")
inference = importlib.util.module_from_spec(spec)
spec.loader.exec_module(inference)
q, fits, rows = inference.q, inference.fits, inference.rows
ORIGINAL, STORE = inference.ORIGINAL, inference.STORE
LABEL = "bounded-a4-inferential-report"
POINTS = {
    "WaldCoverage": ("wald", "coverage"), "StudentCoverage": ("student", "coverage"),
    "WaldLength": ("wald", "length"), "StudentLength": ("student", "length"),
    "WaldReject": ("wald", "reject"), "StudentReject": ("student", "reject"), "LRReject": ("lr", "reject"),
    "WaldSize": ("wald", "size"), "StudentSize": ("student", "size"), "LRSize": ("lr", "size"),
    "WaldPower": ("wald", "power"), "StudentPower": ("student", "power"), "LRPower": ("lr", "power"),
    "WaldFailure": ("wald", "failure"), "StudentFailure": ("student", "failure"), "LRFailure": ("lr", "failure"),
    "WaldIntervalFailure": ("wald", "interval_failure"), "StudentIntervalFailure": ("student", "interval_failure"),
}
PAIRS = {
    "GaussianCoverageContrast": ("StudentCoverage", "WaldCoverage"),
    "GaussianLengthContrast": ("StudentLength", "WaldLength"),
    "GaussianRejectContrast": ("StudentReject", "WaldReject"),
    "PoissonRejectContrast": ("LRReject", "WaldReject"),
}


def independently_fit(y, gaussian, slope):
    estimates, se = fits.independent_fit(y, gaussian, True)
    z = estimates[1] / se
    half = len(y) // 2
    critical = {"wald": 1.959963984540054}
    probabilities = {"wald": math.erfc(abs(z) / math.sqrt(2))}
    if gaussian:
        critical["student"] = inference.quantile(len(y) - 2)
        probabilities["student"] = inference.student(z, len(y) - 2)
    else:
        a, b = math.fsum(y[:half]), math.fsum(y[half:])
        mid = (a + b) / 2
        d = 2 * (a * math.log(a / mid) + b * math.log(b / mid))
        probabilities["lr"] = math.erfc(math.sqrt(d/2))
    output = {}
    for method, p in probabilities.items():
        point = {"reject": float(p < .05), "failure": 0.}
        if method in critical:
            width = se * critical[method]
            point |= {
                "coverage": float(estimates[1] - width <= slope <= estimates[1] + width),
                "length": width * 2, "interval_failure": 0.,
            }
        output[method] = point
    return output


def verify_cell(cell, status, denominator, value, label):
    q.require(cell["status"] == status and cell["denominator"] == denominator,
              f"{label}: expected {status}/{denominator}, got {cell['status']}/{cell['denominator']}")
    if value is None:
        q.require(cell["value"] is None, f"{label}: absent value replaced")
    else:
        inference.comparable(q.bits(cell["value"]["bits"]), value, label)


def verify(store, result):
    path, = store.glob("REPORT-*.json")
    q.require(result.stdout == path.read_bytes() + b"\n", "published report is the immutable report")
    def unique_fields(items):
        if len({key for key, _ in items}) != len(items):
            raise AssertionError("duplicate immutable report field")
        return dict(items)
    desc = json.loads(path.read_bytes(), object_pairs_hook=unique_fields)["descriptor"]
    q.require(desc["scientific_units_completed"] == 8 and desc["evaluation_tasks_completed"] == 28,
              "incorrect scientific or common-contribution cardinality")
    cohorts = defaultdict(list)
    scheduled_units = defaultdict(list)
    words = responses = actual_fits = 0
    for unit in rows.read(store / "SCHEDULE.json")["units"]:
        prefix = unit["record_prefix"]
        scheduled_units[unit["scenario"]].append(unit["unit_index"])
        generated = rows.read(store / (prefix + "CANDIDATE.json"))
        parameters = generated["invocation"]["descriptor"]["task"]["generator_parameters"]
        gaussian, slope = parameters["row_model"] == "1/1", float(parameters["row_slope"] == "1/2") / 2
        y = [q.bits(x) for x in generated["outputs"][0]["descriptor"]["value_bits"]]
        responses += len(y)
        words += generated["primitive_packet"]["descriptor"]["steps"]
        for candidate in store.glob(prefix + "CONSUMER-*-CANDIDATE.json"):
            data = rows.read(candidate)
            value = data["result"]["value"]
            actual_fits += int(value is not None and value["kind"] == "registered_regression_fit")
            q.require(all(w["descriptor"]["value"] is None
                          for w in data["inputs"]
                          if w["descriptor"]["edge"]["name"] == "@target_identity"),
                      "protected hypothesis or target values entered the method")
        cohorts[unit["scenario"]].append((gaussian, slope, independently_fit(y, gaussian, slope)))
    actual_commits = {}
    for path in store.glob("EVALUATION-*-COMMIT.json"):
        commit = rows.envelope(path)
        candidate = rows.envelope(path.with_name(path.name.replace("-COMMIT", "-CANDIDATE")))
        q.require(commit["descriptor"]["candidate_identity"] == candidate["identity"],
                  "original evaluation receipt differs from its committed candidate")
        actual_commits[commit["identity"]] = candidate["descriptor"]
    all_rows = desc["tables"][0]["rows"]
    q.require(len(all_rows) == 4, "bounded evaluation needs both null strata in both families")
    for row in all_rows:
        members = cohorts[row["scenario"]]
        gaussian, slope, _ = members[0]
        q.require(len(members) == 2 and all((g,s) == (gaussian,slope) for g,s,_ in members),
                  "cohort membership changed")
        values = {}
        by_name = {cell["evaluation_name"]: cell for cell in row["cells"]}
        labels = set(POINTS) | set(PAIRS)
        q.require(len(row["cells"]) == 44 and set(by_name) == labels | {name + "MCSE" for name in labels},
                  "the original report request must retain every requested cell")
        for name, (method, operation) in POINTS.items():
            active = (method != "lr") if gaussian else (method != "student")
            eligible = active and (operation != "size" or slope == 0) and (operation != "power" or slope != 0)
            point = [x[method][operation if operation not in {"size","power"} else "reject"]
                     for _,_,x in members] if eligible else None
            cell = by_name[name]
            q.require(cell["known_eligible"] == 2 * eligible and cell["known_ineligible"] == 2 * (not eligible)
                      and cell["unknown_eligibility"] == 0, f"{name}: wrong scientific eligibility")
            expected_eligibility = "Eligible" if eligible else (
                "HypothesisStratumExcluded" if active else "NotApplicableFamily")
            q.require(cell["inference_eligibility"] == expected_eligibility,
                      f"{name}: missing exact eligibility disposition")
            q.require(cell["hypothesis_truth"] is
                      ((slope == 0) if active and operation in {"size","power"} else None),
                      "protected truth may enter only the designated evaluation strata")
            if not eligible:
                verify_cell(cell, "EmptyEligibleCohort", None, None, name)
            elif not gaussian and operation in {"size", "power"}:
                verify_cell(cell, "Withheld", None, None, name)
                q.require(cell["reason"] == "unconditional_inference_not_total"
                          and cell["descriptive_denominator"] == 2, "expected complete-cohort descriptive statistic")
                inference.comparable(q.bits(cell["descriptive_complete_cohort_rate"]["bits"]),
                                     statistics.mean(point), name)
                point = None
            else:
                verify_cell(cell, "Available", 2, statistics.mean(point), name)
            values[name] = point
        for name, (left, right) in PAIRS.items():
            causes = values[left], values[right]
            diff = [a-b for a,b in zip(*causes, strict=True)] if all(x is not None for x in causes) else None
            values[name] = diff
            verify_cell(by_name[name], "Available" if diff is not None else "EmptyEligibleCohort",
                        2 if diff is not None else None, statistics.mean(diff) if diff is not None else None, name)
        for name, values_by_unit in values.items():
            cell = by_name[name + "MCSE"]
            qualified = gaussian and values_by_unit is not None
            mcse = statistics.stdev(values_by_unit) / math.sqrt(2) if qualified else None
            verify_cell(cell, "ModelBasedMCSEAvailable" if qualified else "Withheld",
                        2 if qualified else None, mcse, name + "MCSE")
            model = cell["uncertainty"]["model"]
            q.require((model is None and not qualified) or
                      (model is not None and model["profile"] == "registered_fixed_iid_gaussian_regression"
                       and model["target"] == cell["target"] and qualified),
                      "wrong qualified uncertainty model or reference identity")
            q.require(not cell["uncertainty"]["population_zero_variance_established"],
                      "empirical zero variation cannot certify a population variance")
        for cell in by_name.values():
            producer_order = []
            for group in cell["contribution_commits"]:
                q.require([c["unit_index"] for c in group] == scheduled_units[row["scenario"]],
                          "report must retain the exact ordered unit cohort")
                producers = set()
                for link in group:
                    datum = actual_commits[link["commit_identity"]]
                    selection = datum["selection"]
                    producers.add(selection["operand_grant"]["producer"])
                    q.require(datum["task_identity"] == link["task_identity"]
                              and datum["unit_index"] == link["unit_index"]
                              and selection["reference_target"]["identity"] == cell["target"],
                              "report custody differs from original unit, evaluated port or target")
                q.require(len(producers) == 1 and producers <= set(cell["method_producers"]),
                          "wrong-but-equal report producer")
                producer_order.extend(producers)
            if len(producer_order) == len(cell["method_producers"]):
                q.require(producer_order == cell["method_producers"], "paired producer order differs")
    rows.verify_chain(store)
    q.require((responses, words, actual_fits) == (160, 240, 12), "actual scientific counters differ")
    return {"scientific_units": 8, "responses": responses, "primitive_words": words,
            "fits": actual_fits, "evaluation_contributions": len(actual_commits)}


def preflight(driver, source, root, output):
    result = subprocess.run([driver, source, root, LABEL, "admission"], capture_output=True,
                            check=False, timeout=30)
    (output / "original-a4-resource.stdout").write_bytes(result.stdout)
    (output / "original-a4-resource.stderr").write_bytes(result.stderr)
    q.require(result.returncode == 0 and not root.exists(), f"original A4 preflight refused: {result.stderr!r}")


def main():
    options = argparse.ArgumentParser(description=__doc__)
    for name in ("binary", "driver", "evidence"):
        options.add_argument("--" + name, type=Path, required=True)
    args = options.parse_args()
    binary, driver, out = (p.resolve() for p in (args.binary,args.driver,args.evidence))
    out.mkdir()
    plan = q.cli(binary, out, "plan", str(ORIGINAL.resolve()), name="original-a4")
    q.require(plan.returncode == 0, f"frozen A4 source refused: {plan.stderr!r}")
    report = json.loads(plan.stdout)
    q.require(report["counts"]["units"] == 32 and report["counts"]["primitive_word_obligations"] == "1440",
              "original A4 scientific or RNG budget changed")
    q.require(sum(len(s["inference_reports"]) for s in report["scientific"]["descriptor"]["scenarios"]) == 352,
              "original A4 must retain 352 report cells")
    preflight(driver, ORIGINAL.resolve(), out / "held-original", out)
    fixture = ORIGINAL.read_text().replace("n : ℕ₊ = [20, 40]", "n : ℕ₊ = 20").replace("replicates = 4", "replicates = 2")
    source = out / "bounded-a4-report.sl"
    source.write_text(fixture)
    for label, a, b, code in [
        ("wrong-coverage-role", "coverage(Inference.wald_interval)", "coverage(Inference.wald_decision)", "EVALUATION_ROLE"),
        ("incompatible-pair", "paired_difference(StudentCoverage, WaldCoverage)", "paired_difference(StudentCoverage, WaldLength)", "EVALUATION_PAIRED_COHORT"),
    ]:
        q.require(a in fixture, "negative control must alter its fixture")
        negative = out / f"{label}.sl"
        negative.write_text(fixture.replace(a, b, 1))
        q.refusal(q.cli(binary, out, "check", str(negative), name=label), code, 3)
    root = out / "recovered"
    root.mkdir(mode=0o700)
    producer_start = time.perf_counter()
    with (out / "interrupted.stderr").open("wb") as errors:
        interrupted = subprocess.Popen([driver, source, root, LABEL, "producer"], stdout=subprocess.PIPE,
                                       stderr=errors)
        try:
            ready = select.select([interrupted.stdout], [], [], 30)[0]
            q.require(ready and interrupted.stdout.readline() == b"DURABLE producer\n",
                      "native producer never reached a durable checkpoint")
            prefix = q.inventory(root)
            q.require(any(x.endswith("-RECONCILIATION.json") for x in prefix), "missing durable scientific unit")
            rss = next(line for line in Path(f"/proc/{interrupted.pid}/status").read_text().splitlines()
                       if line.startswith("VmHWM:"))
            producer_peak_kib = int(rss.split()[1])
            interrupted.send_signal(signal.SIGKILL)
            q.require(interrupted.wait(timeout=10) == -signal.SIGKILL, "requires actual process loss")
            producer_wall_seconds = time.perf_counter() - producer_start
        finally:
            if interrupted.poll() is None:
                interrupted.kill()
                interrupted.wait(timeout=10)
    result = subprocess.run([
        "/usr/bin/time", "-v", "-o", out / "native-recovery.time",
        binary, "run", "--recover", source, "--root", root, "--occurrence", LABEL,
    ], capture_output=True, timeout=240, check=False, env={"PATH":"/simlang-no-host-runtimes"})
    (out / "native-recovery.stdout").write_bytes(result.stdout)
    (out / "native-recovery.stderr").write_bytes(result.stderr)
    q.require(result.returncode == 0 and not result.stderr, f"public recovery failed: {result.stderr!r}")
    final = q.inventory(root)
    q.require(all(final.get(path) == receipt for path,receipt in prefix.items()), "original accepted producer prefix changed")
    (out / "original-prefix.json").write_text(json.dumps(prefix, indent=2))
    accounting = verify(root / STORE, result)
    inspector = (HERE.parent.parent / "tools/p6_m1_recovery_inspect.py").resolve()
    inspection = subprocess.run([
        sys.executable, "-B", inspector, "--source", source, "--root", root,
        "--engine", binary, "--occurrence", LABEL,
    ], capture_output=True, check=False, timeout=90)
    (out / "native-report-inspection.stdout").write_bytes(inspection.stdout)
    (out / "native-report-inspection.stderr").write_bytes(inspection.stderr)
    q.require(inspection.returncode == 0, f"independent public report custody refused: {inspection.stderr!r}")
    observed = json.loads(inspection.stdout)
    q.require(observed["state"] == "CompleteReportVerified"
              and observed["requested_aggregate_cells_projected"] == 176
              and observed["scientific_dispatch_by_recovery"] == 0,
              "independent report projection and nondispatch inspection")
    (out / "native-resources.json").write_text(json.dumps({
        "ledger_file_count": len(final),
        "persistent_bytes": sum(path.stat().st_size for path in root.rglob("*") if path.is_file()),
        "producer_peak_rss_kib": producer_peak_kib,
        "producer_wall_seconds": producer_wall_seconds,
        **accounting,
    }, indent=2) + "\n")
    print(f"S3D4D PASS {q.CHECKS} independent assertions; 176 report cells; eight bounded units; no original A4 dispatch")


if __name__ == "__main__":
    main()
