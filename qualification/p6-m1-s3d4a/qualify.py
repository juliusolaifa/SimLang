"""Check selected family execution and preserved native custody on Linux."""
import argparse
from decimal import Decimal, localcontext
import hashlib
import importlib.util
import json
from math import comb
from pathlib import Path
import select
import signal
import subprocess
import zipfile

HERE = Path(__file__).resolve().parent
SPEC = importlib.util.spec_from_file_location("bounded_fits", HERE.parent / "p6-m1-s3b/qualify.py")
fits = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(fits)
q, rows = fits.q, fits.rows
STORE = "results/conditional-regression"
LABEL = "conditional-regression-s3d4a"


def verify(root, result):
    q.require(result.returncode == 0 and not result.stderr, f"native execution refused: {result.stderr!r}")
    store = root / STORE
    report, = store.glob("REPORT-*.json")
    q.require(report.read_bytes() + b"\n" == result.stdout, "published report differs from original record")
    scientific = rows.read(report)
    q.require(scientific["scientific_units_completed"] == 2, "wrong complete roster")
    schedule = rows.read(store / "SCHEDULE.json")
    dispositions = rows.read(store / "SERIAL-RECONCILIATION.json")["tasks"]
    roles = {item["task_identity"]: item for item in dispositions}
    observed = []
    expect_bias = {}
    count = 0
    for unit, family in zip(schedule["units"], (1, 2), strict=True):
        prefix = unit["record_prefix"]
        generator = rows.read(store / (prefix + "CANDIDATE.json"))
        model = generator["invocation"]["descriptor"]["task"]["generator_parameters"]["row_model"]
        q.require(model == f"{family}/1", "wrong original model assignment")
        y = [q.bits(x) for x in generator["outputs"][0]["descriptor"]["value_bits"]]
        packet = generator["primitive_packet"]["descriptor"]
        q.require(packet["steps"] == (2 if family == 1 else 1) * 20, "unexpected random effect")
        committed = {}
        for candidate in store.glob(prefix + "CONSUMER-*-CANDIDATE.json"):
            data = rows.envelope(candidate)
            commit = rows.envelope(candidate.with_name(candidate.name.replace("-CANDIDATE", "-COMMIT")))
            q.require(commit["descriptor"]["payload"]["sha256"] == q.sha(candidate.read_bytes())
                      and commit["descriptor"]["payload"]["identity"] == data["identity"],
                      "incorrect candidate commitment")
            d = data["descriptor"]
            q.require(d["result"]["status"] == "Available", "a selected dependency failed")
            committed[d["task"]["name"]] = d
        expected_inactive = 2 if family == 1 else 1
        inactive = [roles[t] for t in unit["registered_tasks"] if roles[t]["role"] == "NotApplicable"]
        q.require(len(inactive) == expected_inactive and all(
            r["outcome"] == "NotApplicable" and r["current_usability"] == "NoScientificResult"
            and r["commit_identity"] is None and r["task_identity"] not in schedule["execution_order"]
            for r in inactive), "inactive family created executable or numerical evidence")
        fitted_names = {name for name, record in committed.items()
                        if record["result"]["value"]["kind"] == "registered_regression_fit"}
        q.require(fitted_names == ({"full"} if family == 1 else {"full", "restricted"}),
                  "wrong number or role of original fits")
        count += len(fitted_names)
        full = committed["full"]["result"]["value"]
        point, _ = fits.independent_fit(y, family == 1, True)
        estimate = q.bits(committed["full_slope"]["result"]["value"]["bits"])
        q.require(fits.close(estimate, point[1]), "full estimate disagrees with independent reference")
        if family == 1:
            critical = q.bits(committed["critical_student"]["result"]["value"]["bits"])
            q.require(abs(critical - student_critical(18)) < 2e-12, "Student quantile differs")
            q.require("restricted_slope" not in committed, "inactive output was committed")
        else:
            q.require("critical_student" not in committed, "Student procedure evaluated in Poisson unit")
            restricted = committed["restricted"]["result"]["value"]
            point, _ = fits.independent_fit(y, False, False)
            q.require(fits.close(q.bits(restricted["coefficients"][0]["bits"]), point[0])
                      and committed["restricted_slope"]["result"]["value"]["bits"] == "0000000000000000",
                      "restricted Poisson evidence violates independent estimate or fixed slope")
        expect_bias[unit["scenario"]] = estimate - .5
        observed.append([packet["address_token"], packet["numerators"], full,
                         {name: d["result"] for name, d in committed.items()}])
    q.require(count == 3, "exactly three fits should have executed")
    for row in scientific["tables"][0]["rows"]:
        cell, = row["cells"]
        q.require(cell["denominator"] == 1 and cell["status"] == "Available"
                  and fits.close(q.bits(cell["value"]["bits"]), expect_bias[row["scenario"]]),
                  "incorrect empirical pilot report")
    rows.verify_chain(store)
    return observed, scientific["tables"]


def student_critical(df):
    # For even df, u=t/sqrt(df+t²) converts central t probability
    # to the normalized integral of (1-u²)^((df-2)/2).
    with localcontext() as context:
        context.prec = 60
        power = (df - 2) // 2

        def integral(u):
            return sum(Decimal((-1) ** k * comb(power, k)) * u ** (2 * k + 1)
                       / Decimal(2 * k + 1) for k in range(power + 1))

        total = integral(Decimal(1))
        lower, upper = Decimal(0), Decimal(8)
        for _ in range(160):
            middle = (lower + upper) / 2
            u = middle / (Decimal(df) + middle * middle).sqrt()
            if integral(u) < Decimal("0.95") * total:
                lower = middle
            else:
                upper = middle
        return float((lower + upper) / 2)


def retained_fresh(archive_path, evidence, source):
    q.require(hashlib.sha256(archive_path.read_bytes()).hexdigest()
              == "9d1aaa8d5b37daf7319b4ef7866de7769ab1853ce42151ce57686ad7d0e7bcd0",
              "wrong preserved scientific archive")
    with zipfile.ZipFile(archive_path) as archive:
        manifest = archive.read("EVIDENCE.sha256").decode().splitlines()
        q.require(len(archive.namelist()) == len(set(archive.namelist())), "duplicate archive member")
        for line in manifest:
            digest, name = line.split(maxsplit=1)
            name = name.removeprefix("./")
            data = archive.read(name)
            q.require(hashlib.sha256(data).hexdigest() == digest, "retained file digest mismatch")
            if name.startswith("family/fresh/"):
                relative = Path(name).relative_to("family")
                q.require(".." not in relative.parts, "inadmissible member path")
                target = evidence / relative
                target.parent.mkdir(parents=True, exist_ok=True)
                target.write_bytes(data)
        q.require(archive.read("family/conditional.sl") == source.read_bytes(),
                  "retained original source changed")
        original = subprocess.CompletedProcess(
            [], int(archive.read("family/fresh.exit")), archive.read("family/fresh.stdout"),
            archive.read("family/fresh.stderr")
        )
    return verify(evidence / "fresh", original)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for field in ("binary", "driver", "evidence"):
        parser.add_argument("--" + field, type=Path, required=True)
    parser.add_argument("--archive", type=Path)
    parser.add_argument("--retained-only", action="store_true")
    args = parser.parse_args()
    binary, driver, evidence = (p.resolve() for p in (args.binary, args.driver, args.evidence))
    evidence.mkdir()
    fixture = (HERE / "ConditionalRegression.sl").read_text()
    source = evidence / "conditional.sl"
    source.write_text(fixture)
    for name, old, new, code in [
        ("family", 'restricted = if(model == 2', 'restricted = if(model == 1', "CONDITIONAL_FIT_FAMILY"),
        ("bad-selector", 'restricted = if(model == 2', 'restricted = if(n == 2', "CONDITIONAL_SELECTOR"),
        ("bad-condition", 'restricted = if(model == 2', 'restricted = if(model', "CONDITIONAL_CONDITION"),
        ("mixed", 'model = model), not_applicable())', 'model = model), 0)', "CONDITIONAL_ALTERNATIVE"),
        ("private", 'model = context.model', 'model = context.beta1', "PRIVATE_CONTEXT"),
        ("wrong-operand", 'RFormula("y ~ 1"), data = data(x, y)', 'RFormula("y ~ 1"), data = data(x, x)', "FIT_OBSERVATION_SCOPE"),
        ("wrong-student", "critical_student = if(model == 1", "critical_student = if(model == 2", "CONDITIONAL_STUDENT_FAMILY"),
        ("inactive-number", '    df = residual_degrees_of_freedom(full)', '    df = residual_degrees_of_freedom(restricted)', "CONDITIONAL_DEPENDENCY"),
        ("missing-fit", 'coefficient_coordinate(restricted, "slope")', 'coefficient_coordinate(absent, "slope")', "FIT_PROJECTION"),
    ]:
        q.require(old in fixture, "the negative control must change the source")
        mutated = evidence / f"{name}.sl"
        mutated.write_text(fixture.replace(old, new, 1))
        refused = q.cli(binary, evidence, "check", str(mutated), name=name)
        q.refusal(refused, code, 3)

    if args.archive:
        reference = retained_fresh(args.archive.resolve(), evidence, source)
    else:
        fresh = evidence / "fresh"
        normal = q.cli(binary, evidence, "run", "--fresh", str(source), "--root", str(fresh),
                       "--occurrence", LABEL, name="fresh")
        reference = verify(fresh, normal)
    if args.retained_only:
        q.require(args.archive is not None, "retained-only check requires an original artifact")
        print(f"S3D4A retained fresh evidence PASS {q.CHECKS} assertions")
        return
    recovered = evidence / "recovered"
    recovered.mkdir(mode=0o700)
    with (evidence / "holder.stderr").open("wb") as errors:
        holder = subprocess.Popen([driver, source, recovered, LABEL, "producer"],
                                  stdout=subprocess.PIPE, stderr=errors,
                                  env={"PATH": "/simlang-no-host-runtimes"})
        try:
            q.require(bool(select.select([holder.stdout], [], [], 40)[0]), "did not reach producer checkpoint")
            line = holder.stdout.readline()
            (evidence / "holder.stdout").write_bytes(line)
            q.require(bool(line), "holder terminated before the checkpoint")
            before = q.inventory(recovered)
            q.require(len(list((recovered / STORE).glob("UNIT-??????-COMMIT.json"))) == 1,
                      "wrong preexisting generator frontier")
        finally:
            if holder.poll() is None:
                holder.send_signal(signal.SIGKILL)
            holder.wait(timeout=10)
    q.require(holder.returncode == -signal.SIGKILL, "process-loss control did not SIGKILL the producer")
    result = q.cli(binary, evidence, "run", "--recover", str(source), "--root", str(recovered),
                   "--occurrence", LABEL, name="recovered")
    q.require(verify(recovered, result) == reference, "recovery changed the scientific projection")
    after = q.inventory(recovered)
    q.require(all(after.get(name) == value for name, value in before.items()),
              "recovery rewrote a retained original record")
    print(f"S3D4A PASS {q.CHECKS} independent assertions; two two-unit rosters; three fits per roster; original Gaussian prefix preserved")


if __name__ == "__main__":
    main()
