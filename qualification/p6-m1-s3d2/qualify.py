"""Qualify the distinct serial envelope using the complete registered row-law roster."""

import argparse
from fractions import Fraction
import hashlib
import importlib.util
import itertools
import json
import math
from pathlib import Path
import select
import signal
import subprocess
import time

HERE = Path(__file__).resolve().parent
spec = importlib.util.spec_from_file_location("registered_fits", HERE.parent / "p6-m1-s3b/qualify.py")
fit = importlib.util.module_from_spec(spec)
spec.loader.exec_module(fit)
rows, q = fit.rows, fit.q
STORE = fit.STORE
LABEL = "balanced-regression-serial-32"
SEED = 20260303


def digest_file(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def verify(root, public_output):
    store = root / STORE
    report, = store.glob("REPORT-*.json")
    q.require(report.read_bytes() + b"\n" == public_output, "CLI must emit the immutable report")
    report = rows.read(report)
    q.require(report["scientific_units_completed"] == 32, "wrong completed roster")
    schedule = rows.read(store / "SCHEDULE.json")
    plan = schedule["resource_plan"]
    q.require(schedule["profile"] == "bounded-balanced-regression-serial-32-v1"
              and schedule["unit_count"] == plan["max_units"] == 32, "wrong serial profile")
    q.require(schedule["registered_task_count"] == 832 and schedule["executable_task_count"] == 512,
              f"wrong schedule task counts {schedule['registered_task_count'], schedule['executable_task_count']}")
    registration = rows.read(store / "REGISTRATION.json")["preparation"]["descriptor"]
    q.require(registration["profile"] == "balanced-regression-compact-registration-v1"
              and "checked_document_json" not in registration
              and len(registration["checked_document_sha256"]) == 64
              and len(registration["tasks"]) == 832, "wrong compact registration")
    q.require(all(len(task["evidence_sha256"]) == 64 for task in registration["tasks"])
              and len({task["identity"] for task in registration["tasks"]}) == 832,
              "task witness digests or identities are incomplete")
    q.require(len(list(store.glob("UNIT-*-EVALUATION-CLOSURE.json"))) == 32
              and len(list(store.glob("EVALUATION-*-COMMIT.json"))) == 64, "wrong evaluation roster")
    snapshot_path, = store.glob("SNAPSHOT-*.json")
    snapshot = rows.read(snapshot_path)
    q.require("unit_closures" not in snapshot, "expanded snapshot must reference original closures")
    linked = snapshot["unit_closure_references_v1"]
    q.require(len(linked) == 32, "expanded snapshot has incomplete original closure membership")
    for unit, link in enumerate(linked, 1):
        closure = store / f"UNIT-{unit:06}-EVALUATION-CLOSURE.json"
        q.require(link == {"unit_index": unit,
                           "identity": rows.envelope(closure)["identity"],
                           "sha256": digest_file(closure)}, "snapshot closure link differs from original")
    state_starts = rows.starts(SEED, 32)
    roster = [(n, model, slope, replicate) for slope, model, n, replicate in
              itertools.product((Fraction(0), Fraction(1, 2)), (1, 2), (20, 40), range(1, 5))]
    observations, words_total, fit_total = 0, 0, 0
    projection, contributions = [], {}
    for slot, (unit, expected, initial) in enumerate(zip(schedule["units"], roster, state_starts, strict=True)):
        prefix = unit["record_prefix"]
        generator = rows.read(store / (prefix + "CANDIDATE.json"))
        info = generator["invocation"]["descriptor"]
        parameters = info["task"]["generator_parameters"]
        n, model, slope, replicate = expected
        q.require((parameters["count"], int(Fraction(parameters["row_model"])),
                   Fraction(parameters["row_slope"]), unit["replicate"]) == expected,
                  f"slot {slot} differs from registered factorial design")
        packet = generator["primitive_packet"]["descriptor"]
        stride = 2 if model == 1 else 1
        q.require(packet["slot"] == slot and packet["seed"] == SEED and packet["start"] == initial
                  and packet["budget"] == packet["steps"] == n * stride,
                  f"slot {slot} wrong RNG budget or allocation")
        state, numerators = initial, []
        for _ in range(n * stride):
            a, b, c, d, e, f = state
            x = (1403580 * b - 810728 * a) % rows.MODULI[0]
            y = (527612 * f - 1370589 * d) % rows.MODULI[1]
            numerators.append((x - y) % rows.MODULI[0] or rows.MODULI[0])
            state = [b, c, x, e, f, y]
        q.require(packet["end"] == state and packet["numerators"] == numerators,
                  f"slot {slot} wrong RNG evidence")
        words_total += len(numerators)
        output, = generator["outputs"]
        predictors = [-1] * (n // 2) + [1] * (n // 2)
        y = [q.bits(value) for value in output["descriptor"]["value_bits"]]
        eta = [float(Fraction(1, 2) + slope * x) for x in predictors]
        q.require(rows.compare(y, rows.packet_values(numerators, eta, model), model),
                  f"slot {slot} independent response values disagree")
        observations += len(y)
        fits = {}
        projections = {}
        for path in sorted(store.glob(prefix + "CONSUMER-*-CANDIDATE.json")):
            envelope = rows.envelope(path)
            candidate = envelope["descriptor"]
            q.require(candidate["result"]["status"] == "Available", f"{path.name} was unavailable")
            result = candidate["result"]["value"]
            committed = rows.read(path.with_name(path.name.replace("-CANDIDATE", "-COMMIT")))
            q.require(committed["payload"]["sha256"] == digest_file(path)
                      and committed["payload"]["identity"] == envelope["identity"],
                      f"{path.name} lacks its exact commit")
            if result["kind"] == "registered_regression_fit":
                fits[candidate["task"]["name"]] = result
            if candidate["task"]["kind"] == "output":
                projections[candidate["task"]["name"]] = result["bits"]
        q.require(set(fits) == {"full", "restricted"}, f"slot {slot} missing fitted model")
        for fit_name, value in fits.items():
            full = fit_name == "full"
            estimate, se = fit.independent_fit(y, model == 1, full)
            q.require(value["status"] == "Available" and value["rows"] == n
                      and value["model_rank"] == (2 if full else 1), f"slot {slot} wrong fit status")
            for index, term in enumerate(value["coefficients"]):
                estimated = full or index == 0
                coordinate = ("intercept", "slope")[index]
                q.require(term["coordinate"] == coordinate and term["estimated"] is estimated
                          and fit.close(q.bits(term["bits"]), estimate[index])
                          and projections[f"{fit_name}_{coordinate}"] == term["bits"],
                          f"slot {slot} wrong value for {fit_name} {coordinate}")
                q.require(fit.close(q.bits(term["se_bits"]), se) if estimated else
                          term["se_bits"] is None and term["bits"] == "0000000000000000",
                          f"slot {slot} wrong SE or fixed-coordinate semantics")
            fit_total += 1
        amounts = contributions.setdefault(unit["scenario"], [[], []])
        amounts[0].append(q.bits(projections["full_slope"]) - float(slope))
        amounts[1].append(-float(slope))
        projection.append((packet["address_token"], numerators, y, fits, projections))
    for row in report["tables"][0]["rows"]:
        for cell, values in zip(row["cells"], contributions[row["scenario"]], strict=True):
            q.require(cell["status"] == "Available" and cell["denominator"] == 4
                      and fit.close(q.bits(cell["value"]["bits"]), math.fsum(values) / 4),
                      "wrong report cohort or independent scalar bias")
    q.require((observations, words_total, fit_total) == (960, 1440, 64), "wrong computational totals")
    rows.verify_chain(store)
    return projection, report["tables"]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("binary", "driver", "evidence"):
        parser.add_argument("--" + name, type=Path, required=True)
    args = parser.parse_args()
    binary, driver, evidence = (getattr(args, name).resolve() for name in ("binary", "driver", "evidence"))
    evidence.mkdir()
    source = evidence / "roster.sl"
    source.write_bytes((HERE / "RosterProjection.sl").read_bytes())
    resources = {}

    def cli(name, command, expected=0):
        start = time.monotonic()
        result = subprocess.run(
            ["/usr/bin/time", "-v", "-o", str(evidence / f"{name}.time"), *map(str, command)],
            capture_output=True, timeout=600, env={"PATH": "/simlang-no-host-runtimes"},
        )
        (evidence / f"{name}.stdout").write_bytes(result.stdout)
        (evidence / f"{name}.stderr").write_bytes(result.stderr)
        resources[name] = {"elapsed_seconds": time.monotonic() - start}
        q.require(result.returncode == expected, f"{name} exit {result.returncode}: {result.stderr!r}")
        print(f"PASS {name}, cumulative assertions {q.CHECKS}", flush=True)
        return result

    def custody_run(flag, root, file=source):
        return [binary, "run", flag, file, "--root", root, "--occurrence", LABEL]

    scalar = HERE.parents[1] / "native/examples/SampleMeanDemo.sl"
    text = scalar.read_text()
    candidates = []
    for count in (16, 17, 31, 32, 33):
        case = evidence / f"scalar-{count}.sl"
        case.write_text(text.replace("replicates = 4", f"replicates = {count}"))
        candidates.append((count, case))
    for count, case in candidates:
        root = evidence / f"limit-{count}"
        if count == 16:
            profile = cli("boundary-16", [driver, case, root, LABEL, "admission"])
            q.require(json.loads(profile.stdout)["producer_resource_plan"]["max_units"] == 16,
                      "original profile changed")
        else:
            refusal = cli(f"boundary-{count}", custody_run("--fresh", root, case), expected=3)
            q.require(json.loads(refusal.stderr)["code"] == "SERIAL_UNIT_LIMIT" and not root.exists(),
                      "unsupported roster created state")
    reversed_source = evidence / "reordered-roster.sl"
    reversed_source.write_text(source.read_text().replace("[20, 40]", "[40, 20]"))
    reversed_root = evidence / "reordered"
    reversal = cli("reordered-roster", custody_run("--fresh", reversed_root, reversed_source), expected=3)
    q.require(json.loads(reversal.stderr)["code"] == "SERIAL_UNIT_LIMIT" and not reversed_root.exists(),
              "the profile must preserve original allocation order")
    fresh = evidence / "fresh"
    before_science = cli("registered-32-preflight", [driver, source, fresh, LABEL, "admission"])
    q.require(json.loads(before_science.stdout)["producer_resource_plan"]["max_units"] == 32
              and not fresh.exists(), "preflight must precede creation")
    uninterrupted = cli("fresh", custody_run("--fresh", fresh))
    reference = verify(fresh, uninterrupted.stdout)
    recovered = evidence / "recover"
    recovered.mkdir(mode=0o700)

    def interrupt(cut, root):
        start = time.monotonic()
        with (evidence / f"cut-{cut}.stderr").open("wb") as err:
            proc = subprocess.Popen([driver, source, root, LABEL, cut], stdout=subprocess.PIPE,
                                    stderr=err, env={"PATH": "/simlang-no-host-runtimes"})
            try:
                q.require(bool(select.select([proc.stdout], [], [], 600)[0]), f"{cut} did not reach cut")
                line = proc.stdout.readline()
                (evidence / f"cut-{cut}.stdout").write_bytes(line)
                q.require(line.decode().strip() == f"DURABLE {cut}", f"{cut} exited before durable cut")
                stats = Path(f"/proc/{proc.pid}/status").read_text()
                (evidence / f"cut-{cut}.proc-status").write_text(stats)
            finally:
                if proc.poll() is None:
                    proc.send_signal(signal.SIGKILL)
                proc.wait(timeout=20)
        q.require(proc.returncode == -signal.SIGKILL, f"{cut} was not process loss")
        inventory = q.inventory(root)
        resources[cut] = {"elapsed_seconds": time.monotonic() - start, "records": len(inventory)}
        print(f"PASS SIGKILL at {cut}, cumulative assertions {q.CHECKS}", flush=True)
        return inventory

    def inherited(before, after):
        q.require(all(after.get(key) == value for key, value in before.items()),
                  "original records changed during recovery")

    first = interrupt("producer", recovered)
    q.require(len(list((recovered / STORE).glob("UNIT-??????-COMMIT.json"))) == 1,
              "producer cut must preserve exactly one completed generator")
    evaluated = interrupt("evaluation", recovered)
    inherited(first, evaluated)
    q.require(len(list((recovered / STORE).glob("UNIT-*-EVALUATION-CLOSURE.json"))) == 1,
              "evaluation cut has wrong scientific frontier")
    sealed = interrupt("seal", recovered)
    inherited(evaluated, sealed)
    q.require(len(list((recovered / STORE).glob("SNAPSHOT-*.json"))) == 1
              and not list((recovered / STORE).glob("REPORT-*.json")), "incorrect sealed frontier")
    published = cli("publish-recovered", custody_run("--recover", recovered))
    inherited(sealed, q.inventory(recovered))
    q.require(verify(recovered, published.stdout) == reference,
              "fresh and process-loss recovery changed the scientific projection")
    custody = q.INSPECT["inspect"](source=source, root=recovered, engine=binary, occurrence=LABEL)
    q.require(custody["state"] == "CompleteReportVerified", "read-only inspection refused the original report")
    (evidence / "independent-read-only-inspection.json").write_text(json.dumps(custody, indent=2) + "\n")
    completed = q.inventory(recovered)
    repeat = cli("repeat-complete-recovery", custody_run("--recover", recovered))
    q.require(repeat.stdout == published.stdout and q.inventory(recovered) == completed,
              "completed report recovery added scientific work or changed existing files")

    ambiguous = evidence / "ambiguous"
    ambiguous.mkdir(mode=0o700)
    uncertain = interrupt("consumer", ambiguous)
    refusal = cli("consumer-frontier-refusal", custody_run("--recover", ambiguous), expected=6)
    q.require(json.loads(refusal.stderr)["code"].startswith("RECOVERY_")
              and q.inventory(ambiguous) == uncertain, "ambiguous consumer frontier changed evidence")
    for name, root in [("fresh", fresh), ("recovered", recovered), ("ambiguous", ambiguous)]:
        paths = [p for p in root.rglob("*") if p.is_file()]
        resources[name + "_inventory"] = {
            "records": len(paths), "bytes": sum(p.stat().st_size for p in paths),
            "maximum_record_bytes": max(p.stat().st_size for p in paths),
        }
    (evidence / "resources.json").write_text(json.dumps(resources, indent=2) + "\n")
    print(f"S3D2 PASS {q.CHECKS} independent assertions; two complete native 32-unit rosters")


if __name__ == "__main__":
    main()
