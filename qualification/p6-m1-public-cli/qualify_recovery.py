"""Linux process-loss, scientific parity and public native recovery checks."""

import argparse
from collections import defaultdict
import fcntl
import json
import math
import os
from pathlib import Path
import select
import signal
import subprocess
import time

import qualify as q

NORMAL_SOURCE = q.PROJECT / "native/examples/NormalLocationAndVariance.sl"
NORMAL_STORE = "results/m1-normal-location-variance"
NORMAL_LABEL = "m1-normal-interruption"


def digest_record(path):
    record = json.loads(path.read_bytes())
    descriptor = record["descriptor"]
    if path.name.endswith("-INTENT.json") and path.name.startswith("RECOVERY-"):
        domain = "simlang/recovery/intent/v1"
    elif path.name.startswith("RECOVERY-"):
        domain = "simlang/recovery/commit/v1"
    else:
        domain = q.INSPECT["domain"](path.name, descriptor)
    q.require(record["identity"] == q.INSPECT["identity"](domain, descriptor),
              f"wrong canonical ID in {path.name}")
    return record


def verify_chain(store):
    events = {}
    passive = {"ROOT.json", "OWNER.json", "REGISTRATION.json", "SCHEDULE.json", "EVALUATION-PLAN.json"}
    tip = digest_record(store / "SCHEDULE.json")["identity"]
    for path in sorted(store.glob("*.json")):
        record = digest_record(path)
        if path.name in passive or path.name.endswith("-CANDIDATE.json"):
            continue
        descriptor = record["descriptor"]
        ordinal = descriptor["event_ordinal"]
        q.require(ordinal not in events, f"event ordinal collision at {path.name}")
        events[ordinal] = record
    q.require(sorted(events) == list(range(1, len(events)+1)), "global event chain has a gap")
    for ordinal in range(1, len(events)+1):
        record = events[ordinal]
        descriptor = record["descriptor"]
        predecessor = (descriptor["serial_context"]["predecessor"]
                       if "serial_context" in descriptor else descriptor["predecessor"])
        q.require(predecessor == tip, f"event {ordinal} names a wrong predecessor")
        tip = descriptor.get("event_tip", record["identity"])
    q.require(len(events) > 0, "empty scientific event history")
    return len(events), tip


def t_critical(df):
    # Student density under x=sqrt(df)*tan(theta) is proportional to
    # cos(theta)**(df-1). Closed integral recurrence at the two approved dfs.
    def integral(theta):
        value = theta
        for power in range(2, df, 2):
            value = (math.sin(theta)*math.cos(theta)**(power-1)
                     + (power-1)*value)/power
        return value

    total = integral(math.pi/2)
    low, high = 0.0, 64.0
    for _ in range(60):
        mid = (low+high)/2
        if integral(math.atan(mid/math.sqrt(df))) / total < 0.95:
            low = mid
        else:
            high = mid
    return (low+high)/2


def close(actual, expected, message, tolerance=3e-12):
    q.require(math.isclose(actual, expected, rel_tol=tolerance, abs_tol=tolerance), message)


def verify_normal(root, result):
    q.require(result.returncode == 0 and result.stderr == b"", f"public run failed: {result.stderr!r}")
    store = root / NORMAL_STORE
    report = json.loads(result.stdout)
    reports = list(store.glob("REPORT-*.json"))
    q.require(len(reports) == 1 and result.stdout == reports[0].read_bytes() + b"\n",
              "public bytes differ from one immutable report")
    descriptor = report["descriptor"]
    q.require(descriptor["scientific_units_completed"] == 8, "incomplete Normal study")
    q.require(len(list(store.glob("UNIT-*-EVALUATION-CLOSURE.json"))) == 8, "unit closure cardinality")
    q.require(len(list(store.glob("EVALUATION-*-COMMIT.json"))) == 24, "evaluation cardinality")
    snapshot_path = store / "SNAPSHOT-000001.json"
    q.require(digest_record(snapshot_path)["identity"] == descriptor["snapshot_identity"],
              "report must bind the verified snapshot")
    evidence = []
    per_scenario = defaultdict(list)
    coordinates = defaultdict(set)
    total_words = 0
    for unit in range(1, 9):
        unit_prefix = f"UNIT-{unit:06}-"
        original = digest_record(store / (unit_prefix + "CANDIDATE.json"))
        generator = original["descriptor"]
        invocation = generator["invocation"]["descriptor"]
        packet = generator["primitive_packet"]["descriptor"]
        outputs = generator["outputs"][0]["descriptor"]["value_bits"]
        n = len(outputs)
        q.require(n in (4, 8), "unregistered sample size")
        observations = [q.bits(value) for value in outputs]
        start = packet["start"]
        words = []
        for _ in range(2*n):
            a, b, c, d, e, f = start
            x = (1403580*b - 810728*a) % 4294967087
            y = (527612*f - 1370589*d) % 4294944443
            words.append((x-y) % 4294967087 or 4294967087)
            start = [b, c, x, e, f, y]
        q.require(words == packet["numerators"] and start == packet["end"]
                  and packet["steps"] == 2*n, "original RNG recurrence or accounting differs")
        total_words += packet["steps"]
        uniforms = [w*q.bits("3df000000d00000b") for w in words]
        for index, observed in enumerate(observations):
            u, v = uniforms[2*index:2*index+2]
            close(observed, 2*math.sqrt(-2*math.log(u))*math.cos(2*math.pi*v),
                  "Normal realization differs", 3e-15)
        mean = math.fsum(observations)/n
        variance = math.fsum((y-mean)**2 for y in observations)/(n-1)
        mean_se = math.sqrt(variance/n)
        variance_se = variance*math.sqrt(2/(n-1))
        halfwidth = t_critical(n-1)*mean_se
        roles = defaultdict(dict)
        projection = []
        for path in sorted(store.glob(unit_prefix + "CONSUMER-*-CANDIDATE.json")):
            data = digest_record(path)["descriptor"]
            task = data["task"]
            q.require(data["result"]["status"] == "Available", f"unavailable value in {path.name}")
            if task["kind"] == "output":
                roles[task["method_owner"]][task["name"]] = data["result"]["value"]
                projection.append([data["task_identity"], data["result"]["value"]])
        q.require(len(roles) == 2, "declared method roster")
        location, dispersion = sorted(roles.values(), key=len, reverse=True)
        for role, expected in [(location, (mean, mean_se)), (dispersion, (variance, variance_se))]:
            close(q.bits(role["estimate"]["bits"]), expected[0], "independent estimator")
            close(q.bits(role["standard_error"]["bits"]), expected[1], "associated statistical SE")
        interval = location["interval95"]
        close(q.bits(interval["lower_bits"]), mean-halfwidth, "independent Student lower")
        close(q.bits(interval["upper_bits"]), mean+halfwidth, "independent Student upper")
        actual_member = q.bits(interval["lower_bits"]) <= 0 <= q.bits(interval["upper_bits"])
        expected_member = mean-halfwidth <= 0 <= mean+halfwidth
        q.require(actual_member == expected_member and interval["closed"], "inclusive coverage")
        task = invocation["task"]["descriptor"]
        scenario = task["scenario"]
        coordinates[scenario].add(task["replicate"])
        per_scenario[scenario].append((mean, variance-4, expected_member))
        evidence.append([generator["task_identity"], packet["address_token"], words, outputs, projection])
    q.require(len({row[1] for row in evidence}) == 8 and total_words == 96, "original stream roster")
    q.require(len(coordinates) == 2 and all(r == {1, 2, 3, 4} for r in coordinates.values()),
              "original scenario/replication identity")
    for row in descriptor["tables"][0]["rows"]:
        data = per_scenario[row["scenario"]]
        for cell, column in zip(row["cells"], zip(*data), strict=True):
            q.require(cell["denominator"] == 4 and cell["status"] == "Available"
                      and cell["uncertainty"] == "NotRequested", "cohort or uncertainty changed")
            close(q.bits(cell["value"]["bits"]), math.fsum(column)/4, "independent report cell")
    return evidence, descriptor["tables"], verify_chain(store)


def capture_cut(driver, binary, folder, source, root, boundary):
    folder.mkdir()
    root.mkdir(mode=0o700)
    cmd = [driver, source, root, NORMAL_LABEL, boundary]
    with (folder / "holder.stderr").open("wb") as error:
        child = subprocess.Popen(cmd, env={"PATH": "/simlang-no-host-runtimes"},
                                 stdout=subprocess.PIPE, stderr=error)
        try:
            q.require(bool(select.select([child.stdout], [], [], 40)[0]), "original cut was not ready")
            line = child.stdout.readline()
            q.require(bool(line), "original holder ended before its durable cut")
            (folder / "holder.stdout").write_bytes(line)
            old = q.inventory(root)
            locked = recovery(binary, folder, source, root, "live-owner")
            q.refusal(locked, "RECOVERY_LIVE_OWNER", 6)
            q.require(q.inventory(root) == old, "live owner refusal modified evidence")
        finally:
            child.kill()
            child.wait(timeout=10)
    (folder / "holder.exit").write_text(f"{child.returncode}\n")
    q.require(child.returncode == -signal.SIGKILL, "actual process SIGKILL not observed")
    q.require(q.inventory(root) == old, "SIGKILL altered acknowledged files")
    return old, json.loads(line)


def recovery(binary, folder, source, root, name, label=NORMAL_LABEL):
    return q.cli(binary, folder, "run", "--recover", str(source), "--root", str(root),
                 "--occurrence", label, name=name)


def main():
    p = argparse.ArgumentParser()
    p.add_argument("--binary", required=True, type=Path)
    p.add_argument("--old-binary", required=True, type=Path)
    p.add_argument("--driver", required=True, type=Path)
    p.add_argument("--evidence", required=True, type=Path)
    args = p.parse_args()
    binary, old_binary, driver, evidence = (v.resolve() for v in
        (args.binary, args.old_binary, args.driver, args.evidence))
    evidence.mkdir()
    source = evidence / "normal.sl"
    source.write_bytes(NORMAL_SOURCE.read_bytes())
    baseline = evidence / "uninterrupted"
    uninterrupted = q.cli(binary, evidence, "run", "--fresh", str(source), "--root", str(baseline),
                          "--occurrence", NORMAL_LABEL, name="uninterrupted")
    expected, tables, _ = verify_normal(baseline, uninterrupted)
    runs = []
    for boundary, expected_units, expected_evaluations in [("producer", 1, 0), ("evaluation", 8, 3)]:
        folder = evidence / boundary
        root = folder / "root"
        before, audit = capture_cut(driver, binary, folder, source, root, boundary)
        store = root / NORMAL_STORE
        old_generators = len(list(store.glob("UNIT-??????-COMMIT.json")))
        old_evaluations = len(list(store.glob("EVALUATION-*-COMMIT.json")))
        old_words = sum(digest_record(path)["descriptor"]["primitive_packet"]["descriptor"]["steps"]
                        for path in store.glob("UNIT-??????-CANDIDATE.json"))
        q.require((old_generators, old_evaluations) == (expected_units, expected_evaluations),
                  f"wrong retained scientific point at {boundary}")
        resumed = recovery(binary, folder, source, root, "resumed")
        actual, recovered_tables, (events, tip) = verify_normal(root, resumed)
        q.require(actual == expected and recovered_tables == tables, f"scientific parity failed at {boundary}")
        after = q.inventory(root)
        q.require(all(after[name] == record for name, record in before.items()), "prior evidence changed")
        completed = recovery(binary, folder, source, root, "first-completed-frontier")
        q.require(completed.returncode == 0 and completed.stdout == resumed.stdout,
                  "completed frontier must return original report bytes")
        complete_inventory = q.inventory(root)
        expected_pair = {
            f"{NORMAL_STORE}/RECOVERY-{events+1:06}-INTENT.json",
            f"{NORMAL_STORE}/RECOVERY-{events+2:06}-COMMIT.json",
        }
        q.require(set(complete_inventory)-set(after) == expected_pair
                  and all(complete_inventory[name] == item for name, item in after.items()),
                  "first completed frontier changed evidence outside its exact recovery pair")
        complete_events, _ = verify_chain(store)
        q.require(complete_events == events+2, "completed frontier did not append one verified pair")
        repeated = recovery(binary, folder, source, root, "repeat-complete")
        q.require(repeated.returncode == 0 and repeated.stdout == resumed.stdout,
                  "repeated completed frontier must emit the original report")
        q.require(q.inventory(root) == complete_inventory,
                  "repeat at the same completed cut re-dispatched or rewrote")
        runs.append(dict(boundary=boundary, process_exit=-9, retained_generators=old_generators,
                         retained_primitive_words=old_words, new_primitive_words=96-old_words,
                         retained_evaluations=old_evaluations, new_evaluations=24-old_evaluations,
                         events=events, tip=tip))

    # A fresh completed original has no recovery events before its first
    # recovery, and retains all scientific file bytes when recovered.
    initial = q.inventory(baseline)
    completed = recovery(binary, evidence, source, baseline, "completed-first-recovery")
    q.require(completed.returncode == 0 and completed.stdout == uninterrupted.stdout,
              "completed original report bytes changed")
    completed_inventory = q.inventory(baseline)
    q.require(len(completed_inventory) == len(initial)+2
              and all(completed_inventory[name] == item for name, item in initial.items()),
              "completed recovery performed scientific work or overwrote evidence")

    source_bytes = source.read_bytes()
    source.write_bytes(source_bytes + b"\n")
    drift = recovery(binary, evidence, source, baseline, "changed-source")
    q.require(drift.returncode == 6 and json.loads(drift.stderr)["code"] == "OCCURRENCE_STORE_INTEGRITY",
              "source drift must be refused")
    source.write_bytes(source_bytes)
    q.require(q.inventory(baseline) == completed_inventory, "drift refusal changed history")
    q.refusal(recovery(binary, evidence, source, baseline, "foreign-label", "different-label"),
              "OCCURRENCE_STORE_INTEGRITY", 6)
    copied = evidence / "other-build"
    old_result = q.cli(old_binary, evidence, "run", "--fresh", str(source), "--root", str(copied),
                       "--occurrence", NORMAL_LABEL, name="original-other-build")
    q.require(old_result.returncode == 0, "adopted cross-build fixture failed")
    previous = q.inventory(copied)
    q.refusal(recovery(binary, evidence, source, copied, "cross-build"), "OCCURRENCE_STORE_INTEGRITY", 6)
    q.require(q.inventory(copied) == previous, "cross-build refusal mutated original")

    damaged_report = baseline / NORMAL_STORE / "REPORT-000001.json"
    original_report = damaged_report.read_bytes()
    altered = json.loads(original_report)
    altered["descriptor"]["tables"][0]["rows"][0]["cells"][0]["denominator"] = 1
    altered["identity"] = q.INSPECT["identity"]("simlang/evaluation/ScientificReport/v1", altered["descriptor"])
    damaged_report.write_text(json.dumps(altered, ensure_ascii=False, separators=(",", ":")))
    damaged = q.inventory(baseline)
    q.refusal(recovery(binary, evidence, source, baseline, "damaged-report"), "RECOVERY_EVALUATION_RECORD", 6)
    q.require(q.inventory(baseline) == damaged, "damaged report refusal modified evidence")
    (evidence / "damaged-original-report.json").write_bytes(damaged_report.read_bytes())
    damaged_report.write_bytes(original_report)

    # Kill the actual release CLI at a visible original open BEGIN.
    interrupted = evidence / "ambiguous"
    cmd = [binary, "run", "--fresh", source, "--root", interrupted, "--occurrence", NORMAL_LABEL]
    child = subprocess.Popen(cmd, env={"PATH": "/simlang-no-host-runtimes"}, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
    begin = interrupted / NORMAL_STORE / "UNIT-000002-BEGIN.json"
    try:
        start = time.monotonic()
        while not begin.exists() and child.poll() is None and time.monotonic()-start < 25:
            time.sleep(.001)
        q.require(begin.is_file() and child.poll() is None, "release CLI did not reach open BEGIN")
    finally:
        if child.poll() is None:
            child.kill()
        output, error = child.communicate(timeout=10)
    (evidence / "ambiguous.stdout").write_bytes(output)
    (evidence / "ambiguous.stderr").write_bytes(error)
    (evidence / "ambiguous.exit").write_text(f"{child.returncode}\n")
    q.require(child.returncode == -9, "release CLI was not actually killed")
    q.require(not begin.with_name("UNIT-000002-COMMIT.json").exists(), "ambiguous fixture missed the open BEGIN")
    saved = q.inventory(interrupted)
    held = recovery(binary, evidence, source, interrupted, "ambiguous-recovery")
    q.refusal(held, "OCCURRENCE_STORE_INTEGRITY", 6)
    q.require(q.inventory(interrupted) == saved, "ambiguous recovery altered original files")
    withheld_source = evidence / "unavailable-sibling.sl"
    withheld_text = q.SOURCE.read_text().replace("replicates = 4", "replicates = 1")
    withheld_text = withheld_text.replace("m = mean(X)", "m = mean(X)\n    d = m - m\n    broken = 1 / d")
    withheld_text = withheld_text.replace("output estimate : Estimate(T) = m",
        "output estimate : Estimate(T) = m\n    output broken_estimate : Estimate(T) = broken")
    withheld_text = withheld_text.replace("Bias = bias(Average.estimate, uncertainty = none)",
        "Bias = bias(Average.estimate, uncertainty = none)\n        UnavailableBias = bias(Average.broken_estimate, uncertainty = none)")
    withheld_source.write_text(withheld_text.replace("table(Bias, RMSE)", "table(Bias, RMSE, UnavailableBias)"))
    withheld_root = evidence / "withheld"
    result = q.cli(binary, evidence, "run", "--fresh", str(withheld_source), "--root", str(withheld_root),
                   "--occurrence", "unavailable-sibling", name="withheld-sibling")
    q.require(result.returncode == 0 and not result.stderr, "known scientific unavailability erased a complete roster")
    withheld_report = json.loads(result.stdout)["descriptor"]
    cells = {c["evaluation_name"]: c for c in withheld_report["tables"][0]["rows"][0]["cells"]}
    q.require(withheld_report["scientific_units_completed"] == 1, "unavailable unit absent from completed population")
    q.require(cells["Bias"]["status"] == cells["RMSE"]["status"] == "Available",
              "unavailable output erased available sibling metrics")
    withheld = cells["UnavailableBias"]
    q.require(withheld["status"] == "Withheld" and withheld["denominator"] is None
              and withheld["reason"] == "UnavailableMandatoryContribution", "unsupported result was admitted")
    closure = digest_record(withheld_root / q.STORE / "UNIT-000001-EVALUATION-CLOSURE.json")
    q.require(closure["descriptor"]["status"] == "CompletedWithUnavailable", "unavailable disposition changed")
    outcome = dict(assertions=q.CHECKS, recovered=runs, case="NormalLocationAndVariance",
                   full_units=8, full_primitive_words=96, full_evaluations=24,
                   completed_store_new_scientific_work=0, actual_ambiguous_kill=-9,\n                   withheld_sibling_units=1, withheld_sibling_cells=1)
    (evidence / "qualification.json").write_text(json.dumps(outcome, indent=2) + "\n")
    print(f"PASS C2 independent assertions: {q.CHECKS}; two process-loss recoveries and byte-identical completed report")


if __name__ == "__main__":
    main()
