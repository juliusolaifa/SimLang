"""Independent source, ordered-row, report and recovery qualification."""
import argparse
from decimal import Decimal, localcontext
from fractions import Fraction
import importlib.util
import json
import math
from pathlib import Path
import select
import signal
import subprocess
import sys

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent / "p6-m1-public-cli"))
spec = importlib.util.spec_from_file_location("common_cli_qualification", sys.path[0] + "/qualify.py")
q = importlib.util.module_from_spec(spec)
spec.loader.exec_module(q)
# The inherited chain reader imports its peer by name.
sys.modules["qualify"] = q
from qualify_recovery import verify_chain

STORE = "results/ordered-regression-responses"
LABEL = "ordered-regression-row-qualification"
MODULI = (4294967087, 4294944443)


def starts(seed, count):
    """Derive full streams from the two primitive recurrences."""
    def dot(row, column, modulus):
        return sum(u * v for u, v in zip(row, column, strict=True)) % modulus

    mat = (
        [[0, 1, 0], [0, 0, 1], [-810728, 1403580, 0]],
        [[0, 1, 0], [0, 0, 1], [-1370589, 0, 527612]],
    )
    jumps = []
    for matrix, modulus in zip(mat, MODULI, strict=True):
        for _ in range(127):
            cols = list(zip(*matrix, strict=True))
            matrix = [[dot(row, col, modulus) for col in cols] for row in matrix]
        jumps.append(matrix)
    word = seed
    for _ in range(50):
        word = (69069 * word + 1) % 2**32
    state = []
    while len(state) < 6:
        word = (69069 * word + 1) % 2**32
        if word < MODULI[1]:
            state.append(word)
    for _ in range(count):
        yield state
        state = [dot(row, state[i*3:i*3+3], MODULI[i])
                 for i, jump in enumerate(jumps) for row in jump]


def packet_values(numerators, eta, model):
    multiplier = q.bits("3df000000d00000b")
    uniforms = [word * multiplier for word in numerators]
    if model == 1:
        return [
            center + math.sqrt(-2 * math.log(u)) * math.cos(2 * math.pi * v)
            for center, u, v in zip(eta, uniforms[::2], uniforms[1::2], strict=True)
        ]
    with localcontext() as ctx:
        ctx.prec = 58
        result = []
        for center, u in zip(eta, uniforms, strict=True):
            rate = Decimal.from_float(center).exp()
            mass = cdf = (-rate).exp()
            quantile = 0
            while cdf < Decimal.from_float(u):
                quantile += 1
                mass *= rate / quantile
                cdf += mass
            result.append(quantile)
        return result


def envelope(path):
    return json.loads(path.read_text())


def read(path):
    return envelope(path)["descriptor"]


def compare(actual, expected, model):
    if model == 1:
        return all(abs(a-b) <= 3e-14 * max(1, abs(b))
                   for a, b in zip(actual, expected, strict=True))
    return actual == expected


def verify(root, result, expected_slope):
    q.require(result.returncode == 0 and not result.stderr, f"CLI failed: {result.stderr!r}")
    store = root / STORE
    reports = sorted(store.glob("REPORT-*.json"))
    q.require(len(reports) == 1 and reports[0].read_bytes() + b"\n" == result.stdout,
              "CLI output differs from one immutable report")
    report = envelope(reports[0])["descriptor"]
    q.require(report["scientific_units_completed"] == 4, "expected complete registered roster")
    schedule = read(store / "SCHEDULE.json")
    units = schedule["units"]
    q.require(len(units) == 4 and len(list(store.glob("EVALUATION-*-COMMIT.json"))) == 8,
              "incorrect generator or evaluation count")
    inputs = {}
    projections = []
    total_words = 0
    actual_cases = set()
    for slot, (unit, initial) in enumerate(zip(units, starts(20260303, 4), strict=True)):
        prefix = unit["record_prefix"]
        record = read(store / f"{prefix}CANDIDATE.json")
        info = record["invocation"]["descriptor"]
        generator = info["task"]["generator_parameters"]
        effect = info["task"]["effect"]["descriptor"]
        task = info["task"]["descriptor"]
        n = generator["count"]
        model = int(Fraction(generator["row_model"]))
        slope = Fraction(generator["row_slope"])
        variance = int(model == 1)
        stride = 1 + variance
        q.require(n in [20, 40] and model in [1, 2] and slope == expected_slope
                  and Fraction(generator["row_intercept"]) == Fraction(1, 2)
                  and task["scenario"] == unit["scenario"] and task["replicate"] == unit["replicate"] == 1
                  and record["task_identity"] == unit["generator_task"]
                  and generator["law"] == "IndependentRows", "wrong source/scenario/row law")
        actual_cases.add((n, model))
        packet = record["primitive_packet"]["descriptor"]
        q.require(packet["slot"] == slot and packet["seed"] == 20260303 and packet["start"] == initial
                  and packet["budget"] == packet["steps"] == packet["offset_end"] == n * stride
                  and packet["offset_start"] == 0 and packet["address_token"] == effect["address_token"]
                  and info["primitive_budget"] == n * stride, "wrong primitive registration or initial state")
        words = []
        state = initial
        for _ in range(n * stride):
            a, b, c, d, e, f = state
            x = (1403580*b - 810728*a) % MODULI[0]
            y = (527612*f - 1370589*d) % MODULI[1]
            words.append((x-y) % MODULI[0] or MODULI[0])
            state = [b, c, x, e, f, y]
        q.require(words == packet["numerators"] and state == packet["end"], "wrong exact primitive progression")
        total_words += len(words)
        predictor = [-1.0] * (n//2) + [1.0] * (n//2)
        eta = [float(Fraction(1, 2) + slope * x) for x in predictor]
        output, = record["outputs"]
        values = [q.bits(bits) for bits in output["descriptor"]["value_bits"]]
        q.require(output["descriptor"]["status"] == "Available" and
                  compare(values, packet_values(words, eta, model), model), "independent row values differ")
        observations = {}
        ports = {}
        for path in sorted(store.glob(prefix + "CONSUMER-*-CANDIDATE.json")):
            consumer = read(path)
            t = consumer["task"]
            q.require(consumer["result"]["status"] == "Available", f"unexpected failure in {path.name}")
            if t["kind"] == "observation":
                observations[t["name"]] = consumer["result"]["value"]["value_bits"]
                proof, = consumer["inputs"]
                grant = proof["descriptor"]["grant"]
                expected_origin = "accepted_generator" if t["name"] == "y" else "verified_source_declaration"
                q.require(grant["kind"] == "internal" and proof["descriptor"]["origin"] == expected_origin,
                          "private generator or fixed predictor custody changed")
            elif t["kind"] == "input":
                proof, = consumer["inputs"]
                grant = proof["descriptor"]["grant"]
                q.require(grant["kind"] == ("public" if t["name"] == "n" else "observed"),
                          "observation/public scope differs")
            elif t["kind"] == "output":
                ports[t["name"]] = consumer["result"]["value"]["bits"]
        q.require([q.bits(x) for x in observations["x"]] == predictor and
                  observations["y"] == output["descriptor"]["value_bits"], "wrong ordered observed carriers")
        q.require(q.bits(ports["predictor"]) == 0 and
                  abs(q.bits(ports["response"]) - math.fsum(values)/n) <= 3e-14,
                  "wrong source method projection")
        inputs[unit["scenario"]] = ports
        projections.append([unit["generator_task"], packet["address_token"], words, observations, ports])
    q.require(actual_cases == {(20, 1), (40, 1), (20, 2), (40, 2)} and total_words == 180,
              "wrong complete scenario or primitive budget")
    for row in report["tables"][0]["rows"]:
        cells = row["cells"]
        amounts = inputs[row["scenario"]]
        for field, cell in zip(["response", "predictor"], cells, strict=True):
            q.require(cell["denominator"] == 1 and cell["status"] == "Available"
                      and cell["value"]["bits"] == amounts[field], "wrong report cohort/value")
    verify_chain(store)
    return projections, report["tables"]


def main():
    p = argparse.ArgumentParser()
    for key in ("binary", "driver", "evidence"):
        p.add_argument("--" + key, type=Path, required=True)
    args = p.parse_args()
    binary, driver, evidence = (item.resolve() for item in (args.binary, args.driver, args.evidence))
    evidence.mkdir()
    adopted = (HERE / "OrderedRegressionResponses.sl").read_text()
    cases = {}
    for name, slope in (("flat", Fraction(0)), ("affine", Fraction(1, 2))):
        source = evidence / (name + ".sl")
        source.write_text(adopted.replace("beta1 : ℝ = 0.5", "beta1 : ℝ = 0") if name == "flat" else adopted)
        root = evidence / name
        result = q.cli(binary, evidence, "run", str(source), "--root", str(root),
                       "--occurrence", LABEL, name=name)
        cases[name] = verify(root, result, slope)
    source = evidence / "affine.sl"
    for name, old, new, code, status in (
        ("blocks", "repeat_blocks(n, -1, 1)", "repeat_blocks(n, 1, -1)", "ROW_SOURCE_SHAPE", 4),
        ("size", "[20, 40]", "[20, 30]", "ROW_PARAMETER_PROFILE", 4),
        ("family", "[1, 2]", "[1, 3]", "ROW_PARAMETER_PROFILE", 4),
        ("variance", "IndependentRows(model, eta, 1)", "IndependentRows(model, eta, 2)", "ROW_SOURCE_SHAPE", 4),
        ("slope", "beta1 : ℝ = 0.5", "beta1 : ℝ = 1", "ROW_PARAMETER_PROFILE", 4),
        ("private-factor", "public(n, model)", "public(n, model, beta1)", "ROW_INFORMATION_SCOPE", 3),
        ("latent-observation", "observe(x, y)", "observe(x, eta, y)", "ROW_SOURCE_SHAPE", 4),
    ):
        refused_source = evidence / f"refuse-{name}.sl"
        root = evidence / f"refuse-{name}"
        q.require(old in adopted, "control must modify the registered source")
        refused_source.write_text(adopted.replace(old, new))
        result = q.cli(binary, evidence, "run", "--fresh", str(refused_source), "--root",
                       str(root), "--occurrence", LABEL, name=f"refuse-{name}")
        q.refusal(result, code, status)
        q.require(not root.exists(), "unsupported parameters wrote an occurrence")
    root = evidence / "recovered"
    root.mkdir(mode=0o700)
    with (evidence / "holder.stderr").open("wb") as error:
        holder = subprocess.Popen([driver, source, root, LABEL, "producer"],
                                  env={"PATH": "/simlang-no-host-runtimes"}, stdout=subprocess.PIPE, stderr=error)
        try:
            q.require(bool(select.select([holder.stdout], [], [], 45)[0]), "no committed interruption cut")
            ready = holder.stdout.readline()
            q.require(bool(ready), "fixture failed before committed interruption cut")
            (evidence / "holder.stdout").write_bytes(ready)
            before = q.inventory(root)
        finally:
            if holder.poll() is None:
                holder.kill()
            holder.wait(timeout=10)
    (evidence / "holder.exit").write_text(f"{holder.returncode}\n")
    q.require(holder.returncode == -signal.SIGKILL and before == q.inventory(root), "incorrect process-loss custody")
    q.require(len(list((root / STORE).glob("UNIT-??????-COMMIT.json"))) == 1, "unexpected retained producer cut")
    recover = ["run", "--recover", str(source), "--root", str(root), "--occurrence", LABEL]
    result = q.cli(binary, evidence, *recover, name="recovered")
    q.require(verify(root, result, Fraction(1, 2)) == cases["affine"], "recovered scientific result differs")
    after = q.inventory(root)
    q.require(all(after[name] == record for name, record in before.items()), "retained original files changed")
    complete = q.cli(binary, evidence, *recover, name="complete")
    complete_inventory = q.inventory(root)
    q.require(complete.returncode == 0 and complete.stdout == result.stdout and
              len(set(complete_inventory) - set(after)) == 2
              and all(complete_inventory[name] == record for name, record in after.items()),
              "completed recovery rebuilt scientific evidence")
    repeat = q.cli(binary, evidence, *recover, name="repeat")
    q.require(repeat.returncode == 0 and repeat.stdout == result.stdout
              and q.inventory(root) == complete_inventory, "completed recovery did not remain idempotent")
    qualification = {"assertions": q.CHECKS, "completed_fixture_units": 12, "response_values": 360,
                     "primitive_words": 540, "evaluation_contributions": 24, "fits": 0,
                     "sigkill_exit": holder.returncode, "retained_original_units": 1}
    (evidence / "qualification.json").write_text(json.dumps(qualification, indent=2) + "\n")
    print(f"PASS S3A independent public CLI assertions: {q.CHECKS}; 12 units, 360 rows, "
          "540 primitive words, actual SIGKILL and same-binding recovery")


if __name__ == "__main__":
    main()
