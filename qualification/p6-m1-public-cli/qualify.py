"""Independently check compiled native CLI results and retained original evidence."""

import argparse
import hashlib
import json
import math
from pathlib import Path
import runpy
import struct
import subprocess

PROJECT = Path(__file__).resolve().parents[2]
INSPECT = runpy.run_path(str(PROJECT / "tools/p6_m1_recovery_inspect.py"))
SOURCE = PROJECT / "native/examples/SampleMeanDemo.sl"
STORE = "results/sample-mean-demo"
LABEL = "m1-public-mean"
CHECKS = 0


def require(condition, message):
    global CHECKS
    CHECKS += 1
    if not condition:
        raise AssertionError(message)


def sha(data):
    return hashlib.sha256(data).hexdigest()


def bits(value):
    return struct.unpack(">d", bytes.fromhex(value))[0]


def inventory(root):
    return {
        path.relative_to(root).as_posix(): [path.stat().st_ino, sha(path.read_bytes())]
        for path in sorted(root.rglob("*")) if path.is_file()
    }


def cli(binary, cwd, *args, configuration=None, name):
    env = {"PATH": "/simlang-no-host-runtimes"}
    if configuration:
        env.update(configuration)
    result = subprocess.run([binary, *args], cwd=cwd, env=env, capture_output=True, timeout=90)
    (cwd / f"{name}.stdout").write_bytes(result.stdout)
    (cwd / f"{name}.stderr").write_bytes(result.stderr)
    (cwd / f"{name}.exit").write_text(f"{result.returncode}\n")
    return result


def refusal(result, code, exit_code):
    require(result.returncode == exit_code, f"{code}: unexpected exit or diagnostic {result.stderr!r}")
    require(result.stdout == b"", f"{code}: refused command emitted a report")
    require(json.loads(result.stderr)["code"] == code, f"{code}: diagnostic changed")


def verify_mean_report(root, result):
    require(result.returncode == 0 and not result.stderr, f"CLI failed: {result.stderr!r}")
    store = root / STORE
    reports = list(store.glob("REPORT-*.json"))
    require(len(reports) == 1, "expected exactly one immutable report")
    require(result.stdout == reports[0].read_bytes() + b"\n", "CLI did not emit the original report")
    report = json.loads(result.stdout)
    descriptor = report["descriptor"]
    require(descriptor["scientific_units_completed"] == 4, "four scientific units required")
    require(len(list(store.glob("UNIT-*-EVALUATION-CLOSURE.json"))) == 4, "missing closures")
    require(len(list(store.glob("EVALUATION-*-COMMIT.json"))) == 8, "wrong contribution count")
    slots = set()
    means = []
    for unit in range(1, 5):
        candidate, raw, _ = INSPECT["read_record"](store / f"UNIT-{unit:06}-CANDIDATE.json")
        cut = json.loads((store / f"UNIT-{unit:06}-COMMIT.json").read_bytes())["descriptor"]
        require(cut["payload"]["sha256"] == sha(raw), "candidate lacks its committed payload link")
        data = candidate["descriptor"]
        packet = data["primitive_packet"]["descriptor"]
        slots.add(packet["slot"])
        actual = [bits(x) for x in data["outputs"][0]["descriptor"]["value_bits"]]
        require(len(actual) == 4, "four committed observations required")
        require(packet["steps"] == 8 and len(packet["numerators"]) == 8, "wrong primitive budget")
        state = packet["start"]
        numerators = []
        for _ in range(8):
            a, b, c, d, e, f = state
            x = (1403580 * b - 810728 * a) % 4294967087
            y = (527612 * f - 1370589 * d) % 4294944443
            numerators.append((x - y) % 4294967087 or 4294967087)
            state = [b, c, x, e, f, y]
        require(state == packet["end"] and numerators == packet["numerators"], "independent RNG transition mismatch")
        uniforms = [x * bits("3df000000d00000b") for x in numerators]
        for index, observation in enumerate(actual):
            u, v = uniforms[2*index:2*index+2]
            expected_observation = math.sqrt(-2 * math.log(u)) * math.cos(2 * math.pi * v)
            require(math.isclose(observation, expected_observation, rel_tol=2e-15, abs_tol=2e-15),
                    "independent Normal transformation disagrees")
        means.append(math.fsum(actual) / 4)
    require(len(slots) == 4, "registered units reused an assigned stream")
    cells = descriptor["tables"][0]["rows"][0]["cells"]
    require([c["evaluation_name"] for c in cells] == ["Bias", "RMSE"], "wrong report cells")
    expected = [math.fsum(means) / 4, math.sqrt(math.fsum(x*x for x in means) / 4)]
    for cell, reference in zip(cells, expected, strict=True):
        require(cell["status"] == "Available" and cell["denominator"] == 4, "wrong scientific cohort")
        require(math.isclose(bits(cell["value"]["bits"]), reference, rel_tol=2e-15, abs_tol=2e-15),
                "independent report arithmetic disagrees")
    return report


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--binary", required=True, type=Path)
    parser.add_argument("--evidence", required=True, type=Path)
    parser.add_argument("--recovery-enabled", action="store_true")
    args = parser.parse_args()
    binary = args.binary.resolve()
    evidence = args.evidence.resolve()
    evidence.mkdir(parents=True, exist_ok=False)
    source = evidence / "study.sl"
    source.write_bytes(SOURCE.read_bytes())
    discovery = json.loads(cli(binary, evidence, "capabilities", name="capabilities").stdout)
    require(discovery["ordinary_run_enabled"] and discovery["explicit_fresh_serial_cli"], "fresh capability disclosure")
    require(discovery["same_binding_recovery"] is args.recovery_enabled, "public recovery capability disclosure")

    root = evidence / "ordinary"
    env = {"SIMLANG_RUN_ROOT": str(root), "SIMLANG_RUN_OCCURRENCE": LABEL}
    plain = cli(binary, evidence, "run", "study.sl", "--study", "SampleMeanDemo",
                configuration=env, name="ordinary")
    ordinary = verify_mean_report(root, plain)
    inspection = INSPECT["inspect"](source=source, root=root, engine=binary, occurrence=LABEL, study="SampleMeanDemo")
    require(inspection["state"] == "CompleteReportVerified", "independent original custody inspection failed")
    (evidence / "ordinary-inspection.json").write_text(json.dumps(inspection, indent=2) + "\n")
    saved = inventory(root)
    refusal(cli(binary, evidence, "run", "study.sl", configuration=env, name="existing"),
            "CLI_ROOT_IO", 5)
    require(inventory(root) == saved, "ordinary conflict modified existing science")

    fresh_root = evidence / "explicit"
    explicit = cli(binary, evidence, "run", "--fresh", str(source), "--root", str(fresh_root),
                   "--occurrence", LABEL, "--study", "SampleMeanDemo", name="explicit")
    explicit_report = verify_mean_report(fresh_root, explicit)
    require(explicit_report["descriptor"]["tables"] == ordinary["descriptor"]["tables"],
            "ordinary configured invocation differs scientifically from explicit fresh")
    refusal(cli(binary, evidence, "run", "study.sl", name="missing-context"),
            "NATIVE_EXECUTION_UNAVAILABLE", 4)
    refusal(cli(binary, evidence, "run", "study.sl", "--root", str(evidence / "uncreated"),
                configuration=env, name="partial-options"), "CLI_FRESH_SCOPE", 2)
    require(not (evidence / "uncreated").exists(), "partial selection wrote a root")
    refusal(cli(binary, evidence, "run", "--fresh", str(source), "--root", str(evidence / "wrong-study"),
                "--occurrence", LABEL, "--study", "OtherStudy", name="wrong-study"), "STUDY_SELECTION", 3)
    require(not (evidence / "wrong-study").exists(), "unknown study wrote a root")
    print(f"PASS C1 independent assertions: {CHECKS}; 8 scientific units; 64 primitive words; 16 evaluations")
    (evidence / "qualification.json").write_text(json.dumps({
        "assertions": CHECKS, "scientific_units": 8, "primitive_words": 64, "evaluations": 16,
        "ordinary_report": ordinary["identity"], "explicit_report": explicit_report["identity"]
    }, indent=2) + "\n")


if __name__ == "__main__":
    main()
