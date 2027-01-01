#!/usr/bin/env python3
"""Independent exact-integer R01 oracle; no scientific sampling or network.

Jump powers are derived directly from the one-step recurrence at exponent
slot * 2**127 + offset.  No frozen or native jump matrix is imported.  Uniform
bits are obtained by exact rational round-to-nearest-even, not host floating
point multiplication.  Optional frozen-R evidence gives a third comparison.
"""

from __future__ import annotations

import argparse
import csv
import hashlib
import json
from pathlib import Path
import re
import subprocess
import sys


HERE = Path(__file__).resolve().parent
MODULI = (4294967087, 4294944443)
TRANSITIONS = (
    ((0, 1, 0), (0, 0, 1), (-810728, 1403580, 0)),
    ((0, 1, 0), (0, 0, 1), (-1370589, 0, 527612)),
)
VECTOR_KEYS = ("seed", "slot", "offset", "count", "start", "numerators", "uniform_bits", "end")
MAX_TOTAL_WORDS = 1500


class VerificationError(Exception):
    pass


def require(condition: bool, message: str) -> None:
    if not condition:
        raise VerificationError(message)


def load_cases(path: Path) -> list[dict]:
    with path.open(encoding="utf-8", newline="") as handle:
        reader = csv.DictReader(handle, delimiter="\t")
        require(reader.fieldnames == ["id", "seed", "slot", "offset", "count", "purpose"],
                "RNG case table schema differs")
        cases = list(reader)
    require(bool(cases), "RNG case table is empty")
    seen = set()
    for row in cases:
        require(re.fullmatch(r"[a-z][a-z0-9_]*", row["id"]) is not None,
                "Invalid RNG fixture identifier")
        require(row["id"] not in seen, f"Duplicate RNG fixture {row['id']}")
        seen.add(row["id"])
        for field, upper in (("seed", 2147483647), ("slot", 999999),
                             ("offset", 2147483647), ("count", 100000)):
            text = row[field]
            require(re.fullmatch(r"0|[1-9][0-9]*", text) is not None,
                    f"{row['id']}: noncanonical {field}")
            row[field] = int(text)
            require(0 <= row[field] <= upper, f"{row['id']}: {field} outside profile")
        require(row["offset"] + row["count"] <= 2147483647,
                f"{row['id']}: consumption outside offset profile")
    # Three engines, each evaluating precisely these requests.  Large offsets
    # use matrix powers and do not emit the skipped primitive sequence.
    require(3 * sum(row["count"] for row in cases) <= MAX_TOTAL_WORDS,
            "Three-engine primitive-word qualification budget exceeded")
    return cases


def matrix_product(a: tuple, b: tuple, modulus: int) -> tuple:
    return tuple(tuple(sum(a[i][k] * b[k][j] for k in range(3)) % modulus
                       for j in range(3)) for i in range(3))


def transition_power_vector(matrix: tuple, exponent: int, vector: tuple,
                            modulus: int) -> tuple:
    """Exact repeated squaring, directly from a one-step transition."""
    while exponent:
        if exponent & 1:
            vector = tuple(sum(matrix[i][j] * vector[j] for j in range(3)) % modulus
                           for i in range(3))
        exponent >>= 1
        if exponent:
            matrix = matrix_product(matrix, matrix, modulus)
    return vector


def initial_state(seed: int) -> tuple[tuple, list[dict]]:
    state = seed
    for _ in range(50):
        state = (69069 * state + 1) % (1 << 32)
    words, rejected = [], []
    for index in range(6):
        state = (69069 * state + 1) % (1 << 32)
        while state >= MODULI[1]:
            rejected.append({"word_index": index, "candidate": state})
            state = (69069 * state + 1) % (1 << 32)
        words.append(state)
    return tuple(words), rejected


def rational_binary64_bits(numerator: int, denominator: int) -> int:
    """Nearest-even encoding for the strictly positive normal values here."""
    require(numerator > 0 and denominator > 0, "Nonpositive binary64 oracle input")
    exponent = numerator.bit_length() - denominator.bit_length()
    if ((numerator < denominator << exponent) if exponent >= 0
            else (numerator << -exponent < denominator)):
        exponent -= 1
    require(-1022 <= exponent <= 1023, "Binary64 oracle input outside normal profile")
    shift = 52 - exponent
    scaled_numerator = numerator << max(shift, 0)
    scaled_denominator = denominator << max(-shift, 0)
    significand, remainder = divmod(scaled_numerator, scaled_denominator)
    twice_remainder = remainder * 2
    if twice_remainder > scaled_denominator or (
            twice_remainder == scaled_denominator and significand & 1):
        significand += 1
    if significand == 1 << 53:
        significand >>= 1
        exponent += 1
    require(1 << 52 <= significand < 1 << 53, "Binary64 significand outside profile")
    return ((exponent + 1023) << 52) | (significand - (1 << 52))


def represented_fraction(bits: int) -> tuple[int, int]:
    significand = (1 << 52) | (bits & ((1 << 52) - 1))
    exponent = ((bits >> 52) & 0x7FF) - 1023 - 52
    return significand << max(exponent, 0), 1 << max(-exponent, 0)


def expected_vector(case: dict) -> tuple[dict, list[dict]]:
    master, rejected = initial_state(case["seed"])
    exponent = (case["slot"] << 127) + case["offset"]
    first = transition_power_vector(TRANSITIONS[0], exponent, master[:3], MODULI[0])
    second = transition_power_vector(TRANSITIONS[1], exponent, master[3:], MODULI[1])
    start = first + second
    # The represented reciprocal is derived from its exact rational definition.
    norm_bits = rational_binary64_bits(1, MODULI[0] + 1)
    norm_numerator, norm_denominator = represented_fraction(norm_bits)
    numerators, uniform_bits = [], []
    for _ in range(case["count"]):
        x = (1403580 * first[1] - 810728 * first[0]) % MODULI[0]
        y = (527612 * second[2] - 1370589 * second[0]) % MODULI[1]
        k = 1 + (x - y - 1) % MODULI[0]
        numerators.append(k)
        bits = rational_binary64_bits(k * norm_numerator, norm_denominator)
        uniform_bits.append(f"{bits:016x}")
        first, second = first[1:] + (x,), second[1:] + (y,)
    result = {field: case[field] for field in ("seed", "slot", "offset", "count")}
    result.update(start=list(start), numerators=numerators,
                  uniform_bits=uniform_bits, end=list(first + second))
    return result, rejected


def compare_vector(actual: object, expected: dict, label: str) -> int:
    require(isinstance(actual, dict) and set(actual) == set(VECTOR_KEYS),
            f"{label}: vector schema differs")
    comparisons = 0
    for key in VECTOR_KEYS:
        left, right = actual[key], expected[key]
        if isinstance(right, list):
            require(isinstance(left, list) and len(left) == len(right),
                    f"{label}.{key}: wrong vector shape")
            for index, (value, target) in enumerate(zip(left, right)):
                require(type(value) is type(target) and value == target,
                        f"{label}.{key}[{index}]: {value!r} != {target!r}")
                comparisons += 1
        else:
            require(type(left) is int and left == right,
                    f"{label}.{key}: {left!r} != {right!r}")
            comparisons += 1
    return comparisons


def run_example(executable: Path, arguments: list[str]) -> subprocess.CompletedProcess:
    try:
        return subprocess.run([str(executable), *arguments], check=False,
                              capture_output=True, text=True, encoding="utf-8", timeout=30)
    except (OSError, subprocess.TimeoutExpired, UnicodeError) as error:
        raise VerificationError(f"Cannot invoke RNG example: {error}") from error


def write_report(path: Path, report: dict) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(report, indent=2, sort_keys=True) + "\n", encoding="utf-8")


def verify(args: argparse.Namespace) -> dict:
    cases = load_cases(args.cases)
    executable = args.executable.resolve(strict=True)
    r_vectors = None
    r_source = None
    if args.r_reference is not None:
        r_source = json.loads(args.r_reference.read_text(encoding="utf-8"))
        require(r_source.get("schema") == "SimLang-P6-M1-FrozenRNGReference-v1",
                "Frozen-R RNG reference schema differs")
        require(r_source.get("reference", {}).get("version") == "0.0.0.9214",
                "Wrong frozen-R package version")
        require(r_source.get("case_table_sha256") == hashlib.sha256(args.cases.read_bytes()).hexdigest(),
                "Frozen-R RNG case table identity differs")
        require(r_source.get("reference", {}).get("source_sha256", {}).get(
                    "SimLang/inst/provenance/integrated-source.sha256") ==
                "78d8190c4015164b357052a5e2cff0700b9baa082b3a4d2271d0855f38d20883",
                "Wrong frozen-R source manifest")
        require(r_source.get("scientific_simulations") == 0 and r_source.get("fit_attempts") == 0,
                "Frozen-R RNG reference scope differs")
        require(r_source.get("primitive_words") == sum(row["count"] for row in cases),
                "Frozen-R primitive count differs")
        require(isinstance(r_source.get("cases"), list), "Frozen-R cases missing")
        r_vectors = {item["id"]: item["vector"] for item in r_source["cases"]}
        require(len(r_vectors) == len(r_source["cases"]) == len(cases) and
                set(r_vectors) == {row["id"] for row in cases}, "Frozen-R case set differs")

    checked, comparisons, retained = [], 0, {}
    for case in cases:
        expected, rejected = expected_vector(case)
        invocation = [str(case[key]) for key in ("seed", "slot", "offset", "count")]
        process = run_example(executable, invocation)
        require(process.returncode == 0 and not process.stderr.strip(),
                f"{case['id']}: native vector failed: {process.returncode} {process.stderr}")
        try:
            actual = json.loads(process.stdout)
        except json.JSONDecodeError as error:
            raise VerificationError(f"{case['id']}: native output is not one JSON value") from error
        comparisons += compare_vector(actual, expected, f"Rust.{case['id']}")
        if r_vectors is not None:
            comparisons += compare_vector(r_vectors[case["id"]], expected, f"R.{case['id']}")
        if case["id"] == "initializer_rejection":
            require(rejected == [{"word_index": 3, "candidate": 4294947177}],
                    "Initializer rejection branch fixture changed")
        retained[case["id"]] = actual
        checked.append({"id": case["id"], "request": invocation, "status": "PASS",
                        "initializer_rejections": rejected,
                        "oracle": expected, "native": actual})

    # These are relationships among separately returned native requests, not an
    # extra native draw.  They detect slot/offset or endpoint interchange.
    require(retained["sample_mean_prefix"]["end"] ==
            retained["sample_mean_continuation"]["start"], "Adjacent native slices do not join")
    require(retained["sample_mean_continuation"]["end"] ==
            retained["sample_mean_join"]["start"] == retained["sample_mean_join"]["end"],
            "Empty native endpoint differs from joined slices")

    invalid = [
        ([], "USAGE"),
        (["1", "0", "0"], "USAGE"),
        (["-1", "0", "0", "0"], "INTEGER"),
        (["2147483648", "0", "0", "0"], "INTEGER"),
        (["1", "1000000", "0", "0"], "INTEGER"),
        (["1", "0", "2147483648", "0"], "INTEGER"),
        (["1", "0", "0", "100001"], "INTEGER"),
        (["1.0", "0", "0", "0"], "INTEGER"),
        (["1", "0", "2147483647", "1"], "BUDGET"),
    ]
    refusals = []
    for arguments, code in invalid:
        process = run_example(executable, arguments)
        require(process.returncode == 2 and not process.stdout.strip(),
                f"Invalid RNG request {arguments!r} emitted output or wrong exit status")
        try:
            diagnostic = json.loads(process.stderr)
        except json.JSONDecodeError as error:
            raise VerificationError(f"Invalid RNG request {arguments!r} lacks JSON diagnostic") from error
        require(isinstance(diagnostic, dict) and diagnostic.get("code") == code and
                isinstance(diagnostic.get("message"), str),
                f"Invalid RNG request {arguments!r} has wrong diagnostic")
        refusals.append({"arguments": arguments, "expected_code": code,
                         "diagnostic": diagnostic, "status": "PASS"})
    words = sum(row["count"] for row in cases)
    return {
        "schema": "SimLang-P6-M1-RNGVerification-v1", "status": "PASS",
        "case_table_sha256": hashlib.sha256(args.cases.read_bytes()).hexdigest(),
        "executable_sha256": hashlib.sha256(executable.read_bytes()).hexdigest(),
        "frozen_r_reference_sha256": (hashlib.sha256(args.r_reference.read_bytes()).hexdigest()
                                      if args.r_reference is not None else None),
        "frozen_r_compared": r_vectors is not None,
        "requests": len(cases), "refusals": len(refusals),
        "exact_value_comparisons": comparisons,
        "primitive_words_per_engine": words,
        "primitive_words_all_engines": words * (3 if r_vectors is not None else 2),
        "primitive_word_limit": MAX_TOTAL_WORDS,
        "large_offsets": "direct transition exponentiation; skipped words not emitted",
        "uniform_bits": "exact rational nearest-even rounding of represented reciprocal product",
        "normalization_bits": f"{rational_binary64_bits(1, MODULI[0] + 1):016x}",
        "scientific_simulations": 0, "fit_attempts": 0,
        "cases": checked, "invalid_requests": refusals,
    }


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--executable", type=Path, required=True,
                        help="Built rng_vectors example executable (not cargo)")
    parser.add_argument("--cases", type=Path, default=HERE / "rng_cases.tsv")
    parser.add_argument("--r-reference", type=Path,
                        help="Output of export_r_rng.R; required in full qualification")
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    try:
        report = verify(args)
    except (VerificationError, OSError, ValueError, KeyError, TypeError) as error:
        write_report(args.output, {"schema": "SimLang-P6-M1-RNGVerification-v1",
                                  "status": "FAIL", "error": str(error)})
        print(f"FAIL RNG qualification: {error}", file=sys.stderr)
        return 1
    write_report(args.output, report)
    print(f"PASS RNG: {report['requests']} requests, {report['refusals']} controlled refusals, "
          f"{report['exact_value_comparisons']} exact values, "
          f"{report['primitive_words_all_engines']}/{MAX_TOTAL_WORDS} total primitive words")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
