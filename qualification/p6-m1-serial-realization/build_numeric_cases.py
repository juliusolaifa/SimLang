#!/usr/bin/env python3
"""Deterministic preregistered inputs, independent of all candidate outputs."""
from __future__ import annotations

import csv
import math
from pathlib import Path
import struct
import sys


def bits(value):
    return struct.pack(">d", float(value)).hex()


def rows():
    result = []
    def add(name, operation, values, *, rounded=False, code="", purpose=""):
        result.append((name, operation, ",".join(map(bits, values)),
                       "true" if rounded else "false",
                       "refusal" if code else "available", code, purpose))

    dfs = [0.25, 0.5, math.nextafter(1.0, 0.0), 1.0,
           math.nextafter(1.0, 2.0), math.nextafter(2.0, 1.0), 2.0,
           math.nextafter(2.0, 3.0), 3.0, 7.0, 30.0, 100.0, 1000.0, 10000.0]
    probabilities = [2.0**-32, 2.0**-20, 0.025, 0.125,
                     math.nextafter(0.5, 0.0), 0.5 - 2.0**-52, 0.5,
                     0.5 + 2.0**-52, math.nextafter(0.5, 1.0),
                     0.875, 0.975, 1.0 - 2.0**-20, 1.0 - 2.0**-32]
    for i, df in enumerate(dfs):
        for j, p in enumerate(probabilities):
            add(f"student_{i:02d}_{j:02d}", "student-t", [df, p],
                purpose="df boundaries, inverse tails, special-case neighbors, median sign")
    for name, df, p, code in [
        ("df_below", math.nextafter(0.25, 0), .5, "QUANTILE_NUMERICAL_SCOPE"),
        ("df_above", math.nextafter(10000.0, math.inf), .5, "QUANTILE_NUMERICAL_SCOPE"),
        ("p_below", 3, math.nextafter(2.0**-32, 0), "QUANTILE_NUMERICAL_SCOPE"),
        ("p_above", 3, math.nextafter(1-2.0**-32, 1), "QUANTILE_NUMERICAL_SCOPE"),
        ("df_zero", 0, .5, "QUANTILE_INPUT"),
        ("p_zero", 3, 0, "QUANTILE_INPUT"),
        ("p_one", 3, 1, "QUANTILE_INPUT"),
        ("df_infinite", math.inf, .5, "NUMERIC_INPUT"),
        ("p_nan", 3, math.nan, "NUMERIC_INPUT")]:
        add("student_" + name, "student-t", [df, p], code=code, purpose="exact scope refusal")

    uniforms = [(2.0**-32, 2.0**-32), (.5, .125), (.5, .25),
                (.5, math.nextafter(.25, 1)), (math.nextafter(1.0, 0), .5),
                (2.0**-1074, .75), (.125, math.nextafter(1.0, 0)),
                (2.0**-1022, .375)]
    for i, mean in enumerate([-1e6, 0, 1e6]):
        for j, variance in enumerate([2.0**-30, 1, 1e6]):
            for k, pair in enumerate(uniforms):
                add(f"normal_{i}_{j}_{k}", "normal", [mean, variance, *pair],
                    purpose="parameter bounds, cancellation, subnormal and near-one uniforms")
    for name, values, code in [
        ("mean_outside", [math.nextafter(1e6, math.inf), 1, .5, .5], "RC2_LAW_NUMERICAL_SCOPE"),
        ("variance_below", [0, math.nextafter(2.0**-30, 0), .5, .5], "RC2_LAW_NUMERICAL_SCOPE"),
        ("variance_above", [0, math.nextafter(1e6, math.inf), .5, .5], "RC2_LAW_NUMERICAL_SCOPE"),
        ("variance_zero", [0, 0, .5, .5], "NORMAL_INPUT"),
        ("u_zero", [0, 1, 0, .5], "NORMAL_INPUT"),
        ("v_one", [0, 1, .5, 1], "NORMAL_INPUT"),
        ("infinite", [math.inf, 1, .5, .5], "NUMERIC_INPUT")]:
        add("normal_" + name, "normal", values, code=code, purpose="exact scope refusal")

    small = 2.0**-1074
    for name, values, code in [
        ("one", [1], ""), ("signed_zero", [-0.0, 0.0], ""),
        ("ordered_cancellation_a", [1e16, 1, -1e16], ""),
        ("ordered_cancellation_b", [1e16, -1e16, 1], ""),
        ("large_cancel", [1e308, -1e308, 3, -3], ""),
        ("dyadics", [1/8, -3/8, 5/8, 7/8], ""),
        ("subnormal", [small, small, small, small], ""),
        ("overflow", [1e308, 1e308], "NONFINITE_REPRESENTATION"),
        ("underflow", [small, 0], "NONZERO_UNDERFLOW"),
        ("empty", [], "MEAN_INPUT"),
        ("nan", [0, math.nan], "NUMERIC_INPUT"),
        ("max_count", [float(i % 7 - 3) for i in range(4096)], ""),
        ("over_count", [1.0] * 4097, "REDUCTION_RESOURCE")]:
        add("mean_" + name, "mean", values, code=code, purpose="ordered reduction and representation boundary")
    for name, values, rounded, code in [
        ("two", [1, 3], False, ""),
        ("constant", [3, 3, 3, 3], False, ""),
        ("rounded_constant", [3, 3, 3, 3], True, "UNRESOLVED_ZERO_SD"),
        ("near_constant", [1, math.nextafter(1, 2), 1, math.nextafter(1, 0)], True, ""),
        ("huge_finite", [1e308, -1e308], False, ""),
        ("huge_overflow", [sys.float_info.max, -sys.float_info.max], False, "NONFINITE_REPRESENTATION"),
        ("subnormal_nonzero", [0, small], False, ""),
        ("subnormal_underflow", [0, small, 0, 0], False, "NONZERO_UNDERFLOW"),
        ("large_offset", [1e12, 1e12 + .25, 1e12 - .25, 1e12 + .5], False, ""),
        ("one", [1], False, "SD_INPUT"),
        ("nan", [0, math.nan], False, "NUMERIC_INPUT"),
        ("max_count", [float(i % 7 - 3) for i in range(4096)], False, ""),
        ("over_count", [1.0] * 4097, False, "REDUCTION_RESOURCE")]:
        add("sd_" + name, "sd", values, rounded=rounded, code=code,
            purpose="scaled sample SD, all-equal evidence, extrema and resource bound")
    assert len(result) <= 350 and len({row[0] for row in result}) == len(result)
    return result


def write(path):
    with Path(path).open("w", newline="", encoding="utf-8") as stream:
        writer = csv.writer(stream, delimiter="\t", lineterminator="\n")
        writer.writerow(["id", "operation", "args_bits", "rounded", "expectation", "code", "purpose"])
        writer.writerows(rows())


if __name__ == "__main__":
    write(sys.argv[1] if len(sys.argv) == 2 else Path(__file__).with_name("numeric_cases.tsv"))
