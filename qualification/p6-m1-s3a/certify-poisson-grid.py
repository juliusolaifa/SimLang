"""Check every inverse-CDF cutoff using rational outward bounds."""
import re
from fractions import Fraction as Q
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
M = 4294967087
STEP = Q(float.fromhex("0x1.000000d00000bp-32"))
# Includes both binary64 uniform rounding and the frozen R eight-epsilon guard.
GUARD = Q(9, 2**52)
RATES = [Q(1), Q(float.fromhex("0x1.a61298e1e069cp+0")),
         Q(float.fromhex("0x1.5bf0a8b145769p+1"))]


def positive_exp(x):
    term = total = Q(1)
    for j in range(1, 49):
        term = term * x / j
        total += term
    next_term = term * x / 49
    return total, total + next_term / (1 - x / 50)


def rational_bounds(eta, rate):
    lower, upper = positive_exp(eta)
    lo, hi = min(lower, rate), max(upper, rate)
    # Round the rate enclosure outwards before the second exponential.
    grid = 10**65
    lo, hi = Q((lo * grid).__floor__(), grid), Q((hi * grid).__ceil__(), grid)
    return lo, hi


def prove():
    rust = (ROOT / "native/crates/simlang-engine/src/ordered_rows.rs").read_text()
    table = rust.split("const POISSON_CUTOFFS:", 1)[1].split("#[derive", 1)[0]
    cutoffs = [list(map(int, re.findall(r"\d{6,}", child)))
               for child in re.findall(r"&\[([^]]+)\]", table)[1:]]
    if len(cutoffs) != 3:
        raise ValueError("expected exactly three production cutoff tables")
    controls = []
    minimum = Q(1)
    for group, (rate, table) in enumerate(zip(RATES, cutoffs, strict=True)):
        lam_lo, lam_hi = rational_bounds(Q(group, 2), rate)
        p_lo, p_hi = 1 / positive_exp(lam_hi)[1], 1 / positive_exp(lam_lo)[0]
        sum_lo, sum_hi = Q(0), Q(0)
        assert table[-1] == M and table == sorted(set(table))
        for k, boundary in enumerate(table):
            sum_lo, sum_hi = sum_lo + p_lo, sum_hi + p_hi
            dp = sum_lo - STEP * boundary
            assert dp > GUARD, (group, k, "lower")
            minimum = min(minimum, dp)
            controls.append((group, boundary, k))
            if boundary < M:
                dp = STEP * (boundary + 1) - sum_hi
                assert dp > GUARD, (group, k, "upper")
                minimum = min(minimum, dp)
                controls.append((group, boundary+1, k+1))
            p_lo, p_hi = p_lo * lam_lo / (k+1), p_hi * lam_hi / (k+1)
    print(f"PASS exact rational CDF bounds for all {sum(map(len, cutoffs))} cutoffs, "
          f"{len(controls)} endpoint controls; minimum separation {float(minimum):.16g}")
    return controls


if __name__ == "__main__":
    prove()
