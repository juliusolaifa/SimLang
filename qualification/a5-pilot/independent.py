"""Read-only independent checks of already recorded RNG and reference evidence."""
import csv
from fractions import Fraction as F
from pathlib import Path
import struct
import sys

def rows(path):
    with Path(path).open(newline="") as f:
        return list(csv.DictReader(f, delimiter="\t"))

def matmul(a, b, m):
    return tuple(tuple(sum(a[i][k] * b[k][j] for k in range(3)) % m
                       for j in range(3)) for i in range(3))

def apply_power(a, exponent, v, m):
    while exponent:
        if exponent & 1:
            v = tuple(sum(x * y for x, y in zip(row, v)) % m for row in a)
        a = matmul(a, a, m)
        exponent >>= 1
    return v

def master(seed):
    state = seed
    for _ in range(50):
        state = (69069 * state + 1) % 2**32
    out = []
    while len(out) < 6:
        state = (69069 * state + 1) % 2**32
        if state < 4294944443:
            out.append(state)
    return tuple(out)

def integers(v):
    return tuple(map(int, v.split(",")))

def verify_streams(path):
    m, n = 4294967087, 4294944443
    a = ((0, 1, 0), (0, 0, 1), (-810728, 1403580, 0))
    b = ((0, 1, 0), (0, 0, 1), (-1370589, 0, 527612))
    inputs = rows(path)
    seen = set()
    count = 0
    for r in inputs:
        index, offset = int(r["scientific_slot"]), int(r["stream_slot"])
        assert offset == 2 * index + (r["component"] == "Y") and offset not in seen, r
        seen.add(offset)
        assert r["component"] in ("B", "Y") and int(r["seed"]) == 20260505, r
        seed = master(int(r["seed"]))
        u = apply_power(a, offset * 2**127, seed[:3], m)
        v = apply_power(b, offset * 2**127, seed[3:], n)
        assert u + v == integers(r["start"]), (index, r["component"], "start")
        nums = integers(r["numerators"])
        assert len(nums) == int(r["used"]), r
        # Verify the recorded stream path by exact modular recurrence.
        # This checks existing numerators and does not initialize or advance
        # a native scientific cursor or make an additional sample.
        for recorded in nums:
            x = (1403580 * u[1] - 810728 * u[0]) % m
            y = (527612 * v[2] - 1370589 * v[0]) % n
            assert recorded == 1 + (x - y - 1) % m, (index, r["component"], "numerator")
            u, v = u[1:] + (x,), v[1:] + (y,)
        assert u + v == integers(r["end"]), (index, r["component"], "end")
        count += len(nums)
    assert inputs
    print(f"Exact integer audit of {len(inputs)} retained stream receipts and {count} retained numerators.")

def number(v):
    return F.from_float(struct.unpack(">d", bytes.fromhex(v))[0])

def exceeds(poly, lower, upper):
    c0, c1, c2 = poly
    points = [lower, upper]
    if c2 > 0 and lower < -c1 / (2 * c2) < upper:
        points.append(-c1 / (2 * c2))
    return all(c0 + x * (c1 + x * c2) >= 0 for x in points)

def verify_references(path):
    ref = rows(path)
    for row in ref:
        q = F(row["q"])
        assert q in (-F(15, 8), -F(3, 2), -F(7, 8), -F(1, 2))
        r = -q
        term = total = F(1)
        for j in range(1, 37):
            term *= r / j
            total += term
        tail = term * r / 37 / (1 - r / 38)
        lo, hi, point = map(number, (row["lo"], row["hi"], row["point"]))
        assert 0 < lo <= 1 / (total + tail) <= 1 / total <= hi and lo <= point <= hi
    assert len(ref) == 8 and len({r["certificate"] for r in ref}) == 8
    print("Exact rational exponential bounds verified for all eight target instances.")

def verify_losses(path):
    values = rows(path)
    for row in values:
        a, b, lower, upper = [number(row[k]) for k in ("theta_lo", "theta_hi", "lo", "hi")]
        x = list(map(number, row["estimates"].split(",")))
        k = len(x)
        mean = lambda seq: sum(seq) / k
        mu = mean(x)
        risk = (mean([z*z for z in x]), -2*mu, F(1))
        where = min(max(mu, a), b)
        evaluate = lambda t: risk[0] + t * (risk[1] + t)
        minimum, maximum = evaluate(where), max(evaluate(a), evaluate(b))
        metric = row["metric"]
        if metric == "Bias":
            assert lower <= mu-b and mu-a <= upper, row
        elif metric == "MSE":
            assert lower <= minimum <= maximum <= upper, row
        else:
            assert metric == "RMSE" and 0 <= lower and lower**2 <= minimum <= maximum <= upper**2, row
        if row["se_lo"]:
            assert k >= 2 and metric in ("MSE", "RMSE")
            x2 = [z*z for z in x]
            cov = lambda v, w: sum((i-mean(v))*(j-mean(w)) for i,j in zip(v,w))/(k-1)
            numerator = (cov(x2,x2), -4*cov(x2,x), 4*cov(x,x))
            denom = (F(k), F(0), F(0)) if metric == "MSE" else tuple(4*k*r for r in risk)
            low, high = map(number, (row["se_lo"], row["se_hi"]))
            assert maximum > 0 and low <= high and high >= 0, row
            low = max(F(0), low)
            assert exceeds(tuple(p-low**2*q for p,q in zip(numerator,denom)), a,b), row
            assert exceeds(tuple(high**2*q-p for p,q in zip(numerator,denom)), a,b), row
    print(f"Exact loss and reported reference-sensitivity containment checks for {len(values)} retained rows.")

if __name__ == "__main__":
    {"rng": verify_streams, "references": verify_references, "losses": verify_losses}[sys.argv[1]](sys.argv[2])
