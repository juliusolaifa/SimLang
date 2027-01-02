"""Independent exact comparison to the registered two-sided 0.05 threshold."""
from fractions import Fraction as Q
from pathlib import Path
import re


def alternating(term, ratio_negative, pairs=48):
    partial = Q(0)
    for k in range(2*pairs):
        partial += term
        term = -term * ratio_negative(k)
    return partial, partial + term


def atan_inverse(n):
    x = Q(1, n)
    return alternating(x, lambda k: x*x*Q(2*k+1, 2*k+3), 28)


a_lo, a_hi = atan_inverse(5)
b_lo, b_hi = atan_inverse(239)
pi_lo, pi_hi = 16*a_lo - 4*b_hi, 16*a_hi - 4*b_lo


def gaussian_integral(z):
    return alternating(z, lambda k: z*z*Q(2*k+1, 2*(k+1)*(2*k+3)), 28)


p_center = Q(95, 100)
z_lo = Q("1.959963984540052")
z_hi = Q("1.959963984540056")
assert 2 * gaussian_integral(z_lo)[1]**2 < p_center**2 * pi_lo
assert 2 * gaussian_integral(z_hi)[0]**2 > p_center**2 * pi_hi

root = Path(__file__).resolve().parents[2]
kernel = (root / "native/crates/simlang-engine/src/likelihood_order.rs").read_text()
constants = dict(re.findall(r"const CRITICAL_(LOWER|UPPER): f64 = ([0-9._]+);", kernel))
d_lo = Q(float(constants["LOWER"].replace("_", "")))
d_hi = Q(float(constants["UPPER"].replace("_", "")))
assert d_lo < z_lo**2 < z_hi**2 < d_hi
print("PASS: exact rational LR rejection cutoff enclosure", float(d_lo), float(d_hi))


def lr_enclosure(a, b):
    n = a + b
    square = Q((b-a)**2,n**2)
    power = square
    partial = Q(0)
    for k in range(1,17):
        partial += 2*power / ((2*k)*(2*k-1))
        power *= square
    return n*partial, n*(partial+2*power / (34*33*(1-square)))


for counts, decision in (((40393, 40952), False), ((31645, 32140), True)):
    lo,hi=lr_enclosure(*counts)
    assert lo>d_hi if decision else hi<d_lo
    print(counts, "Reject" if decision else "Retain", float(lo), float(hi))
