"""Independent finite qualification oracles, with no production imports."""
import csv
import math
import struct
from fractions import Fraction
import sys

M1, M2 = 4294967087, 4294944443
TRANSITIONS = (
    ((0, 1, 0), (0, 0, 1), (-810728, 1403580, 0)),
    ((0, 1, 0), (0, 0, 1), (-1370589, 0, 527612)),
)


def stream_jump(matrix, modulus):
    # Square 127 times using Python exact integers.
    for _ in range(127):
        matrix = tuple(tuple(
            sum(x * y for x, y in zip(row, column)) % modulus
            for column in zip(*matrix)
        ) for row in matrix)
    return matrix


def apply(matrix, words, modulus):
    return tuple(sum(x * y for x, y in zip(row, words)) % modulus for row in matrix)


def normal_rows(seed):
    def advance(word):
        return (69069 * word + 1) % 2**32

    for _ in range(50):
        seed = advance(seed)
    master = []
    for _ in range(6):
        seed = advance(seed)
        while seed >= M2:
            seed = advance(seed)
        master.append(seed)

    jumps = [stream_jump(matrix, modulus) for matrix, modulus in zip(TRANSITIONS, (M1, M2))]
    starts = [tuple(master[:3]), tuple(master[3:])]
    for slot in range(4):
        left, right = starts
        numerators = []
        for _ in range(16):
            left = apply(TRANSITIONS[0], left, M1)
            right = apply(TRANSITIONS[1], right, M2)
            delta = left[-1] - right[-1]
            numerators.append(delta if delta > 0 else delta + M1)
        u = [value / (M1 + 1) for value in numerators]
        values = [math.sqrt(-2 * math.log(x)) * math.cos(2 * math.pi * y)
                  for x, y in zip(u[::2], u[1::2])]
        yield [slot, *starts[0], *starts[1], *left, *right, *numerators, *values]
        starts = [apply(matrix, words, m) for matrix, words, m in zip(jumps, starts, (M1, M2))]


def psd_rows():
    tiny = math.ulp(0.0)
    largest = sys.float_info.max
    cases = [
        ("pd", (4., 1., 1., 4.)),
        ("rank_one", (4., -2., -2., 1.)),
        ("zero", (0., -0., 0., 0.)),
        ("indefinite", (1., 2., 2., 1.)),
        ("negative_diagonal", (-1., 0., 0., 1.)),
        ("asymmetric", (3., 1., 1.01, 3.)),
        ("infinite", (float("inf"), 0., 0., 1.)),
        ("nan", (1., float("nan"), 0., 1.)),
        ("overflow_pd", (largest, largest / 2, largest / 2, largest)),
        ("overflow_indefinite", (largest / 2, largest, largest, largest / 2)),
        ("underflow_indefinite", (tiny, tiny * 2, tiny * 2, tiny)),
        ("extreme_exponent_pd", (tiny, 2**-29, 2**-29, largest)),
        ("extreme_exponent_indefinite", (tiny, 1., 1., largest)),
        ("near_rank_transition", (math.nextafter(1., 0.), 1., 1., 1.)),
    ]
    for exponent in (-1074, -1070, -1022, -1000, -500, 0, 500, 1000, 1023):
        scale = math.ldexp(1., exponent)
        for step, value in enumerate((math.nextafter(scale, 0.), scale, math.nextafter(scale, math.inf))):
            cases.append((f"scale_{exponent}_{step}", (scale, value, value, scale)))
    # Unequal significands and exponents exercise long exact product comparisons.
    for k in range(1, 41):
        a = (1 + k / 128) * 2**(10*k-300)
        d = (2 - k / 128) * 2**(220-5*k)
        b = math.sqrt(a*d)
        for step, value in enumerate((math.nextafter(b, 0.), b, math.nextafter(b, math.inf))):
            cases.append((f"det_boundary_{k}_{step}", (a, -value, -value, d)))
    for label, values in cases:
        a, b, c, d = values
        if not all(map(math.isfinite, values)):
            membership = "invalid"
        elif b != c or a < 0 or d < 0:
            membership = "violated"
        else:
            x, y, z = map(Fraction.from_float, (a, b, d))
            membership = "satisfied" if x*z >= y*y else "violated"
        yield [label, *(struct.pack(">d", value).hex() for value in values), membership]


if __name__ == "__main__":
    rows = psd_rows() if sys.argv[1:] == ["psd"] else normal_rows(2026)
    csv.writer(sys.stdout, delimiter="\t", lineterminator="\n").writerows(rows)
