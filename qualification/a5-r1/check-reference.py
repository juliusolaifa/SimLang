"""Independent rational enclosures for the frozen target registry."""
import csv
from fractions import Fraction
from pathlib import Path
import struct
import sys

rows = list(csv.DictReader(Path(sys.argv[1]).open(), delimiter="\t"))
assert len(rows) == 8
assert len({row["scenario"] for row in rows}) == len({row["reference"] for row in rows}) == 8
assert {Fraction(row["q"]) for row in rows} == {
    -Fraction(15, 8), -Fraction(3, 2), -Fraction(7, 8), -Fraction(1, 2)
}
for row in rows:
    r = -Fraction(row["q"])
    term = total = Fraction(1)
    for k in range(1, 37):
        term *= r / k
        total += term
    tail = term * r / 37 / (1 - r / 38)
    lo, hi, point = (Fraction.from_float(struct.unpack(">d", bytes.fromhex(row[n]))[0]) for n in ("lo", "hi", "point"))
    assert 0 < lo <= 1 / (total + tail) <= 1 / total <= hi
    assert lo <= point <= hi
print("Independent exact-rational exponential containment PASS: eight target identities, four arguments.")
