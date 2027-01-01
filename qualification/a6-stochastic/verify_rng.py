"""Check recorded A6 RNG evidence without drawing from a scientific stream."""
from pathlib import Path
import runpy
import sys


reference = runpy.run_path(str(Path(__file__).resolve().parents[1] / "a5-pilot" / "independent.py"))
modulus_u, modulus_v = 4294967087, 4294944443
transition_u = ((0, 1, 0), (0, 0, 1), (-810728, 1403580, 0))
transition_v = ((0, 1, 0), (0, 0, 1), (-1370589, 0, 527612))


def verify(path):
    rows = reference["rows"](path)
    seen = set()
    for row in rows:
        slot = int(row["scientific_slot"])
        assert 0 <= slot < 16 and int(row["stream_slot"]) == slot and slot not in seen
        seen.add(slot)
        assert int(row["seed"]) == 20260606
        initial = reference["master"](20260606)
        power = reference["apply_power"]
        u = power(transition_u, slot * 2**127, initial[:3], modulus_u)
        v = power(transition_v, slot * 2**127, initial[3:], modulus_v)
        assert u + v == reference["integers"](row["start"]), (slot, "start")
        recorded = reference["integers"](row["numerators"])
        assert len(recorded) == int(row["used"]) == 20
        for value in recorded:
            x = (1403580 * u[1] - 810728 * u[0]) % modulus_u
            y = (527612 * v[2] - 1370589 * v[0]) % modulus_v
            assert value == 1 + (x - y - 1) % modulus_u, (slot, "numerator")
            u, v = u[1:] + (x,), v[1:] + (y,)
        assert u + v == reference["integers"](row["end"]), (slot, "end")
    assert rows
    print(f"Independent integer reference checked {len(rows)} retained streams and {len(rows) * 20} numerators.")


if __name__ == "__main__":
    verify(sys.argv[1])
