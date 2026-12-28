# W1C2 Sample SD v0.1.0 — candidate

Parent W1C1 reported 237 native assertions passed. All 36 inherited R files preserved. New top-level sd expression adapter replays inherited sessions, checks the extended catalog, evaluates its operand using the inherited interpreter, and returns a structured outcome. This is not general composition of new operations or scientific admission. No change to default catalog or public API.

The centered/scaled kernel uses sample divisor n-1. Differences from an anchor are used when finite; otherwise scale the original input. Zero on rounded operands is withheld, nonfinite and rounded-to-zero nonconstant outcomes are unavailable. Results are approximate on represented inputs, not certified error bounds. Native reference tolerance: relative 5e-14 or one minimum subnormal absolute, with exact zero checks. SD_REFERENCES.tsv generated independently by 1200-digit Decimal evaluation of the pairwise squared-difference identity on exact binary64 inputs; 52 fixtures. No native execution in preparation environment.

Run python3 run_native.py --verify-only or python3 run_native.py on Mac. No simulation or historical suite replay.
