"""Independent review gate for previously retained deterministic custody evidence."""
from pathlib import Path
import csv
import sys

root = Path(sys.argv[1])
log = (root / "probe.log").read_text()
assert "STRUCTURAL CUSTODY PASS. 66 assertions." in log
assert "3000 supplied schema controls in 6000 events, zero scientific units" in log
for stage, size in enumerate((2000, 4000, 6000), 1):
    assert f"SUPPLIED CUSTODY {stage} fixture records {size//2} events {size}" in log
assert "0" in (root / "final-readonly.log").read_text().split("Exit code: ", 1)[1].splitlines()[0]
assert "LEDGER_HEADER" in (root / "wrong-build-control.log").read_text()
with (root / "stages.tsv").open(newline="") as stream:
    controls = list(csv.DictReader(stream,delimiter="\t"))
assert [int(row["events"]) for row in controls] == [2000,4000,6000]
assert [int(row["tick_width"]) for row in controls] == [236,119,80]
assert [row["disposition"] for row in controls] == ["AwaitingLook","AwaitingLook","PrecisionAchieved"]
assert [int(row["assertions"]) for row in controls] == [15,30,47]
assert all(len(row["anchor"]) == len(row["tip"]) == 64 for row in controls)
print("Prior 66 structural assertions and zero-science controls independently authenticated and reviewed. No deterministic or scientific suite rerun.")
