"""Verify only the supplied-control archive against its stage inventory.
For live RP09, the expected boundary digests must come from independent custody.
"""
import csv
import hashlib
import stat
import sys
from pathlib import Path


def sha(path):
    digest = hashlib.sha256()
    with path.open("rb") as stream:
        for block in iter(lambda: stream.read(1024 * 1024), b""):
            digest.update(block)
    return digest.hexdigest()


def rows(path):
    with path.open(newline="") as stream:
        return list(csv.DictReader(stream, delimiter="\t"))


def directory(path):
    assert stat.S_ISDIR(path.lstat().st_mode), path
    return set(x.name for x in path.iterdir())


def regular(path):
    meta = path.lstat()
    assert stat.S_ISREG(meta.st_mode) and meta.st_nlink == 1, path
    return meta.st_size


def verify(root):
    earlier = []
    parent = "GENESIS"
    stages = rows(root / "stages.tsv")
    assert len(stages) == 3
    for row in stages:
        i = int(row["stage"])
        n = int(row["events"])
        store = root / f"read-only-fixture-{i}"
        boundary = root / f"fixture-boundary-{i}.tsv"
        listing = root / f"fixture-inventory-{i}.tsv"
        report = root / f"fixture-report-{i}.rds"
        assert sha(boundary) == row["anchor"]
        value, = rows(boundary)
        assert value["inventory"] == sha(listing) and value["parent"] == parent
        assert value["events"] == row["events"] and value["tip"] == row["tip"]
        assert value["snapshot"] == row["snapshot"]
        assert directory(store) == {"binding.rds", "ledger"}
        assert directory(store / "ledger") == {"header.rds"} | {f"e-{j:08d}.rds" for j in range(1, n+1)}
        items = rows(listing)
        expect_paths = ["binding.rds","ledger/header.rds"] + [f"ledger/e-{j:08d}.rds" for j in range(1,n+1)]
        assert [entry["path"] for entry in items] == expect_paths
        assert items[:len(earlier)] == earlier
        file_sizes = []
        for entry in items:
            file = store / entry["path"]
            size = regular(file)
            assert size == int(entry["bytes"]) and sha(file) == entry["sha256"]
            file_sizes.append(size)
        assert sum(file_sizes) == int(row["ledger_and_binding_bytes"])
        assert regular(report) == int(row["export_bytes"])
        print(i, n, row["disposition"], len(items), sha(boundary), sha(report), sep="\t")
        earlier = items
        parent = sha(boundary)


if __name__ == "__main__":
    verify(Path(sys.argv[1]))
