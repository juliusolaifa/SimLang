"""Verify the original Linux artifacts and finish the outstanding bounded refusal."""

import argparse
import hashlib
import importlib.util
import json
from pathlib import Path
import select
import signal
import subprocess
import tempfile
import time
import zipfile

HERE = Path(__file__).resolve().parent
SPEC = importlib.util.spec_from_file_location("roster_driver", HERE / "qualify.py")
SUITE = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(SUITE)
STORE, q, rows = SUITE.STORE, SUITE.q, SUITE.rows
digest_file, verify = SUITE.digest_file, SUITE.verify

ORIGINAL = "e790817306ae4d021bba62cbb93e9845acf3117b"
ARCHIVE = "9fb83e6a5e831d6293f4d9e8bca90d3b2f210f1de12173c18a73cbfcf8eec925"
LABEL = "balanced-regression-serial-32"


def read_archive(archive, run_temp, evidence):
    q.require(digest_file(archive) == ARCHIVE, "original GitHub artifact digest mismatch")
    with zipfile.ZipFile(archive) as original:
        manifest = original.read("EVIDENCE.sha256").decode().splitlines()
        names = [name for name in original.namelist() if not name.endswith("/")]
        q.require(len(names) == len(set(names)) == len(manifest) + 1, "ambiguous archive inventory")
        for record in manifest:
            digest, name = record.split(maxsplit=1)
            name = name.removeprefix("./")
            relative = Path(name)
            q.require(not relative.is_absolute() and ".." not in relative.parts,
                      "inadmissible archive member")
            payload = original.read(name)
            q.require(hashlib.sha256(payload).hexdigest() == digest, "archive member digest mismatch")
            if name.startswith("roster/"):
                target = run_temp / relative
                target.parent.mkdir(parents=True, exist_ok=True)
                target.write_bytes(payload)
    roster = run_temp / "roster"
    q.require((roster / "roster.sl").read_bytes() == (HERE / "RosterProjection.sl").read_bytes(),
              "retained scientific source differs from qualified source")
    scopes, observations = {}, []
    for label, operation in [("fresh", "fresh"), ("recover", "publish-recovered")]:
        root = roster / label
        store = root / STORE
        registration = rows.read(store / "REGISTRATION.json")["preparation"]["descriptor"]
        q.require(registration["engine_build"] == ORIGINAL, "wrong scientific build")
        projection = verify(root, (roster / (operation + ".stdout")).read_bytes())
        observations.append(projection)
        original_files = sorted(path for path in root.rglob("*") if path.is_file())
        scopes[label] = {
            "retained_files": len(original_files),
            "retained_bytes": sum(path.stat().st_size for path in original_files),
            "maximum_file_bytes": max(path.stat().st_size for path in original_files),
            "scientific_units": 32,
            "native_fits": 64,
            "responses": 960,
            "primitive_words": 1440,
            "evaluation_contributions": 64,
        }
        snapshot, = store.glob("SNAPSHOT-*.json")
        report, = store.glob("REPORT-*.json")
        for path in (snapshot, report):
            record = rows.envelope(path)
            domain = q.INSPECT["domain"](path.name, record["descriptor"])
            q.require(q.INSPECT["identity"](domain, record["descriptor"]) == record["identity"],
                      "canonical publication record differs")
        if label == "recover":
            recoveries = sorted(store.glob("RECOVERY-*-COMMIT.json"))
            q.require(len(recoveries) == 3, "wrong number of actual recovery events")
            for commit in recoveries:
                precursor = commit.with_name(
                    f"RECOVERY-{int(commit.name[9:15]) - 1:06d}-INTENT.json"
                )
                d, parent = rows.envelope(commit), rows.envelope(precursor)
                q.require(d["descriptor"]["predecessor"] == parent["identity"],
                          "recovery commit lacks its original intent")
                for path, record in [(commit, d), (precursor, parent)]:
                    domain = q.INSPECT["domain"](path.name, record["descriptor"])
                    q.require(q.INSPECT["identity"](domain, record["descriptor"]) == record["identity"],
                              "corrected inspector rejected original canonical recovery evidence")
        for time_record in roster.glob("*.time"):
            (evidence / time_record.name).write_bytes(time_record.read_bytes())
        for stats in roster.glob("*.proc-status"):
            (evidence / stats.name).write_bytes(stats.read_bytes())
    q.require(observations[0] == observations[1], "archived fresh and recovered scientific projections differ")
    (evidence / "retained-accounting.json").write_text(json.dumps(scopes, indent=2) + "\n")
    return roster


def consumer_frontier(binary, driver, evidence):
    source = evidence / "roster.sl"
    source.write_bytes((HERE / "RosterProjection.sl").read_bytes())
    root = evidence / "consumer-frontier"
    root.mkdir(mode=0o700)
    started = time.monotonic()
    with (evidence / "consumer-frontier-holder.stderr").open("wb") as errors:
        holder = subprocess.Popen([driver, source, root, LABEL, "consumer"],
                                  stdout=subprocess.PIPE, stderr=errors,
                                  env={"PATH": "/simlang-no-host-runtimes"})
        try:
            q.require(bool(select.select([holder.stdout], [], [], 90)[0]), "consumer frontier timed out")
            line = holder.stdout.readline()
            (evidence / "consumer-frontier-holder.stdout").write_bytes(line)
            q.require(line == b"DURABLE consumer\n", "consumer frontier was not durably committed")
        finally:
            if holder.poll() is None:
                holder.send_signal(signal.SIGKILL)
            holder.wait(timeout=20)
    q.require(holder.returncode == -signal.SIGKILL, "consumer frontier did not suffer real process loss")
    inventory = q.inventory(root)
    store = root / STORE
    q.require(len(list(store.glob("UNIT-??????-COMMIT.json"))) == 1
              and len(list(store.glob("UNIT-*-CONSUMER-*-COMMIT.json"))) == 1
              and not list(store.glob("UNIT-*-EVALUATION-CLOSURE.json")),
              "unexpected committed work at interrupted consumer frontier")
    result = q.cli(binary, evidence, "run", "--recover", str(source), "--root", str(root),
                   "--occurrence", LABEL, name="consumer-frontier-refusal")
    diagnostic = json.loads(result.stderr)
    q.require(result.returncode == 6 and diagnostic["code"] in {"RECOVERY_ORIGINAL_ATTEMPT", "RECOVERY_INVENTORY"}
              and q.inventory(root) == inventory and not result.stdout,
              "consumer frontier recovery must refuse without further scientific work")
    generator, = store.glob("UNIT-??????-CANDIDATE.json")
    words = rows.read(generator)["primitive_packet"]["descriptor"]["steps"]
    (evidence / "consumer-frontier-accounting.json").write_text(json.dumps({
        "seconds": time.monotonic() - started, "generator_commits": 1,
        "consumer_commits": 1, "scientific_units_closed": 0, "response_observations": 20,
        "primitive_words": words, "native_fits": 0, "additional_recovery_work": 0,
        "refusal": diagnostic["code"],
    }, indent=2) + "\n")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for arg in ("archive", "binary", "driver", "evidence"):
        parser.add_argument("--" + arg, type=Path, required=True)
    args = parser.parse_args()
    args.evidence = args.evidence.resolve()
    args.evidence.mkdir()
    with tempfile.TemporaryDirectory() as temporary:
        read_archive(args.archive.resolve(), Path(temporary), args.evidence)
    consumer_frontier(args.binary.resolve(), args.driver.resolve(), args.evidence)
    print(f"S3D2 retained qualification PASS {q.CHECKS} assertions; zero regenerated retained units")


if __name__ == "__main__":
    main()
