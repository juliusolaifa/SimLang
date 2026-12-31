import csv
import hashlib
import io
from pathlib import Path
import zipfile

source = Path("outputs/SIMLANG_A3_R1_QUALIFICATION.zip")
archive_sha = hashlib.sha256(source.read_bytes()).hexdigest()
assert archive_sha == source.with_suffix(".zip.sha256").read_text().split()[0]
folder = Path("work/simlang-a3-pilot/qualification/a3-pilot")
with zipfile.ZipFile(source) as z:
    root = "SIMLANG_A3_R1_QUALIFICATION/"
    def read(p):
        return z.read(root+p)
    manifest = read("MANIFEST.sha256").decode().splitlines()
    verified = {}
    for line in manifest:
        sha, name = line.split("  ", 1)
        assert hashlib.sha256(read(name)).hexdigest() == sha
        verified[name] = sha
    fit_paths = sorted(p for p in verified if p.endswith("Q2-attempted-work.tsv"))
    fit_paths += [p for p in verified if "52999944865/artifacts" in p and p.endswith("Q2 retained numerical reconciliation-attempted-work.tsv")]
    if len(fit_paths) != 6:
        fit_paths = sorted(p for p in verified if "github-linux/" in p and p.endswith("-attempted-work.tsv") and
            ("/Q2-attempted-work.tsv" in p or "52999944865/artifacts" in p))
    assert len(fit_paths) == 6, fit_paths
    attempts = []
    for p in fit_paths:
        row, = csv.DictReader(io.StringIO(read(p).decode()), delimiter="\t")
        assert int(row["primitive_transitions"]) == int(row["unit_attempts"]) == 0
        attempts.append((p.split("/")[1],int(row["native_host_fits"]),int(row["independent_fits"]),verified[p]))
    assert sum(x[1] for x in attempts) == 10
    assert sum(x[2] for x in attempts) == 8
    history = {
        "a3r1-a2-supplied", "a2r1-rc3-preflight", "a2r1-moment-regression", "a3r1-rc4-preflight",
        "a1r1-history", "a2r1-static-recovery", "a3r1-rc2-regression", "a3r1-a1-static",
        "a3r1-rc1-static", "a3r1-rc2s-preflight",
    }
    selected = []
    for v in csv.DictReader(io.StringIO(read("LINUX_EVIDENCE_INDEX.tsv").decode()), delimiter="\t"):
        if v["suite"] not in history or v["conclusion"] != "success":
            continue
        directory = f"github-linux/{v['run']}/artifacts/{v['artifact']}/"
        log, = [p for p in verified if p.startswith(directory) and p.endswith("/native.log")]
        assert b" PASS;" in read(log) and b"Error:" not in read(log).split(b"COMMAND:")[-1]
        selected.append((v["suite"],v["run"],v["job"],v["reported_assertions"],verified[log]))
    assert {x[0] for x in selected} == history
    logs = [p for p in verified if "53000564917/artifacts" in p and
            ("-exact-package/" in p or "-approved-supplied/" in p) and p.endswith("native.log")]
    assert any(b"Q4 PASS; 143 assertions" in read(p) and b"Status: OK" in read(p) for p in logs)
    assert any(b"Q3 PASS; 85 assertions" in read(p) for p in logs)
    q5 = [p for p in verified if "53002397787/artifacts" in p and p.endswith("native.log")]
    assert len(q5)==1 and b"Q5 PASS; 159 assertions" in read(q5[0])
    with (folder/"retained-gate.tsv").open("w") as out:
        out.write("scope\trun\tjob\tassertions\tnative_fit_calls\tindependent_fits\tretained_sha256\n")
        out.write(f"qualification archive\t\t\t{len(verified)}\t\t\t{archive_sha}\n")
        for run,native,independent,sha in attempts:
            out.write(f"Q2\t{run}\t\t\t{native}\t{independent}\t{sha}\n")
        for suite,run,job,assertions,sha in selected:
            out.write(f"{suite}\t{run}\t{job}\t{assertions}\t\t\t{sha}\n")
        out.write(f"Q5\t53002397787\t164111579194\t159\t0\t5\t{verified[q5[0]]}\n")
print("Qualification archive and per-file manifests verified. Q2 totals 10 native attempts and 8 independent fits.")
