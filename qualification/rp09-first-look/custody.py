"""GitHub evidence and a separate external boundary for the RP09 live store."""
import csv
import hashlib
import json
import shutil
import stat
import sys
import tempfile
import zipfile
from pathlib import Path


def sha(path):
    digest = hashlib.sha256()
    with path.open("rb") as stream:
        for block in iter(lambda: stream.read(1024 * 1024), b""):
            digest.update(block)
    return digest.hexdigest()


def load_json(path):
    return json.loads(path.read_text())


def write_json(path, value):
    path.write_text(json.dumps(value, sort_keys=True, indent=2, ensure_ascii=False) + "\n")


def rows(path):
    with path.open(newline="") as stream:
        return list(csv.DictReader(stream, delimiter="\t"))


def single(path):
    item, = rows(path)
    return item


def check_zip(archive, dst, digest):
    if sha(archive) != digest.removeprefix("sha256:"):
        raise ValueError("GitHub immutable artifact digest mismatch")
    with zipfile.ZipFile(archive) as z:
        names = [i.filename for i in z.infolist()]
        if len(set(names)) != len(names):
            raise ValueError("Duplicate archive member")
        for i in z.infolist():
            path = Path(i.filename)
            if path.is_absolute() or ".." in path.parts or "\\" in i.filename or stat.S_ISLNK(i.external_attr >> 16):
                raise ValueError("Unsafe archive member")
        if z.testzip() is not None:
            raise ValueError("GitHub artifact CRC mismatch")
        z.extractall(dst)
    files = {p.relative_to(dst).as_posix(): p for p in dst.rglob("*") if p.is_file()}
    manifest = files.pop("MANIFEST.sha256")
    expected = {}
    for line in manifest.read_text().splitlines():
        checksum, name = line.split("  ", 1)
        name = name.removeprefix("./")
        if name in expected:
            raise ValueError("Duplicate manifest member")
        expected[name] = checksum
    if set(files) != set(expected) or any(sha(files[name]) != checksum for name, checksum in expected.items()):
        raise ValueError("Complete artifact file inventory or bytes differ")
    print(f"GitHub archive and {len(expected)} manifested members verified.", flush=True)


def inventory(path,events=2000):
    missing = ValueError("Incomplete or unexpected live store inventory")
    if not stat.S_ISDIR(path.lstat().st_mode) or {p.name for p in path.iterdir()} != {"binding.rds", "ledger"}:
        raise missing
    ledger = path / "ledger"
    paths = ["binding.rds", "ledger/header.rds"] + [f"ledger/e-{n:08d}.rds" for n in range(1, events+1)]
    if not stat.S_ISDIR(ledger.lstat().st_mode) or {p.name for p in ledger.iterdir()} != {
        p.removeprefix("ledger/") for p in paths[1:]
    }:
        raise missing
    files = []
    for relative in paths:
        name = path / relative
        info = name.lstat()
        if not stat.S_ISREG(info.st_mode) or info.st_nlink != 1 or not 0 < info.st_size <= 1024**2:
            raise ValueError("Live store evidence must be a bounded regular file")
        files.append({"path": relative, "bytes": info.st_size, "sha256": sha(name)})
    return files


def verify_boundary(executed, boundary):
    current = inventory(executed / "live-store",int(boundary["look"]["sequence"]))
    if current != boundary["store_inventory"]:
        raise ValueError("Live store bytes disagree with independent anchor")
    if sha(executed / "MANIFEST.sha256") != boundary["execution_manifest_sha256"]:
        raise ValueError("Execution evidence manifest disagrees with independent anchor")
    if single(executed / "plan-identities.tsv") != boundary["plan"] or single(executed / boundary.get("look_file","first-look.tsv")) != boundary["look"]:
        raise ValueError("Plan or look identity disagrees with independent anchor")
    return current


def anchor(executed, anchor_dir, run, commit, artifact, artifact_digest):
    plan = single(executed / "plan-identities.tsv")
    look = single(executed / "first-look.tsv")
    if not (executed / "EXECUTION_PASS").is_file() or look["N"] != "1000" or look["sequence"] != "2000":
        raise ValueError("No complete authorized first look to anchor")
    if plan["binding_id"] != look["binding_id"] or plan["plan_id"] != look["plan_id"]:
        raise ValueError("Plan binding mismatch")
    if (plan["namespace"], plan["revision"], plan["seed"]) != ("wave4", "r1", "2026"):
        raise ValueError("Original registration mismatch")
    accounting = single(executed / "computational-accounting.tsv")
    required = dict(attempts=1000,units=1000,sample_blocks=1000,observations=20000,primitives=40000,students=1000,
                    contributions=1000,commits=1000,fits=0,retries=0,replacements=0,scientific_replays=0,forbidden_calls=0)
    if any(int(accounting.get(key,"-1")) != n for key,n in required.items()):
        raise ValueError("Execution budget does not match the exact original first look")
    boundary = {
        "scope":"RP09 original first look; independent store boundary; same build",
        "production_commit":"ee38b7f630baa7f152c7fde92af88762432a3879",
        "package_tree":"66c0f8a02c523af97a73e98a0a19958871182e6b",
        "execution_run":run, "execution_commit":commit, "execution_artifact":artifact,
        "execution_artifact_digest":artifact_digest,
        "execution_manifest_sha256":sha(executed / "MANIFEST.sha256"),
        "plan":plan, "look":look, "store_inventory":inventory(executed / "live-store"),
    }
    write_json(anchor_dir / "FIRST_LOOK_BOUNDARY.json",boundary)
    print("Independently issued boundary:",sha(anchor_dir / "FIRST_LOOK_BOUNDARY.json"),flush=True)


def refusal(executed, anchor_file):
    boundary = load_json(anchor_file)
    current = verify_boundary(executed,boundary)
    messages = []
    with tempfile.TemporaryDirectory(prefix="rp09-anchor-controls-") as tmp:
        trial = Path(tmp)
        shutil.copytree(executed / "live-store",trial / "live-store")
        for name in ("MANIFEST.sha256",boundary.get("look_file","first-look.tsv"),"plan-identities.tsv"):
            shutil.copy2(executed / name,trial / name)
        ending = int(boundary["look"]["sequence"])
        last = trial / f"live-store/ledger/e-{ending:08d}.rds"
        before = trial / f"live-store/ledger/e-{ending-1:08d}.rds"
        for control, paths in (("missing final event",(last,)),("rollback two events",(last,before)),
                               ("corrupt terminal event",(last,))):
            saved = {p:p.read_bytes() for p in paths}
            for p in paths:
                if control.startswith("corrupt"):
                    content = bytearray(saved[p])
                    content[-1] ^= 1
                    p.write_bytes(content)
                else:
                    p.unlink()
            try:
                verify_boundary(trial,boundary)
            except ValueError as error:
                messages.append({"control":control,"refusal":str(error)})
            else:
                raise ValueError("Mutation escaped independent boundary")
            for p, raw in saved.items():
                p.write_bytes(raw)
            verify_boundary(trial,boundary)
    verify_boundary(executed,boundary)
    return {"entries":len(current),"bytes":sum(x["bytes"] for x in current),
            "anchor_sha256":sha(anchor_file),"refusals":messages}


if __name__ == "__main__":
    action, *args = sys.argv[1:]
    if action == "extract":
        check_zip(Path(args[0]),Path(args[1]),args[2])
    elif action == "anchor":
        anchor(Path(args[0]),Path(args[1]),*args[2:])
    elif action == "refusal":
        write_json(Path(args[2]),refusal(Path(args[0]),Path(args[1])))
    else:
        raise SystemExit("Unknown custody operation")
