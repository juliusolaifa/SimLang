"""Validate the original-study runner without creating a scientific store."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import platform
import resource
import shutil
import subprocess
import time

GIB = 1024**3
BUILD = "cb04f6e53e53657cd881d8a7515f128ca41ae21a"
STUDIES = {
    "A3": ("qualification/a3-r1/A3_RegressionAndCountModel.siml",
           "23b43775af5b72f029ba8fa7fd69968d8c20ad0321789dccad6a4b1651372443",
           "coefficient_reports", 128, 64, 5148508160, 1927),
    "A4": ("qualification/a4/A4_StatisticalInference.siml",
           "3c9a739ed77a61c672107975e6fbed1d5a1ae8fe8d66b3498c016752b4ea573e",
           "inference_reports", 352, 112, 5450498048, 2935),
}


def require(condition, message):
    if not condition:
        raise RuntimeError(message)


def read_optional(path):
    candidate = Path(path)
    return candidate.read_text().strip() if candidate.exists() else None


def sha256(path):
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest()


def command(*args):
    return subprocess.check_output(args, text=True, timeout=75)


def verify_host(workspace, output):
    memory = {key: int(value.split()[0])*1024 for key, value in
              (line.split(":", 1) for line in Path("/proc/meminfo").read_text().splitlines())}
    available = memory["MemAvailable"]
    cgroup_cap = read_optional("/sys/fs/cgroup/memory.max")
    cgroup_used = read_optional("/sys/fs/cgroup/memory.current")
    effective_available = available
    if cgroup_cap and cgroup_cap.isdecimal():
        effective_available = min(available, int(cgroup_cap) - int(cgroup_used))
    disk = shutil.disk_usage(output)
    ofile_soft, ofile_hard = resource.getrlimit(resource.RLIMIT_NOFILE)
    system_handles = [int(v) for v in Path("/proc/sys/fs/file-nr").read_text().split()]
    caps = {
        "platform": platform.platform(),
        "runner": {key: os.environ.get(key) for key in
                   ("RUNNER_OS", "RUNNER_ARCH", "RUNNER_ENVIRONMENT", "ImageOS", "ImageVersion",
                    "GITHUB_RUN_ID", "GITHUB_RUN_ATTEMPT")},
        "cpu": json.loads(command("lscpu", "-J")),
        "effective_cpu_affinity": sorted(os.sched_getaffinity(0)),
        "cpu_governor": read_optional("/sys/devices/system/cpu/cpu0/cpufreq/scaling_governor"),
        "cpu_quota": read_optional("/sys/fs/cgroup/cpu.max"),
        "numa_online": read_optional("/sys/devices/system/node/online"),
        "filesystem": json.loads(command("findmnt", "--json", "--target", str(output),
                                        "--output", "TARGET,FSTYPE")),
        "workspace_and_output_same_device": workspace.stat().st_dev == output.stat().st_dev,
        "observed_disk_free_bytes": disk.free,
        "observed_disk_total_bytes": disk.total,
        "observed_physical_memory_bytes": memory["MemTotal"],
        "observed_available_memory_bytes": available,
        "effective_available_memory_bytes": effective_available,
        "cgroup_memory_max": cgroup_cap,
        "cgroup_memory_current": cgroup_used,
        "process_open_files_soft": ofile_soft,
        "process_open_files_hard": ofile_hard,
        "system_handles_allocated_unused_limit": system_handles,
        "system_process_open_file_cap": read_optional("/proc/sys/fs/nr_open"),
        "checkout_and_build_bytes": int(command("du", "-sb", str(workspace)).split()[0]),
        "physical_resource_reservation": False,
    }
    (output / "host.json").write_text(json.dumps(caps, indent=2) + "\n")
    require(platform.system() == "Linux" and platform.machine() == "x86_64", "wrong native platform")
    require(os.environ.get("ImageOS") == "ubuntu24", "wrong GitHub image family")
    require(not any(m["fstype"] in {"nfs", "nfs4", "cifs", "fuse.sshfs", "overlay", "tmpfs"}
                    for m in caps["filesystem"]["filesystems"]), "unsupported durability filesystem")
    require(disk.free >= 10*GIB, "less than 10 GiB free after building")
    require(effective_available >= 4*GIB and memory["MemTotal"] >= 4*GIB,
            "less than 4 GiB available to the runner")
    require((ofile_soft >= 2960 or ofile_soft == resource.RLIM_INFINITY)
            and system_handles[2] - system_handles[0] >= 2960
            and int(caps["system_process_open_file_cap"]) >= 2960, "descriptor admission unavailable")


def smoke(output):
    # Fixed qualification bytes exercise exclusive create, durable rename and reopen.
    # This payload does not use a scientific generator or allocate a scientific unit.
    data = b"".join(hashlib.sha256(i.to_bytes(8, "big")).digest() for i in range(131072))
    start = time.monotonic()
    pending, retained = output / "file.pending", output / "storage-smoke.bin"
    with pending.open("xb") as stream:
        stream.write(data)
        stream.flush()
        os.fsync(stream.fileno())
    os.replace(pending, retained)
    dirfd = os.open(output, os.O_RDONLY | os.O_DIRECTORY)
    try:
        os.fsync(dirfd)
    finally:
        os.close(dirfd)
    digest = sha256(retained)
    require(digest == hashlib.sha256(data).hexdigest(), "durable smoke bytes differ")
    elapsed = time.monotonic() - start
    (output / "storage-smoke.json").write_text(json.dumps({
        "elapsed_seconds": elapsed,
        "bytes": len(data), "sha256": digest, "scientific_units": 0,
        "rng_words": 0, "method_invocations": 0,
        "boundary": "exclusive creation, file fsync, rename, directory fsync, reopened digest",
    }, indent=2) + "\n")


def plans(workspace, output, cli, driver):
    version = command(str(cli), "--version").strip()
    require(BUILD in version, "wrong compiled native build")
    (output / "native-build.json").write_text(json.dumps(
        {"version": version, "cli_sha256": sha256(cli), "custody_driver_sha256": sha256(driver),
         "compiler": command("rustc", "-vV").strip()}, indent=2) + "\n")
    for study, (rel, digest, field, cells, tasks, history, records) in STUDIES.items():
        source = workspace / rel
        root = output / f"held-{study}"
        require(sha256(source) == digest and not root.exists(), f"{study} frozen source or root differs")
        raw = command(str(cli), "plan", str(source))
        (output / f"{study}-plan.json").write_text(raw)
        plan = json.loads(raw)
        roster = plan["scientific"]["descriptor"]["scenarios"]
        count = plan["counts"]
        require((count["scenarios"], count["replicates"], count["units"],
                 count["primitive_word_obligations"]) == (8,4,32,"1440"), f"{study} count mismatch")
        require(sum(len(s[field]) for s in roster) == cells
                and sum(len(s["evaluations"]) for s in roster) * 4 == tasks, f"{study} task mismatch")
        require(not plan["dispatch_authorized"] and not plan["scientific_work_started"]
                and plan["randomization_words_consumed"] == 0 and not plan["store_accessed"],
                f"{study} plan is not nondispatch")
        raw = command(str(driver), str(source), str(root), f"m1-original-{study}-resource-only", "admission")
        (output / f"{study}-resource.json").write_text(raw)
        admitted = json.loads(raw)
        require(admitted["complete_history_byte_upper_bound"] == history
                and admitted["complete_retained_records"] == records
                and admitted["producer_resource_plan"]["max_history_bytes"] == 6*GIB,
                f"{study} resource envelope differs")
        require(not admitted["physical_resource_reservation"] and not root.exists(), f"{study} created store")
        print(f"{study} frozen nondispatch reservation PASS: 32 registered, zero executed")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("workspace", "evidence", "binary", "driver"):
        parser.add_argument("--"+name, type=Path, required=True)
    args = parser.parse_args()
    workspace, output = args.workspace.resolve(), args.evidence.resolve()
    verify_host(workspace, output)
    smoke(output)
    plans(workspace, output, args.binary.resolve(), args.driver.resolve())


if __name__ == "__main__":
    main()
