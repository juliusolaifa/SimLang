#!/usr/bin/env python3
"""Independent installed-kernel qualification; no scientific execution."""

from __future__ import annotations

import argparse
import asyncio
from contextlib import contextmanager, suppress
import copy
import hashlib
import importlib.metadata
import json
import os
from pathlib import Path
import queue
import shlex
import subprocess
import sys
import time
import traceback

import nbformat
from nbclient import NotebookClient
from jupyter_client import AsyncKernelManager, KernelManager
from jupyter_client.kernelspec import KernelSpecManager

BUILD = "1fc9b271dda68d345b926eb0ff9ee3f767bbe6c1"
VERSION = "0.1.0-dev.7"
ENGINE_SHA256 = "e98fa1324ce9c4ca5ab108c1aab73a478295ddc73e6db5f993e47549493a6d1c"
FALSE_CLAIMS = ("plan_ready", "runtime_ready", "dispatch_authorized", "scientific_execution",
                "scientific_admission", "scientific_work_started", "store_accessed")


def sha(data):
    return hashlib.sha256(data).hexdigest()


def save(path, value):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(value, ensure_ascii=True, indent=2, default=str) + "\n")


class Evidence:
    def __init__(self, root):
        self.root, self.cases, self.assertions = root, [], 0
        self.cli_requests = self.native_kernel_requests = 0
        self.synthetic_protocol_requests = 0

    def require(self, condition, description):
        self.assertions += 1
        if not condition:
            raise AssertionError(description)

    @contextmanager
    def case(self, name, scope="native inspection interface"):
        count, started = self.assertions, time.monotonic()
        record = {"name": name, "scope": scope, "status": "FAIL"}
        try:
            yield
            record["status"] = "PASS"
        except Exception as error:
            record.update(error=str(error), traceback=traceback.format_exc())
            raise
        finally:
            record.update(assertions=self.assertions-count, seconds=round(time.monotonic()-started, 4))
            self.cases.append(record)
            save(self.root / "cases.json", self.cases)
            print(f"{record['status']}: {name} ({record['assertions']} assertions)", flush=True)


def snapshot(path):
    return {str(p.relative_to(path)): sha(p.read_bytes())
            for p in sorted(path.rglob("*")) if p.is_file()}


def split_cell(cell):
    """Independent reading of the documented transport header."""
    if not cell.startswith("%%simlang"):
        return "check", None, cell, 0
    first, newline, body = cell.partition("\n")
    words = shlex.split(first)
    return (words[1], words[words.index("--study")+1] if "--study" in words else None,
            body if newline else "", 1 if newline else 0)


def normalized(document):
    result = copy.deepcopy(document)
    if isinstance(result.get("source"), dict):
        result["source"].pop("locator", None)
    return result


def direct(ev, engine, name, cell):
    operation, study, source, lines = split_cell(cell)
    if operation not in ("check", "plan"):
        raise ValueError("Qualification only invokes native check/plan")
    directory = ev.root / "cli" / name
    directory.mkdir(parents=True)
    path = directory / "module.sl"
    path.write_bytes(source.encode())
    args = [str(engine), operation, str(path)]
    if study is not None:
        args += ["--study", study]
    result = subprocess.run(args, capture_output=True, timeout=15)
    ev.cli_requests += 1
    (directory / "stdout.json").write_bytes(result.stdout)
    (directory / "stderr.json").write_bytes(result.stderr)
    save(directory / "request.json", {"operation": operation, "study": study,
         "source_sha256": sha(source.encode()), "cell_sha256": sha(cell.encode()),
         "header_lines": lines, "exit_code": result.returncode})
    return result.returncode, json.loads(result.stdout if result.returncode == 0 else result.stderr)


class Wire:
    """Use the installed kernel through ordinary Jupyter messaging APIs."""
    def __init__(self, ev, prefix, name, cwd, env=None, *, synthetic=False):
        self.ev = ev
        self.synthetic = synthetic
        environment = dict(os.environ)
        environment.pop("PYTHONPATH", None)
        environment["PYTHONNOUSERSITE"] = "1"
        environment["IPYTHONDIR"] = str(ev.root / "ipython")
        environment.update(env or {})
        specs = KernelSpecManager(kernel_dirs=[str(prefix / "share/jupyter/kernels")])
        self.km = KernelManager(kernel_name=name, kernel_spec_manager=specs)
        try:
            self.km.start_kernel(cwd=str(cwd), env=environment)
            self._client()
        except Exception:
            with suppress(Exception):
                if hasattr(self, "client"):
                    self.client.stop_channels()
            with suppress(Exception):
                if self.km.has_kernel:
                    self.km.shutdown_kernel(now=True)
            raise

    def _client(self):
        self.client = self.km.client()
        self.client.start_channels()
        self.client.wait_for_ready(timeout=25)

    def close(self):
        try:
            self.client.stop_channels()
        finally:
            if self.km.has_kernel:
                self.km.shutdown_kernel(now=True)

    def restart(self):
        self.client.stop_channels()
        self.km.restart_kernel(now=True)
        self._client()

    def send(self, code, *, msg_id=None, silent=False, expressions=None, metadata=None):
        content = {"code": code, "silent": silent, "store_history": not silent,
                   "user_expressions": expressions or {}, "allow_stdin": False,
                   "stop_on_error": False}
        message = self.client.session.msg("execute_request", content=content)
        if msg_id is not None:
            message["header"]["msg_id"] = msg_id
        message["metadata"].update(metadata or {})
        # Repeated logical IDs use fresh normal messages and timestamps.
        # Authentication and the client's wire replay policy are unchanged.
        self.client.shell_channel.send(message)
        if self.synthetic:
            self.ev.synthetic_protocol_requests += 1
        return message["header"]["msg_id"]

    def collect(self, ids, case, timeout=30):
        records = {identity: {"reply": None, "messages": [], "idle": False} for identity in ids}
        deadline = time.monotonic() + timeout
        while not all(r["reply"] is not None and r["idle"] for r in records.values()):
            if time.monotonic() >= deadline:
                save(self.ev.root / "wire" / (case+"-timeout.json"), records)
                raise AssertionError("Missing correlated reply/idle: "+case)
            for channel in ("shell", "iopub"):
                try:
                    msg = getattr(self.client, f"get_{channel}_msg")(timeout=0.03)
                except queue.Empty:
                    continue
                identity = msg.get("parent_header", {}).get("msg_id")
                if identity not in records:
                    continue
                item = records[identity]
                # Connection files, authentication keys and session internals
                # are never included in these protocol transcripts.
                item["messages"].append({"channel": channel, "message": msg})
                kind = msg["header"]["msg_type"]
                if channel == "shell" and kind == "execute_reply":
                    item["reply"] = msg["content"]
                if kind == "status" and msg["content"]["execution_state"] == "idle":
                    item["idle"] = True
        save(self.ev.root / "wire" / (case+".json"), records)
        for identity, item in records.items():
            states = [m["message"]["content"]["execution_state"] for m in item["messages"]
                      if m["message"]["header"]["msg_type"] == "status"]
            self.ev.require("busy" in states and states[-1] == "idle", case+": busy/idle lifecycle")
            self.ev.require(all(m["message"]["parent_header"]["msg_id"] == identity for m in item["messages"]),
                            case+": parent request correlation")
        return records

    def execute(self, code, case, **kwargs):
        identity = self.send(code, **kwargs)
        return self.collect([identity], case)[identity]

    def interrupt(self):
        request = self.client.session.msg("interrupt_request", content={})
        self.client.control_channel.send(request)
        deadline = time.monotonic() + 10
        while time.monotonic() < deadline:
            try:
                reply = self.client.get_control_msg(timeout=0.2)
            except queue.Empty:
                continue
            if reply.get("parent_header", {}).get("msg_id") == request["header"]["msg_id"]:
                self.ev.require(reply["header"]["msg_type"] == "interrupt_reply", "control interrupt reply")
                return
        raise AssertionError("Missing interrupt_reply")


def envelope(ev, record, label):
    values = [m["message"]["content"]["data"]["application/json"] for m in record["messages"]
              if m["message"]["header"]["msg_type"] in ("display_data", "execute_result")
              and "application/json" in m["message"]["content"].get("data", {})]
    ev.require(len(values) == 1, label+": exactly one envelope")
    value = values[0]
    ev.require(value["schema"] == "SimLangNotebookInspection/v0.1", label+": schema")
    ev.require(value["purpose"] == "inspection", label+": purpose")
    for claim in FALSE_CLAIMS:
        ev.require(value[claim] is False, label+": false "+claim)
    ev.require(value["randomization_words_consumed"] == 0, label+": no primitive words")
    return value


def retained_source(ev, value, cell, label, *, parsed=True):
    """Recover the submitted revision from an output, without notebook state."""
    source = value["source"]
    ev.require(source["retention"] == "exact_submitted_cell" and
               source["association"] == "submitted_revision_only", label+": exact historical source scope")
    ev.require(source["submitted_cell_text"].encode() == cell.encode(), label+": retained exact cell bytes")
    ev.require(source["submitted_cell_utf8_bytes"] == len(cell.encode()) and
               source["submitted_cell_sha256"] == sha(cell.encode()), label+": retained cell length/hash")
    if parsed:
        _, _, module, _ = split_cell(cell)
        recovered = source["submitted_cell_text"].encode()[source["header_bytes"]:]
        ev.require(recovered == module.encode() and sha(recovered) == source["raw_sha256"],
                   label+": module reconstructed from retained snapshot/source map")


def parity(ev, wire, engine, cell, name, expected=0):
    exit_code, reference = direct(ev, engine, name, cell)
    ev.require(exit_code == expected, name+": independent expected CLI status")
    record = wire.execute(cell, name)
    ev.native_kernel_requests += 1
    value = envelope(ev, record, name)
    retained_source(ev, value, cell, name)
    operation, study, source, lines = split_cell(cell)
    ev.require(value["operation"] == operation, name+": operation")
    ev.require(value["outcome"]["exit_code"] == exit_code, name+": native exit status")
    ev.require(normalized(value["outcome"]["document"]) == normalized(reference),
               name+": complete native parity except source locator")
    ev.require(value["source"]["submitted_cell_sha256"] == sha(cell.encode()), name+": submitted cell")
    ev.require(value["source"]["raw_sha256"] == sha(source.encode()), name+": exact module")
    ev.require(value["source"]["utf8_bytes"] == len(source.encode()), name+": byte count")
    ev.require(value["source"]["header_lines"] == lines, name+": header/body separation")
    ev.require(value["engine"]["version"] == VERSION and value["engine"]["build_commit"] == BUILD,
               name+": version/build")
    ev.require(value["engine"]["sha256"] == sha(engine.read_bytes()), name+": engine bytes")
    ev.require(record["reply"]["status"] == ("ok" if exit_code == 0 else "error"), name+": protocol status")
    if exit_code == 0:
        ev.require(reference["source"]["text"].encode() == source.encode(), name+": native source text")
        ev.require(reference["source"]["byte_length"] == len(source.encode()), name+": native source length")
        ev.require(reference["source"]["raw_sha256"] == sha(source.encode()), name+": native raw hash")
        ev.require(value["source"]["selected_study"] == reference["source"]["selected_study"], name+": selected study")
        ev.require(all(reference[c] is False for c in FALSE_CLAIMS), name+": no native effects/authority")
        ev.require(reference["randomization_words_consumed"] == 0, name+": no native random words")
    else:
        ev.require(record["reply"]["ename"] == reference["code"], name+": typed native diagnostic")
        if "byte_start" in reference:
            position = value["diagnostic_positions"]
            for endpoint, field in (("start", "byte_start"), ("end", "byte_end")):
                byte = reference[field]
                prefix = source.encode()[:byte].decode()
                tail = prefix.rsplit("\n", 1)[-1]
                expected_position = {"module_byte_offset": byte,
                    "cell_byte_offset": byte + len(cell.encode())-len(source.encode()),
                    "line_zero_based": prefix.count("\n")+lines,
                    "column_codepoints_zero_based": len(tail),
                    "column_utf16_zero_based": len(tail.encode("utf-16-le"))//2}
                ev.require(position[endpoint] == expected_position, name+": independent Unicode "+endpoint)
    return value


def native_cases(ev, wire, engine, repo, cwd):
    sample = (repo/"native/examples/SampleMeanDemo.sl").read_text()
    normal = (repo/"native/examples/NormalLocationAndVariance.sl").read_text()
    before = snapshot(cwd)
    another = sample.replace("SampleMeanDemo", "OtherDemo").replace("SampleMean", "OtherMean")
    combined = sample+"\n"+another
    variants = [
        ("plain-source", sample, 0),
        ("explicit-plan", "%%simlang plan --study SampleMeanDemo\n"+sample, 0),
        ("normal-plan", "%%simlang plan --study NormalLocationAndVariance\n"+normal, 0),
        ("crlf", "%%simlang check --study SampleMeanDemo\n"+sample.replace("\n", "\r\n"), 0),
        ("exact-literals", "%%simlang plan\n"+sample.replace("mu : ℝ = 0", "mu : ℝ = 9007199254740993").replace("v : ℝ₊ = 1", "v : ℝ₊ = 1.0000000000000001"), 0),
        ("unicode-study", "%%simlang plan --study Δοκιμή\n"+sample.replace("SampleMeanDemo", "Δοκιμή"), 0),
        ("nfd-selector", "%%simlang check --study Cafe\u0301\n"+sample.replace("SampleMeanDemo", "Café"), 0),
        ("unicode-diagnostic", "%%simlang check\nstudy Δ {\n aims { \"ok 😀\" }\n design { n : ℕ₊ = @ }\n}\n", 3),
        ("utf16-diagnostic", "%%simlang check\nstudy Δ { aims { \"ok 😀\" @ } }\n", 3),
        ("duplicate-definition", sample[:sample.index("study ")]+sample, 3),
        ("missing-definition-after-valid-cell", sample[sample.index("study "):], 3),
        ("unknown-study", "%%simlang check --study MissingStudy\n"+sample, 3),
        ("ambiguous-studies", combined, 3),
        ("selected-first-study", "%%simlang plan --study SampleMeanDemo\n"+combined, 0),
        ("selected-second-study", "%%simlang plan --study OtherDemo\n"+combined, 0),
    ]
    values = {}
    for name, source, expected in variants:
        with ev.case(name):
            values[name] = parity(ev, wire, engine, source, name, expected)
    with ev.case("edited-and-queued-source"):
        edited = sample.replace("n : ℕ₊ = 4", "n : ℕ₊ = 8")
        left_id, right_id = wire.send(sample), wire.send(edited)
        replies = wire.collect([left_id, right_id], "queued")
        ev.native_kernel_requests += 2
        left, right = (envelope(ev, replies[i], label) for i, label in ((left_id, "first"), (right_id, "second")))
        ev.require(left["source"]["raw_sha256"] == sha(sample.encode()), "first queued snapshot")
        ev.require(right["source"]["raw_sha256"] == sha(edited.encode()), "second queued snapshot")
        ev.require(left["outcome"]["document"]["identities"]["scientific"] != right["outcome"]["document"]["identities"]["scientific"], "edited scientific identity")
        ev.require(values["plain-source"]["source"]["raw_sha256"] == left["source"]["raw_sha256"], "old output keeps original association")
    with ev.case("cell-locator-revision-association"):
        first = envelope(ev, wire.execute(sample, "cell-first", metadata={"cellId": "stable-cell"}), "cell-first")
        second = envelope(ev, wire.execute(sample+"\n", "cell-edited", metadata={"cellId": "stable-cell"}), "cell-edited")
        ev.native_kernel_requests += 2
        ev.require(second["source"]["supersedes_source_sha256"] == first["source"]["raw_sha256"], "observed edit refers to prior revision")
        ev.require(second["source"]["association"] == "submitted_revision_only", "no claim about unsent source")
    with ev.case("logical-duplicate-and-conflict"):
        identity = "nb1-logical-request"
        first = wire.execute(sample, "logical-first", msg_id=identity)
        ev.native_kernel_requests += 1
        ev.require(first["reply"]["status"] == "ok", "first request succeeds")
        for name, source, expected in (("logical-duplicate", sample, "NB1_DUPLICATE_REQUEST"),
                                       ("logical-conflict", sample+"\n", "NB1_CONFLICTING_REQUEST")):
            result = wire.execute(source, name, msg_id=identity)
            ev.require(result["reply"]["ename"] == expected, name+": request refused")
            value = envelope(ev, result, name)
            retained_source(ev, value, source, name, parsed=False)
            ev.require(value["source"]["raw_sha256"] is None, name+": no unperformed native/module binding")
    with ev.case("silent-inspection"):
        record = wire.execute(sample, "silent", silent=True)
        ev.native_kernel_requests += 1
        ev.require(record["reply"]["status"] == "ok", "silent request succeeds")
        visible = ("display_data", "execute_result", "stream", "error")
        ev.require(not any(x["message"]["header"]["msg_type"] in visible for x in record["messages"]), "silent output remains silent")
    with ev.case("host-evaluation-and-run-refusal"):
        for name, source, expected in (("run-refused", "%%simlang run\n"+sample, "NB1_EXECUTION_UNAVAILABLE"),
                                       ("header-refused", "%%simlang plan --unknown SampleMeanDemo\n"+sample, "NB1_HEADER")):
            result = wire.execute(source, name)
            ev.require(result["reply"]["ename"] == expected, name+": directive refused")
            value = envelope(ev, result, name)
            retained_source(ev, value, source, name, parsed=False)
            ev.require(value["source"]["raw_sha256"] is None, name+": rejected header has no module binding")
        ev.require(wire.execute(sample, "expressions-refused", expressions={"x": "__import__('pathlib').Path('host-eval-marker').touch()"})["reply"]["ename"] == "NB1_USER_EXPRESSIONS", "host expressions refused")
        for name, source in (("python-refused", "__import__('pathlib').Path('host-eval-marker').touch()"),
                             ("shell-refused", "!touch host-eval-marker")):
            ev.require(wire.execute(source, name)["reply"]["status"] == "error", name)
            ev.native_kernel_requests += 1
        ev.require(not (cwd/"host-eval-marker").exists(), "foreign code not evaluated")
    with ev.case("source-bound"):
        result = wire.execute(" "*(1048576+1), "large-source")
        ev.require(result["reply"]["ename"] == "NB1_SOURCE_LIMIT", "source bound refuses")
        source = envelope(ev, result, "large-source")["source"]
        ev.require(source["retention"] == "omitted_source_limit" and
                   source["association"] == "request_identity_only", "oversized source has explicit limited association")
        ev.require(source["submitted_cell_text"] is None and source["submitted_cell_sha256"] is None and
                   source["raw_sha256"] is None, "oversized source is not copied or claimed as retained")
    with ev.case("restart-and-no-definition-custody"):
        old_session = values["plain-source"]["kernel_session"]
        wire.restart()
        restarted = parity(ev, wire, engine, sample, "restart-valid")
        ev.require(restarted["kernel_session"] != old_session, "fresh kernel session")
        parity(ev, wire, engine, sample[sample.index("study "):], "restart-no-definitions", 3)
    with ev.case("workspace-store-sentinel"):
        ev.require(snapshot(cwd) == before, "inspection has no prospective-store/workspace mutation")
    return sample, values["plain-source"]["outcome"]["document"]


def fixture_engine(ev, capabilities, document):
    directory = ev.root/"synthetic"
    directory.mkdir()
    trace, path = directory/"calls.jsonl", directory/"fixture-engine.py"
    script = (
        "#!"+sys.executable+"\nimport json,os,pathlib,sys,time\n"
        "TRACE="+repr(str(trace))+"\nCAP="+repr(capabilities)+"\nGOOD="+repr(document)+"\n"
        "with open(TRACE,'a') as f: f.write(json.dumps({'argv':sys.argv[1:],'pid':os.getpid()})+'\\n')\n"
        "op=sys.argv[1]\n"
        "if op=='capabilities': print(json.dumps(CAP)); sys.exit(0)\n"
        "if op not in ('check','plan'): sys.exit(99)\n"
        "source=pathlib.Path(sys.argv[-1]).read_text()\n"
        "if source.startswith('FIXTURE_SLEEP'): time.sleep(30)\n"
        "if source.startswith('FIXTURE_OUTPUT'): print('x'*4000000); sys.exit(0)\n"
        "if source.startswith('FIXTURE_STDERR'): sys.stderr.write('x'*4000000); sys.exit(3)\n"
        "if source.startswith('FIXTURE_CRASH'): sys.exit(17)\n"
        "if source.startswith('FIXTURE_FALSE_CLAIM'): GOOD['scientific_execution']=True\n"
        "GOOD['source']['locator']=sys.argv[-1]\n"
        "GOOD['status']='Checked' if op=='check' else 'PlanVerified'\n"
        "print(json.dumps(GOOD))\n"
    )
    path.write_text(script)
    path.chmod(0o700)
    return path, trace


def rows(path):
    return [json.loads(line) for line in path.read_text().splitlines()] if path.exists() else []


def wait_child(trace, count):
    deadline = time.monotonic()+5
    while time.monotonic() < deadline:
        children = [r for r in rows(trace)[count:] if r["argv"][0] in ("check", "plan")]
        if children:
            return children[-1]["pid"]
        time.sleep(0.02)
    raise AssertionError("Synthetic child did not start")


def no_live_child(ev, pid):
    import psutil
    deadline = time.monotonic()+5
    while time.monotonic() < deadline:
        if not psutil.pid_exists(pid):
            ev.require(True, "inspection child reaped")
            return
        try:
            if psutil.Process(pid).status() == psutil.STATUS_ZOMBIE:
                ev.require(True, "inspection child terminated")
                return
        except psutil.NoSuchProcess:
            ev.require(True, "inspection child reaped")
            return
        time.sleep(0.02)
    ev.require(False, "inspection child remained live")


def synthetic_cases(ev, caps, document, sample, cwd):
    engine, trace = fixture_engine(ev, caps, document)
    prefix = ev.root/"synthetic-prefix"
    installed = subprocess.run([sys.executable, "-m", "simlang_kernel.install", "--prefix", str(prefix),
                               "--engine", str(engine), "--engine-sha256", sha(engine.read_bytes())],
                              capture_output=True, text=True, timeout=20)
    save(ev.root/"synthetic/install.json", {"exit": installed.returncode, "stdout": installed.stdout, "stderr": installed.stderr})
    ev.require(installed.returncode == 0, "synthetic fixture kernelspec installed")
    wire = Wire(ev, prefix, "simlang-inspection", cwd,
                {"SIMLANG_NB1_TIMEOUT_SECONDS": "0.6", "SIMLANG_NB1_OUTPUT_BYTES": "262144"}, synthetic=True)
    try:
        with ev.case("bounded-native-process-controls", "synthetic process fixture"):
            for name, source, expected in (
                ("timeout", "FIXTURE_SLEEP", "NB1_TIMEOUT"),
                ("stdout-flood", "FIXTURE_OUTPUT", "NB1_OUTPUT_LIMIT"),
                ("stderr-flood", "FIXTURE_STDERR", "NB1_OUTPUT_LIMIT"),
                ("exit", "FIXTURE_CRASH", "NB1_ENGINE_EXIT"),
                ("false-claim", "FIXTURE_FALSE_CLAIM", "NB1_ENGINE_RESPONSE"),
            ):
                result = wire.execute(source, "fixture-"+name)
                ev.require(result["reply"]["ename"] == expected, name+": bounded refusal")
                last = [r for r in rows(trace) if r["argv"][0] in ("check", "plan")][-1]
                no_live_child(ev, last["pid"])
        wire.close()
        wire = Wire(ev, prefix, "simlang-inspection", cwd,
                    {"SIMLANG_NB1_TIMEOUT_SECONDS": "3", "SIMLANG_NB1_OUTPUT_BYTES": "262144"}, synthetic=True)
        with ev.case("repeated-control-interrupt", "synthetic process fixture"):
            count = len(rows(trace))
            identity = wire.send("FIXTURE_SLEEP")
            pid = wait_child(trace, count)
            wire.interrupt()
            wire.interrupt()
            result = wire.collect([identity], "fixture-interrupted")[identity]
            ev.require(result["reply"]["ename"] == "NB1_INTERRUPTED", "interrupt typed as operational inspection interruption")
            retained_source(ev, envelope(ev, result, "fixture-interrupted"), "FIXTURE_SLEEP", "interrupted source")
            no_live_child(ev, pid)
            ev.require(wire.execute(sample, "after-interrupt")["reply"]["status"] == "ok", "session usable after interrupt")
        with ev.case("refusals-before-subprocess", "synthetic process fixture"):
            count = len(rows(trace))
            ev.require(wire.execute("%%simlang run\n"+sample, "fixture-run")["reply"]["ename"] == "NB1_EXECUTION_UNAVAILABLE", "run refused")
            ev.require(wire.execute(sample, "fixture-expression", expressions={"x": "1+1"})["reply"]["ename"] == "NB1_USER_EXPRESSIONS", "expression refused")
            bad_config = Wire(ev, prefix, "simlang-inspection", cwd,
                              {"SIMLANG_NB1_TIMEOUT_SECONDS": "nan"}, synthetic=True)
            try:
                result = bad_config.execute(sample, "fixture-invalid-config")
                ev.require(result["reply"]["ename"] == "NB1_LIMIT_CONFIG", "configuration refused before subprocess")
                retained_source(ev, envelope(ev, result, "fixture-invalid-config"), sample,
                                "configuration refusal", parsed=False)
            finally:
                bad_config.close()
            ev.require(len(rows(trace)) == count, "forbidden request starts no native process")
        with ev.case("changed-engine-fingerprint", "synthetic process fixture"):
            original = engine.read_bytes()
            engine.write_bytes(original+b"\n# changed bytes\n")
            count = len(rows(trace))
            ev.require(wire.execute(sample, "changed-engine")["reply"]["ename"] == "NB1_ENGINE_IDENTITY", "changed engine refused")
            ev.require(len(rows(trace)) == count, "changed engine not launched")
            engine.write_bytes(original)
        with ev.case("kernel-loss-and-child-cleanup", "synthetic process fixture"):
            count = len(rows(trace))
            identity = wire.send("FIXTURE_SLEEP")
            pid = wait_child(trace, count)
            wire.restart()
            no_live_child(ev, pid)
            result = wire.execute(sample, "after-process-loss")
            ev.require(result["reply"]["status"] == "ok", "new kernel can inspect source afresh")
            value = envelope(ev, result, "after-process-loss")
            ev.require(value["request"]["msg_id"] != identity, "new request is not old unresolved request")
        ev.require(all(row["argv"][0] in ("capabilities", "check", "plan") for row in rows(trace)),
                   "fixture logs only allow-listed CLI invocations")
    finally:
        wire.close()
    wire = Wire(ev, prefix, "simlang-inspection", cwd, {"SIMLANG_NB1_MAX_REQUESTS": "3"}, synthetic=True)
    try:
        with ev.case("bounded-ledger-retains-old-ids", "synthetic transport fixture"):
            for i in range(3):
                ev.require(wire.execute("%%simlang run\n", f"ledger-{i}", msg_id=f"ledger-{i}")["reply"]["ename"] == "NB1_EXECUTION_UNAVAILABLE", "request recorded")
            ev.require(wire.execute(sample, "ledger-full")["reply"]["ename"] == "NB1_SESSION_LIMIT", "full ledger refuses new request")
            ev.require(wire.execute("%%simlang run\n", "ledger-duplicate", msg_id="ledger-0")["reply"]["ename"] == "NB1_DUPLICATE_REQUEST", "old request identity not evicted")
    finally:
        wire.close()


def notebook_case(ev, prefix, name, path, cwd):
    with ev.case("example-notebook-save-reopen"):
        notebook = nbformat.read(path, as_version=4)
        source_before = [cell.source for cell in notebook.cells]
        specs = KernelSpecManager(kernel_dirs=[str(prefix/"share/jupyter/kernels")])
        async def execute_notebook():
            manager = AsyncKernelManager(kernel_name=name, kernel_spec_manager=specs)
            client = NotebookClient(notebook, km=manager, timeout=30, startup_timeout=25,
                                    allow_errors=False, shutdown_kernel="immediate",
                                    resources={"metadata": {"path": str(cwd)}})
            environment = dict(os.environ)
            environment.pop("PYTHONPATH", None)
            environment["PYTHONNOUSERSITE"] = "1"
            environment["IPYTHONDIR"] = str(ev.root / "ipython")
            try:
                return await asyncio.wait_for(client.async_execute(cleanup_kc=True, env=environment), timeout=180)
            finally:
                if client.kc is not None:
                    client.kc.stop_channels()
                if manager.has_kernel:
                    await manager.shutdown_kernel(now=True)
        executed = asyncio.run(execute_notebook())
        ev.require([cell.source for cell in executed.cells] == source_before, "notebook source unchanged")
        envelopes, errors, code_cells, expected_errors = 0, 0, 0, 0
        for cell in executed.cells:
            if cell.cell_type != "code":
                continue
            code_cells += 1
            ev.native_kernel_requests += 1
            expected_error = "raises-exception" in cell.metadata.get("tags", [])
            expected_errors += int(expected_error)
            cell_errors = [out for out in cell.outputs if out.output_type == "error"]
            errors += len(cell_errors)
            values = [out.data["application/json"] for out in cell.outputs
                      if "application/json" in out.get("data", {})]
            ev.require(len(values) == 1, "exactly one saved envelope per code cell")
            envelopes += 1
            value = values[0]
            retained_source(ev, value, cell.source, "saved notebook source")
            operation, study, source, lines = split_cell(cell.source)
            ev.require(value["schema"] == "SimLangNotebookInspection/v0.1" and value["purpose"] == "inspection", "saved output inspection scope")
            ev.require(value["operation"] == operation, "saved operation")
            ev.require(value["source"]["submitted_cell_sha256"] == sha(cell.source.encode()), "saved cell source association")
            ev.require(value["source"]["raw_sha256"] == sha(source.encode()) and value["source"]["utf8_bytes"] == len(source.encode()), "saved exact module association")
            ev.require(value["source"]["header_lines"] == lines and value["source"]["requested_study"] == study, "saved source header binding")
            ev.require(value["engine"]["sha256"] == ENGINE_SHA256 and value["engine"]["version"] == VERSION and value["engine"]["build_commit"] == BUILD, "saved engine binding")
            ev.require(all(value[claim] is False for claim in FALSE_CLAIMS) and value["randomization_words_consumed"] == 0, "saved outputs grant no execution authority")
            ev.require(len(cell_errors) == int(expected_error), "only tagged deliberate cell has error output")
            ev.require(value["outcome"]["status"] == ("refused" if expected_error else "ok"), "exact expected notebook cell status")
            ev.require(value["outcome"]["exit_code"] == (3 if expected_error else 0), "exact expected native notebook exit")
            if expected_error:
                ev.require(cell_errors[0].ename == value["outcome"]["document"]["code"], "saved typed native refusal")
        ev.require(envelopes == code_cells == 5 and errors == expected_errors == 1, "all five example cells inspected with exactly one deliberate refusal")
        saved = ev.root/"inspection-executed.ipynb"
        nbformat.write(executed, saved)
        ev.require(nbformat.read(saved, as_version=4) == executed, "notebook save/reopen exact roundtrip")
        # Model a frontend edit with old output still visible. The historical
        # error must retain recoverable source independently of current text.
        edited = copy.deepcopy(executed)
        old_error_cell = next(cell for cell in edited.cells if cell.cell_type == "code" and
                              "raises-exception" in cell.metadata.get("tags", []))
        original_source, original_outputs = old_error_cell.source, copy.deepcopy(old_error_cell.outputs)
        old_error_cell.source = "// Edited after inspection; the diagnostic below is historical.\n"
        edited_path = ev.root/"inspection-edited-with-historical-error.ipynb"
        nbformat.write(edited, edited_path)
        reopened = nbformat.read(edited_path, as_version=4)
        retained_error_cell = next(cell for cell in reopened.cells if cell.cell_type == "code" and
                                   "raises-exception" in cell.metadata.get("tags", []))
        historical = next(out.data["application/json"] for out in retained_error_cell.outputs
                          if "application/json" in out.get("data", {}))
        ev.require(retained_error_cell.source != original_source and
                   retained_error_cell.outputs == original_outputs, "edited cell retains unmodified historical error output")
        retained_source(ev, historical, original_source, "historical error after edit")
        ev.require(historical["outcome"]["status"] == "refused" and
                   historical["source"]["submitted_cell_sha256"] != sha(retained_error_cell.source.encode()),
                   "saved error remains associated with the submitted revision, not edited text")
        save(ev.root/"notebook-summary.json", {"inspection_envelopes": envelopes, "deliberate_errors": errors,
                                              "historical_error_source_retained_after_edit": True,
                                              "saved_output_is_execution_authority": False})


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--engine", required=True, type=Path)
    parser.add_argument("--kernel-prefix", required=True, type=Path)
    parser.add_argument("--kernel-name", default="simlang-inspection")
    parser.add_argument("--evidence-dir", required=True, type=Path)
    parser.add_argument("--example-notebook", required=True, type=Path)
    args = parser.parse_args()
    root = args.evidence_dir.resolve()
    root.mkdir(parents=True, exist_ok=False)
    ev, wire, status = Evidence(root), None, "FAIL"
    repo, engine = Path(__file__).resolve().parents[2], args.engine.resolve()
    cwd = root/"workspace"
    cwd.mkdir()
    (cwd/"results").write_bytes(b"Inspection must not access this prospective store.\n")
    try:
        with ev.case("installation-and-native-pin", "installation provenance"):
            import simlang_kernel
            imported = Path(simlang_kernel.__file__).resolve()
            ev.require("site-packages" in imported.parts and repo not in imported.parents, "installed distribution imported")
            ev.require(importlib.metadata.version("simlang-notebook") == "0.1.0a1", "adapter package version")
            ev.require(sha(engine.read_bytes()) == ENGINE_SHA256, "qualified native executable bytes")
            result = subprocess.run([str(engine), "capabilities"], capture_output=True, timeout=10, check=True)
            caps = json.loads(result.stdout)
            ev.require(caps["version"] == VERSION and caps["build_commit"] == BUILD, "independent native version/build")
            ev.require(set(caps["operations"]) == {"source.read", "source.syntax_inspection", "scientific.check", "scientific.plan"}, "pinned public operation set")
            save(root/"capabilities.json", caps)
            spec = json.loads((args.kernel_prefix/"share/jupyter/kernels"/args.kernel_name/"kernel.json").read_text())
            ev.require(spec.get("interrupt_mode") == "message", "registered message-mode interrupt")
            save(root/"kernelspec.json", spec)
        wire = Wire(ev, args.kernel_prefix, args.kernel_name, cwd)
        sample, document = native_cases(ev, wire, engine, repo, cwd)
        wire.close()
        wire = None
        synthetic_cases(ev, caps, document, sample, cwd)
        notebook_case(ev, args.kernel_prefix, args.kernel_name, args.example_notebook, cwd)
        status = "PASS"
    except Exception:
        (root/"failure.txt").write_text(traceback.format_exc())
        traceback.print_exc()
    finally:
        if wire is not None:
            try:
                wire.close()
            except Exception:
                status = "FAIL"
                with (root/"failure.txt").open("a") as failure:
                    failure.write("\nKernel cleanup failure:\n"+traceback.format_exc())
        synthetic_rows = rows(root/"synthetic/calls.jsonl")
        result = {
            "status": status, "scope": "NB1 installed notebook inspection interface",
            "cases": len(ev.cases), "assertions": ev.assertions,
            "direct_native_inspection_requests": ev.cli_requests,
            "native_kernel_inspection_requests": ev.native_kernel_requests,
            "actual_native_interface_cases": sum(c["scope"] == "native inspection interface" for c in ev.cases),
            "synthetic_control_cases": sum(c["scope"].startswith("synthetic") for c in ev.cases),
            "synthetic_execute_requests": ev.synthetic_protocol_requests,
            "synthetic_process_inspection_invocations": sum(r["argv"][0] in ("check", "plan") for r in synthetic_rows),
            "synthetic_process_capability_invocations": sum(r["argv"][0] == "capabilities" for r in synthetic_rows),
            "native_binary_sha256": sha(engine.read_bytes()), "native_build_commit": BUILD,
            "scientific_tests_run": 0, "scientific_units_run": 0, "native_builds_run": 0,
            "notebook_scientific_execution_qualified": False,
            "synthetic_controls": "separate process/transport fixtures; not native science",
        }
        save(root/"summary.json", result)
        print(json.dumps(result, indent=2), flush=True)
    return 0 if status == "PASS" else 1


if __name__ == "__main__":
    raise SystemExit(main())
