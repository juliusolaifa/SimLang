"""Exact source transport to an explicitly pinned public native CLI."""

from __future__ import annotations

import asyncio
from dataclasses import dataclass
import hashlib
import json
import math
import os
from pathlib import Path
import re
import shlex
import tempfile
from typing import Any


ENGINE_VERSION = "0.1.0-dev.7"
ENGINE_COMMIT = "1fc9b271dda68d345b926eb0ff9ee3f767bbe6c1"
PROFILE = "scalar-normal-inspection-v0.1"
SOURCE_BYTES = 1_048_576
OUTPUT_BYTES = 40 * 1024 * 1024
STDERR_BYTES = 65_536
TIMEOUT_SECONDS = 10.0
MAX_REQUESTS = 512
ENGINE_MAX_BYTES = 16 * 1024 * 1024
FALSE_CLAIMS = (
    "plan_ready", "runtime_ready", "dispatch_authorized", "scientific_execution",
    "scientific_admission", "scientific_work_started", "store_accessed",
)


class NotebookRefusal(Exception):
    """A typed adapter refusal, distinct from a native scientific diagnostic."""

    def __init__(self, code: str, message: str):
        super().__init__(message)
        self.code = code
        self.message = message


def digest(payload: bytes) -> str:
    return hashlib.sha256(payload).hexdigest()


@dataclass(frozen=True)
class InspectionRequest:
    operation: str
    study: str | None
    source: str
    cell_sha256: str
    source_sha256: str
    header_lines: int = 0
    header_bytes: int = 0

    @classmethod
    def from_cell(cls, code: str) -> "InspectionRequest":
        if not isinstance(code, str):
            raise NotebookRefusal("NB1_SOURCE_TYPE", "The submitted cell must be text.")
        try:
            cell_bytes = code.encode("utf-8")
        except UnicodeError as error:
            raise NotebookRefusal("NB1_SOURCE_ENCODING", "The cell is not valid UTF-8 text.") from error
        if len(cell_bytes) > SOURCE_BYTES + 8192:
            raise NotebookRefusal("NB1_SOURCE_LIMIT", "The cell exceeds the bounded source envelope.")
        operation, study, source, header_lines, header_bytes = "check", None, code, 0, 0
        first, separator, tail = code.partition("\n")
        if first.startswith("%%simlang"):
            if len(first.encode("utf-8")) > 8192:
                raise NotebookRefusal("NB1_HEADER_LIMIT", "The inspection header exceeds 8192 bytes.")
            try:
                words = shlex.split(first)
            except ValueError as error:
                raise NotebookRefusal("NB1_HEADER", "Malformed inspection header quoting.") from error
            if len(words) >= 2 and words[0] == "%%simlang" and words[1] == "run":
                raise NotebookRefusal("NB1_EXECUTION_UNAVAILABLE", "NB1 permits inspection only; scientific execution is unavailable.")
            if len(words) not in (2, 4) or words[0] != "%%simlang" or words[1] not in ("check", "plan"):
                raise NotebookRefusal("NB1_HEADER", "Use %%simlang check|plan [--study NAME].")
            operation = words[1]
            if len(words) == 4:
                if words[2] != "--study" or not words[3] or any(ord(c) < 32 or ord(c) == 127 for c in words[3]):
                    raise NotebookRefusal("NB1_HEADER", "Study selection must be one nonempty text argument.")
                study = words[3]
            if not separator:
                raise NotebookRefusal("NB1_HEADER", "An inspection header must end with a newline before its source body.")
            source = tail
            header_lines = 1
            header_bytes = len((first + separator).encode("utf-8"))
        payload = source.encode("utf-8")
        if len(payload) > SOURCE_BYTES:
            raise NotebookRefusal("NB1_SOURCE_LIMIT", "The module exceeds the 1 MiB native inspection bound.")
        return cls(operation, study, source, digest(cell_bytes), digest(payload), header_lines, header_bytes)


@dataclass(frozen=True)
class EngineConfig:
    path: Path
    sha256: str

    def __post_init__(self):
        path = Path(self.path)
        if not path.is_absolute() or not re.fullmatch(r"[0-9a-f]{64}", self.sha256):
            raise NotebookRefusal("NB1_ENGINE_CONFIG", "An absolute engine path and lowercase expected SHA-256 are required.")
        object.__setattr__(self, "path", path)

    @classmethod
    def from_env(cls) -> "EngineConfig":
        return cls(Path(os.environ.get("SIMLANG_ENGINE", "")), os.environ.get("SIMLANG_ENGINE_SHA256", ""))

    def verify_file(self) -> None:
        try:
            if not self.path.is_file() or not os.access(self.path, os.X_OK):
                raise OSError("not an executable regular file")
            if not 0 < self.path.stat().st_size <= ENGINE_MAX_BYTES:
                raise OSError("executable outside the bounded engine-file profile")
            with self.path.open("rb") as source:
                fingerprint = hashlib.file_digest(source, "sha256").hexdigest()
        except OSError as error:
            raise NotebookRefusal("NB1_ENGINE_CONFIG", "The configured native executable is unavailable.") from error
        if fingerprint != self.sha256:
            raise NotebookRefusal("NB1_ENGINE_IDENTITY", "The native executable does not match the independently supplied fingerprint.")


@dataclass(frozen=True)
class Limits:
    timeout_seconds: float = TIMEOUT_SECONDS
    output_bytes: int = OUTPUT_BYTES
    max_requests: int = MAX_REQUESTS

    def __post_init__(self):
        if not isinstance(self.timeout_seconds, (int, float)) or not math.isfinite(self.timeout_seconds) or not 0 < self.timeout_seconds <= TIMEOUT_SECONDS:
            raise NotebookRefusal("NB1_LIMIT_CONFIG", "The inspection deadline must be positive and at most 10 seconds.")
        if type(self.output_bytes) is not int or not 1024 <= self.output_bytes <= OUTPUT_BYTES:
            raise NotebookRefusal("NB1_LIMIT_CONFIG", "The output bound must be between 1024 bytes and 40 MiB.")
        if type(self.max_requests) is not int or not 1 <= self.max_requests <= MAX_REQUESTS:
            raise NotebookRefusal("NB1_LIMIT_CONFIG", "The request ledger bound must be between 1 and 512.")

    @classmethod
    def from_env(cls) -> "Limits":
        try:
            return cls(float(os.environ.get("SIMLANG_NB1_TIMEOUT_SECONDS", str(TIMEOUT_SECONDS))),
                       int(os.environ.get("SIMLANG_NB1_OUTPUT_BYTES", str(OUTPUT_BYTES))),
                       int(os.environ.get("SIMLANG_NB1_MAX_REQUESTS", str(MAX_REQUESTS))))
        except ValueError as error:
            raise NotebookRefusal("NB1_LIMIT_CONFIG", "Invalid numeric inspection limit.") from error


def _strict_json(payload: bytes) -> dict[str, Any]:
    def pairs(items):
        result = {}
        for key, value in items:
            if key in result:
                raise ValueError("duplicate JSON member")
            result[key] = value
        return result

    def constant(value):
        raise ValueError("nonfinite JSON value")

    try:
        result = json.loads(payload.decode("utf-8"), object_pairs_hook=pairs, parse_constant=constant)
        if not isinstance(result, dict):
            raise ValueError("not a JSON object")
        return result
    except (UnicodeError, ValueError, RecursionError) as error:
        raise NotebookRefusal("NB1_ENGINE_RESPONSE", "The native response is not one bounded, unambiguous JSON object.") from error


def map_span(source: str, span: dict[str, Any], header_lines: int = 0, header_bytes: int = 0) -> dict[str, Any] | None:
    """Map engine byte endpoints; preserve the untouched native span elsewhere."""
    if "byte_start" not in span or "byte_end" not in span:
        return None
    payload = source.encode("utf-8")
    start, end = span["byte_start"], span["byte_end"]
    if type(start) is not int or type(end) is not int or not 0 <= start <= end <= len(payload):
        raise NotebookRefusal("NB1_ENGINE_RESPONSE", "The diagnostic byte span is outside the submitted module.")

    def position(offset):
        try:
            prefix = payload[:offset].decode("utf-8")
        except UnicodeError as error:
            raise NotebookRefusal("NB1_ENGINE_RESPONSE", "A diagnostic byte endpoint splits a UTF-8 character.") from error
        line_text = prefix.rsplit("\n", 1)[-1]
        return {"line_zero_based": prefix.count("\n") + header_lines,
                "column_codepoints_zero_based": len(line_text),
                "column_utf16_zero_based": len(line_text.encode("utf-16-le")) // 2,
                "cell_byte_offset": offset + header_bytes,
                "module_byte_offset": offset}
    return {"basis": "submitted_cell_revision", "start": position(start), "end": position(end)}


@dataclass(frozen=True)
class InspectionOutcome:
    exit_code: int
    document: dict[str, Any]
    engine: dict[str, Any]

    @property
    def status(self):
        return "ok" if self.exit_code == 0 else "refused"


class NativeInspector:
    """Calls only capabilities/check/plan in a private, disposable source directory."""

    def __init__(self, config: EngineConfig, limits: Limits | None = None):
        self.config = config
        self.limits = limits or Limits()
        self._process: asyncio.subprocess.Process | None = None
        self._cleanup_unresolved = False

    async def _run(self, arguments: list[str], cwd: Path, output_limit: int | None = None):
        self.config.verify_file()
        if self._cleanup_unresolved:
            raise NotebookRefusal("NB1_CLEANUP_UNRESOLVED", "A prior child cleanup is unresolved; restart the kernel.")
        if self._process is not None:
            raise NotebookRefusal("NB1_BUSY", "A native inspection is already active.")
        process = None
        readers = []

        async def read_bounded(stream, bound):
            chunks, count = [], 0
            while chunk := await stream.read(65536):
                count += len(chunk)
                if count > bound:
                    raise NotebookRefusal("NB1_OUTPUT_LIMIT", "The native response exceeded its inspection output bound.")
                chunks.append(chunk)
            return b"".join(chunks)

        try:
            launch = asyncio.create_task(asyncio.create_subprocess_exec(
                str(self.config.path), *arguments, cwd=str(cwd),
                env={"PATH": "/usr/bin:/bin", "LANG": "C.UTF-8", "LC_ALL": "C.UTF-8"},
                stdin=asyncio.subprocess.DEVNULL, stdout=asyncio.subprocess.PIPE,
                stderr=asyncio.subprocess.PIPE,
            ))
            # A control interrupt arriving during process creation must still
            # acquire and reap the child; no subprocess can escape via this race.
            try:
                process = await asyncio.shield(launch)
            except asyncio.CancelledError:
                process = await launch
                raise
            self._process = process
            readers = [asyncio.create_task(read_bounded(process.stdout, output_limit or self.limits.output_bytes)),
                       asyncio.create_task(read_bounded(process.stderr, STDERR_BYTES)),
                       asyncio.create_task(process.wait())]
            try:
                stdout, stderr, exit_code = await asyncio.wait_for(asyncio.gather(*readers), self.limits.timeout_seconds)
            except asyncio.TimeoutError as error:
                raise NotebookRefusal("NB1_TIMEOUT", "The bounded native inspection deadline expired.") from error
            if exit_code < 0:
                raise NotebookRefusal("NB1_ENGINE_EXIT", "The native inspection ended without a complete response.")
            return exit_code, stdout, stderr
        except OSError as error:
            raise NotebookRefusal("NB1_ENGINE_IO", "The native inspection process could not be started.") from error
        finally:
            if process is not None and process.returncode is None:
                try:
                    process.kill()
                except ProcessLookupError:
                    pass
            for reader in readers:
                if not reader.done():
                    reader.cancel()
            if readers:
                await asyncio.gather(*readers, return_exceptions=True)
            if process is not None:
                # A paused PIPE reader can keep process.wait pending after a
                # kill. Drain remaining buffered bytes without retaining them.
                async def discard(stream):
                    while await stream.read(65536):
                        pass
                cleanup = [asyncio.create_task(discard(process.stdout)),
                           asyncio.create_task(discard(process.stderr)),
                           asyncio.create_task(process.wait())]
                try:
                    await asyncio.wait_for(asyncio.gather(*cleanup), 2.0)
                except (asyncio.TimeoutError, OSError) as error:
                    self._cleanup_unresolved = True
                    raise NotebookRefusal("NB1_CLEANUP_UNRESOLVED", "The native child cleanup could not be confirmed; restart the kernel.") from error
                finally:
                    for step in cleanup:
                        if not step.done():
                            step.cancel()
                    await asyncio.gather(*cleanup, return_exceptions=True)
            self._process = None

    async def probe(self, cwd: Path | None = None) -> dict[str, Any]:
        if cwd is None:
            with tempfile.TemporaryDirectory(prefix="simlang-nb1-probe-") as directory:
                return await self.probe(Path(directory))
        code, stdout, stderr = await self._run(["capabilities"], cwd, output_limit=65536)
        if code != 0 or stderr:
            raise NotebookRefusal("NB1_ENGINE_IDENTITY", "Native capability discovery did not succeed cleanly.")
        caps = _strict_json(stdout)
        expected = {"schema": "SimLangNativeCapabilities/v0.2", "version": ENGINE_VERSION,
                    "build_commit": ENGINE_COMMIT, "planning_profile": PROFILE,
                    "source_binding_profile": "single-module-explicit-study-v1"}
        if any(caps.get(key) != value for key, value in expected.items()):
            raise NotebookRefusal("NB1_ENGINE_IDENTITY", "The native build/profile is outside NB1's pinned qualification.")
        operations = caps.get("operations")
        if not isinstance(operations, list) or not all(isinstance(item, str) for item in operations) or not {"scientific.check", "scientific.plan"}.issubset(operations):
            raise NotebookRefusal("NB1_ENGINE_IDENTITY", "The required native inspection operations are absent.")
        if any(caps.get(key) is not False for key in FALSE_CLAIMS[:5]):
            raise NotebookRefusal("NB1_ENGINE_IDENTITY", "The native public capability scope does not match inspection-only NB1.")
        return {"version": ENGINE_VERSION, "build_commit": ENGINE_COMMIT, "sha256": self.config.sha256,
                "planning_profile": PROFILE}

    async def inspect(self, request: InspectionRequest) -> InspectionOutcome:
        if request.operation not in ("check", "plan"):
            raise NotebookRefusal("NB1_EXECUTION_UNAVAILABLE", "NB1 permits only check and plan.")
        # Revalidate public dataclass inputs; callers cannot bypass source custody.
        source = request.source.encode("utf-8")
        if len(source) > SOURCE_BYTES or digest(source) != request.source_sha256:
            raise NotebookRefusal("NB1_SOURCE_LIMIT", "The source snapshot is invalid or outside the inspection bound.")
        with tempfile.TemporaryDirectory(prefix="simlang-nb1-") as directory:
            root = Path(directory)
            engine = await self.probe(root)
            path = root / "submitted.sl"
            with path.open("xb") as output:
                os.chmod(path, 0o600)
                output.write(source)
            args = [request.operation]
            if request.study is not None:
                args.extend(["--study", request.study])
            args.extend(["--", str(path)])
            code, stdout, stderr = await self._run(args, root)
            if code == 0:
                if stderr:
                    raise NotebookRefusal("NB1_ENGINE_RESPONSE", "Successful inspection unexpectedly wrote diagnostics.")
                document = _strict_json(stdout)
                if document.get("schema") != "SimLang-Native-CheckedPlan-v0.1" or document.get("purpose") != "inspection":
                    raise NotebookRefusal("NB1_ENGINE_RESPONSE", "Native success is not the qualified inspection schema.")
                expected_status = "Checked" if request.operation == "check" else "PlanVerified"
                if document.get("status") != expected_status or any(document.get(key) is not False for key in FALSE_CLAIMS):
                    raise NotebookRefusal("NB1_ENGINE_RESPONSE", "Native success carries an incompatible status or authority claim.")
                source_record = document.get("source", {})
                selected = source_record.get("selected_study")
                if source_record.get("text") != request.source or source_record.get("raw_sha256") != request.source_sha256 or source_record.get("byte_length") != len(source):
                    raise NotebookRefusal("NB1_ENGINE_RESPONSE", "Native source identity does not match the submitted snapshot.")
                # The qualified frontend owns pinned Unicode normalization of
                # selectors; raw requested spelling can differ from its NFC name.
                if not isinstance(selected, str) or not selected:
                    raise NotebookRefusal("NB1_ENGINE_RESPONSE", "Native study selection is absent from the inspection result.")
            elif code in (2, 3, 4, 5):
                if stdout:
                    raise NotebookRefusal("NB1_ENGINE_RESPONSE", "Native refusal unexpectedly supplied success output.")
                document = _strict_json(stderr)
                if document.get("status") != "Refused" or not isinstance(document.get("code"), str) or document.get("dispatch_authorized") is not False:
                    raise NotebookRefusal("NB1_ENGINE_RESPONSE", "Native refusal is not a qualified diagnostic.")
            else:
                raise NotebookRefusal("NB1_ENGINE_EXIT", "The native inspection returned an unsupported exit status.")
            return InspectionOutcome(code, document, engine)
