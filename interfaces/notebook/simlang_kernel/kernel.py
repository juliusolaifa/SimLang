"""Jupyter transport for the bounded NB1 inspection profile."""

from __future__ import annotations

import asyncio
import hashlib
import json
import signal
import uuid

from ipykernel.kernelbase import Kernel

from . import __version__
from .bridge import EngineConfig, FALSE_CLAIMS, InspectionRequest, Limits, NativeInspector, NotebookRefusal, SOURCE_BYTES, map_span


class SimLangKernel(Kernel):
    implementation = "simlang-inspection"
    implementation_version = __version__
    language = "simlang"
    language_version = "0.1.0-dev.7"
    language_info = {"name": "simlang", "version": language_version,
                     "mimetype": "text/x-simlang", "file_extension": ".sl"}
    banner = "SimLang NB1 — inspection only. Cells check source or inspect plans; no scientific execution."

    def __init__(self, **kwargs):
        super().__init__(**kwargs)
        self._kernel_session = uuid.uuid4().hex
        self._requests = {}
        self._cells = {}
        self._active_task = None
        self._active_loop = None
        self._inspector = None
        self._limits = None
        self._config_error = None
        try:
            self._limits = Limits.from_env()
            self._inspector = NativeInspector(EngineConfig.from_env(), self._limits)
        except NotebookRefusal as error:
            self._config_error = error

    def _request_interrupt(self):
        task, loop = self._active_task, self._active_loop
        if task is not None and loop is not None and not task.done():
            def cancel_once():
                # Repeated controls cannot interrupt the child's cleanup.
                if task is self._active_task and not task.done() and not task.cancelling():
                    task.cancel()
            loop.call_soon_threadsafe(cancel_once)
            return True
        return False

    def pre_handler_hook(self):
        self.saved_sigint_handler = signal.signal(signal.SIGINT, lambda _s, _f: self._request_interrupt())

    def post_handler_hook(self):
        signal.signal(signal.SIGINT, self.saved_sigint_handler)

    async def interrupt_request(self, stream, ident, parent):
        requested = self._request_interrupt()
        if self.session:
            self.session.send(stream, "interrupt_reply", {"status": "ok", "interruption_requested": requested}, parent, ident=ident)

    def do_shutdown(self, restart):
        self._request_interrupt()
        return {"status": "ok", "restart": restart}

    @staticmethod
    def _reply_error(code, message, count):
        return {"status": "error", "execution_count": count, "ename": code,
                "evalue": message, "traceback": [f"{code}: {message}"]}

    @staticmethod
    def _bounded_locator(value):
        if not isinstance(value, str):
            return False
        try:
            return 0 < len(value.encode("utf-8")) <= 1024
        except UnicodeError:
            return False

    @staticmethod
    def _source_snapshot(code):
        """Retain bounded incoming source before any adapter refusal can occur.

        A single exact cell string plus the parsed header byte count recovers
        the native module, including for diagnostics whose native document
        does not repeat source text. Oversized or malformed input never enters
        the output as an unbounded or lossy source representation.
        """
        source = {
            "submitted_cell_text": None, "submitted_cell_sha256": None,
            "submitted_cell_utf8_bytes": None, "retention": "omitted_non_text",
            "raw_sha256": None, "utf8_bytes": None,
            "header_lines": None, "header_bytes": None,
            "requested_study": None, "selected_study": None,
            "association": "request_identity_only",
            "client_cell_id": None, "supersedes_source_sha256": None,
        }
        if not isinstance(code, str):
            return source
        # The optional transport header has the same bounded allowance as
        # InspectionRequest. Plain modules retain the 1 MiB source ceiling.
        limit = SOURCE_BYTES + 8192 if code.startswith("%%simlang") else SOURCE_BYTES
        if len(code) > limit:
            source["retention"] = "omitted_source_limit"
            return source
        try:
            payload = code.encode("utf-8")
        except UnicodeError:
            source["retention"] = "omitted_invalid_utf8"
            return source
        source["submitted_cell_utf8_bytes"] = len(payload)
        if len(payload) > limit:
            source["retention"] = "omitted_source_limit"
            return source
        source.update(submitted_cell_text=code,
                      submitted_cell_sha256=hashlib.sha256(payload).hexdigest(),
                      retention="exact_submitted_cell", association="submitted_revision_only")
        return source

    async def do_execute(self, code, silent, store_history=True, user_expressions=None,
                         allow_stdin=False, *, cell_meta=None, cell_id=None):
        # Control requests must never replace the shell request's source binding.
        parent = self.get_parent("shell")
        header = parent.get("header", {})
        client_session, msg_id = header.get("session"), header.get("msg_id")
        request = None
        envelope = {
            "schema": "SimLangNotebookInspection/v0.1", "purpose": "inspection",
            "adapter_version": __version__, "kernel_session": self._kernel_session,
            "request": {"client_session": client_session, "msg_id": msg_id},
            "source": self._source_snapshot(code), "engine": None, "operation": None,
            "diagnostic_positions": None,
            **{name: False for name in FALSE_CLAIMS},
            "randomization_words_consumed": 0,
        }
        outcome = None
        reply = None
        try:
            omitted = envelope["source"]["retention"]
            if omitted == "omitted_non_text":
                raise NotebookRefusal("NB1_SOURCE_TYPE", "The submitted cell must be text; no source snapshot was retained.")
            if omitted == "omitted_invalid_utf8":
                raise NotebookRefusal("NB1_SOURCE_ENCODING", "The cell is not valid UTF-8 text; no lossy source snapshot was retained.")
            if omitted == "omitted_source_limit":
                raise NotebookRefusal("NB1_SOURCE_LIMIT", "The cell exceeds the bounded source envelope; its source snapshot was omitted.")
            if self._config_error is not None:
                raise self._config_error
            if not all(self._bounded_locator(value) for value in (client_session, msg_id)):
                raise NotebookRefusal("NB1_REQUEST_ID", "A bounded client session and message identifier are required.")
            # Content and the supported cell locator are bound before invocation.
            try:
                fingerprint = hashlib.sha256(json.dumps({"content": parent.get("content", {}), "cell_id": cell_id}, sort_keys=True, ensure_ascii=False,
                                                          allow_nan=False, separators=(",", ":")).encode("utf-8")).hexdigest()
            except (ValueError, TypeError, UnicodeError) as error:
                raise NotebookRefusal("NB1_REQUEST", "Malformed inspection request content.") from error
            key = (client_session, msg_id)
            if key in self._requests:
                reason = "NB1_DUPLICATE_REQUEST" if self._requests[key] == fingerprint else "NB1_CONFLICTING_REQUEST"
                raise NotebookRefusal(reason, "This session already recorded that request identity; no new native inspection was started.")
            if len(self._requests) >= self._limits.max_requests:
                raise NotebookRefusal("NB1_SESSION_LIMIT", "The bounded inspection request ledger is full; restart the kernel.")
            self._requests[key] = fingerprint
            request = InspectionRequest.from_cell(code)
            envelope["operation"] = request.operation
            envelope["source"].update(raw_sha256=request.source_sha256,
                                      utf8_bytes=len(request.source.encode("utf-8")),
                                      header_lines=request.header_lines,
                                      header_bytes=request.header_bytes,
                                      requested_study=request.study)
            if cell_id is not None:
                if not self._bounded_locator(cell_id):
                    raise NotebookRefusal("NB1_CELL_ID", "A supplied cell locator must be bounded nonempty text.")
                cell_key = (client_session, cell_id)
                previous = self._cells.get(cell_key)
                envelope["source"]["client_cell_id"] = cell_id
                if previous is not None and previous != request.source_sha256:
                    envelope["source"]["supersedes_source_sha256"] = previous
                self._cells[cell_key] = request.source_sha256
            if user_expressions:
                raise NotebookRefusal("NB1_USER_EXPRESSIONS", "NB1 does not evaluate host user expressions.")
            self._active_loop = asyncio.get_running_loop()
            # Cancel this operation, never the kernel's long-lived dispatch task.
            self._active_task = asyncio.create_task(self._inspector.inspect(request))
            outcome = await self._active_task
            envelope["engine"] = outcome.engine
            envelope["outcome"] = {"status": outcome.status, "exit_code": outcome.exit_code, "document": outcome.document}
            envelope["source"]["selected_study"] = outcome.document.get("source", {}).get("selected_study")
            envelope["diagnostic_positions"] = map_span(request.source, outcome.document, request.header_lines, request.header_bytes)
            if outcome.exit_code:
                reply = self._reply_error(outcome.document["code"], outcome.document.get("message", "Native inspection refused."), self.execution_count)
            else:
                reply = {"status": "ok", "execution_count": self.execution_count, "payload": [], "user_expressions": {}}
        except asyncio.CancelledError:
            error = NotebookRefusal("NB1_INTERRUPTED", "Inspection was interrupted; no scientific execution was authorized.")
            envelope["outcome"] = {"status": "interrupted", "exit_code": None,
                                   "document": {"code": error.code, "stage": "notebook", "message": error.message}}
            reply = self._reply_error(error.code, error.message, self.execution_count)
        except NotebookRefusal as error:
            envelope["outcome"] = {"status": "refused", "exit_code": None,
                                   "document": {"code": error.code, "stage": "notebook", "message": error.message}}
            reply = self._reply_error(error.code, error.message, self.execution_count)
        except Exception:
            # A transport defect must not expose a successful or scientific result.
            envelope["outcome"] = {"status": "unresolved", "exit_code": None,
                                   "document": {"code": "NB1_INTERNAL", "stage": "notebook", "message": "The inspection adapter could not complete this request."}}
            reply = self._reply_error("NB1_INTERNAL", envelope["outcome"]["document"]["message"], self.execution_count)
        finally:
            self._active_task = None
            self._active_loop = None

        if not silent:
            if reply["status"] == "ok":
                selected = envelope["source"]["selected_study"]
                text = f"SimLang inspection only — {outcome.document['status']}\nStudy: {selected}\nSource SHA-256: {request.source_sha256}\nNo scientific execution or store access."
            else:
                text = f"SimLang inspection only — {reply['ename']}\n{reply['evalue']}"
                if envelope["source"]["submitted_cell_sha256"] is not None:
                    text += f"\nSubmitted cell SHA-256: {envelope['source']['submitted_cell_sha256']}"
                else:
                    text += f"\nSource association: request identity only ({envelope['source']['retention']})."
            if envelope["source"].get("supersedes_source_sha256"):
                text += f"\nPrevious cell source {envelope['source']['supersedes_source_sha256']} is historical for this submitted revision."
            self.session.send(self.iopub_socket, "display_data", {"data": {"text/plain": text, "application/json": envelope}, "metadata": {}}, parent=parent)
            if reply["status"] == "error":
                self.session.send(self.iopub_socket, "error", {key: reply[key] for key in ("ename", "evalue", "traceback")}, parent=parent)
        return reply
