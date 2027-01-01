#!/usr/bin/env python3
"""Compare native token/located-AST or diagnostic records with frozen R.

This is source conformance only: every invocation is `check --syntax-only`.
The original input bytes and exact native JSON are retained next to the report.
No source program is executed, compiled to a scientific plan, or simulated.
"""

from __future__ import annotations

import argparse
import hashlib
import json
from pathlib import Path
import re
import subprocess
import sys


EXPECTED_PARSED = (
    "sample_mean", "native_normal", "common_normal", "registered_callables",
    "structured_normal", "integrated_source", "sample_mean_bom_crlf",
    "sample_mean_cr_only", "normalized_identifier", "unicode_hangul",
    "syntax_surface", "mathematical_callables", "string_escapes",
    "logical_newlines", "report_axis", "template_declarations",
)
EXPECTED_REFUSED = (
    "empty_module", "comment_only", "invalid_utf8", "truncated_utf8",
    "overlong_utf8", "surrogate_utf8", "embedded_nul", "embedded_bom",
    "bidi_control", "unsupported_assignment", "unsupported_power", "leading_decimal",
    "numeric_boundary", "domain_boundary", "invalid_escape", "raw_string_tab",
    "unterminated_string", "superscript_sign", "superscript_boundary",
    "unsupported_semicolon", "duplicate_argument", "argument_order", "indirect_call",
    "detached_superscript", "mixed_power", "mixed_power_rhs", "math_call_required",
    "missing_expression", "output_type_required", "missing_closing_brace",
    "missing_statement_newline", "missing_components", "missing_method",
    "duplicate_procedure", "depth_limit", "not_a_declaration",
)


class VerificationError(Exception):
    pass


def require(condition: bool, message: str) -> None:
    if not condition:
        raise VerificationError(message)


def exact_compare(actual: object, expected: object, label: str) -> int:
    """Compare every JSON type and value, including null/empty-list distinctions."""
    require(type(actual) is type(expected),
            f"{label}: JSON type {type(actual).__name__} != {type(expected).__name__}")
    if isinstance(expected, dict):
        require(set(actual) == set(expected),
                f"{label}: object fields differ: actual={sorted(actual)}, expected={sorted(expected)}")
        return sum(exact_compare(actual[key], value, f"{label}.{key}")
                   for key, value in expected.items())
    if isinstance(expected, list):
        require(len(actual) == len(expected),
                f"{label}: length {len(actual)} != {len(expected)}")
        return sum(exact_compare(a, b, f"{label}[{index}]")
                   for index, (a, b) in enumerate(zip(actual, expected)))
    require(actual == expected, f"{label}: {actual!r} != {expected!r}")
    return 1


def ast_nodes(value: object) -> int:
    if isinstance(value, dict):
        return int("tag" in value) + sum(ast_nodes(item) for item in value.values())
    if isinstance(value, list):
        return sum(ast_nodes(item) for item in value)
    return 0


def write_json(path: Path, value: dict) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(value, ensure_ascii=False, sort_keys=True, indent=2) + "\n",
                    encoding="utf-8")


def verify(args: argparse.Namespace) -> dict:
    reference_bytes = args.reference.read_bytes()
    reference = json.loads(reference_bytes)
    require(reference.get("schema") == "SimLang-P6-M1-FrozenFrontendReference-v1",
            "Frozen frontend reference schema differs")
    metadata = reference.get("reference", {})
    require(metadata.get("version") == "0.0.0.9214" and
            metadata.get("production_commit") == "ee38b7f630baa7f152c7fde92af88762432a3879" and
            metadata.get("package_tree") == "66c0f8a02c523af97a73e98a0a19958871182e6b",
            "Wrong frozen R identity")
    require(metadata.get("source_sha256", {}).get("SimLang/inst/provenance/integrated-source.sha256")
            == "78d8190c4015164b357052a5e2cff0700b9baa082b3a4d2271d0855f38d20883",
            "Wrong frozen source manifest")
    require(reference.get("unicode_profile") == "15.1.0" and
            reference.get("scientific_simulations") == 0 and reference.get("fit_attempts") == 0,
            "Reference scope differs")
    cases = reference.get("cases")
    require(isinstance(cases, list), "Reference cases missing")
    expected_ids = set(EXPECTED_PARSED + EXPECTED_REFUSED)
    require(len(cases) == len(expected_ids) and {case.get("id") for case in cases} == expected_ids,
            "Frontend fixture set differs")
    require(reference.get("parsed_cases") == len(EXPECTED_PARSED) and
            reference.get("refused_cases") == len(EXPECTED_REFUSED), "Reference counts differ")
    executable = args.executable.resolve(strict=True)
    evidence_dir = args.output.resolve().parent / "frontend-cases"
    evidence_dir.mkdir(parents=True, exist_ok=True)
    summary, comparisons, tokens, nodes = [], 0, 0, 0
    for case in cases:
        identifier = case["id"]
        require(re.fullmatch(r"[a-z][a-z0-9_]*", identifier) is not None,
                "Noncanonical fixture identifier")
        expected = case["result"]
        expected_status = "Parsed" if identifier in EXPECTED_PARSED else "Refused"
        require(expected.get("status") == expected_status, f"{identifier}: wrong control disposition")
        source = bytes.fromhex(case["source_hex"])
        require(source.hex() == case["source_hex"] and len(source) == case["byte_length"],
                f"{identifier}: source bytes differ")
        input_path = evidence_dir / f"{identifier}.sl"
        input_path.write_bytes(source)
        try:
            process = subprocess.run([str(executable), "check", "--syntax-only", str(input_path)],
                                     capture_output=True, check=False, timeout=30, cwd=evidence_dir)
        except (OSError, subprocess.TimeoutExpired) as error:
            raise VerificationError(f"{identifier}: native invocation failed: {error}") from error
        stdout_path = evidence_dir / f"{identifier}.stdout"
        stderr_path = evidence_dir / f"{identifier}.stderr"
        stdout_path.write_bytes(process.stdout)
        stderr_path.write_bytes(process.stderr)
        if expected_status == "Parsed":
            require(process.returncode == 0 and not process.stderr.strip(),
                    f"{identifier}: expected parse success, exit={process.returncode}; see {stderr_path}")
            actual = json.loads(process.stdout)
            require(actual.get("schema") == "SimLang-Native-SyntaxInspection-v0.1" and
                    actual.get("unicode_profile") == "15.1.0", f"{identifier}: inspection identity differs")
            for field in ("scientific_typing", "plan_ready", "dispatch_authorized"):
                require(actual.get(field) is False, f"{identifier}: unsupported claim in {field}")
            comparisons += exact_compare(actual.get("source"),
                                         {"byte_length": len(source), "text": source.decode("utf-8")},
                                         f"{identifier}.source")
            projected = {key: actual.get(key) for key in ("status", "tokens", "ast")}
            comparisons += exact_compare(projected, expected, identifier)
            case_tokens = len(expected["tokens"])
            case_nodes = ast_nodes(expected["ast"])
            tokens += case_tokens
            nodes += case_nodes
            summary.append({"id": identifier, "status": "PASS", "disposition": "Parsed",
                            "byte_length": len(source), "source_sha256": hashlib.sha256(source).hexdigest(),
                            "native_json_sha256": hashlib.sha256(process.stdout).hexdigest(),
                            "tokens": case_tokens, "located_ast_nodes": case_nodes})
        else:
            require(process.returncode == 3 and not process.stdout.strip(),
                    f"{identifier}: expected refusal exit3, observed {process.returncode}; see {stderr_path}")
            actual = json.loads(process.stderr)
            require(actual.get("dispatch_authorized") is False,
                    f"{identifier}: refusal must not authorize dispatch")
            projected = {key: actual.get(key) for key in expected}
            comparisons += exact_compare(projected, expected, identifier)
            summary.append({"id": identifier, "status": "PASS", "disposition": "Refused",
                            "byte_length": len(source), "source_sha256": hashlib.sha256(source).hexdigest(),
                            "native_json_sha256": hashlib.sha256(process.stderr).hexdigest(),
                            "diagnostic": projected})
    return {
        "schema": "SimLang-P6-M1-FrontendVerification-v1", "status": "PASS",
        "reference_sha256": hashlib.sha256(reference_bytes).hexdigest(),
        "executable_sha256": hashlib.sha256(executable.read_bytes()).hexdigest(),
        "parsed_cases": len(EXPECTED_PARSED), "refused_cases": len(EXPECTED_REFUSED),
        "tokens_compared": tokens, "located_ast_nodes_compared": nodes,
        "exact_value_comparisons": comparisons,
        "scientific_simulations": 0, "fit_attempts": 0,
        "cases": summary,
    }


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--reference", type=Path, required=True,
                        help="Output of export_r_frontend.R")
    parser.add_argument("--executable", type=Path, required=True,
                        help="Built simlang CLI executable")
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    try:
        result = verify(args)
    except (VerificationError, OSError, ValueError, KeyError, TypeError) as error:
        write_json(args.output, {"schema": "SimLang-P6-M1-FrontendVerification-v1",
                                 "status": "FAIL", "error": str(error)})
        print(f"FAIL frontend qualification: {error}", file=sys.stderr)
        return 1
    write_json(args.output, result)
    print(f"PASS frontend: {result['parsed_cases']} parsed, {result['refused_cases']} controlled refusals, "
          f"{result['tokens_compared']} tokens, {result['located_ast_nodes_compared']} located AST nodes")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
