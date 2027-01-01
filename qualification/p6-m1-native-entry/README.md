# M1 native foundations: independent deterministic qualification

This directory qualifies source syntax and the primitive R01 RNG contract against
the frozen SimLang `0.0.0.9214` reference. It does not execute a SimLang study,
generate Normal observations, estimate a target, fit a model, or claim completion
of the M1 source-to-report acceptance contract.

## Interfaces

The qualification coordinator must verify the complete frozen package identity
before these checks. Both R exporters independently verify the SHA-256 identities
of the exact lexer, parser, allocation/backend files, pinned Unicode files and
original integrated source manifest before sourcing any reference functions.
The files are loaded into a private R environment; the R package is unchanged.
R 4.5.2 or later and the Linux `sha256sum` command are required. No extra R package
is needed. The mandatory qualification environment remains the pinned GitHub
Linux R 4.5.2 workflow.

Run from the repository root, with `EVIDENCE` pointing outside the checkout:

```sh
Rscript qualification/p6-m1-native-entry/export_r_frontend.R --repo-root "$PWD" --output "$EVIDENCE/r-frontend.json"
Rscript qualification/p6-m1-native-entry/export_r_rng.R --repo-root "$PWD" --output "$EVIDENCE/r-rng.json"
python3 qualification/p6-m1-native-entry/verify_frontend.py --reference "$EVIDENCE/r-frontend.json" --executable "$SIMLANG_BINARY" --output "$EVIDENCE/frontend-verification.json"
python3 qualification/p6-m1-native-entry/verify_rng.py --r-reference "$EVIDENCE/r-rng.json" --executable "$RNG_VECTORS_BINARY" --output "$EVIDENCE/rng-verification.json"
```

`SIMLANG_BINARY` is the built native CLI. `RNG_VECTORS_BINARY` is the built
`rng_vectors` example, invoked directly as `rng_vectors SEED SLOT OFFSET COUNT`.
Neither comparator invokes a compiler or accesses a network. All processes have
a bounded timeout. Failed comparisons emit a `FAIL` JSON report and exit nonzero.

## Source oracle

The R exporter exercises 52 fixed controls: 16 accepted modules and 36 expected
refusals. It includes the delivered SampleMean source, five unchanged installed
native source examples, BOM/CRLF/CR source locations, NFC identifiers, Hangul,
Unicode aliases, exact numeric lexemes, quoted escapes, multiline grouping,
templates and report axes. Invalid controls cover malformed UTF-8, forbidden
code points, unsupported operators, literal boundaries, strings, superscript
rules, direct-call restrictions, declaration structure and the nesting limit.

Every control has an independently declared expected acceptance or diagnostic
code. The exporter fails before writing its reference if a control does not
exercise that outcome. The native comparator requires the exact fixture set,
compares every token field and every located AST field, and compares diagnostic
stage, code, byte span, line/column and actual token for refusals. Diagnostic prose
is deliberately excluded. JSON types and null/empty-array distinctions are
checked, not just textual equality. The original input bytes and native stdout
and stderr are retained in `frontend-cases/` beside the verification report.

An accepted parse is required to retain `scientific_typing=false`,
`plan_ready=false` and `dispatch_authorized=false`. Syntax acceptance of a source
fixture containing a fit declaration does not run that fit or qualify it.

## RNG oracle and word budget

The fixed `rng_cases.tsv` contains **17 requests and 324 output words per
implementation**. A full three-way comparison consumes **972 primitive words**
across the Python oracle, frozen R backend and native Rust implementation. The
Python verifier refuses a case table whose three-way total exceeds 1,500 words.
This leaves 528 words for other bounded primitive unit controls in the same
qualification run. Invalid requests and zero-length requests consume no output
words. Large jumps are matrix exponentiations, never sequential generation of
the skipped words.

The independent Python oracle uses arbitrary-precision integer arithmetic. It
derives the state directly from the one-step recurrence at exponent
`slot * 2^127 + offset`; it does not read, import or copy the R or Rust precomputed
stream-jump constants. Uniform bits are independently rounded from exact
rational arithmetic: first the represented reciprocal `1 / (m1 + 1)`, then its
product with the exact numerator. No host floating-point multiplication supplies
the expected bits. The frozen R exporter separately uses the unchanged backend
and retains its exact big-endian binary64 representations.

Controls include both seed boundaries, the largest stream slot, large and
non-power-of-two offsets, consumption ending at the maximum offset, empty
requests, adjacent slices, and seed 2071's initialization rejection of candidate
4294947177. Each request compares its initial state, every numerator, every
uniform bit pattern and its final state. Nine invalid-request controls check
argument count, integer bounds and offset-budget refusal. Adjacent native slices
must also join at identical states without another draw.

These are deterministic functional conformance checks. They do not establish
statistical independence, cryptographic properties, distribution quality,
scientific admission, a live allocation ledger, or a performance claim.
