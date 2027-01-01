# SimLang native engine — first M1 implementation increment

This Rust workspace begins the adopted Phase 6 M1 implementation. It contains
one engine library and a standalone CLI, with no third-party Rust dependencies.
The native development version is `0.1.0-dev.1`; the frozen R reference remains
`0.0.0.9214` at `ee38b7f630baa7f152c7fde92af88762432a3879`.

## Build and inspect a source file

Use the pinned Rust `1.101.0` toolchain:

```sh
cd native
cargo build --release --locked --offline
./target/release/simlang capabilities
./target/release/simlang check --syntax-only examples/SampleMeanDemo.sl
```

The qualification artifact contains `simlang` and a `simLang` alias for the same
executable. R and Python are qualification tools, not execution dependencies of
the native binary.

`check --syntax-only` reports located tokens and a structural syntax tree. Raw
number spellings, Unicode 15.1 normalization and source byte locations retain
the frozen frontend contract. A successful inspection does not establish
scientific typing, a verified plan, readiness, or admission.

The public bounds are 1 MiB of source, 131,072 tokens, parser recursion depth 100
and AST depth 100. The separate AST bound also controls long flat operator and
postfix chains. Exceeding a bound produces a structured refusal.

The CLI also provides `--help` and `--version`. `run FILE` currently returns
`NATIVE_EXECUTION_UNAVAILABLE` before reading the file or creating a store. It
will use the checked-plan, realization and evidence services as they are added
within M1. This increment is not the initial M1 source-to-report acceptance or
complete serial closure.

| Exit status | Meaning |
| --- | --- |
| 0 | Requested inspection/discovery succeeded |
| 2 | Invalid command or arguments |
| 3 | Source, syntax, or inspection-bound refusal |
| 4 | Native scientific execution is unavailable |
| 5 | Input/output failure |

## Shared engine services

- `frontend`: bounded UTF-8 source ingestion, pinned Unicode lexical handling,
  structural parsing, original spans and staged diagnostics.
- `rng`: reference-compatible seed expansion, MRG32k3a integer transitions,
  stream jumps, ordered address allocation and budgeted cursors. Primitive
  conformance does not qualify a Normal transform or scientific independence.

The development-only `rng_vectors` example exposes exact interoperability
vectors to the independent R/Python qualification harness. It is not a public
sampling command or a scientific execution route.

## Qualification

Run `python3 tools/run_p6_m1_qualification.py --help` from the repository root.
The Linux workflow checks the complete frozen package, source manifest,
formatting, lints, Rust tests, standalone CLI behavior, frozen R frontend
equivalence and independent exact primitive vectors. It preserves native and
reference logs, structured results, build identity and artifact hashes.

The controlling increment scope and resource limits are in
`planning/phase6/m1-native-entry/CONTRACT.md`. The full Book IV M1 acceptance
continues to require A1-shaped source-to-report execution, recovery, and the
remaining mandatory serial capability rows.

Unicode-derived data retain their existing notices under `profiles/unicode`.
