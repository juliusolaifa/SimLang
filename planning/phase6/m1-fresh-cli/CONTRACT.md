# M1 explicit fresh source-to-report CLI

A bounded incremental piece of the adopted **same-binding recovery and public
CLI acceptance** group. This implementation **does not** qualify recovery or
initial M1 acceptance.

## Fresh execution

On trusted local Linux x86_64, with an existing parent directory, run:

```sh
simlang run --fresh FILE --root NEW_ROOT --occurrence ID [--study NAME]
```

- Requires an explicit nonempty unique occurrence label, an exclusively
  created NEW_ROOT (mode 0700), and a complete bounded source, execution and
  report binding. Original source checking and resource admission happen
  before the directory is created.
- Uses the previously qualified original-owner serial producer workflow,
  task reconciliation, checked metric evaluation, explicit unit closure,
  immutable snapshot sealing, and exact source-requested aggregate report.
- Emits only the authenticated public report JSON on successful completion.
  Detailed evidence remains in the source-declared store within NEW_ROOT.
- Any later failure leaves original files intact and refuses implicit retry.
  Reusing or replacing an existing root is forbidden, regardless of its
  apparent completion or its source/occurrence label.
- Source and method bodies are never substituted with hardcoded estimators.

## Scope and exclusions

The pre-existing `simlang run FILE` refusal remains unchanged in meaning:
`NATIVE_EXECUTION_UNAVAILABLE`. The explicit `--fresh` mode is not an
importer, recovery operation or an authorization to continue from an
interrupted or previously committed occurrence. Same-binding store reopening,
recovered dispatch, independent recovered-report reconstruction, and the
public unqualified-default command are **not implemented**.

Retain all existing R and native scientific sources, the frozen R
0.0.0.9214 reference, original RNG/fit/inference decisions and every
previously qualified test. Scientific uncertainty remains `none`;
reported interval membership does not assert nominal coverage calibration.
A3/A4 native fitting and complete M1 closure remain separately gated.

## Qualification

Base: adopted PR #16 merge `fcca3fa66ad04721f4d0739f0ef967bdb386594e`.
Native candidate version: `0.1.0-dev.10`.
Require a pinned Rust1.101.0 Ubuntu24.04 GitHub workflow on the exact
feature-branch commit, format and strict lint, retained native tests,
source fingerprints, original frozen R custody, independent real-process
fresh-run/repetition/refusal checks and archived original evidence.
