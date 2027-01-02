# R2: explicit expected version for the retained commitment verifier

The R1 candidate `07fd2964dfc81ff4aa9e0907f70dce2445826363` passed all
214 native tests in [Linux run 53218782132](https://github.com/juliusolaifa/SimLang/actions/runs/53218782132),
attempt 1, job `164804247360`. Qualification subsequently failed at
`generator-commitment-contracts` with `AssertionError: native increment version`.
The failed candidate remains unqualified despite its successful earlier gates.

The original [artifact 18432414501](https://github.com/juliusolaifa/SimLang/actions/runs/53218782132/artifacts/18432414501),
SHA-256 `01074843052f557a643a25be5d245bd83136b39fc02ab1fe1f20216a1a36f99e`,
and the actual job log remain part of the retained failed evidence. The first
generator process completed and produced a real commitment before its verifier
rejected the version. Empty completed-case or accounting lists at that early
assertion are not evidence of zero actual execution. The new consumer suite
was not reached in this failed workflow.

## Diagnosis and bounded correction

The retained generator-commitment verifier passed its fixed `0.1.0-dev.6`
expectation to the BEGIN inspector. The new coordinator was qualifying a
`0.1.0-dev.7` binary without an explicit version bridge. The inspector correctly
refused the mismatch; the defect was the caller's version configuration.

The verifier now accepts an optional `expected_version` constructor parameter
and `--native-version` command-line argument. Both retain the original dev.6
default. The dev.7 coordinator supplies its declared version explicitly. The
existing provenance assertion remains, and the expected value is never inferred
from the tested receipt or executable output.

The source-custody gate compares the verifier with its adopted original after
exactly four named parameter-plumbing substitutions. Every other verifier byte,
including all scientific, numerical, storage and identity predicates, must match.
The retained profile and README remain byte-identical. The source-custody receipt
separately records preserved checks and the explicit version bridge.

Local verification must run the full retained commitment suite with explicit
dev.7 against the R1 release driver and frozen R oracle. A separate default-dev.6
negative control must still reject that dev.7 driver at the unchanged provenance
assertion; its actual process output and work are retained. All native source,
wire schemas and numerical code remain byte-identical to R1.

The corrected candidate still requires complete exact-commit Linux qualification,
artifact reconciliation and independent final review. Both failed candidates
and their evidence remain in branch history. Main stays at the adopted PR #12
boundary; this correction authorizes no later milestone or scientific campaign.
