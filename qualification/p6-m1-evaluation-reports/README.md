# Source-bound evaluation, immutable snapshots and scientific reports

This private qualification group extends the adopted complete serial producer
owner. It evaluates the original checked `bias`, `rmse` and `coverage` nodes,
closes each original scientific unit after all required tasks are terminal,
seals immutable evaluation-prefix snapshots, and projects the exact tables
requested by the source. Public `run`, reopening/recovery, new uncertainty and
nominal confidence calibration remain outside this group.

## Complete primary corpus

The two original sources are retained byte for byte:

| Source | Original units | Metric commitments | Scenario/metric cells |
| --- | ---: | ---: | ---: |
| `native/examples/SampleMeanDemo.sl` | 4 | 8 | 2 |
| `native/examples/NormalLocationAndVariance.sl` | 8 | 24 | 6 |
| Total | 12 | 32 | 8 |

The verifier reconstructs all 272 registered tasks, including 56 declarations,
12 generator tasks and 172 consumer tasks. It retains all 64 sample comparisons,
128 primitive words, 20 declared method invocations, 44 role outputs and 52
scalar/interval endpoint comparisons from the adopted original producer scope.
It verifies twelve distinct durable evaluation closure records. A closure with
an unavailable result remains distinct from an entirely available closure.

## Independent comparison route

The qualification coordinator regenerates the original source-matched
`r-realization.json` with the retained oracle. The three new steps are:

```sh
python3 qualification/p6-m1-evaluation-reports/build_evaluation_cases.py \
  --repo "$REPO" --r-reference "$EVIDENCE/r-realization.json" \
  --output "$EVIDENCE/evaluation-cases.tsv"

Rscript --vanilla qualification/p6-m1-evaluation-reports/frozen_r_evaluation.R \
  --repo-root "$REPO" --cases "$EVIDENCE/evaluation-cases.tsv" \
  --output "$EVIDENCE/r-evaluation.json"

python3 qualification/p6-m1-evaluation-reports/verify_evaluation_reports.py \
  --repo "$REPO" --binary "$EVALUATION_DRIVER" \
  --r-reference "$EVIDENCE/r-realization.json" \
  --evaluation-reference "$EVIDENCE/r-evaluation.json" \
  --output "$EVIDENCE/evaluation-reports"
```

The projection binds every original R unit, replicate, method, port, role,
target, source hash, scenario and original receipt hash. The Python inspector
reconstructs its entire TSV bytes before accepting the R reduction result.
The R script loads the unchanged frozen `0.0.0.9214` sources at production
commit `ee38b7f630baa7f152c7fde92af88762432a3879`, checks all 218 integrated
source hashes and 157 modules, and requires `digest` 0.6.39. It calls the frozen
`sl_rc3_scalar_reduce_local`, `sl_c4_inferential_binary` and
`sl_w1d3_membership` functions over the original represented operands.

This adds 34 scalar reduction calls, 7 coverage reduction calls and 27 exact
membership comparisons. It adds no R sampling, primitive stream allocation,
method invocation, scientific unit admission or report materialization. The
R result is a numeric component oracle; it does not purport to reproduce the
native lifecycle or report custody implementation.

Python independently computes each native point value from the selected
original contributions. Bias uses exact rational summation of represented
binary64 error factors followed by nearest-even rounding. RMSE scales signed
error factors before squaring, sums the represented normalized squares exactly,
then applies the registered binary64 square-root and rescaling steps. Coverage
compares represented endpoints inclusively and counts exact integer indicators.
Every complete primary cohort has denominator four. Pending and unavailable
mandatory contributions retain their positions and withhold the primary value
and denominator. `uncertainty = none` remains `NotRequested`, with a null MCSE.

All eight primary source comparisons retain the reference-scaled bound
`1e-10 + 5e-10 * abs(R_reference)`. The cancellation characterization documented
in `numerical_registration.md` is retained explicitly as
`NumericallyDifferent`; it is excluded from R numeric-parity successes and must
pass the independent exact native invariant. No universal finite-input R
numeric parity is claimed.

## Custody and immutable scientific objects

The full original producer reconstruction is composed with new checks for the
complete union of durable files. No retained verifier, source fixture or
comparison gate is edited. The new inspector verifies original root/store
custody, every per-unit frame, all source/role/reference grants, each metric
BEGIN/candidate/commit, and the uninterrupted global event chain.

Each snapshot contains a deduplicated operand map keyed by original unit,
operand role and qualified producer port. Reference declaration selections are
explicit. The per-evaluation contribution roster links back to that map and
retains exactly one contribution key for the original evaluation revision,
unit and role. Snapshot cohorts distinguish known eligibility, method operand
availability, exact reference availability, committed evaluations, available
contributions, pending evaluations and unavailable mandatory contributions.
Known source eligibility is not confused with pending evaluation work.

Three partial-to-final controls cover an empty evaluation prefix, one committed
metric and one complete scenario. They retain the actual old opaque snapshot
and report objects through later evaluations and final publication, compare
their bytes, and separately verify `Current` versus `Historical` applicability.
An old immutable report never embeds a permanent claim of current authority.

Reports disclose the requested aggregate cells and supported cohort counts.
They bind the exact source request and snapshot and exclude individual samples,
estimates, truths, private design factors and private unit dispositions. The
report projection and verification paths perform no sampling, method execution
or new metric dispatch.

## Registered controls and work accounting

`qualification_profile.json` registers 71 native child processes: two primary
studies, 33 typed numerical controls, three immutable snapshot controls, eight
live custody controls, three real process exits and three fresh-reopen refusals,
one four-API replay control, twelve scope refusal controls, one registration
control, and five source binding/dependency controls. Another 36 semantic
mutations run only in the independent inspector, with correctly recomputed
outer identities, and cannot become native execution authority.

The scope controls include complete-producer prerequisites, unknown/nonmetric/
future task selection, imported report refusal, exact reference representability,
source table order, requested report table/cell resource limits and zero or
out-of-roster execution cuts before effects. Live controls test changed bytes
and identical bytes in a replacement inode across producer, evaluation,
snapshot and report boundaries. Process exits retain actual acknowledged work;
fresh processes cannot reopen those owners.

Every child retains raw stdout, stderr, root inventories and durable record
counts before outcome assertions. Each process has an independently attributed
work row. Pure numerical arithmetic is counted separately from scientific-unit
dispatch. Exited and custody-failed processes retain their positive producer,
metric, closure, snapshot and report work. The verifier preserves failures and
requires a fresh output directory for each attempt.

The parent coordinator runs all retained component suites without weakening
their predicates, plus the registered inherited native test inventory and the
new native lifecycle, publication-fault, capacity and opaque-owner tests. The
qualified result depends on exact-head Linux evidence; local development
receipts remain separately attributed.
