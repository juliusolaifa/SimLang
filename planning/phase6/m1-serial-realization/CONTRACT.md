# P6-M1 serial numerical candidate realization

## Authority and exact baseline

The owner authorized integration of qualified PR #7 and the next M1 development
increment on 2027-01-01. This increment implements the numerical candidate
component of the adopted serial architecture. Book IV remains the authority;
its architecture and scientific acceptance matrix are not replaced here.

| Record | Exact identity |
| --- | --- |
| Adopted checked plans / integration | `63772794d13b93f81bd5e906f11cd9200ed2f763` |
| Adopted checked candidate | `1b1c96f0c8599ad46432e6677840fef992ebe193` |
| Frozen R reference | `0.0.0.9214`, `ee38b7f630baa7f152c7fde92af88762432a3879` |
| Frozen R package tree | `66c0f8a02c523af97a73e98a0a19958871182e6b` |
| Adopted Book IV | `v1.0.0`, `4bf25f870b01f627a5acda1436beddf816824083` |
| Book IV canonical freeze | `701d5dfc4111e63b65aee8237e7e822ec4bfbbc6` |
| Native candidate | `0.1.0-dev.3` |
| Feature branch | `phase6/m1-serial-realization` |

The integration receipt is `planning/phase6/adoptions/m1-checked-plans.md`.
The source and checked-plan contracts remain prerequisites. The frozen package,
archived campaigns and the private adopted books remain unchanged.

## Implemented boundary

The engine accepts an opaque verified source document, lowers its checked method
expressions and produces bounded numerical qualification receipts. A caller
cannot deserialize JSON into a verified document or promote a candidate receipt
to execution authority. Random packets are constructed internally from the
qualified registry and cursor. Publicly constructible raw RNG structs are not
accepted as authenticated inputs to this path.

Supported numerical candidates cover one shared scalar Normal sample per unit,
source-declared method inputs, ordinary locals, scalar arithmetic, ordered mean,
sample SD, square root, a bounded Student quantile and interval endpoints. The
actual source expressions determine results. Method names, including
`SampleMean`, have no privileged implementation. Both existing examples are
realized, including the location-and-variance example's two methods, standard
errors and interval. Nominal target identities and estimate/standard-error
associations remain separate from values.

The receipt records source, scientific plan and operational binding identities;
the exact scenario, replicate, producer and port; represented input provenance;
random assignment and cursor spans; and per-port available or unavailable
numerical candidates. Generated observations are rounded representations.
An unavailable SD can withhold a dependent standard error or interval while
leaving an independent mean candidate available. An available interval has no
inferred nominal-confidence or calibration admission.

Every qualification receipt retains false runtime-readiness, dispatch,
scientific-admission and commitment claims. Actual numerical work is counted
separately. No execution/report store is opened. No admitted scientific units,
committed contributions, fitted models or new production campaign are created.

## Why the public run command remains gated

Book IV Chapter 5 requires verified occurrence and input/grant authority,
compatible storage, and a durable begin event before production scientific
dispatch. These lifecycle obligations are not supplied by an in-memory numeric
candidate, a content hash, a static plan or a development test receipt.

The public CLI retains `check`, `plan`, discovery and the early
`NATIVE_EXECUTION_UNAVAILABLE` refusal for `run FILE`. The separate
`realization_vectors` development example invokes numerical qualification
services. It does not execute the source's prospective execute/report requests.
There is no public `run --preview` or new production `realize` command.

## Numerical profiles

The supported deployment for this increment is Ubuntu 24.04 x86_64, Rust
1.101.0, ordinary binary64 operations and the platform math runtime. No foreign
R/Python execution and no third-party Rust dependency are used by the candidate.
This is a named Rust numerical profile; it is not Boost, a C++ shim qualification
or a general error enclosure. No compiler fast-math, explicit fused operations,
ambient RNG, sine-cache Normal transform or parallel reduction is selected.

Exact source rationals remain exact through supported exact scalar arithmetic.
At a numerical boundary, integer-based nearest-even conversion produces a
binary64 value and retains the original rational and represented bits. Values
and intermediate computations outside supported domains refuse explicitly.
Zero is canonicalized as positive zero; a rounded zero is not automatically an
exact mathematical-zero witness.

The named numerical service uses these bounded domains:

| Service | Supported candidate domain |
| --- | --- |
| Normal parameters | finite `abs(mean) <= 1e6`, `2^-30 <= variance <= 1e6` |
| Normal primitive packet | two ordered uniforms strictly between zero and one per scalar |
| Vector reduction | finite scalars, at most 4096 entries; operation-specific minimum length |
| Student quantile | finite `0.25 <= df <= 10000`, `2^-32 <= p <= 1-2^-32` |
| Exact arithmetic | adopted reduced i128 rational envelope and checked intermediates |
| Qualification population | at most 64 complete units and 8192 sampled scalars |
| Qualification methods / role candidates | at most 256 / 1024 |
| Repeated expression evaluation count | at most 65536 |
| Serialized candidate receipt | at most 16 MiB |

The source-realization budget is separately bounded before assignment; it can be
tighter than inspection's prospective population envelope. A larger checked plan
receives an explicit numerical-profile refusal and is never truncated to a
convenient subset. Every iterative numerical routine has a fixed bound and an
explicit nonconvergence disposition.

Normal uses two words for the frozen cosine Box-Muller sequence. The complete
fixed batch is consumed before transformation. Mean uses ordered left-to-right
addition from positive zero and one division by the exact count. SD uses the
frozen shifted/scaled two-pass structure with an explicitly named compensated
binary64 internal reduction; it makes no bitwise claim against R's wider host
accumulation. For constant rounded observations,
SD is unavailable with `UNRESOLVED_ZERO_SD`; exact supplied constant vectors
are tested separately. Student inversion is independently compared with the
frozen `stats::qt` route and analytic identities within the recorded profile.

The qualification directory contains the versioned comparison profile and
deterministic cases. The initial cases and thresholds were registered before
candidate comparison; `registration_history.json` retains each subsequent
correction and the point at which candidate values had been observed. Exact
identity, shape, provenance, status and accounting gates are never weakened by a
numeric tolerance. Operation-specific mixed bounds concern the named represented
values only. Passing the finite corpus supplies bounded deterministic conformance,
not a proof of numerical error over every supported input or a new distributional
or scientific acceptance claim.

The Student boundary comparator evaluates the small tail directly through the
unchanged frozen R `stats::qt` and applies exact Student symmetry for upper
probabilities. This reference-evaluation correction follows a retained failed
comparison and independent high-precision diagnosis of the default upper-
probability route. All original default R outputs remain available as diagnostics;
their recorded extreme-tail discrepancies are not labeled passing conformance.
The actual source-method R comparison is unchanged, as are the numerical
acceptance thresholds. The reference correction does not alter the frozen R
package or change the native numerical algorithm.

## Qualification and accounting

The primary source comparison realizes the unchanged native examples once in
each implementation:

| Primary fixture, per backend | Units | Observation batches | Sample scalars | Primitive words | Method invocations | Raw role candidates |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| `SampleMeanDemo.sl` | 4 | 4 | 16 | 32 | 4 | 4 |
| `NormalLocationAndVariance.sl` | 8 | 8 | 48 | 96 | 16 | 40 |
| Total | 12 | 12 | 64 | 128 | 20 | 44 |

These are the primary comparison counts, not the total work of the complete
test suite. Native deterministic replays, source variants, supplied numerical
boundary vectors and retained primitive regressions are accounted separately.
No full RP09 or other historical scientific campaign is rerun.

Qualification must:

- Preserve the exact 306 frozen R package blobs, 218 original source hashes,
  copied Unicode material and byte-identical Normal location/variance example.
- Preserve prior frontend, primitive RNG and checked-plan regression coverage.
- Run formatting, strict lint, native tests and release builds using the pinned
  toolchain. Test supported and refused domains, source-driven expression
  behavior, exact conversion, typed unavailable propagation and resource bounds.
- Use actual frozen R source for independent sampling and method candidates,
  without calling scientific admission, store, campaign or report services.
  Preserve `.Random.seed`; retain exact oracle routes and dependency receipt.
- Compare primitive numerators, represented uniforms, cursor states/spans,
  assignments, producer associations and counts exactly. Compare transformed
  values under the preregistered operation-specific profile.
- Independently check selected analytical identities, exact rational rounding,
  monotonicity, symmetry and boundary statuses. Avoid using native computed
  values as their own expected results.
- Retain primary and auxiliary work counts separately. Check deterministic
  replay and store sentinels; never relabel a numerical refusal as scientific
  nonexistence, an eligible result, or a successful contribution.
- Build and inspect the CLI and development driver without R/Python runtime
  dependencies. Keep public `run` gated and plan/check free of random draws.
- Commit all source, fixture, profile, workflow and scope fingerprints before
  the Linux attempt. Retain every attempted run and actual logs/artifact hashes.
  One Linux job has a 20-minute limit; no performance score is claimed.

The entry point is `tools/run_p6_m1_realization_qualification.py`. Failed attempts
must be diagnosed and preserved; corrections require qualification at their
exact new commit. Local development preflight is not GitHub Linux qualification.

## Acceptance and continuation

This increment is qualified only after completed exact-commit Linux evidence
and independent source/custody review. Owner adoption and integration of the new
candidate remain separate. Main stays at the adopted checked-plan integration
while this feature branch is qualified.

Next M1 work must supply the governed occurrence and durable begin lifecycle,
scientific role admission, commitment, evidence, reporting and recovery through
these services. Initial M1 acceptance still requires the adopted A1-shaped
standalone source-to-report path. Complete M1 retains all mandatory serial
capability rows, including bounded A3/A4 native fitting and inference. This
increment closes neither boundary and opens no M2-M4 scope.
