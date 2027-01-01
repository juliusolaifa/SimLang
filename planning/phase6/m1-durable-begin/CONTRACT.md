# P6-M1 occurrence registration and durable BEGIN

## Authority and baseline

The owner's next-development instruction on 2027-01-01 adopts qualified PR #8
and continues the existing M1 implementation. This increment implements the
occurrence, readiness and BEGIN component of the adopted serial architecture.
Book IV remains the architecture and acceptance authority.

| Record | Exact identity |
| --- | --- |
| Adopted numerical integration | `e421e09967383c76df9d10dad3e2291c4e8df3cd` |
| Adopted numerical candidate | `96a373e27b239959f104268cc6f1d1cb9b90e1a9` |
| Qualified and integrated tree | `27225bff177bf1009ec541fcea227c3e911f3053` |
| Frozen R reference | `0.0.0.9214`, `ee38b7f630baa7f152c7fde92af88762432a3879` |
| Frozen R package tree | `66c0f8a02c523af97a73e98a0a19958871182e6b` |
| Adopted Book IV | `v1.0.0`, `4bf25f870b01f627a5acda1436beddf816824083` |
| Book IV canonical freeze | `701d5dfc4111e63b65aee8237e7e822ec4bfbbc6` |
| Native increment | `0.1.0-dev.4` |
| Feature branch | `phase6/m1-durable-begin` |

The adoption receipt is `planning/phase6/adoptions/m1-serial-numerical.md`.
The frozen R implementation, historical scientific campaigns, adopted books and
previous numerical comparison thresholds remain unchanged.

## Implemented component

The occurrence service accepts the opaque document produced by the in-process
source checker. It derives a complete bounded roster and task registration,
retains the exact source/scientific/execution-request identities, and constructs
a separate occurrence binding. The earlier inspection binding retains
`runtime_binding_verified=false`; it is never relabeled production authority.

The occurrence binds the serial single-worker policy, epoch and generation,
engine/build, numerical and randomization profiles, resource limits, exact
declared store locator, qualification mapping and storage fault profile. A
caller-supplied occurrence label is an operational identifier, not scientific
identity or authority. Exported JSON and task identifiers do not construct
verified documents, owned stores, BEGIN handles or resume credentials.

The supported BEGIN target is an exact registered scalar Normal generator task
within the checked scope. Normal generation depends on declaration inputs. The
service verifies the actual exact declaration-input witnesses, source producers
and ports, types, values and their consumer-specific internal grants. It resolves
the Normal mean, variance and count and reconciles these with the checked
generator descriptor and the registered unit, scenario and replicate. Composite
exact expressions and renamed factors retain their actual source dependencies.
Source declarations are not relabeled admitted sampled observations.

Logical stochastic addresses, ordered registry assignments, slots, primitive
budgets and start-cursor evidence are registered under the adopted randomization
service. Physical attempt identifiers do not select scientific streams. This
component consumes no primitive word and evaluates no numerical method.

Observation, method and evaluation tasks require runtime parent evidence that
this component does not supply. They receive a reasoned readiness refusal.
No special rule is attached to the name `SampleMean`.

After readiness, an owned store can record one exact task BEGIN. The record
binds the occurrence, task/version, attempt policy, matched input witnesses,
grants and assigned effects to the persisted registration. The acknowledged
BEGIN handle is opaque and non-cloneable. It supplies no general invocation or
scientific-admission capability. One BEGIN does not authorize the aggregate
numerical qualification service or the remainder of its task graph.

## Store mapping and ownership

`qualification-relative-store-v1` retains the exact logical store name from
the source execution request. It resolves that relative path beneath an
explicit fresh, empty private qualification root and records both logical and
physical locations in the occurrence binding. Source/scientific identities remain
unchanged. The binding identifies qualification purpose; it does not claim
that the user's production store has been opened.

Unsupported absolute paths, parent traversal, ambiguous components, symlinks,
incompatible requests, nonempty roots and existing initialized targets refuse.
One occurrence owns each qualification root. A persistent create-new `ROOT.json`
reservation with a held kernel lock claims that fresh root before creating any
source-store directory. Intermediate store directories are also created new;
a new occurrence cannot nest inside or mutate an existing live occurrence.
The source store has its own `OWNER.json` with a real held `File::try_lock`.
The owned mutable store handle retains both locks and verifies the reservation,
root/container inventories and store records. A reservation remains after
failure or handle drop; it cannot be imported, cleaned up or reopened as new
authority. Reserved locators refuse before writes.

There is no writable import or reopen path. A marker or filename alone is not a
durability claim. Observed path or object substitutions must refuse rather than
adopt the replacement as the original occurrence.

The storage profile assumes trusted local Linux storage, cooperating API users,
and no external deletion/replacement of live paths by an actor outside the
profile. It records file and directory synchronization and the point at which
registration or BEGIN may be acknowledged. Published records are immutable.
An uncertain write or publication poisons/holds the live handle and preserves
evidence. Neither an error nor dropping the handle erases a recorded attempt.

| Boundary | Required behavior |
| --- | --- |
| Before registration is durably published | No registered occurrence is acknowledged; partial bytes remain nonauthoritative |
| Before BEGIN is durably published | No acknowledged BEGIN or invocation capability exists |
| Publication is uncertain | Preserve bytes and hold the occurrence; do not claim safe retry or untouched state |
| After durable BEGIN, before invocation | Preserve the open attempt without inventing a sampled result or scientific failure |
| A second task or competing writer arrives | Refuse conflicting ownership or the unresolved active attempt |
| Process restart, existing store or old archive is offered | Refuse continuation while the recovery policy is unqualified |

An in-process read-only audit checks the owned occurrence's retained bytes. An
independent evidence inspector checks consistency under explicitly supplied
source/expected identities. Neither establishes a trusted latest cut for an
arbitrary archive or grants resume authority.

Process termination, real competing processes and injected I/O/publication
failures are tested under the declared profile. Those controls are not a
hardware power-loss test, a hostile-filesystem guarantee, a rollback detector,
or proof of resumed scientific equivalence. The later recovery increment must
establish its own trusted target and open-attempt policy.

## Resource and qualification boundaries

Source parsing and scientific-plan limits remain those of the adopted checker.
Occurrence preparation also reuses the adopted bounded numerical preflight and
enforces complete roster/task, record and path budgets before store publication.
An oversized scope refuses as a whole. It is never silently shortened to fit
the qualification fixtures. Actual registration, BEGIN and filesystem work is
accounted separately from retained numerical regression work.

| Component resource | Bound |
| --- | ---: |
| Complete qualification population | 64 units |
| Prospective sampled scalars in that population | 8,192 |
| Registered task instances | 4,096 |
| Registration record | 2 MiB |
| BEGIN record | 1 MiB |
| Store/root path text | 4,096 bytes |
| Source-store path components | 32 |
| Operational occurrence label | 128 bytes |
| Active local attempts | 1 |
| Occurrences per reserved qualification root | 1 |

All candidate BEGIN records receive a conservative size preflight before store
creation. Root aliases are refused using the raw canonical absolute path, not
merely the normalized component sequence. Store directories use mode 0700 and
single-link regular record files use mode 0600 in this Linux profile.
Complete ROOT, OWNER and registration templates are also bounded before root
reservation, using actual escaped path text and maximum-width object-identity
fields. Container evidence records ordered relative components instead of
repeating every full path prefix.

The qualification entry point is `tools/run_p6_m1_begin_qualification.py`.
The workflow must:

- Verify the complete native source inventory and preserve all 306 frozen R
  package blobs, 218 original source hashes, Unicode copies and native examples.
- Run pinned Rust formatting, strict lint, native tests and release builds.
- Retain the adopted frontend, primitive RNG, checked-plan and numerical
  comparisons, including the explicit Student reference amendment and retained
  default-R diagnostic disagreements.
- Independently inspect persisted registration/BEGIN bytes against exact
  source-derived tasks, declaration values, grants, assignments and identities.
- Refuse wrong tasks, units, grants, input values, cursor/assignment evidence,
  bindings, unsupported profiles, exceeded bounds and missing runtime parents.
- Test semantic mutations even when their enclosing hashes are recomputed.
- Exercise fresh-store contention, staged/publication failures, open attempts,
  process loss and refused reopen while preserving actual inventories.
- Verify driver source/argument bounds, status and output separation, explicit
  store mapping, and absence of R/Python runtime dependencies.
- Keep public `run FILE` unavailable and check/plan free of store or random
  effects. No production dispatch or scientific admission follows from BEGIN.
- Publish an exact committed source, inspect completed native Linux logs and
  artifacts, and retain failed development/CI attempts with their diagnosis.

The new lifecycle controls must account for zero consumed primitive words,
numerical candidates, scientific admissions, committed contributions, reports
and recovered executions. Reserving an assignment or computing its start cursor
is distinct from consuming its scientific draw budget. The retained numerical
regression suite performs its separately recorded qualification work.

The independent occurrence verifier derives expected registrations from the
retained checked-plan descriptor and verifies raw-source custody and descriptor
identities. It is not a second full SimLang parser/compiler. The source-to-checked-
plan boundary remains covered by the retained checker and frozen-R regression
suite. Read-only consistency checks under those expected inputs do not
authenticate arbitrary rehashed archives or grant execution authority.

## Acceptance and continuation

This increment is qualified only after exact-commit Linux evidence and
independent implementation and custody review. Owner adoption of this new
candidate remains separate; main stays at the adopted numerical integration
while the feature branch is qualified.

The following M1 work must connect a governed immutable per-task invocation to
the numerical services, recheck candidate eligibility, and implement scientific
commitment and operational resolution before further dispatch. Evidence,
reporting and recovery remain open. Initial M1 still requires the adopted
A1-shaped standalone source-to-report/recovery acceptance. Complete M1 retains
the full mandatory serial matrix, including bounded A3/A4 fitting and inference.
This component closes neither M1 boundary and opens no M2–M4 scope.
