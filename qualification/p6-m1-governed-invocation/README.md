# Governed generator invocation qualification

This directory qualifies one source-bound generator invocation after durable
BEGIN, followed by a separate candidate-eligibility check under the same live
occurrence. Its scope is
`planning/phase6/m1-governed-invocation/CONTRACT.md`, using the adopted Book IV
serial lifecycle and fixed primitive-packet rules. It does not close M1 or
authorize public `run`, a method invocation, scientific admission, commitment,
reporting, attempt resolution, or recovery.

## Entry point and evidence

The root coordinator builds the native example and invokes:

```sh
python3 -B qualification/p6-m1-governed-invocation/verify_invocation.py \
  --repo /absolute/path/to/SimLang \
  --binary /absolute/path/to/invocation_vectors \
  --r-reference /absolute/path/to/r-realization.json \
  --evidence-dir /absolute/path/to/new-empty-evidence-directory
```

The evidence directory must be empty and outside the source checkout. The
verifier writes `verification.json`, raw child stdout and stderr, process
metadata, source variants, persisted records, before/after inventories, and
semantic mutation controls. Unsuccessful attempts remain in their own
directories; a correction uses a fresh directory. A child timeout or held-child
failure retains the observed output and process record before failing the run.

`invocation_vectors` is a development-only evidence exporter, separate from the
public CLI. It consumes source bytes through the native checked-plan frontend:

```text
invocation_vectors MODE SOURCE PRIVATE_ROOT OCCURRENCE [SELECTOR] [REPLICATE]
```

`eligible` executes one selected generator and checks its candidate.
`candidate`, `drop-invocation`, and `drop-candidate` leave the attempt unresolved
at the corresponding completed boundary. `hold-invocation` and `hold-candidate`
emit the current snapshot and wait for one newline for at most 15 seconds, so
the external verifier can change a live retained record. The two explicit
process-exit modes stop without unwinding after scoped invocation preparation
or after a returned candidate. These are qualification controls; no mode
imports JSON as execution authority or performs aggregate cohort realization.

The native child PATH has no host R or Python command. Python is independent
qualification infrastructure, not a runtime dependency of the native driver.
Native binary dependency checks belong to the root coordinator.

## Independent source, identity, and effect checks

The inspector reuses the retained independent canonical-byte implementation,
checked-plan verifier, occurrence inspector, and integer RNG reference. It does
not import the new Rust invocation implementation or accept candidate values
as expected values.

The qualified source checker and exact native-binary custody are prerequisites.
This inspector checks source bytes, the checked graph, and the new relationships
from source-bound preparation through ROOT, OWNER, REGISTRATION, BEGIN, scoped
invocation, primitive packet, private result port, candidate, and eligibility.
It is not a second general source compiler, a proof of arbitrary archive
authenticity, a latest-cut selector, or a resume authority.

The retained BEGIN inspector reconstructs the whole scenario/replicate task
roster and verifies exact logical nodes, versions, source edges, declaration
witnesses, factor/literal producers, output types, grants, and effect
assignments. The new inspector selects the requested generator independently
from that roster. The invocation must match exactly that task and its begun
attempt, including the source and checked-plan identities, mean/variance
conversion, result port, assignment address, full budget, seed, and slot.

The independent integer reference reconstructs the registered cursor start and
all `2*n` primitive words, uniform payloads, successor cursor, and offsets. The
packet must be complete before the sample is exposed. There is exactly one
private generator output and no method or cohort realization. The separately
computed Normal transformation uses the retained operation order and unchanged
Normal comparison gate from
`qualification/p6-m1-serial-realization/numerical_profile.json`: absolute
`1e-13` plus relative `1e-13` times the adopted scale.

Both official source examples are bound to the exact retained frozen R source
realization by source hash, scenario factors, replicate, and allocation slot.
The R reference must identify production commit
`ee38b7f630baa7f152c7fde92af88762432a3879`, 218 verified manifest entries, 157
verified R modules, no forbidden calls, and an unchanged global RNG. Exact
primitive packets and numerical samples are compared with those records. The
root coordinator generates and retains that reference using the unchanged R
realization harness; this inspector does not rerun R.

The case set includes first and nonfirst replicates, the second scenario of
the two-scenario example, the same scientific unit in distinct physical
occurrences, renamed factors with composite generator expressions, literal
generator parameters, and a changed location declaration. Distinct occurrence
labels and roots must change invocation/candidate custody identities while
preserving the same scientific packet and sample for the same unit.

Eight semantic mutation controls alter declaration value, effect slot, unit,
primitive word, sample value, port producer, admission status, or eligibility
candidate association. Affected enclosing identities are recomputed and their
canonical envelopes are verified before the semantic predicate must refuse
them. These controls exercise the independent inspector, not an import API or
additional native scientific execution.

## Eligibility and honest progress

Native eligibility checks trusted internal construction, its private candidate
seal, and the current live occurrence binding. It does not redraw primitives
or rerun transformations. Independent numerical and trace checks belong to
this qualification harness. An eligibility receipt is a historical snapshot of
that checked cut, not a durable candidate record, accepted-parent capability,
current-applicability proof, scientific admission, or committed contribution.

Historical BEGIN retains zero-at-BEGIN. After invocation issuance, the live
audit must report actual progress and must never relabel completed work as
untouched. Dropping an invocation before realization retains known zero;
dropping a returned candidate retains the complete packet and transformation
counts. A second BEGIN is refused without resetting the unresolved attempt.

For each live-corruption control, the verifier retains the original BEGIN
bytes, appends one whitespace byte, and releases the still-running token. A
change before effects must refuse with known zero. A change after candidate
return must refuse eligibility with the exact completed work retained. The
corrupted evidence remains in place and a fresh creator must refuse it without
changing the inventory. This checks an observed inconsistency under the
documented local store profile; it makes no hostile-writer or race guarantee.

Actual child exits cover completed scoped preparation and completed candidate
return. Their emitted snapshots are process diagnostics of those completed
calls, not durable invocation-progress receipts. After exit the persisted
historical BEGIN alone cannot reconstruct current scientific work or authorize
resume. A new process must refuse reopening the store. Earlier failures inside
the irreversible packet/transform path are separate native `cfg(test)`
controls. No external partial-packet kill, general interrupted-write recovery,
resumed scientific equivalence, or host power-loss qualification is claimed.

## Accounting, isolation, and retained compatibility

Every native process is recorded, including expected refusals. Store work and
invocation work use separate per-case and aggregate ledgers:

- `all_new_store_work` describes root, ownership, registration, and historical
  BEGIN publication. Its scientific counters are zero at those boundaries.
- `all_invocation_work` describes actual issued/started invocations, primitive
  words, transformation calls, sampled scalars, returned candidates, and
  completed eligibility checks. It records the positive scientific work of
  this component and zero downstream methods/admissions/commits/reports/recovery.
- Independent identity, primitive, sample, frozen R, and mutation-check counts
  count verification operations. They are not additional native executions or
  consumed scientific primitives.

Repeated inspection does not duplicate physical-work ledger rows. The positive
work of retained numerical/RNG regression suites and native injected-fault
tests is reported separately by the coordinator and is excluded from these
new-driver counters. No zero-at-registration/BEGIN field describes the whole
combined qualification run.

Existing source-requested production-store directories contain owner sentinels
in a separate working directory. All native writes use explicit private
qualification roots. Full sentinel and store inventories must remain correct;
refused reopen and early argument/source checks preserve their initial
inventories. The publishable evidence contains only regular files and
directories.

The profile bounds the overall run to 180 seconds, ordinary children to 30
seconds, held readiness to 15 seconds, processes to 100, and retained output
and record sizes. Driver controls cover unavailable source, invalid source,
source size, argument size, unsupported mode, malformed replicate, absent
replicate, and non-generator/unknown tasks. Successful snapshots use stdout;
typed refusals use stderr, with no later success snapshot after a refused
live cut.

The retained `p6-m1-durable-begin/verify_begin.py` now accepts
`--native-version`, with its original exact default `0.1.0-dev.4`. The new
coordinator passes `0.1.0-dev.5`, and this inspector explicitly selects that
same expected version. This is version-provenance compatibility only: no
scientific predicate, fixture, count, threshold, or default behavior of the
retained suite has changed.
