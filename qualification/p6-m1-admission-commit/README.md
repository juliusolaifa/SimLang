# Generator admission and commitment qualification

This directory qualifies one original generator task version after the adopted
governed invocation and candidate-eligibility boundary. The governing scope is
`planning/phase6/m1-admission-commit/CONTRACT.md`, using adopted Book IV Chapter 5.
The new transition rechecks admission, durably publishes the exact request and
accepted disposition with the event and indices, and completes the original
attempt. Exact redelivery and request resolution use the same live owner.

## Entry point and retained evidence

The root coordinator builds the native development driver and runs:

```sh
python3 -B qualification/p6-m1-admission-commit/verify_commitment.py \
  --repo /absolute/path/to/SimLang \
  --binary /absolute/path/to/commitment_vectors \
  --r-reference /absolute/path/to/r-realization.json \
  --evidence-dir /absolute/path/to/new-empty-evidence-directory
```

The evidence directory must be empty and outside the checkout. Each actual
native process retains its command, exit status, raw stdout and stderr, and
before/after store inventories. Source variants, original bytes used by live
corruption controls, semantic mutation payloads, and all persisted records are
retained. Unsuccessful attempts use their own directories and are never replaced
by a later corrected attempt. A timeout retains observed output and its process
metadata before qualification fails.

The development driver accepts:

```text
commitment_vectors MODE SOURCE PRIVATE_ROOT OCCURRENCE [SELECTOR] [REPLICATE]
```

`commit` prepares and commits one exact request, resolves it, and redelivers the
same request. The returned dispositions must agree exactly. `request` and
`drop-request` leave a prepared request without scientific commitment; a pending
query and second BEGIN must refuse. `discard-ack` deliberately discards an
actually returned acknowledgement and resolves that same request under the live
owner. This control does not claim a transport failure or an interrupted native
commit call.

The three held modes pause before request preparation, before commitment, or
after the completed commit and before exact resolution. A single newline releases
the child within 15 seconds. The verifier uses these boundaries to change one
retained record. The two exit modes stop the actual child after completed request
preparation or after completed commitment. These development modes neither import
serialized authority nor expose the native internal publication-fault controls.

Native children have no host R or Python command on their PATH. Python and R are
qualification infrastructure; the binary dependency gate belongs to the root
coordinator.

## Independent source, sample and request checks

The new inspector reuses the retained independent checked-source, occurrence,
canonical-byte and integer-RNG implementations. It captures the complete earlier
invocation/eligibility snapshot before commitment and verifies that historical
snapshot under its original exact predicates. The retained invocation verifier
now accepts `--native-version`, with its original `0.1.0-dev.5` default. The new
coordinator and inspector explicitly supply `0.1.0-dev.6`. No scientific or
storage predicate, source fixture, numerical comparison gate or legacy default
has been weakened.

The whole registered roster, exact selected task, declarations, input grants,
scenario/replicate, assignment and primitive packet are reconstructed independently.
The inspector checks every assigned word, uniform payload, cursor extent and
successor. Actual sample values are compared with an independent Normal
transformation using the unchanged adopted absolute/relative comparison rule.
Official source examples also bind directly to the retained frozen R evidence
through source hash, factors, replicate and allocation slot.

The frozen R source must identify production commit
`ee38b7f630baa7f152c7fde92af88762432a3879`, 218 verified source-manifest entries,
157 verified R modules, no forbidden calls and an unchanged global RNG. The root
coordinator generates that retained evidence once using the adopted realization
harness. This inspector does not rerun R.

New commitment checks derive the request and result relationships from the
verified original candidate. They check candidate payload bytes and references,
the accepted receipt, exact request identity and recorded disposition, event
ordinal two and original BEGIN predecessor, accepted/applicability indices and
completion of the original attempt. The committed cut must be consistent as a
whole. A stored candidate or a prepared request alone is not acceptance.

Rehashed semantic controls modify the new scientific associations, publication
ordering, indices or disposition and recompute the relevant enclosing identities
before requiring the semantic predicate to refuse them. These are independent
inspector controls, not imported requests or additional native scientific runs.

The qualified checked-source compiler and exact native-binary custody remain
prerequisites. This inspector is not a second general compiler, an arbitrary
archive-authentication proof, a latest-cut selector, or a recovery service.

## Publication, redelivery and live integrity

The original ROOT, OWNER, REGISTRATION and BEGIN records remain immutable.
Successful completed source-driver cases retain the exact immutable
`CANDIDATE.json` and authoritative `COMMIT.json` records. No pending publication
file may survive a normal completed cut. Candidate bytes must agree exactly with
the originally produced candidate; the event must reference those bytes and the
one exact request and task. The receipt and all relevant primary indices belong
to the same committed cut.

The driver returns an original commitment, an exact-resolution result and an
exact redelivery result. These identify the same immutable disposition and
accepted event. The historical invocation snapshot retains its correct earlier
zero-at-precommit fields; the separate current audit reports the later positive
admission, task commitment and resolved-attempt counts. No second primitive
packet, transformation, event or acceptance can be hidden inside resolution.

Live-corruption controls retain the original record bytes and append one
whitespace byte to the selected BEGIN, payload or commitment record. Before
commitment this must refuse new acceptance while preserving generator work.
After commitment, current resolution must refuse the altered custody while
preserving the established historical task commitment. The altered record stays
in place. A fresh process must refuse to reopen the store and preserve its full
inventory, even when its published commitment had previously been complete.

## Evidence categories and actual work

The external matrix contains 47 actual child processes:

| Process group | Count |
| --- | ---: |
| First and last registered units from both official source examples | 4 |
| Same scientific unit under a different physical occurrence | 1 |
| Renamed/composite expressions, literal parameters and changed location | 3 |
| Dropped pending request | 1 |
| Deliberately discarded returned acknowledgement, then exact resolution | 1 |
| Exits after completed request preparation and completed commitment | 2 |
| Live corruption before request, before commit and after commit | 5 |
| Observation, method and unknown-task dependency refusals | 3 |
| Source, mode, argument and absent-replicate guards | 7 |
| Fresh-process reopen refusals for all retained registered stores | 20 |

The independent inspector also checks 23 validly rehashed semantic controls:
the eight retained source/invocation controls and fifteen new request, payload,
receipt, event, index, attempt-resolution and authority controls. These controls
run in the inspector and are excluded from native process and scientific-work
counts.

The first local attempt passed this complete matrix. Its source-driver work was
17 invocations, 144 primitive words, 72 Normal transforms/scalars, 16 prepared
requests and 13 admitted/committed generator task versions. Nine requests each
returned an exact resolution and an exact redelivery. All 20 registered stores
refused reopening. The per-attempt receipts bind these results to their actual
binary and source snapshot; exact-commit Linux qualification remains a separate
gate. A later qualification run reports its observed work independently.

The verifier records three separate per-process and aggregate ledgers:

- `all_new_store_work` records root reservation, registration and historical
  BEGIN publication. Its scientific counters are zero at those original cuts.
- `all_invocation_work` records the actual newly issued generator invocation,
  consumed primitive words, transformations, sample values, returned candidate
  and completed eligibility check before the commitment phase.
- `all_commitment_work` records prepared requests, written payloads, published
  events, admitted and committed task versions, completed original attempts,
  observed exact redeliveries/resolutions and discarded returned acknowledgements.
  It separately retains zero whole-unit completion and downstream work.

The sum of actual physical work is not obtained by relabeling an earlier
zero-at-BEGIN field as a current count. Repeated inspection and semantic mutation
checks count verification operations, not new native draws or scientific
acceptances. The retained numerical/RNG suites and native injected-fault tests
have their own evidence and are excluded from these source-driver totals.

Actual source-driver sample cases here produce Available Normal output. Completed
NumericalUnavailable commitment is exercised by a separate native `cfg(test)`
control with explicit injection provenance. Internal partial staging,
publication/synchronization and lost-acknowledgement failures are likewise native
controls. No production fault knob or invented source case is used to claim that
those internal boundaries were exercised by an external child process.

Actual process exits occur only after completed request preparation or completed
commitment. The emitted snapshot is diagnostic. In the latter case the committed
record is also inspected as persisted evidence, but a new process still receives
no reopen, import, resume or recovery authority. No external partial-packet kill,
mid-write process kill, hardware power-loss behavior or physical exactly-once
execution claim follows from these experiments.

## Scope retained

This component commits one generator task version. It does not complete every
task of its outer scientific unit or select a report contribution. Observation
and method execution, another BEGIN, downstream dispatch, alternate-candidate
duplicate/conflict adjudication, version corrections, reporting and recovery
remain later work. Accepted receipts are historical evidence; later use still
requires exact current applicability, consumer, grant and purpose checks.

Existing source-requested store directories contain sentinels outside the explicit
qualification-root mapping. They must remain unchanged. The publishable evidence
inventory contains only regular files and directories. Resource bounds, process
timeouts and output limits are registered in `qualification_profile.json`.

Public `run FILE` remains `NATIVE_EXECUTION_UNAVAILABLE`. Initial and complete M1
acceptance remain open, and this qualification opens no M2–M4 scope.
