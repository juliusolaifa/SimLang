# M1 complete serial study scheduling and task reconciliation

## Adopted authority and scope

The owner's **“go to the next development group”** instruction adopts qualified
PR #13 and authorizes this existing M1 delivery group. The adopted integration
is `5d48ca2e725fa9471b6123dca3ac5678c45fe005`, preserving candidate
`1fc9b271dda68d345b926eb0ff9ee3f767bbe6c1` and tree
`33ca8cdab0be96364928f9acf586beefc2a4b916`. Its exact qualification and merge
receipt are recorded in `planning/phase6/adoptions/m1-governed-consumers.md`.

The candidate also preserves the independently adopted NB0 notebook contract
merge at current main `127f5d9a3b773f02cee935cc1efcd735e3736e0b`. That merge
adds three documentation, workflow and scope-verification files, with no native
implementation change or M1 prerequisite. They remain byte-identical to that
main integration; M1 authority and scientific scope remain as stated below.

The governing specification is adopted Book IV v1.0.0, publication
`4bf25f870b01f627a5acda1436beddf816824083`, especially Chapters 2, 4 and 5 and
the adopted roadmap, M1 contract and capability matrix. Frozen R SimLang
`0.0.0.9214` remains at `ee38b7f630baa7f152c7fde92af88762432a3879`.

Native `0.1.0-dev.8` extends the qualified per-unit lifecycle across the complete
fixed roster of one verified selected study. It supplies serial scheduling of
supported producer tasks and full registered-task reconciliation under the
original live occurrence. Evaluation, scientific snapshots, reports, same-binding
process recovery and integrated public `run` remain the next M1 groups. No
original scientific campaign or later milestone is opened.

## Complete registration and scheduling

One opaque coordinator owns the original occurrence registration. ROOT, OWNER
and REGISTRATION are established once. An immutable SCHEDULE binds the verified
source/plan, complete original unit and task roster, assignments, traversal,
aggregate resource profile, declaration roles and deferred evaluation roles.
Exported descriptors and JSON records are evidence and cannot instantiate a new
execution owner or override the schedule.

The checked document retains the original source bytes and verified plan in
memory. Editing the external source pathname after registration does not replace
that original binding or require live file watching. The same occurrence must
continue to use the original source, assignments and task graph. A separately
changed or rechecked source supplies no authority to substitute tasks or requests
into this occurrence. Qualification records the pathname-edit boundary and checks
continued original-plan execution separately from refused metadata substitution.

Unit traversal follows the existing canonical scenario identity order and fixed
replicate numbers. Within a unit the registered generator precedes observation
and the existing dependency-respecting consumer traversal. This is a declared
implementation order; Book IV's scientific identities and random assignments
are independent of physical dispatch order. No unit is omitted, renumbered,
replaced or freshly sampled to accommodate a scheduling or resource failure.

Each actual task follows the existing governing transitions: current readiness,
durable BEGIN, scoped invocation, typed candidate, current eligibility, exact
request, admission and durable commitment. Only one scientific attempt may be
active in the occurrence. An unresolved attempt cannot be skipped to start a
replacement or to move to another frame. The coordinator reuses the existing
numeric evaluator, generator allocation and consumer grants.

## One history and retained frames

The schedule and successive task and unit-reconciliation boundaries establish
one exact predecessor chain and global event ordinals. Serial-only private
context binds each task's record namespace, expected ordinal and predecessor.
Legacy single-unit APIs and their original wire contracts remain unchanged
outside the new serial profile.

Completed unit frames preserve their original BEGIN, candidate and commitment
records and their original open file objects. The immutable step ledger retains
the accepted opaque request and original disposition. Historical lookup verifies
the complete live store and returns that disposition; it does not switch an old
frame back into a dispatchable state. Only the current frame may dispatch.

Each repeated request is identified by its exact task/cursor or retained intent.
Replaying that same request adds no draw, calculation, admission, accepted version
or event. Asking for the next distinct task is a separate operation. Completing
an already completed producer phase is idempotent. Current custody loss withholds
further use while preserving all historical positive work and exact original
accepted versions.

The serial API resolves already acknowledged steps retained in its own immutable
ledger. A native error before that acknowledgement, including an uncertain native
publication, holds the occurrence and remains an unresolved attempt; the serial
coordinator does not reconstruct or retry it. Lower-level native resolution
contracts remain unchanged. Discarding a successfully returned serial response
is different: the original acknowledged ledger entry remains exactly replayable
under the same live owner.

## Reconciliation and honest completion

Every registered task appears exactly once. Its source role, execution state,
typed numerical result and current usability remain distinct. Reconciliation
accounts for source declarations, committed Available or NumericalUnavailable
producer outcomes, pending or operationally held producer work, and explicitly
deferred evaluation tasks with their reasons. An absent record cannot silently
be treated as a completed task or scientific failure.

Producer-phase completion means that all registered generator, observation and
method tasks across the fixed roster have committed typed outcomes. It closes
this delivery group's execution scope. It does not mean that scientific units,
evaluation contributions, the study, a sealed selection or a report are complete.
The metric tasks remain registered and deferred. Scientific-unit completion,
evaluation, report and recovery counters remain zero in this increment.

Numerical unavailability preserves its original reason and propagates only along
exact dependent edges. Independent sibling outputs and later independent units
remain eligible. Operational errors and interruption remain operational; they
cannot manufacture a terminal scientific outcome or authorize replacement work.
Generic ConfidenceSet outputs retain the previous nominal-level limitations.

## Resources and custody

The complete original roster is checked against inherited source, realization,
registration and per-task bounds and the new aggregate profile before dispatch.
The serial profile caps units at 16 and executable producer tasks at 256. Its
conservative retained-record demand is `3 + 3 * tasks + units + 2`, at most 789
records. Directory demand is one plus the source-store path component count;
16 additional descriptors are reserved in the admission calculation for transient
I/O. Before ROOT creation, the observed open-descriptor count plus those demands
must fit the current Linux soft limit. The scheduler reads bounded `/proc`
evidence and never raises that limit.

The aggregate retained-file byte ceiling is 3 GiB. Its conservative admitted
bound is 10 MiB plus 137 MiB per unit: the three original metadata ceilings,
each unit's generator BEGIN (1 MiB), candidate (4 MiB), commit (2 MiB), inherited
consumer history (128 MiB), unit reconciliation (2 MiB), and the schedule and
final reconciliation ceilings. Actual retained bytes are checked against the
admitted bound after accepted tasks; every record remains independently subject
to its inherited ceiling. This bounds the file history, not the process's total
memory. Descriptor admission and byte accounting are not a physical reservation
of RAM, disk or file descriptors. Later allocation or I/O failure remains an
operational hold with prior work retained. No resource check may
truncate the scientific roster, discard old record handles or claim completeness
for a prefix. The inherited trusted local Linux, cooperating single-writer and
process-loss profile remains the durability model. No hostile writer, host
power-loss, network filesystem or generic reopened-writer claim is added.

## Qualification

The preregistered primary corpus is the complete unchanged SampleMeanDemo and
NormalLocationAndVariance studies: two studies, 12 units, 272 registered tasks,
56 declaration tasks, 12 generators, 172 consumers and 32 deferred evaluation
tasks. It contains 64 generated scalars, 128 primitive words, 20 declared-method
executions, 44 role outputs and 52 scalar/interval-endpoint comparisons.

Independent inspection reconstructs the original roster, assignments, every
exact producer/grant, global predecessor chain, durable files and all task-state
partitions. It checks original sample bits and numerical outputs against the
frozen source-matched R oracle under unchanged operation-specific tolerances.
Changed-source generic-body and numerical-unavailability controls remain separate
from that primary comparison.

Controls cover exact repeated step/completion requests, historical disposition
after later units, source and store substitution, corrupt prior frames, missing
or extra files, wrong task/cursor, unsupported worker/backend, current ownership,
complete-roster resource refusal, unavailable dependencies with surviving siblings
and later units, and operational interruption with exact positive accounting.
Real child-process exits, discarded acknowledgements and native publication fault
seams retain their distinct evidence and fault claims. Rehashed metadata mutation
controls check that internally consistent substituted evidence is rejected.

The exact Linux coordinator replays every retained frontend, RNG, checked-plan,
numerical, BEGIN, invocation, generator-commitment and consumer suite, then the
new serial-study suite. All 214 previously qualified native test names must
appear in the passing log, alongside the 17 new serial native controls. The retained consumer
verifier preserves its dev.7 default and assertions through exactly five
expected-version plumbing edits; the new coordinator explicitly supplies dev.8.
The positive explicit-version and original-default negative controls remain
required local compatibility evidence.

Source and evidence manifests, frozen R blobs, actual completed job logs and the
original published artifact must be inspected. All failures remain preserved and
are corrected and requalified before advancement. Independent authority/custody
review and owner adoption remain the final verification and integration gates.
