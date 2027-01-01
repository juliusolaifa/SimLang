# Occurrence and durable-BEGIN qualification

This directory qualifies the bounded occurrence-registration and BEGIN
component. It does not qualify public `run`, numerical task dispatch, scientific
admission, committed results, reporting, or recovery. The authoritative scope is
`planning/phase6/m1-durable-begin/CONTRACT.md` and the adopted Book IV serial
lifecycle. The frozen R source and prior numerical thresholds are unchanged.

## Entry point

The root coordinator builds the native driver and invokes:

```sh
python3 qualification/p6-m1-durable-begin/verify_begin.py \
  --repo /absolute/path/to/SimLang \
  --binary /absolute/path/to/begin_vectors \
  --evidence-dir /absolute/path/to/new-empty-evidence-directory
```

The evidence directory must be empty. An unsuccessful attempt is retained, and
the next attempt uses a new directory. The result is `verification.json`; raw
stdout, stderr, process metadata, synthetic sources, persisted store records,
independent mutation controls, and filesystem inventories accompany it.

`begin_vectors` is a development evidence exporter, separate from the public
CLI. Its interface is:

```text
begin_vectors MODE SOURCE PRIVATE_ROOT OCCURRENCE [SELECTOR] [REPLICATE]
```

Ordinary modes register an occurrence or record one eligible generator BEGIN.
Other explicit qualification modes exercise an unresolved second attempt,
unsupported options, controlled process exits, and live holds. A hold emits its
evidence and waits for one newline for at most 15 seconds. No mode imports a
serialized record as authority, reopens a store, draws a primitive, realizes a
method, or admits a scientific result.

The child runs with a PATH containing no host R/Python command. The harness is
Python-only qualification infrastructure; the native driver does not invoke it.
Binary dependency checks are part of the root coordinator.

## Independent source and evidence checks

The verifier imports the retained independent canonical-byte implementation and
checked-plan verifier. It does not import the new Rust occurrence code or use a
native-computed identity as its own expected result.

The independently qualified in-process source checker and exact native-binary
custody remain prerequisites. This inspector rechecks source bytes, canonical
identities and the checked graph, then independently derives the new occurrence
relationships from that checked source plan. It is not a second general SimLang
compiler and cannot establish authenticity or a trusted latest cut for an
arbitrary archive by examining its self-declared hashes alone.

For each retained registration it checks the exact original source bytes and
the separate scientific plan, execution request, report request, and inspection
binding. It reconstructs the complete per-scenario/per-replicate task roster
from the checked source graph. Every registered task must retain its exact
logical node, version, operation, unit scope, inputs, and outputs.

Generator readiness requires actual declaration witnesses. The verifier matches
each witness to the exact factor, design-literal producer, output port, type,
consumer edge, purpose, and grant. The original examples are supplemented by
composite parameter expressions with renamed factors and by literal generator
parameters. Those controls prevent a hidden assumption that Normal parameters
must be supplied by factors literally named `mu`, `v`, and `n`.

Logical addresses, full primitive budgets, allocation slots, and initial cursor
states are checked independently. The cursor oracle uses the previously
qualified pure-Python one-step MRG32k3a recurrence and matrix exponentiation for
`slot * 2**127`, with zero draws. It imports neither native jump matrices nor
candidate cursor values as expected data.

The verifier checks ROOT, OWNER, REGISTRATION and BEGIN identities independently and
then checks their semantic relationships. The exact declared relative source
store is retained and mapped beneath an explicit private qualification root.
The root, resolved store, device/inode identities, file modes and link counts
must agree with actual filesystem objects. The registration cannot promote the
inspection binding into production runtime authority. A BEGIN must name the
exact registered generator task and predecessor registration; it retains the
open attempt and grants no invocation, admission or commitment.

Seven independent mutation controls change a declaration value, producer,
grant, replicate, assignment, inspection binding, or store mapping. The affected
enclosing identities are recomputed before inspection. Each mutation must still
fail a source or scope relationship. These are retained-evidence verifier
controls, not claims that the native engine accepts untrusted serialized input.

## Filesystem and process controls

The harness retains the actual source-requested production-store sentinels in a
separate working directory. The native calls use only explicitly designated
private qualification roots. Their exact before/after inventories are saved.

Controls cover existing/partial stores, unsupported path forms, symlink
parents, private-directory requirements, missing runtime dependencies, unknown
tasks, invalid replicate selection, unsupported worker/backend/epoch/generation
options, source and argument limits, and refused use of serialized registration
as source. Refusals must preserve the applicable existing-store inventory.

Ownership is checked in two distinct ways:

- While a native process holds ROOT.json and OWNER.json, an independent Python
  `fcntl.flock(LOCK_EX | LOCK_NB)` must fail. The same lock must be acquirable
  after the native process exits. This checks the actual Linux lock family.
- A second native creator must refuse the occupied source-store path. This is
  fresh-store creation exclusion, separate from the lock-syscall observation.

The profile reserves a fresh private qualification root for one occurrence.
A separate source requesting `results/child` must be refused while a live
occurrence owns `results` under the same root. Supplying the live store itself
as the new qualification root must also refuse. The original complete inventory
and live audit must remain valid after both attempts. These controls prevent
supported API calls from creating overlapping authoritative stores.

One live-holder control changes a retained BEGIN byte and then asks the still
running native handle to audit. The original acknowledged bytes, controlled
corruption, and exact audit refusal are preserved. The control tests detection
of an observed inconsistency; it makes no hostile-race or arbitrary-writer
security claim.

Actual child processes deliberately exit without unwinding immediately after
durable registration or after durable BEGIN, before their client success
receipt. The retained files must match the corresponding boundary, and a new
process must refuse reopen/resume. This does not establish recovery, a trusted
latest cut, a general interrupted-write result, or resumed scientific
equivalence.

Earlier publication windows are exercised separately by native `cfg(test)`
controls: after BEGIN file creation, after its write, after file synchronization,
and after directory synchronization. The public driver has no fault-injection
or production-dispatch API. Neither those controls nor the observed child exits
are hardware power-loss qualification. The store profile states its trusted
local filesystem and cooperating-caller assumptions explicitly.

The synthetic FIFO and symlink are removed only after their native controls,
with exact object/topology and cleanup receipts retained. The final publishable
evidence contains regular files and directories, preventing archive tools from
silently dereferencing an unmanifested synthetic alias. These removals do not
alter actual occurrence records or existing-owner sentinels. A timed-out or
aborted native child retains its captured channels and process record before
the harness reports failure.

## Accounting and limits

All process, registration, task, assignment, BEGIN and identity-check counts are
derived from actual calls and inspected records. Primary source examples and
auxiliary controls are listed separately. A reservation or initial cursor is
not a consumed primitive word, and a BEGIN is not an admitted scientific result.
The lifecycle fixture group records zero primitive draws, numerical candidates,
method invocations, scientific admissions, committed contributions and reports.

The coordinator also retains the previous numerical and RNG regression suites.
Those suites perform their separately recorded qualification work. The zero
work counters of this BEGIN harness do not describe the entire combined run.

`qualification_profile.json` records the scope, input sources, invariants and
resource limits. The harness has a 180-second overall budget, 30-second ordinary
child timeout, 100-process ceiling and bounded output/record inspection. It
refuses unexpected data or missing evidence; it does not omit a failing case to
complete the result.
