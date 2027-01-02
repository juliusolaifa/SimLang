# SimLang native engine — governed observation and method consumers

This Rust workspace implements the adopted Phase 6 M1 foundations and the next
checked plans, bounded numerical candidate realization, occurrence registration,
durable BEGIN, governed generator invocation, and one generator-task admission
and durable commitment with exact-request resolution, followed by governed
observation and declared-method tasks for that same selected unit. It contains
one engine library and a standalone CLI,
with no third-party Rust dependencies. The native development version is
`0.1.0-dev.8`; the frozen R reference remains `0.0.0.9214` at
`ee38b7f630baa7f152c7fde92af88762432a3879`.

## Build and check an example

Use the pinned Rust `1.101.0` toolchain:

```sh
cd native
cargo build --release --locked --offline
./target/release/simlang capabilities
./target/release/simlang check examples/SampleMeanDemo.sl
./target/release/simlang plan examples/NormalLocationAndVariance.sl
./target/release/simlang check --syntax-only examples/SampleMeanDemo.sl
```

The Linux qualification artifact contains `simlang` and a `simLang` alias for
the same executable, both examples, the identity schema and separate numerical,
BEGIN, invocation, commitment and consumer qualification drivers. The artifact is for
Ubuntu 24.04 x86_64. R and Python serve as independent qualification tools; the
native binary has no R or Python runtime dependency.

`check FILE` resolves and checks a selected scientific study and its referenced
method definitions. `plan FILE` returns its inspection descriptor, typed graph,
information grants, population recipe, resource obligations and separate
source, scientific, execution-request and report-request identities. Both
commands verify the plan for **inspection**, with runtime readiness, dispatch
and scientific admission flags false. They open only the source file. They
create no store, allocate no random streams and execute no scientific unit.

Source binding covers **one combined module**. If the module declares multiple
studies, use `--study NAME`. Execute and report declarations bind by the selected
study name; each is optional, unique and checked within this module. Their stores
must agree when both requests are present. They remain prospective requests.
Multi-file loading and production store binding are subsequent work. Unreferenced
method bodies and unselected study bodies are outside the selected scientific
type-check scope.

## Supported scientific planning profile

The `scalar-normal-inspection-v0.1` profile covers finite scalar factor designs,
one shared scalar Normal draw per unit, explicit public factors and observation
projections, scalar targets, generic declared methods, dependent vector inputs,
scalar arithmetic and `mean`, `sd`, `sqrt`, `Normal`, `StudentT`, `quantile` and
`interval`. Methods resolve through declarations and formal inputs; the spelling
`SampleMean` has no privileged implementation.

Typed output candidates include `Estimate`, `StandardError` and
`ConfidenceSet`. Method inputs must be explicitly supplied and permitted. Target
identities remain distinct from numeric values, truth-bearing factors remain
restricted, and equal-valued targets or producers retain distinct identities.
The graph records exact producer-port-consumer grants and is checked for type,
shape, target and dependency closure, including cycles.

The bounded evaluation profile includes bias, RMSE and coverage with
`uncertainty = none`, fixed seed and replication count, a prospective serial
execution request and explicit table reports. Pending domain checks and
procedure/calibration evidence appear as obligations. A confidence-set type or
an output named `interval95` supplies no nominal-level or coverage qualification
witness. No mean, standard error, interval or metric value is realized.

`NormalLocationAndVariance.sl` is a byte-exact copy of the frozen R example.
Its two scenarios, four replications per scenario and two methods produce a
plan for eight units. The 96 Normal primitive-word obligations are calculated
without registering or consuming any words.

## Exact values, identities and public limits

Static literals and arithmetic use reduced bounded rational values with a
symmetric signed 128-bit numerator and a positive 128-bit denominator. Decimal
coefficients have at most 39 digits and decimal exponent magnitude at most 38;
a value or intermediate outside the envelope refuses explicitly. Static value
checking performs no binary64 conversion.

The versioned, typed canonical encoding retains exact bytes and distinct
identity domains. Raw source and its locator remain provenance; the locator is
excluded from source content identity. Operational requests and build identity
are outside the scientific plan identity. Canonical bytes and SHA-256 indices
are inspectable. This JSON is a diagnostic/planning transport, with no
deserialization route to a trusted runtime plan.

| Resource | Limit |
| --- | ---: |
| Source bytes / tokens | 1 MiB / 131,072 |
| Parser recursion / AST depth | 100 / 100 |
| Factors / method invocations | 16 / 16 |
| Scenarios | 256 |
| Draw extent per unit | 4,096 |
| Replications / total units | 1,000,000 / 1,000,000 |
| Graph nodes / dependency edges | 16,384 / 65,536 |
| Seed (inclusive) | 0–2,147,483,647 |
| Expanded descriptor budget | 32 MiB |
| Canonical bytes / nesting depth | 4 MiB / 256 |
| Logical identity or locator bytes | 8,192 |

AST depth counts edges from the module root at depth zero. The separate AST
limit also controls long operator and postfix chains. Limits produce a
structured refusal; they never truncate the population or graph. See
[the identity schema](../planning/phase6/m1-checked-plans/IDENTITY_SCHEMA.md)
for exact encoding and equivalence rules.

## Commands and exit statuses

`check --syntax-only` retains the original located token/AST inspection without
claiming scientific typing. `capabilities`, `--help` and `--version` describe
this build. `run FILE` returns `NATIVE_EXECUTION_UNAVAILABLE` before reading
source or accessing a store.

| Exit status | Meaning |
| --- | --- |
| 0 | Requested inspection or discovery succeeded |
| 2 | Invalid command or arguments |
| 3 | Source, static, binding or plan refusal |
| 4 | Requested native capability/profile unavailable |
| 5 | Input/output failure |

## Engine services and qualification

- `frontend`: bounded UTF-8 ingestion, pinned Unicode 15.1 normalization,
  located syntax and staged diagnostics.
- `exact`, `identity`: bounded exact arithmetic, versioned canonical descriptor
  bytes and independent content indices.
- `source`, `checked`: declaration/input binding, typed descriptors, explicit
  obligations, graph verification and opaque verified inspection plans.
- `rng`: the adopted reference-compatible primitive/stream service. Planning
  does not call it. Primitive conformance supplies no Normal-transform or
  scientific independence qualification.
- `numerics`: bounded finite scalar kernels, ordered mean, shifted/scaled sample
  SD, cosine Box-Muller Normal transformation and a bounded Student quantile.
- `realization`: source-driven numerical qualification, internally constructed
  random packets, exact-to-represented conversion witnesses, typed per-port
  candidates and immutable source-bound receipts. This service accepts an
  opaque checked document; caller JSON supplies no authority.
- `occurrence`: complete bounded task/assignment registration, exact declaration
  input/grant witnesses, explicit private-root store mapping, exclusive fresh
  ownership, immutable durable BEGIN and live-cut integrity checks. The owned
  BEGIN handles supply only their scoped handoff; admission and commitment
  require the separately checked candidate and the same live writer.
- `invocation`: consuming store-borrowed authority for one exact begun generator,
  its assigned complete primitive packet, typed candidate and separate live-cut
  eligibility check. Historical eligibility evidence supplies no accepted parent,
  scientific commitment or resumed-execution authority.
- `commitment`: exact opaque request preparation, current scientific admission,
  durable publication of one generator task/version, original-attempt resolution,
  and exact-request redelivery/query under the same live owner. One accepted
  generator does not complete its whole unit or authorize a downstream consumer.
- `consumers`: individually governed observation, method-input, expression and
  output tasks from exact accepted same-unit producers. Each has its own durable
  BEGIN, typed candidate, admission, commitment and exact-request resolution.

Run `python3 tools/run_p6_m1_consumer_qualification.py --help` from the repository
root. The Linux workflow preserves the complete frozen R package, replays the
adopted frontend and primitive RNG comparisons, compares supported static
projections with the actual R reference, independently reconstructs canonical
identities and checks refusals, scopes and absence of store effects. It also
compares actual source-driven Normal samples and both generic methods with the
frozen R numerical realization boundary. Numerical boundary vectors and analytic
identities use a preregistered operation-specific comparison profile. The workflow
retains native/reference logs, exact source identities, separate primary and
auxiliary work counts and published artifact hashes.

The BEGIN suite independently inspects persisted registration and task evidence,
tests fresh-store and live-lock exclusion, source and grant mutations, open
attempts, uncertain publication and actual child-process loss. Its operational
store work is separate from the retained numerical/RNG regressions.

The invocation suite checks the same live occurrence before effects and at
candidate submission. It independently reconstructs the selected packet and
compares source-matched samples with frozen R evidence. Process loss, abandoned
handles, altered live records and rehashed semantic mutations retain their
actual work and expected refusals. The new suite never treats historical
zero-at-BEGIN counters as zero current consumption after effects.

## Numerical qualification driver

The development driver realizes bounded numerical candidates in memory:

```sh
cd native
cargo build --release --examples --locked --offline
./target/release/examples/realization_vectors examples/SampleMeanDemo.sl
./target/release/examples/realization_vectors examples/NormalLocationAndVariance.sl
```

The binary archive places it under `qualification/realization_vectors`. It reads
the supplied source and emits a numerical qualification receipt. The source's
execute/report store is not opened. This is a development interface, not the
production study executor. Public `run FILE` remains unavailable while downstream
task execution, evidence selection, reporting and recovery are completed.

The source examples have 12 primary qualification units, 64 sampled scalars,
128 primitive words, 20 method invocations and 44 raw role candidates per
backend. Both mean and variance methods use the same observation producer within
each unit. Available values remain candidates; they are never admitted or
committed scientific contributions. Replay and other fixture work is counted
separately. Typed numerical failures can withhold dependent ports while leaving
independent candidates available.

The numerical profile is bounded: Normal location and variance, vector extents,
Student degrees of freedom and tail probability all have explicit envelopes.
Its comparison corpus establishes deterministic conformance, not a general
numerical error certificate or a distributional/scientific acceptance result.
See the contract and qualification profile for exact bounds and comparisons.

The numerical scope remains
[the numerical contract](../planning/phase6/m1-serial-realization/CONTRACT.md).

## Occurrence and durable-BEGIN qualification

The separate development driver exercises the next lifecycle component:

```sh
cd native
cargo build --release --examples --locked --offline
simlang_qualification_root="$(mktemp -d)"
./target/release/examples/begin_vectors begin examples/SampleMeanDemo.sl "$simlang_qualification_root" example-1
```

The root must be a fresh, empty absolute private directory with mode 0700.
One occurrence reserves that root before any child store is created. The source's
exact relative store name is resolved beneath it under the explicit
`qualification-relative-store-v1` mapping. This example creates an isolated
operational store; it does not open the source's production location. Its output
binds the persisted registration and BEGIN to the checked source, exact unit and
generator task, declaration inputs/grants and assigned random-stream start.

The complete supported roster is registered, but only one generator BEGIN is
recorded. The attempt remains open. A second BEGIN, existing or overlapping
store, missing runtime parent or unsupported occurrence policy receives a typed refusal.
Dropping or restarting the process does not resolve that attempt. There is no
JSON import, writable reopen or recovery interface.

The Linux local-store profile records file and directory synchronization and
holds exclusive ownership. Tests cover the declared process-loss boundary;
hardware power loss, hostile path replacement, remote stores and general
recovery are outside this qualification. The driver consumes zero primitive
words, realizes no candidate and admits or commits no scientific result.

The BEGIN component's scope is
[the BEGIN contract](../planning/phase6/m1-durable-begin/CONTRACT.md).

## Governed generator invocation and candidate eligibility

The next development driver executes one registered generator after its durable
BEGIN, while retaining the owning store through candidate submission:

```sh
cd native
cargo build --release --examples --locked --offline
simlang_invocation_root="$(mktemp -d)"
./target/release/examples/invocation_vectors eligible examples/SampleMeanDemo.sl "$simlang_invocation_root" invocation-example-1
```

The fresh-root rules above apply. The default selected task is the first eligible
generator. Only its exact registered primitive packet and sample are realized;
the other registered units and all methods remain uninvoked by this driver.
The returned eligibility snapshot records a successful check at that live cut.
It does not admit a sampled parent, commit a result, resolve the open attempt,
authorize another task or create a scientific report.

The opaque invocation and candidate each retain an exclusive borrow of the live
store and consume their predecessor. Actual consumption survives in the live
audit even if the candidate is abandoned or its eligibility is refused. A whole
fixed-cost packet is drawn before transforms; a transform failure withholds the
whole sample and retains its packet, with no replacement draws. Exported JSON
cannot recreate these capabilities. Process loss retains the earlier unresolved
BEGIN and supplies no qualified reopen or retry.

The new scope is [the invocation contract](../planning/phase6/m1-governed-invocation/CONTRACT.md).
Candidate eligibility uses trusted internal construction and a private expected
identity together with live custody checks; independent qualification supplies
the separate numerical/primitive comparisons. It is not general foreign-candidate
validation or archive authentication.

## Generator admission, durable commitment and live resolution

The generator development driver completes one generator-task commitment under the
same fresh live owner, then checks exact-request repetition and resolution:

```sh
cd native
cargo build --release --examples --locked --offline
simlang_commitment_root="$(mktemp -d)"
./target/release/examples/commitment_vectors commit examples/SampleMeanDemo.sl "$simlang_commitment_root" commitment-example-1
```

The library API prepares an opaque exact request from the internally produced
eligible candidate. `commit` rechecks current admission before it publishes;
the old eligibility snapshot alone supplies no permanent authority. The candidate
payload is synchronized first. One complete commit record publishes its exact
request/disposition, admitted receipt reference, event boundary, accepted and
applicable task indices, and resolved original attempt. The returned
acknowledgement follows directory synchronization.

Repeating the same request returns the original recorded disposition without
another event, acceptance, draw or transformation. An exact-request query can
resolve a lost acknowledgement under the still-live owner. The controlled profile
preserves incomplete or uncertain staging and refuses general reopen, recovery,
replacement generation and another BEGIN. Actual process exits end live authority;
retained bytes alone cannot reconstruct it.

A completed available generator port and numerical unavailability retain their
own types and evidence. Native injected-fault tests exercise unavailable and
interrupted cases; source-driver sample cases realize actual available outputs.
Commitment adds positive task-level admission and commitment counts. Whole-unit
completion, method invocations, scientific reports and recovered executions stay
zero in this bounded component. Historical precommit snapshots remain separate
from current progress, and later custody corruption cannot erase established work.

The independent commitment suite checks the new publication relationships,
exact request/receipt/index identities, repeated requests and live resolution,
real completed-boundary exits, source/store corruption, and rehashed semantic
mutations. It compares source-matched samples with the retained frozen R evidence
and keeps creation, invocation and commitment ledgers separate. The registered
scope is [the commitment contract](../planning/phase6/m1-admission-commit/CONTRACT.md).

## Governed observation and declared-method tasks

The consumer driver first commits one selected generator unit, then follows its
registered observation, method input, local expression and output tasks. Each
node has its own durable BEGIN and commitment before any dependent node starts:

```sh
cd native
cargo build --release --examples --locked --offline
simlang_consumer_root="$(mktemp -d)"
./target/release/examples/consumer_vectors consume examples/SampleMeanDemo.sl "$simlang_consumer_root" consumer-example-1
```

This is a bounded qualification driver, selecting one unit by default. Its
optional selector and replicate arguments identify another registered unit in a
fresh occurrence. It consumes the original committed sample and adds no random
words or Normal transformations. Methods execute their declared expressions
through the existing generic evaluator; `SampleMean` has no special dispatch.

The library uses opaque original generator requests and consumer lifecycle
handles. Exported JSON cannot supply authority. Each BEGIN, invocation and
admission rechecks the exact producer version, port, permitted grant and current
live store. Accepted numerical unavailability propagates to dependent values;
independent sibling outputs retain their outcomes. A generic `ConfidenceSet`
role remains separate from nominal-confidence or coverage-procedure acceptance;
this source profile retains `nominal_level = null`. Current corruption withholds
access without erasing established work.

Exact consumer requests replay or resolve their original disposition after later
consumers commit, as does the original generator request. Actual process exit
ends this component's live authority. There is no generic reopen or recovery
constructor. The independent qualification inspector checks all retained primary
source units, generic method bodies, sibling outcomes, provenance, durable
history, process exits and semantic corruption. See the
[consumer contract](../planning/phase6/m1-governed-consumers/CONTRACT.md) and
[M1 progress register](../planning/phase6/M1_PROGRESS.md).

Public `run FILE` remains unavailable. Evaluation, scientific snapshots,
recovery and reporting remain M1 work.
Initial M1 acceptance still requires the adopted A1-shaped source-to-report and
recovery path; complete M1 retains the full mandatory capability matrix, including
the bounded A3/A4 fitting and inference rows.

Unicode-derived data retain their existing notices under `profiles/unicode`.


## Complete fixed-study producer scheduling

The `serial` library coordinates the original registered occurrence across the
complete selected fixed study. The `serial_vectors` qualification driver uses
that library to execute generator, observation and source-declared method tasks
through the existing durable lifecycle. It does not construct separate unrelated
occurrences for individual units.

```sh
cd native
cargo build --release --examples --locked --offline
simlang_serial_root="$(mktemp -d)"
./target/release/examples/serial_vectors run examples/SampleMeanDemo.sl "$simlang_serial_root" serial-example-1
```

A source-bound immutable schedule retains every registered unit, task and random
assignment. Unit traversal follows canonical scenario identity and then replicate
number; consumer tasks follow the existing declared dependency traversal. Global
BEGIN, commitment and reconciliation ordinals preserve one event chain. Only one
scientific attempt is active at a time. Completed unit frames retain the original
record objects and immutable request/disposition history.

Every registered task remains in the reconciliation: source declarations,
committed available or unavailable producer tasks, pending or held producer work,
and deferred evaluation tasks are distinct. Completing the producer phase leaves
evaluation obligations explicit. It does not supply complete scientific units,
contributions, a sealed selection, reports, nominal-confidence qualification or
initial M1 acceptance.

The finite profile admits the complete roster before execution, including its
aggregate task, record, history and current process descriptor requirements.
It refuses a request that cannot fit; it never selects a smaller scientific
cohort. Exact original step/cursor replay and historical disposition lookup add
no scientific effects for acknowledged ledger steps. Native failures before
coordinator acknowledgement stay held and unresolved; this serial API does not
reconstruct or retry them. An operational interruption preserves actual work and
withholds further dispatch under the same live owner's policy. General writable
reopening and process recovery remain separate M1 work.

See [the serial study contract](../planning/phase6/m1-serial-study/CONTRACT.md)
and [qualification registration](../qualification/p6-m1-serial-study/qualification_profile.json).
