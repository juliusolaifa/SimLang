# NB0 — Notebook and interactive-session architectural contract

Status: architectural candidate, authorized for preparation on 2027-01-01.
Owner: U01 public interfaces; authorized report presentation uses U02.
Scope: interface obligations and future acceptance cases only.

## 1. Authority and relationship to M1

NB0 applies the adopted architecture to a future notebook surface. It adds no
logical component, scientific evaluator, language semantics or native runtime
capability. Book IV v1.0.0 remains controlling, especially Chapters 2, 4, 5 and
8. Its manuscript identity is `4bf25f870b01f627a5acda1436beddf816824083` and
canonical freeze is `701d5dfc4111e63b65aee8237e7e822ec4bfbbc6`.

The repository baseline is adopted main
`63772794d13b93f81bd5e906f11cd9200ed2f763`, native `0.1.0-dev.2`.
The [checked-plan contract](../m1-checked-plans/CONTRACT.md),
[identity schema](../m1-checked-plans/IDENTITY_SCHEMA.md) and
[M1 entry contract](../m1-native-entry/CONTRACT.md) retain their scope.
The frozen R reference remains `0.0.0.9214` at
`ee38b7f630baa7f152c7fde92af88762432a3879`, package tree
`66c0f8a02c523af97a73e98a0a19958871182e6b`.

The separately developed [M1 numerical candidate, PR #8](https://github.com/juliusolaifa/SimLang/pull/8)
was observed at `96a373e27b239959f104268cc6f1d1cb9b90e1a9`, native
`0.1.0-dev.3`. That candidate performs bounded numerical qualification work;
its development driver is not a public execution interface. NB0 does not
adopt that candidate or change its qualification or integration decision.

**NB0 is not a prerequisite for M1 implementation, qualification, adoption or
completion.** M1 continues through its governed occurrence/durable-begin,
admission, commitment, evidence, reporting and recovery work. Initial M1
acceptance remains the adopted A1-shaped standalone path; complete M1 retains
every mandatory serial capability, including bounded A3/A4 fitting and
inference. The twelve components, eight original Phase 6 boundaries, M1–M4
and separate Phase 7/8 authorities are unchanged.

## 2. One engine, bounded adapter

The notebook adapter translates user requests, manages transport and displays
authorized responses through U01/U02. The common Rust engine retains parsing,
checking, scientific identities, randomization, numerical realization,
admission, commitment and report projection. A transport implementation in
another language does not evaluate SimLang or substitute mathematical results.

A future initial adapter may use a qualified public CLI operation; a later
binding must use the same public service. NB0 selects no dependency, Jupyter
implementation, C ABI or wire-format version. It requires neither a new C++
kernel nor a second scientific engine. An unavailable operation stays
unavailable across every entrypoint.

## 3. Source snapshots and cells

The first notebook profile must submit **one immutable complete source module
per check, plan or execution request**, with the selected study made explicit
in the bound request. A self-contained code cell can supply that module.
An ambiguous study selection refuses. Markdown and presentation cells are not
part of scientific source.

Retain the exact UTF-8 source bytes presented to the engine. Do not pre-round
numeric literals, rewrite Unicode identifiers or infer missing definitions
from previous cell execution. The notebook has no implicit mutable scientific
namespace. It cannot concatenate execution history, silently replace an
earlier declaration or bypass the existing duplicate/reference checks.

Multi-cell source composition is deferred to a separately qualified interface
profile. Such a profile must explicitly retain ordered cell revisions, their
exact assembled module and source map. NB0 grants no multi-file or incremental
evaluation capability. Editing, moving or deleting a cell never rewrites an
already submitted module or its result association.

## 4. Identity and stale output

Keep presentation and transport identities separate from engine authority:

| Identity | Required interpretation |
| --- | --- |
| Notebook/document and cell identifier | Presentation locator; optional client metadata cannot supply a scientific grant. |
| Cell revision and submitted source snapshot | Exact observed source association, retained with the request. |
| Kernel session and message/request identifier | Transport correlation and session scope, not a randomization address or scientific occurrence. |
| Engine source, scientific-plan, execution-request, report-request and binding identities | Existing canonical domains and verification rules remain authoritative. |
| Engine occurrence, attempt, receipt and snapshot references | Used only when the relevant runtime/custody service is qualified and the requested use is authorized. |

Cell order, execution count, filename, wall clock and message arrival order do
not determine scientific units or random streams. Renaming a notebook alone
does not redefine the study. A source edit creates a new source association;
the engine decides whether scientific or request identities also change under
its existing schema. A matching hash or saved JSON cannot manufacture a
verified plan or authorize reuse.

Every displayed result retains its originating source/plan and receipt scope.
When an edit is observed, mark affected displayed associations as historical
or stale until checked against the new snapshot. A kernel cannot claim to
detect edits the frontend has not supplied. In that case the display describes
the submitted revision, without claiming it represents current unsent text.
Clients lacking stable cell IDs still need an unambiguous request/source
locator; unsupported correlation refuses rather than guessing.

## 5. Session state and request authorization

A session may hold bounded presentation state and validated inspection caches.
It is not the scientific store. Reusing a handle requires the engine's current
session, lifetime, source and authority checks; copied identifiers are inert.
Restarting a kernel discards ephemeral handles. Reopening saved output does
not reconstruct executable authority.

Discovery, syntax checking and planning remain inspection operations. On the
baseline, public `run FILE` returns `NATIVE_EXECUTION_UNAVAILABLE`. The dev.3
`realization_vectors` qualification driver must not become a notebook run or
preview workaround. A Jupyter execution request, a successful plan or an
available numeric candidate supplies no dispatch or scientific admission.

When a public execution profile is qualified, an explicit request must name
the immutable source, selected study, applicable configuration and engine
binding. The engine validates occurrence, inputs, grants, resources and store
compatibility and records the required durable begin before scientific
dispatch. The adapter must not manufacture these premises. Queued requests
retain the snapshot and binding originally submitted; conflicts require
revalidation or explicit refusal, never silent retargeting.

Repeated transport delivery resolves to the same bound operation or an
explicit refusal under the qualified request lifecycle. A deliberate rerun is
handled through the engine's authorized reuse/new-occurrence policy, never by
secretly reseeding or appending another contribution. The adapter serializes
effectful requests in its initial session profile; cross-session/store
coordination remains an engine obligation. No exactly-once or distributed
recovery claim follows from a client message identifier.

## 6. Progress, interruption and recovery

Progress reports an authorized operational view with a bound request identity;
it cannot label incomplete work scientifically admitted. Cancellation is a
request to the engine. Receiving an interrupt, disconnecting a frontend or
closing a tab does not prove that dispatch stopped or that an effect rolled
back. Committed evidence survives cancellation and kernel termination.

Keep cancellation requested, confirmed interruption, completed commitment and
unresolved outcome distinct. After an uncertain return, query or recover the
exact operation through the qualified custody boundary before allowing
continuation. If that service is unavailable, report the unresolved scope and
refuse continuation. Never restart the RNG, discard failed evidence or retry
scientific work merely to fill a missing cell output. Operational interruption
is not mathematical nonexistence or a zero-valued result.

## 7. Diagnostics and result custody

Preserve the engine's stage, reason, typed disposition and allowed source
attribution. Map engine UTF-8 byte spans to the exact submitted cell revision
and the frontend's position convention. Do not assume bytes, Unicode code
points and display positions coincide. Diagnostics and progress obey the same
information grants as successful outputs; inspection cannot expose private
truth, latent values or protected randomization evidence.

U02 supplies authorized result/report projections. Preserve target, producer,
port, units/shapes, cohort, availability and provenance. Keep unavailable,
inapplicable, scientific failure, pending/unresolved and operational failure
distinct. Display partial results only when the engine authorizes those
scoped completed outputs. Do not recompute a statistic, fit, interval or
uncertainty in notebook transport/presentation code.

A saved notebook, MIME bundle, screenshot or embedded JSON is presentation
evidence. It is not a custody root, checkpoint or continuation grant. Reading
a historical report and continuing a live store require different checks.
Exported views retain their originating selection, version/profile and
authorized evidence references, including limits on replay or reconstruction.

## 8. Reproducibility and future qualification

Reproducibility is assessed at the engine's declared scope using retained
source, study selection, descriptors, engine/build and numerical profile,
randomization provenance and authoritative evidence. A seed or successful
notebook Run All alone is insufficient. Compare notebook and CLI requests
under the same admitted profile; match identities, dispositions, counts and
custody exactly, and represented numbers under that profile's adopted rules.

These are **future implementation acceptance cases, not tests passed by NB0**:

| Case | Required observed behavior |
| --- | --- |
| Edited or out-of-order cells | Immutable submitted source; no ambient definition leakage; historical output retains its origin. |
| Missing/duplicate definitions or ambiguous study | Same checked refusal as the common engine. |
| Duplicate delivery and deliberate rerun | Governed request resolution; no extra unauthorized draw, attempt or contribution. |
| Execution unavailable | Public refusal; no development-driver substitution or store mutation. |
| Changed queued request or expired session handle | Original binding retained, revalidated or refused; no authority from stale metadata. |
| Interrupt before/after commitment; lost response | Correct durable disposition, retained evidence and bounded recovery/refusal. |
| Restart or saved-output reopening | No recreated grants; historical views distinguished from current execution. |
| Unicode source and numeric literals | Exact source custody and correct diagnostic mapping; unchanged engine parsing. |
| Restricted or partial output | Authorized projection only; typed unavailable/dependent results preserved. |
| Equivalent CLI and notebook request | Same governed scientific behavior within the qualified numerical profile. |

Jupyter's [messaging specification](https://jupyter-client.readthedocs.io/en/stable/messaging.html)
and [notebook format](https://nbformat.readthedocs.io/en/stable/format_description.html)
are prospective transport/storage references, consulted 2027-01-01. Notebook
metadata may be ignored by clients, and protocol execution counters are not
SimLang authority. Versions and client-specific behavior must be pinned and
tested in a later implementation contract.

## 9. NB0 completion and continuation

NB0 adds this contract, a read-only repository-scope verifier and one isolated
five-minute GitHub Actions job. The verifier checks the exact baseline,
additions, preservation of every existing tracked entry and retained source
fingerprints. It does not validate notebook behavior or scientific semantics.
Independent architectural review assesses the obligations above; exact-commit
Linux logs and the evidence artifact establish only document/source custody.
No scientific test, simulation, native build or historical campaign is rerun.

NB0 is ready for owner review after those checks and review findings are
resolved. Repository integration/adoption remains explicit. No kernel,
notebook package, command, public wire format or notebook implementation
milestone is authorized by completion of NB0. A later inspection-only adapter
can be scoped separately; runtime notebook work must wait for the applicable
qualified public execution services. M1 work proceeds independently.
