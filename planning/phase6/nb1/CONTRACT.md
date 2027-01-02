# NB1 — Inspection-only notebook kernel

## Authority and pinned baseline

The owner authorized the proposed sequence: adopt NB0, then implement and
qualify NB1 while M1 continues independently. [NB0 adoption](../adoptions/nb0.md)
and the [NB0 contract](../nb0/CONTRACT.md) remain authoritative for notebook
source, identity, lifecycle and custody obligations. NB1 implements the
inspection subset under U01; it creates no scientific evaluator or runtime.

| Record | Pin |
| --- | --- |
| Adopted repository baseline | `127f5d9a3b773f02cee935cc1efcd735e3736e0b` |
| Baseline tree | `adccbb5b807477ec2e63017bca70b8bc74670025` |
| Adopted native integration | `5d48ca2e725fa9471b6123dca3ac5678c45fe005` |
| Qualified native candidate/build | `1fc9b271dda68d345b926eb0ff9ee3f767bbe6c1` |
| Native source tree | `55514bae59a21396ea6346271b6f8a8d98596452` |
| Native version | `0.1.0-dev.7` |
| Frozen R package tree | `66c0f8a02c523af97a73e98a0a19958871182e6b` |
| NB1 package / branch | `simlang-notebook 0.1.0a1` / `phase6/nb1-inspection-kernel` |

All 1,789 baseline tracked blobs must remain identical. Existing native,
scientific qualification, workflow and NB0 files are preserved. NB1 additions
are confined to its interface package, qualification directory, planning
contract/profile/manifest, adoption receipt, coordinator and isolated workflow.
There is no native version bump, Rust or C++ change, scientific test rerun,
native rebuild or production simulation in this increment.

## Installed interface and request model

Deliver an installable Python wheel/source distribution, kernelspec installer,
documented cell interface and one complete `.ipynb` example. Use the actual
installed package through a pinned Jupyter client. A Python 3.12 / Ubuntu
24.04 x86_64 profile fixes `ipykernel 6.30.1`, `jupyter_client 8.6.3`,
`nbformat 5.10.4`, `nbclient 0.10.2`, and all accepted transitive wheel hashes.
The profile does not claim GUI qualification for JupyterLab, VS Code or Quarto.

The initial operation is native `check`. An optional first-line notebook
directive selects `check` or `plan` and `--study NAME`. It is transport syntax,
separate from the exact UTF-8 module body. Retain both submitted-cell and body
identities, including the header-to-body source mapping. The common engine
resolves a unique study or the explicit selection and retains its normalized
identity. An ambiguous selection receives the same native refusal as the CLI.

Every request contains one complete combined module. Prior cells, cached
outputs, notebook metadata and execution history supply no definitions or
grants. A request's code string is immutable once submitted, including queued
requests. Raw source bytes and exact numeric spellings reach the existing
frontend unchanged. No Python evaluation, shell execution, arbitrary magic,
nonempty user expression or development-driver invocation is exposed.

## Engine binding and outcomes

The profile reuses the exact qualified native binary from original M1 artifact
`18434275320`, run `53219947201`, attempt `1`. Verify the archive digest and
binary digest in `profile.json` before use. The adapter requires an absolute
engine path and independently supplied binary fingerprint, plus the expected
native version, build, planning and source-binding profile. An unknown binary,
profile mismatch or changed binary refuses. This is trusted-local installation
and byte/version binding, not a claim of hostile filesystem-race exclusion.

Only capabilities discovery, `check` and `plan` may be invoked. Scientific
dispatch, RNG allocation, simulation, fitting, admission, commitment, store
access, report materialization and recovery are absent from the adapter path.
Public native `run` availability does not automatically expand NB1 permissions.
The adapter returns text and JSON, preserving the engine's original typed
document and diagnostic. Runtime/admission/dispatch claims remain false.

Distinguish source/static refusal from adapter configuration, timeout,
interruption, child-process and malformed-output failures. Diagnostics retain
the native reason and exact source attribution. Map valid UTF-8 byte spans to
module and cell positions, accounting for a directive and Unicode representation;
never guess a span for an unlocated native diagnostic.

## Session and transport bounds

Each output binds the kernel session, client session/message and immutable
source snapshot. Retain the exact bounded UTF-8 submitted cell text before
configuration, directive and duplicate checks, including refusal and interrupted
outcomes. The header-to-body mapping recovers the exact engine module from that
snapshot. Requests outside the source or encoding bounds retain an explicit
limited association rather than an unbounded or invalid text payload. A bounded
ledger rejects duplicate logical request identities
before another native invocation and distinguishes conflicting payloads. Ledger
exhaustion refuses further work until a new kernel session; it does not evict
old identities and silently admit replay. Jupyter's signed-wire replay behavior
is separate from logical request handling.
Ledger admission follows source-envelope, configuration and request-ID
validation. Malformed, oversized and invalid-encoding envelopes refuse before
admission; the adapter does not claim to record every rejected transport attempt.

The adapter serializes inspection and imposes explicit source, output and
deadline bounds. Configuration can reduce those bounds, never enlarge them.
Message-mode interrupt cancels the current child inspection and gives a typed
operational result. Normal shutdown/restart cleans up the owned child. Actual
kernel-manager process termination is exercised where supported. General
operating-system failure, remote execution and durable recovery are not claimed.

Outputs always name the submitted revision. Optional client cell metadata may
identify observed superseded submissions but is not required or trusted for
scientific identity. Unsent edits are not visible. A saved/reopened notebook is
historical presentation; it reconstructs no engine handle or execution grant.
Session restart discards the duplicate ledger and ephemeral handles without
creating scientific authority.

## Qualification and accounting

Qualification runs one isolated GitHub Linux job at the exact NB1 commit and
must inspect its actual logs and published artifact. It installs the built
wheel, not the source directory, and launches the installed kernelspec through
the pinned client. Preserve unsuccessful attempts and correct/requalify exact
new commits as required by `AGENTS.md`.

The independent harness covers actual native valid/invalid source and study
selection, check/plan parity, Unicode and literal/source custody, source edits,
out-of-order cells, absent definition state, typed errors, output correlation,
silent requests, restart and saved notebook roundtrip. It compares direct CLI
and notebook documents/identities exactly, excluding only the explicitly
noncanonical temporary source locator. It also exercises real notebook
execution via `nbclient` while retaining expected refusal cells distinctly.
An edited notebook cell must preserve the exact originating source snapshot in
its retained old diagnostic output. Early adapter refusals and interruption
must also retain their bounded submitted-source association.

Separate synthetic transport fixtures exercise bounds, conflicting/duplicate
IDs, interruption, timeout, process failure and unsupported operations. They
are not native scientific tests or mathematical evidence. Preserve the
distinction between authenticated wire retransmission and logical-ID replay.
Verify that refused execution cannot invoke a native command or create a
scientific store. Connection files and authentication keys are transient and
must not enter the published evidence.

The coordinator verifies the complete baseline inventory, native/R subtrees,
all new source fingerprints, pinned dependency wheels, original native artifact
and exact binary. It retains installed-package identity, commands, message
transcripts, typed results, the executed notebook, checksums and work accounting.
No original M1 scientific suite, R test or production campaign is run.

## Completion boundary

NB1 acceptance means the installed SimLang kernel performs source checking and
scientific-plan inspection in the declared client/platform profile. It does not
mean notebook scientific execution, multi-cell language state, interactive data
exploration, graphical frontend compatibility, scientific report generation or
M1 closure. M1 continues independently through its already adopted development
groups. A later NB2 may expose only execution services that have acquired their
own public qualification and notebook authorization.
