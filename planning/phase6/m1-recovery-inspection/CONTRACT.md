# M1 Recovery, increment R1: read-only original-binding assessment

## Scope and adoption boundary

The adopted M1 fresh serial CLI is merged at
`32c7f6adf9b29e0b00437b34c1cd5b53d7244e36` (PR #17).
This increment develops a **read-only recovery-inspection boundary**, not a
new native engine or a writable recovered owner. It reconstructs the original
persisted event frontier from a precisely matched source, occurrence, and
qualified trusted-local store, without sampling or dispatch.

Supported on the existing Linux x86_64 trusted local-process-loss profile,
with original source/engine paths and the original source store still at its
recorded device/inode. Operators can use:

```sh
python3 tools/p6_m1_recovery_inspect.py \
  --source /absolute/path/to/study.sl \
  --root /absolute/path/to/original-root \
  --engine /absolute/path/to/original/simlang \
  --occurrence ORIGINAL_ID
```

The inspector reads only. It obtains nonblocking exclusive advisory locks on
`ROOT.json` and `OWNER.json` to refuse an active original writer. It checks
private directory/file modes, single-link original records, inode/device
identity, canonical SHA-256 descriptor identities and event ordinal/prev
linkage, bounded inventory, original checked-plan bytes produced again by the
**same qualified native build**, exact source/execute/report binding and task
contribution consistency. A preserved report is compared with the authentic
immutable snapshot's source-requested aggregate projection. It returns report
byte SHA-256 digests, counts, retained original event frontier, unresolved
attempt counts, and explicitly false values for recovered authority and
scientific work performed by inspection.

## Explicit prohibitions

- This **cannot reconstitute a writer, authorize replay, or continue a failed
  task**. The result JSON is diagnostic only, never a dispatch credential.
- It may identify a durable incomplete task, but cannot classify that task's
  scientific effects as never having happened. The next recovered generation
  needs registered execution/stream custody and an explicit resolution policy.
- Original `simlang run FILE` remains `NATIVE_EXECUTION_UNAVAILABLE` and the
  fresh-only `run --fresh` command does not reopen an existing root.
- Stored canonical hashes are **not digital signatures** and do not protect
  against a hostile actor with write access to the trusted original directory.
  This is **not** an adversarial filesystem, moved-store, remote-filesystem or
  power-loss qualification.
- No generic M1 completion, fitting/inference or nominal coverage claim.

## Qualification

The original 250 native tests, formatting, strict Clippy and full release
build remain mandatory. Real process tests must verify a completed
`SampleMeanDemo` report, SIGKILL during an actual bounded
`NormalLocationAndVariance` run, no new RNG/method/reduction work, intact
before/after original stores, corruption and coherent rehashed-report
refusals, source drift, locked original owner and relocated-store refusal.
Publication requires exact commit/run IDs, original logs and artifact hashes
before any adoption. Follow-up: implement **actual same-binding writable
reconstitution**, recovery of unresolved work and recovered report equivalence
under independently qualified authority before ordinary `run FILE`.
