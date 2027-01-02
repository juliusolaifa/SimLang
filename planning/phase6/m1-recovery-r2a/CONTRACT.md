# Phase 6 / M1 — R2A native conservative frontier policy

## Status and claim boundary

R1 was adopted at `f59d2c3695e586a8425dc82e572b44c465b1209e`.
R2A introduces a **pure, non-authorizing** Rust frontier classifier and tests.
Its return value MUST NEVER be accepted as a recovered writer or native
scientific dispatch credential. In particular, a caller-supplied structure,
including one derived from the R1 Python inspector, is **not original native
custody**.

The new module checks bounded producer/evaluation counts, serial-prefix
ordering, per-unit closure dependencies, source-independent event progress
sequencing and snapshot/report count compatibility. It refuses any unresolved
original BEGIN or candidate, even if the candidate bytes look complete, rather
than redispatching or silently losing an attempt. It reports the *logical*
next unstarted request while setting writer authority, dispatch authority,
new RNG consumption and scientific invocations to zero. This classification
is not a claim of actual recovery or a recovered report.

## Recovery R2B native writer obligation (NOT IMPLEMENTED HERE)

- Introduce an unforgeable internal reconstitution constructor that holds the
  original ROOT and OWNER locks for its lifetime and independently revalidates
  the exact source/qualified engine, original inodes, immutable plan identities,
  all versioned canonical envelopes, task payloads and the event chain.
- Reconstruct every generator/consumer/evaluation state from verified *original*
  records, never from exported JSON, synthetic counters or R1 results. Preserve
  prior committed payloads, random streams, report versions and original BEGINs.
- Adopt an explicit safety disposition for an opened but uncommitted attempt.
  Until it is scientifically justified, refuse this case (including SIGKILL at
  the original BEGIN) without retry or cleanup. A candidate alone is not proof
  of a committed task. No gap is filled by guessing.
- Publish a uniquely numbered, source-bound and predecessor-linked
  recovery-intent and recovery-commit sequence with the same exclusive owner,
  fsync/rename confirmation and retained failed/prepublication evidence.
- Reexecute ONLY demonstrably unstarted tasks after verified original prefixes,
  using the original assigned streams. Never reconsume a committed stream, renew
  an accepted task under a different identity or rewrite immutable reports.
- Compare independently recovered report byte digests and the scientific values
  against a fresh uninterrupted reference on identical source and logical
  occurrence. Inject real SIGKILL, dropped acknowledgements, partial rename,
  corruption, foreign source, concurrent writer, moved root and malformed JSON.
- Qualify with exact source fingerprints, focused native tests, Linux Actions
  logs and preserved artifacts. Ordinary `simlang run FILE` remains NO-GO
  until the full writable constructor and integrated scientific acceptance.

## Adoption gate

R2A can be adopted ONLY as a safety-policy primitive if its exact candidate CI
passes. It does not satisfy R2 and cannot advance M1 scientific acceptance.
