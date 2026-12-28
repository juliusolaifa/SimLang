# Scientific persistence and interchange
S0E.5 | Adopted design

## Identity and representation
Separate internal R/Rust/C++ representations, persistent evidence and portable scientific interchange. Preserve study lineage, revision, scenario, replication, operation, attempt and snapshot identities. Physical worker count, checkpoint frequency and path do not change scientific identity; changes to target, generating law, procedure or replication policy may require new revision. Retain original native source bytes/fingerprint, specification revision, resolved IR, applicable validation evidence. AST can be reconstructed when qualified; temporary elaboration objects ordinarily discarded. Scientific equivalence is not source-byte identity.

## Randomization and execution
Preserve canonical logical RNG addresses, backend/version, initial or reconstructible state, consumption and terminal receipts. Retain unit/operation/invocation relationships independently of scheduling. No ad hoc seed arithmetic. Dataset regeneration substitutes for saved data only with qualified reconstruction for the producing profile; logical allocation invariance is not cross-backend bitwise equivalence. Separate roster, tasks, attempts, outcomes, commitment, conflicts, checkpoints and snapshots. Retry does not create a new replication. Preserve raw outcomes, structured failures and refusals, producer ports, target relations, admission and computational provenance. Failed outcomes may contribute to declared failure metrics, not automatically to estimation metrics.

## Aggregation and retention
For disjoint compatible cohorts A and B with counts nA,nB, mean vectors mA,mB and centered scatters MA,MB, define delta=mB-mA and n=nA+nB. For positive group counts the merged mean is mA+(nB/n)delta; scatter is MA+MB+(nA*nB/n)delta delta^T. Empty groups require explicit handling. Formula alone does not prove disjointness, cohort compatibility or statistical applicability. Preserve contribution identities, denominators, joint pairing and uncertainty evidence. Aggregate summaries alone may not support later reaggregation or new metrics.

| Profile | Retain |
|---|---|
| RET1 | Scientific definition, source, IR, protocol, identity |
| RET2 | Scientific results, outcomes, admission, references, contributions, evaluation |
| RET3 | Replay allocations, receipts, retained or qualified reconstructible operands |
| RET4 | Selected datasets, fitted objects, numerical intermediates when justified |

Default objective RET1–RET3 plus necessary RET4. No automatic discarding of unique evidence; no indiscriminate bulky checkpoints. Scientific reproducibility differs from exact historical byte recovery. Verified immutable content sharing is permitted without collapsing distinct scientific references.

## Interchange and reuse
Scientific schema before technology. Preserve schema version, Unicode rules, canonical identity, exact/approximate/bounded numeric distinctions, shapes/order, mathematical carriers, unavailable dispositions, provenance, unknown-field/version policy. JSON, CSV/TSV, RDS, Arrow, Parquet and CBOR are candidates with distinct roles, not selected permanent formats. Reuse requires evidence-specific compatibility: unchanged data may support changed methods, compatible admitted outputs may support new metrics, changed generating law generally requires new affected generation. Never merge incompatible revisions by matching names or values.

## Integrity and recovery
Content fingerprints check bytes against expected identity; authenticity and mathematical correctness separate. Duplicate identical commitments reconcile without double counting; conflicting outcomes remain disputed and withheld; corrupted evidence refused; missing unique evidence unavailable; missing reconstructible evidence only recovered under qualified contract. Trusted-local RDS remains initial scope; no claims of crash atomicity, secure untrusted deserialization, concurrency or distributed recovery. Transactional/scalable backend later.

Logical store collections: study (source, revision, IR, validation); randomization (allocations, receipts); execution (roster, tasks, attempts, commitments, checkpoints); science (references, outcomes, admission, contributions, performance, uncertainty); artifacts; provenance; reports; integrity. These are logical responsibilities, not mandated physical files. PG01–PG16 apply by scope.
