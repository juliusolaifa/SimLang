# Source preservation, modification and rollback
Adopted S0E.7 classifications (M0–M5):

| Class | Meaning |
|---|---|
| M0 | Byte-identical preservation |
| M1 | Relocation without content change |
| M2 | Package integration modification |
| M3 | Effective parser consolidation |
| M4 | New package infrastructure |
| M5 | Mathematical/scientific behavior modification |

M0 and M1 can overlap: record location and byte identity independently. M5 outside ordinary S0F authorization; require demonstrated defect, explicit justification and separate approval. Preserve original and corrected parser in historical archive. Keep all unrelated scientific source unchanged wherever integration permits. Every change requires original/new fingerprints, patch, rationale, affected contracts/dependencies, tests and disposition. Preserve failures rather than overwrite evidence. Roll back to a verified prior candidate or frozen Phase 4 source if necessary; diagnose cause first. Do not expand functionality while baseline is unresolved. Report incomplete and deferred qualification honestly.
