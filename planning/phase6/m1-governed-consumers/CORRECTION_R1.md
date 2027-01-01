# R1: continuous custody of immutable records

The first published dev.7 candidate
`765fbc8f28f6ada36eceead21571282d21bb1e2f` failed the required Linux gate in
[run 53217618144](https://github.com/juliusolaifa/SimLang/actions/runs/53217618144),
attempt 1, job `164800565925`. The failing native test was
`consumers::tests::hardlink_symlink_mode_and_inode_replacement_are_not_current_custody`:
`resolve_consumer` did not reject a record substitution. Seven CLI tests and
125 engine tests passed; one engine test failed. The remaining coordinator
suites were not executed, so that candidate is unqualified.

The original [artifact 18432363011](https://github.com/juliusolaifa/SimLang/actions/runs/53217618144/artifacts/18432363011),
SHA-256 `805dbb83d2cf3832abc508d7064f5309ce89d45884a3e1b621e642d652a44cd4`,
and all 23 evidence payloads were verified and preserved with the actual job
log. Earlier local passes do not supersede this failed Linux evidence.

## Diagnosis and bounded correction

The consumer record retained expected bytes and device/inode/length metadata,
but closed the original file descriptor after creation. Unlinking and recreating
an identical file can recycle an inode. Matching metadata and bytes therefore
did not establish continuous record identity. The original failure log does not
record per-mutation inode numbers; the defective lifetime rule is established
by source inspection and independent review.

The same lifetime pattern exists in occurrence registration/BEGIN records and
generator commitment payload/cut records, which form the consumer's upstream
custody chain. ROOT and OWNER already hold separate live descriptors. The
correction retains a descriptor for each immutable record for its entire live
owner lifetime, checks its link count, mode and original metadata against the
current pathname, and retains that descriptor across a qualified pending-to-final
rename. This restores the existing exact-current-custody requirement.

The correction changes neither numerical algorithms nor wire schemas. It keeps
real unlink/recreate, link, mode and corruption controls and adds applicable
continuous-handle checks. A test fixture that merely forces a different inode
would not establish the required guarantee and is not the correction.

Retained descriptors are bounded by the already bounded record/task inventory.
Their allocation can still fail as an operational resource error; this component
does not promise full-study resource admission or hostile-concurrent-writer
protection. Prior source, record and history limits remain in force.

The corrected source must pass the complete native and exact-commit Linux
qualification, artifact reconciliation and independent final reviews. The
failed candidate remains in branch history; main remains at the adopted PR #12
boundary. This correction opens no scientific campaign or later milestone.
