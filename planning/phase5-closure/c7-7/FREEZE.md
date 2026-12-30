# C7.7 — scoped Phase 5 baseline freeze

User approval: 2026-12-30, "okay Go for freezing", in the immediately preceding discussion of a scoped freeze followed by ChatGPT/Codex collaboration on residual scientific limitations before Phase 6. This approval is for the stable baseline, not closure of open obligations.

- Frozen R reference interpreter: 0.0.0.9196.
- Exact final package qualification commit: bf0602f5539ab35ed1cbd0ce18a90a35ad31f45b.
- Exact 13 scientific regression commit: c0e054376b8f339d8877a9e160db4516f92bd51c.
- All 256 package blobs identical across R2 and R3; 168 registered source hashes and 129 R files. R3 changed only qualification fixture, workflow route and failure record.
- Integrated source manifest SHA256: 95f66a430d71ab7922c9e737c00dba51d90494cba680c6b1286ab8cdb59cb353.
- Final native build archive SHA256 (as logged): e0209087a855655cbda8e8d0ec79c8945268c21befac1799bebfaa5b8350b97f. Archive and logs are in artifact 18276192194, run 52836443307. Artifact retention is controlled by GitHub; preserve downloaded evidence independently for long-term custody.
- 14/14 final scoped suites, 1670 assertions (61 package + 1609 scientific/public regressions); actual native logs inspected. R CMD check Status OK, no errors/warnings/notes, manual omitted and remote CRAN incoming checks disabled. No independent fresh local native run or bitwise reproducible build claim.
- R2 package fixture failed on saved RNG variable collision; R3 corrected only fixture and passed. R2 notification job 163565162140 reports failure; log retrieval returned BlobNotFound. Scientific results verified directly, notification not claimed qualified. Original failures retained. No failed scientific suite counted as PASS.
- Rollback previous main: b96d09e9a8c69b5d26b78ba0e0dc429894c4e944. Qualified source checkpoint: bf0602f5539ab35ed1cbd0ce18a90a35ad31f45b. Freeze record adds documentation and a static custody workflow only, not production changes.
- Stable baseline branch: freeze/phase5-v0.0.0.9196. The commit SHA, rather than a mutable branch name, is the immutable identity. No tag or branch protection asserted.

## Scope and continuation

Adopted Book I and Book II, twelve-component architecture, and registered scientific contracts remain unchanged. All fifteen open obligations in RETAINED_OBLIGATIONS.tsv stay open; this decision does not move them to Phase 6, promote fixtures to general admission, or erase other descriptor-only, preview-only, conditional or registered-profile restrictions in E10C. The eight already authorized backend boundaries remain as originally registered. No general public execution, portable interchange, public release, Phase6 entry, native Rust/C++ rewrite or new simulation campaign is authorized by this freeze.

Next: read-only Codex repository-wide audit against adopted specifications and retained scope, identify common causes and a targeted extension plan for approval; implement and qualify approved scientific changes separately in R. Preserve this baseline and avoid unnecessary replay. No scope expansion by implication.
