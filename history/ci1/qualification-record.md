# CI.1 — Scoped integration record (2026-12-28)

Qualified scientific candidate: SimLang 0.0.0.9015.1
Qualified candidate Git commit: c77d62e58c4d34621bd7a41a19d2c6b2e2d3d9a3
Qualified package manifest SHA-256: dfca78b674ac7fa142d50b5785605b7c6cf126ca19378cfc68a593206db3af71
Parent W1E4 baseline: 861e11858688be11c20de49992a75f27f016349c

Disposition: scoped GO for integrating the exact qualified package tree. W1F remains unimplemented.

## Evidence

| Run | Head | Outcome |
| --- | --- | --- |
| 52289675280 | 1c17a927c99c2150f7215ea8281cd8b5b2f8456b | Cancelled, approximately 15-minute job cap; build/install succeeded |
| 52293331631 | a2d18f69587717ee955192dd6400141b3b793f2e | Bounded diagnostic PASS only |
| 52296104768 | c77d62e58c4d34621bd7a41a19d2c6b2e2d3d9a3 | Native PASS: 17 optimization assertions and unchanged 134 W1E4 assertions |

Run links: https://github.com/juliusolaifa/SimLang/actions/runs/52289675280
https://github.com/juliusolaifa/SimLang/actions/runs/52293331631
https://github.com/juliusolaifa/SimLang/actions/runs/52296104768

The adjacent text logs preserve connector-retrieved native-step log excerpts (from invocation through job cleanup, omitting lines containing credential/secret-related terms). They are not original artifact ZIPs. Original run #3 artifact: 18050977506, SHA256 acf27b6fdc67201fc08bcea49384648316c7e7b8f7bd128d9df360a297879210; expires 2027-01-11. Full original CI logs may also expire.

## Timing, same runner, seconds

| n | Original | Standalone candidate | Shared local context |
|---|---:|---:|---:|
|20|18.146|7.266|3.595|
|50|19.341|7.754|4.092|
|100|20.977|8.621|4.858|
|Sum|58.464|23.641|12.545|

Strict equality of tested receipts, roster, external mutation rejection, method failure isolation and host RNG preservation. 17 new assertions and 134 repeated W1E4 assertions. No MCSE or full-study execution. No cross-platform or general performance claim. Shared-context times exclude initial contract construction. Frozen original comparison code retained under qualification/ci1-reference.

Routine workflow: feature branch pushes and manual dispatch (including main); avoid a redundant automatic main replay for already-qualified package trees. Linux/R 4.5.2, 15-minute job cap, 13-minute native-step cap, dependency version logged, 14-day artifact retention. The historical benchmark is retained via --profile-only and need not run every increment. The integrated routine workflow configuration itself has not yet executed; the next scientific branch will exercise it. Package tree and original W1E4 native script are unchanged from the qualified candidate. This record, not a new public release, documents the integration.
