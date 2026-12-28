# Initialization and installed resources
S0E.3 | Adopted design

Replace sixteen historical loaders (15 loader-to-loader and 32 implementation edges) with ordinary namespace construction. Retain historical loaders in frozen evidence. Use explicit DESCRIPTION Collate to satisfy top-level aliases; ordinary function bodies can refer to later definitions. Do not wrap aliases merely to avoid order dependencies. Aliases evaluated during lazy-load database construction cannot be repaired merely by .onLoad. Avoid assignments to locked namespace bindings. Prefer ordinary namespace construction, minimal .onLoad only if necessary, no .onAttach dependency. No simulation, network, global option or working-directory changes, store creation or RNG consumption at package load.

## Active alias inventory
| Source | Alias | Target |
|---|---|---|
| admission.R | sl_6a_need | sl_5a_need |
| arrays.R | sl_c4_fail | sl_a4_fail |
| arrays.R | sl_c4_req | sl_a4_require |
| declaration.R | sl_5d_need | sl_5a_need |
| integrated.R | sl_e4_fail | sl_a4_fail |
| integrated.R | sl_e4_req | sl_a4_require |
| orchestration.R | sl_6d_need | sl_6a_need |
| performance.R | sl_6b_need | sl_6a_need |
| report.R | sl_6e_need | sl_6a_need |
| sampling.R | sl_5c_need | sl_5a_need |
| serial.R | sl_5e_need | sl_5a_need |
| statistical.R | sl_d4_fail | sl_a4_fail |
| statistical.R | sl_d4_req | sl_a4_require |
| uncertainty.R | sl_6c_need | sl_6a_need |

## Unicode 15.1.0 resources
Keep the exact four source files under inst/unicode/ and add an explicit manifest. The following bytes and digests were independently read from the effective frozen I6E archive during document assembly.

| File | Bytes | SHA-256 |
|---|---:|---|
| properties.tsv | 47590 | `b3b43634dde9a25eabe11761d823cbe5ed4c032e2473f8e205a903cea47738a8` |
| compose.tsv | 12438 | `7d885aad2ee9fc9dfe199de563204700e17cb6928c037a3aacdf3c25d97f1495` |
| nfd.tsv | 260508 | `39e836fae7a7938c9d754aadd2aed405003be62c440f4cb3c4bd969f8be94c74` |
| nfkd.tsv | 309280 | `ab3cf45db92fa422a46240004816fd4be1985728188ccf51f88c40e2f59e1032` |

Resolve installed resources via the package library path or system.file(..., package="SimLang", mustWork=TRUE) when applicable. Avoid installed-resource lookups at build time before resources exist. Prefer lazy validated profile construction; optional private caching requires equivalence and isolation tests. Do not substitute host Unicode or a newer profile. Missing/corrupt resource claims fail closed at the affected capability boundary. Preserve the 52 expression-signature catalog and constructors sl_c_catalog and sl_c_registry.

## Provenance and paths
Distinguish historical source manifest, integrated source manifest, built archive digest and execution environment record. Source manifests do not authenticate an installed lazy-load database. Do not include a manifest in its own hash coverage or require a ZIP to contain its own digest. Proposed installed provenance files: inherited-source.tsv, integrated-source.sha256, specification-revisions.tsv, software-build.tsv, qualification-scope.tsv. Exact schemas remain to be resolved. Replace report.R nested Unicode path and ambient SHA256SUMS discovery with explicit resource resolution. Preserve trusted-local historical verification as a distinct profile; current installed software is not automatically the recorded producer. Keep explicit user paths relative if desired, without internal cwd dependencies.

## Qualification
IG01–IG14: clean process, unrelated cwd, installed-only environment, paths containing spaces/Unicode where supported, read-only installed location with writable output, missing and altered resource controls, no network dependency, RNG absent remains absent and existing .Random.seed preserved, study isolation, inherited workflow. No installed behavior has been tested during document generation.
