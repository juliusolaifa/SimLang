# Integrated package architecture
S0E.1 | Adopted design | v1.0.0

## Purpose and authority
SimLang is a scientific language, not an R simulation grammar. Books I–III govern mathematical meaning, native syntax and interpreter responsibilities. The R package is the initial reference implementation; future Rust execution and specialized C++ numerical kernels are separate development obligations. Neither backend is required for S0F. Preserve the 23 frozen Phase 4 milestones within their registered scopes. The initial integrated development package is `SimLang` version `0.0.0.9000`, not a public release.

## Organization
One package, four conceptual layers and twelve logical components: scientific core C01 frontend, C02 semantic contracts, C03 scientific elaboration, C04 realization/admission; runtime R01 randomization, R02 execution, R03 persistence; library L01 mathematics, L02 probability/statistics, L03 evaluation; interfaces U01 access and U02 reporting. Use the S0C component register as the detailed ownership authority. Logical ownership does not require physical splitting.

```
SimLang/
  DESCRIPTION NAMESPACE README.md NEWS.md .Rbuildignore .gitignore
  R/ man/ vignettes/
  inst/{unicode,schemas,provenance,examples}/
  tests/testthat.R tests/testthat/
  dev/{architecture,conformance,migration,qualification,tools}/
  .github/workflows/
```
This is a target layout, not a requirement for empty directories or premature workflows. Exclude dev/ from ordinary installed runtime. Preserve books and archives outside the package. Do not add src/ before native development is justified.

## Metadata and dependencies
UTF-8; package name availability checked before public release. Record specification revision, implementation version, backend revision, qualification profile independently. License, authorship, minimum R version and exact dependencies remain explicit pre-freeze decisions. Essential runtime dependencies belong in Imports, optional test/adapter dependencies in Suggests, development tooling outside ordinary runtime. Do not infer dependencies from unrelated historical tools. Use a new private repository; do not publish without approval.

## Baseline contract
PK01–PK10 govern metadata, namespace, traceability, corrected parser, resources, independence from nested loaders, installation, inherited workflow, regression and reproducible rollback. Package installation is not general scientific qualification. No new mathematical or statistical features in S0F.
