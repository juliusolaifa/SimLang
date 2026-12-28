# Dependency policy — S0C v1.0.0

Adopted 2026-12-27. Governing authority: AC1–AC7 and C-D01–C-D26. Logical components are not separate packages. Ownership is by responsibility; mixed file assignments are intentional. Component IDs in the registers are editorial mappings of the adopted ownership, not independently verified function-level partitions.

## Permitted boundaries

| Component | Permitted dependency responsibility |
|---|---|
| C01 | Lexical, syntactic and source contracts |
| C02 | Parsed representation, mathematical types and operation descriptors |
| C03 | Semantic system, identities and authorization |
| C04 | Authorized operands, registered realizations and scientific evidence |
| R01 | Logical stochastic identities and RNG contracts |
| R02 | Scientific IR, authorized realization and runtime resources |
| R03 | Scientific identities, execution records and integrity |
| L01 | Mathematical types and operation contracts |
| L02 | Mathematical operations, laws and authorized stochastic resources |
| L03 | Admitted operands, evaluation populations and mathematics |
| U01 | Documented public contracts |
| U02 | Validated results and execution evidence |

Preserve legitimate cross-component calls. Core governs authorization and admission; library supplies operation-specific semantics and statistical constructions; runtime owns stochastic and execution state; interfaces present verified results. Composition and registration are integration responsibilities, not a fifth layer. Do not infer authorization from a call edge. Preserve separate state models and closure-local mutation. Avoid ambient global sourcing, working-directory resource discovery and uncontrolled binding replacement. Do not break the three-file recursive evaluator group (integrated.R, array_composition.R, statistical_composition.R) merely for an acyclic file graph.

## Evidence and counting convention

S0B archive SHA256: `7eb7c5e716ea723ec1329ba1c1f8936fa898359376f0e2d5899fb32e82bddcfd`.
Frozen Phase 4 archive SHA256: `554e66d7b1727d7ef2c0d32fe5ba3c7275733561b183bdaf43919eb4d3803428`.
All 20 S0B manifest entries and 32 active implementation fingerprints checked in this packaging turn. The dependency register selects current runtime-source origins and distinct current runtime-source targets, excluding self edges and the three parser override records. It retains 794 occurrences on 147 directed file pairs: 738 calls, 26 function references, 16 global references, 14 alias targets. Including overrides would yield 797 occurrences on 148 pairs; overrides are separately governed by C-D15. There are 4,581 static records originating in active files. The inventory is not a complete runtime call graph; inferred targets are not observed calls. Full AST extraction and native testing were not repeated. Treatment labels are conservative editorial applications of adopted decisions, not individual new author approvals or proven interface conformance.

## Priority policy

P0: corrected parser, historical loader removal, alias initialization, Unicode resource discovery and report manifest discovery. P1: mathematical realization/library, sampling/runtime, admission/reference, report/persistence boundaries; clarify as relevant workstreams progress. P2: broader dynamic target resolution and portable interchange. Preserve numerical and scientific algorithms unless a separate approved change is required.

## Treatment codes

R reuse; W wrap; S separate responsibilities (not necessarily files); E extend in approved future scope; P preserve historical or compatibility behavior; F refactor only with demonstrated need. No source moves or changes authorized by this document alone.
