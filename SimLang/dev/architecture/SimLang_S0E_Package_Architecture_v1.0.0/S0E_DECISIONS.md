# S0E adopted decision ledger
Version 1.0.0 | 2026-12-27
Consolidated normative wording, not a verbatim transcript. E-D01–E-D28 are reconstructed from the available prior decision summaries; confirm original numbering and wording before relying on exact historical correspondence. E-D46–E-D67 incorporate the subsequently adopted native-language priority refinement. All entries are adopted design requirements, not implementation results.

## S0E.1 — Package identity and organization
| Decision | Adopted requirement |
|---|---|
| E-D01 | Use SimLang as initial package and separate private software repository name; verify availability before public release. |
| E-D02 | Keep the three book repositories separate and unchanged. |
| E-D03 | Use one integrated R package with twelve logical components. |
| E-D04 | Use initial development version 0.0.0.9000. |
| E-D05 | Distinguish specification, implementation, backend and qualification versions. |
| E-D06 | Use conventional R package source structure and explicit installed resources. |
| E-D07 | Keep development architecture, conformance, migration and qualification evidence outside installed runtime; exclude dev/ from normal builds. |
| E-D08 | Resolve license and authorship explicitly before baseline freeze. |
| E-D09 | Derive dependencies from source; essential Imports, optional Suggests, development tooling separately. |
| E-D10 | Do not add native src/ infrastructure prematurely. |
| E-D11 | Preserve inherited code and distinguish installed resources from historical archives. |
| E-D12 | Adopt PK01–PK10 package acceptance gates. |

## S0E.2 — Internal components and namespaces
| Decision | Adopted requirement |
|---|---|
| E-D13 | Consolidate 32 active source files into 31 inherited implementation files before package infrastructure. |
| E-D14 | Preserve the twelve logical component ownership map. |
| E-D15 | Allow mixed-responsibility files without premature splitting or duplication. |
| E-D16 | Preserve inherited names; use descriptive sl_ names for new internal functions. |
| E-D17 | Distinguish public, developer and internal interfaces. |
| E-D18 | Use explicit exports, not exportPattern. |
| E-D19 | Retain the 147 directed static dependency pairs as a planning baseline. |
| E-D20 | Preserve legitimate recursive evaluator dependency cycles. |
| E-D21 | Consolidate original and corrected parser definitions while preserving historical sources and qualifying equivalence. |
| E-D22 | Separate registry ownership and lifecycle responsibilities. |
| E-D23 | Keep study-specific mutable state outside ambient package-global state. |
| E-D24 | Preserve legitimate closure-local mutation. |
| E-D25 | Justify scientific behavior changes separately from integration changes. |
| E-D26 | Resolve initialization and dependency relationships without uncontrolled global sourcing. |
| E-D27 | Maintain source traceability and applicable inherited regression evidence. |
| E-D28 | Adopt NG01–NG10 namespace acceptance gates. |

## S0E.3 — Initialization and resources
| Decision | Adopted requirement |
|---|---|
| E-D29 | Replace the sixteen historical loaders with ordinary R package namespace loading. |
| E-D30 | Preserve historical loaders in the immutable research archive. |
| E-D31 | Establish explicit source collation for initialization-time dependencies. |
| E-D32 | Preserve all fourteen active function aliases and qualify their effective targets. |
| E-D33 | Keep package initialization minimal and independent of scientific study construction. |
| E-D34 | Do not require .onAttach() for scientific functionality. |
| E-D35 | Preserve the four Unicode 15.1.0 resource files byte-for-byte. |
| E-D36 | Resolve Unicode resources through installed-package resource discovery. |
| E-D37 | Prefer lazy profile construction with controlled caching where justified. |
| E-D38 | Preserve the existing operation catalog and canonical registry constructors. |
| E-D39 | Distinguish historical source, integrated source, archive and execution provenance. |
| E-D40 | Replace ambient manifest discovery with explicit package-owned provenance resources. |
| E-D41 | Distinguish recorded producing software from currently installed software during evidence verification. |
| E-D42 | Eliminate hidden working-directory dependencies while preserving explicit user paths. |
| E-D43 | Require capability-specific resource failure handling without silent substitution or network recovery. |
| E-D44 | Preserve host RNG state and independent scientific study lifecycles. |
| E-D45 | Adopt IG01–IG14 as initialization and resource acceptance gates. |

## S0E.4 — Public programming interfaces
| Decision | Adopted requirement |
|---|---|
| E-D46 | Preserve native SimLang source as the scientific language authority. |
| E-D47 | Adopt .simlang as the proposed native source extension. |
| E-D48 | Provide native and developer access; R-native declaration construction is deferred optional interoperability. |
| E-D49 | Require all access modes to share scientific contracts and IR. |
| E-D50 | If optional R declarations are developed, prefer named-component construction with reusable declarations; defer now. |
| E-D51 | Do not adopt ggplot2-style additive grammar. |
| E-D52 | Preserve the seven scientific responsibilities in any future R declaration interface. |
| E-D53 | Require controlled expression capture and scientific name resolution if such an interface is developed. |
| E-D54 | Separate source ingestion, parsing, elaboration, validation and execution. |
| E-D55 | Establish scientific study and execution objects with distinct lifecycles. |
| E-D56 | Keep physical execution configuration separate from scientific declarations. |
| E-D57 | Distinguish preview, qualification and production scopes. |
| E-D58 | Preserve scientific results as evidence-bearing objects rather than tables alone. |
| E-D59 | Provide familiar R inspection methods and scientific accessors where appropriate. |
| E-D60 | Distinguish checkpointing, resume and scientific extension. |
| E-D61 | Establish public capability discovery and structured diagnostics. |
| E-D62 | Establish controlled, versioned external method contracts. |
| E-D63 | Do not claim secure isolation of arbitrary external R callbacks. |
| E-D64 | Use prefixed software lifecycle functions; scientific constructor naming applies only to optional future interoperability. |
| E-D65 | Defer exact API signatures and exports until source compatibility is established. |
| E-D66 | Keep the S0F integration API minimal and defer general scientific interface expansion. |
| E-D67 | Adopt AG01–AG12 as scoped public API acceptance gates. |

## S0E.5 — Scientific persistence and interchange
| Decision | Adopted requirement |
|---|---|
| E-D68 | Distinguish internal representation, persistent storage and canonical interchange. |
| E-D69 | Preserve separate study, revision, scenario, replication, operation, attempt and snapshot identities. |
| E-D70 | Keep physical execution configuration separate from scientific revision identity. |
| E-D71 | Preserve original native source, specification revision and resolved scientific meaning. |
| E-D72 | Retain applicable validation evidence and avoid unnecessary intermediate-object storage. |
| E-D73 | Preserve logical RNG allocations independently of physical scheduling. |
| E-D74 | Require qualified reconstruction before substituting regenerated data for retained artifacts. |
| E-D75 | Distinguish scientific rosters, tasks, attempts, outcomes and commitments. |
| E-D76 | Distinguish execution ledgers, checkpoints and snapshots. |
| E-D77 | Preserve structured scientific outcomes and admission evidence. |
| E-D78 | Retain unavailable, failed and disputed evidence where scientifically relevant. |
| E-D79 | Support compact contributions and applicable mergeable joint moments. |
| E-D80 | Preserve scientific pairing and population identities during aggregation. |
| E-D81 | Adopt RET1–RET4 as initial evidence-retention profiles. |
| E-D82 | Prefer compact scientific replay evidence with justified extended retention. |
| E-D83 | Distinguish scientific reproducibility from historical byte-level artifact recovery. |
| E-D84 | Establish scientific interchange schemas before committing to serialization technology. |
| E-D85 | Preserve mathematical types, numeric representation and scientific dispositions in interchange. |
| E-D86 | Establish evidence-specific cross-revision compatibility and selective reuse. |
| E-D87 | Permit verified immutable content sharing without erasing scientific identities. |
| E-D88 | Distinguish content integrity, authenticity and scientific correctness. |
| E-D89 | Require explicit corruption, duplication, conflict and recovery dispositions. |
| E-D90 | Preserve the existing trusted-local RDS profile during S0F. |
| E-D91 | Defer general portable interchange and scalable storage engines to their appropriate development phases. |
| E-D92 | Adopt PG01–PG16 as scoped persistence acceptance gates. |

## S0E.6 — Testing and qualification
| Decision | Adopted requirement |
|---|---|
| E-D93 | Preserve the multidimensional AC7 qualification framework. |
| E-D94 | Retain scoped Q0–Q5 capability qualification. |
| E-D95 | Distinguish mathematical proof, numerical evidence, statistical experiments and regression tests. |
| E-D96 | Establish operation-specific numerical reference and acceptance contracts. |
| E-D97 | Preserve predetermined criteria and document justified revisions. |
| E-D98 | Include boundary, adversarial and unavailable-result tests. |
| E-D99 | Establish specification-driven lexical, syntactic and semantic conformance tests. |
| E-D100 | Include applicable metamorphic language and mathematical tests. |
| E-D101 | Establish permanent scientific identity, authorization and admission mutation controls. |
| E-D102 | Qualify primitive RNG, allocation, sampling, replay and execution invariance separately. |
| E-D103 | Prohibit unregistered selective stochastic reruns as a qualification strategy. |
| E-D104 | Distinguish statistical contribution correctness, performance and uncertainty applicability. |
| E-D105 | Establish scientific persistence and recovery controls. |
| E-D106 | Use the thirteen native representative programs as the long-term integration suite. |
| E-D107 | Preserve the distinction between contract fixtures, integrated fixtures and scientific production. |
| E-D108 | Use dependency-aware regression selection. |
| E-D109 | Permit evidence inheritance only under justified compatibility conditions. |
| E-D110 | Adopt the four testing tiers. |
| E-D111 | Use testthat for routine R regression and separate runners for broader scientific qualification. |
| E-D112 | Establish one authoritative qualification entry point with registered profiles. |
| E-D113 | Preserve structured, integrity-verifiable qualification evidence. |
| E-D114 | Adopt the six qualification dispositions. |
| E-D115 | Adopt BQ01–BQ12 as the initial S0F baseline qualification groups. |
| E-D116 | Limit S0F to the inherited scientific profile and necessary integration qualification. |
| E-D117 | Adopt TG01–TG16 as testing and qualification architecture gates. |

## S0E.7 — Integration and migration
| Decision | Adopted requirement |
|---|---|
| E-D118 | Use the frozen Phase 4 snapshot as the authoritative integration source. |
| E-D119 | Perform all integration in a separate development workspace. |
| E-D120 | Preserve the three adopted book repositories unchanged. |
| E-D121 | Establish a separate private software repository. |
| E-D122 | Maintain complete inherited source lineage and fingerprint records. |
| E-D123 | Adopt M0–M5 source change classifications. |
| E-D124 | Require separate justification for mathematical or scientific behavior modifications. |
| E-D125 | Preserve the effective corrected parser during consolidation. |
| E-D126 | Preserve inherited implementation files wherever integration permits. |
| E-D127 | Implement namespace and resource relocation through controlled package-specific changes. |
| E-D128 | Establish valid package metadata and minimal native-language access interfaces. |
| E-D129 | Resolve license, authorship and applicable dependency requirements explicitly. |
| E-D130 | Adopt S0F-A–S0F-F as the six implementation milestones. |
| E-D131 | Reuse existing qualification evidence and runners where applicability is established. |
| E-D132 | Require explicit change-impact analysis, failure preservation and rollback. |
| E-D133 | Adopt MG01–MG10 as final migration acceptance gates. |
| E-D134 | Freeze the integrated baseline only after applicable qualification passes. |
| E-D135 | Defer new scientific capabilities until the integrated baseline is established. |
| E-D136 | Preserve native SimLang syntax as the primary scientific language throughout integration. |
