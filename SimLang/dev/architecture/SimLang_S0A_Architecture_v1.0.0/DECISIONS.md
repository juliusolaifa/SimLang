# SimLang architectural decision register

Edition 1.0.0 | 2026-12-27 | S0A adopted design baseline

This register consolidates author-approved decisions. It does not authorize new implementation changes. A1–A10 and AC1–AC7 in ARCHITECTURE.md govern interpretation. The following identifiers are editorial tracking labels, not additional normative invariants.

| ID | Decision | Rationale / authority |
|---|---|---|
| AD01 | Retain original eight-phase roadmap | Scientific development precedes scalable execution; recent engineering objectives are subordinate milestones. |
| AD02 | Four functional layers | Separate meaning, realization coordination, scientific library functionality and access (AC1–AC4). |
| AD03 | Three cross-cutting contracts | Dependencies, extensions and qualification govern all layers (AC5–AC7). |
| AD04 | Preserve independent language semantics | R is an initial host/reference, not the language definition (AC1, AC4, AC6). |
| AD05 | Preserve logical identities and RNG relationships | Physical assignment, retries and resource interruptions must not redefine experiments (AC2). |
| AD06 | Eight conceptual library modules | Consolidate mathematical and statistical functionality under explicit contracts (AC3). |
| AD07 | Reuse performance and uncertainty architecture | Contribution–aggregation–transformation and joint moments underpin expansion (AC3). |
| AD08 | Separate scientific and operational completeness | Do not redefine populations or denominators after failures (AC2–AC4). |
| AD09 | Contract-based communication and composition | Control concrete dependencies, shared state, identity and registration (AC5). |
| AD10 | Logical separation does not require physical separation | Avoid premature package splitting and unnecessary copying (AC5). |
| AD11 | Controlled external extensions | Scientific contracts and declared authorization do not imply technical sandboxing (AC6). |
| AD12 | R reference, Rust native engine, C++ specialized kernels | Qualify backend substitution rather than migrate unnecessarily (AC6). |
| AD13 | Scoped E0–E5 and Q0–Q5 frameworks | Registration, implementation, verification and release are distinct; no automatic crosswalk (AC6–AC7). |
| AD14 | Continuous independent qualification | Use predeclared criteria and impact-based evidence inheritance (AC7). |
| AD15 | Preserve frozen Phase 4 | Historical scoped qualification is evidence, not comprehensive implementation conformance. |
| AD16 | S0 before scientific expansion | Inventory and reconcile architecture before restructuring or implementing new functionality. |
| AD17 | Shared development with author acceptance | ChatGPT and Codex share scientific/engineering work; evidence production, independent review and author approval remain distinct (AC7). |

## Open decisions (not adopted implementation choices)

- S0C: exact component ownership, dependency direction at source level, reuse/wrap/separate/extend/refactor classification.
- S0D: detailed specification-to-implementation coverage and qualification status.
- S0E: package/repository layout, namespace and composition, public API, native source extension, serialization and technology choices.
- S0F: baseline integration acceptance plan and evidence inheritance.
- No source movement, package splitting, broader native qualification, public release or new library capability is authorized by this register alone.
