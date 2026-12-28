# SimLang Software Architecture Specification

**Edition:** 1.0.0 — S0A adopted design baseline  
**Date:** 2026-12-27  
**Authorial approval:** AC1–AC7 and A1–A10 adopted in the architecture review.  
**Implementation status:** S0B inventory accepted; S0C–S0F open.

## Status, authority and editorial treatment

This engineering specification consolidates the adopted architecture into a repository-ready Markdown document. The seven adoption statements, 105 numbered invariants and ten original principles are retained verbatim. Numbered responsibility inventories are retained; explanatory discussion, interactive illustrations and examples are consolidated into prose, rather than reproducing the complete chat transcript. This is an editorial consolidation, not a newly approved language specification or an implementation qualification. Illustrative notation, API names and technology choices remain illustrative. No new normative decisions are intended; consult the original adopted discussion and the books where interpretation requires more detail. The author should review the consolidated wording before repository adoption.

Authority: [Book I, Mathematical Foundations](https://github.com/juliusolaifa/SimLang-Foundations), v0.4.1; [Book II, Language Specification](https://github.com/juliusolaifa/SimLang-Language), v0.5.0-rc8 plus approved editorial commit `01b2ce76db129d47c4cc937dc9a6f8f6e287c9a3` (historical tag unchanged); [Book III, Interpreter](https://github.com/juliusolaifa/SimLang-Interpreter), v1.0.0. The books govern mathematics, language and computational contracts; the frozen Phase 4 archive is historical executable evidence, not the definition of language limits. Repository commit information is operator-reported; no remote verification is performed for this deliverable.

## Architectural vision

One independent scientific programming language, not merely an R package. Four functional layers: core language; execution runtime; scientific standard library; user interfaces. AC5–AC7 govern their cooperation, extensibility and qualification. Shared contracts and composition are not a fifth functional layer. R is the reference implementation and initial host, Rust the intended native execution engine, and C++ the intended specialized numerical-kernel technology where justified. Logical boundaries do not imply separate packages, processes or repositories. No physical package layout is adopted yet.

## Governing principles A1–A10

| ID | Principle |
|---|---|
| A1 | Scientific semantics are independent of execution technology. |
| A2 | Scientific identities are independent of physical execution assignments. |
| A3 | Statistical functionality is exposed through explicit scientific contracts. |
| A4 | Unsupported functionality must be reported rather than silently approximated or substituted. |
| A5 | Numerical success does not automatically establish scientific validity. |
| A6 | External statistical methods must enter through controlled extension interfaces. |
| A7 | The R reference interpreter remains an executable reference for its qualified scope. |
| A8 | Native backends must satisfy the relevant language and computational contracts. |
| A9 | User interfaces must preserve scientific meaning. |
| A10 | New development must preserve previously qualified functionality. |

## AC1 — Core Language

**Adopted normative statement**

> The SimLang core language establishes the syntactic, semantic, mathematical and scientific meaning of programs. It owns scientific identities, typing, authorization, intermediate representations, validation, realization control and scientific admission. It coordinates registered operations through explicit contracts while remaining independent of particular statistical libraries, numerical algorithms, execution infrastructures and user interfaces.

### Purpose and subsystems (AC1.1–AC1.2)
The core establishes the meaning, structure and validity of a SimLang program independently of physical execution. It comprises lexical/syntactic, semantic, scientific, intermediate-representation, and realization/validation systems. Validation occurs at multiple stages, not necessarily a linear pipeline.

### Responsibilities (AC1.3)
| ID | Responsibility | Description |
|---|---|---|
| CL1 | Lexical analysis | Interpret source characters as language tokens |
| CL2 | Syntactic analysis | Construct valid abstract syntax |
| CL3 | Name and scope resolution | Resolve declared objects and permitted references |
| CL4 | Type system | Establish mathematical and scientific compatibility |
| CL5 | Operation resolution | Identify applicable registered operation contracts |
| CL6 | Scientific identities | Establish target, method, scenario and other scientific identities |
| CL7 | Scientific relationships | Establish relationships among declared scientific objects |
| CL8 | Information authorization | Determine permitted information access |
| CL9 | Intermediate representation | Represent elaborated scientific programs |
| CL10 | Dependency analysis | Determine scientific and computational dependencies |
| CL11 | Validation obligations | Identify satisfied, violated and unresolved conditions |
| CL12 | Realization control | Request implementation of authorized operations |
| CL13 | Outcome validation | Interpret and validate returned computational outcomes |
| CL14 | Scientific admission | Determine whether results may enter scientific evaluation |

### Meaning, contracts and scientific intelligence (AC1.4–AC1.7)
The core resolves operations and validates types, applicability and realized outcomes; the library supplies mathematical definitions and numerical requirements; registered implementations perform calculations. Backend conventions must not silently change mathematical meaning (e.g., the mean of an empty vector). The illustrative operation contract is $\mathcal C_o=(\iota_o,\mathcal T_o,\mathcal D_o,\mathcal S_o,\mathcal N_o,\mathcal A_o)$: identity, type contract, domain, semantics, numerical requirements and authorization. This is not a replacement for Book II signatures. A numerical type match is not scientific target compatibility: a variance estimate cannot be admitted as an estimate of the mean just because both are real-valued. Distinguish syntactic, semantic, numerical and scientific validity. Admission is not proof of unbiasedness, consistency or inferential validity.

### Exclusions and foundations (AC1.8–AC1.9)
Distribution, estimator and performance catalogs belong to the library; particular algorithms to registered implementations; RNG, scheduling, checkpoints and distributed execution to the runtime (law-specific sampling implementations cooperate with it); convenience APIs, report presentation and editors to user interfaces. The core governs these through contracts. Existing foundations: I1 lexer; I2 parser; I3A registry; I3B–C types and operations; I3D roles/authorization; I3E dependencies/validation; I3F IR; I4A–E realization; I6A admission. Mapping is preliminary pending S0C.

### Adopted invariants

| ID | Invariant |
|---|---|
| CI1 | Program meaning does not depend on the execution backend. |
| CI2 | Scientific identity is not erased by numerical type compatibility. |
| CI3 | Operation resolution must respect declared contracts. |
| CI4 | Information authorization must be preserved throughout realization. |
| CI5 | Unresolved validation obligations must not be silently treated as satisfied. |
| CI6 | Numerical realization does not automatically imply scientific admission. |
| CI7 | Unsupported functionality must be explicitly identified. |
| CI8 | Backend substitution must preserve the applicable semantic contract. |
| CI9 | Operational metadata must not silently alter scientific meaning. |
| CI10 | A library extension must not implicitly redefine existing language semantics. |

## AC2 — Execution Runtime

**Adopted normative statement**

> The SimLang execution runtime realizes scientifically authorized computations through logical task construction, randomization management, dependency execution, scheduling, dispatch, persistence, recovery and reconciliation. It preserves scientific identities and declared stochastic relationships independently of physical resource assignment. It distinguishes scientific replications from execution attempts, computational outcomes from scientific admission, and operational completion from scientific completeness. It must not silently modify the scientific meaning, statistical procedures, evaluation populations or stopping rules of a study.

### Purpose and subsystems (AC2.1–AC2.2)
Realize scientifically authorized computations without redefining their meaning. Support serial, parallel and distributed environments as qualified, without promising bitwise-identical numerical results. Six subsystems: logical execution planning, randomization management, scheduling/dispatch, computational execution, persistence/recovery, execution reconciliation.

### Responsibilities (AC2.3)
| ID | Responsibility | Description |
|---|---|---|
| ER1 | Logical task construction | Materialize computational tasks from the authorized scientific IR |
| ER2 | Dependency execution | Respect declared computational dependencies |
| ER3 | Logical randomization | Preserve declared stochastic identities and coupling |
| ER4 | Stream allocation | Associate logical stochastic requests with RNG resources |
| ER5 | Scheduling | Determine when eligible computations execute |
| ER6 | Resource assignment | Assign computations to available execution resources |
| ER7 | Computational dispatch | Invoke authorized implementations |
| ER8 | Execution monitoring | Record computational progress and operational outcomes |
| ER9 | Persistence | Preserve state, results and necessary evidence |
| ER10 | Recovery | Resume interrupted execution without redefining the study |
| ER11 | Retry management | Distinguish scientific replication from execution attempts |
| ER12 | Reconciliation | Identify duplicates, conflicts and missing outcomes |
| ER13 | Execution provenance | Record implementation, environment and execution history |
| ER14 | Completion accounting | Establish execution completeness relative to the scientific plan |

### Identity, randomization and attempts (AC2.4–AC2.6)
Physical assignment of logical tasks to workers does not redefine scientific identity. Worker, process, host and incidental execution order must not become scientific replication identifiers. Logical stochastic context determines an address; registered allocation associates it with an RNG resource. Preserve persistent allocations, explicit coupling, shared versus separate sources, permitted retry/reassignment reproducibility and algorithm/allocation provenance. Separate streams are not automatically mathematically independent. A retry is not another replication: preserve the task and applicable stochastic identity. Never choose a favorable attempt or silently replace a numerical failure with a successful result obtained under different scientific conditions. Declared multistart/resampling is a scientific method component, not an infrastructure retry.

### Failure and dependencies (AC2.7–AC2.8)
Distinguish infrastructure, resource, numerical, domain, scientific incompatibility, unsupported functionality, integrity and dependency failures. Infrastructure/resource recovery may be authorized; numerical failures retain their scientific disposition; invalid domains produce structured outcomes; incompatible scientific outcomes are refused; integrity failures are withheld; unresolved dependencies are blocked. Runtime records operational/computational outcomes; core and scientific contracts govern consequences. For a fixed dependency DAG, a task cannot be ready before required dependencies resolve. Adaptive/nested designs may authorize additional tasks. Schedule independence does not establish numerical equality.

### Persistence and completeness (AC2.9–AC2.11)
Preserve study identity, plan, RNG allocations, readiness/task state, attempt history and outcomes/provenance. Validate compatibility and evidence before continuing. Preserve scientific definitions, logical identities, unique scientific/numerical evidence and necessary attempt records. Reconstruct derived arrays only where equivalence and required validation are established; avoid unnecessary temporary-file retention. Operational completion is not scientific completeness. Do not redefine denominators using only available outcomes. Recognize identical duplicate delivery; reconcile equivalent outcomes only under an authorized equivalence contract; refuse incompatible identities, retain disputes and withhold missing/invalid provenance. Arrival order and favorable statistical values are not reconciliation criteria.

### Exclusions and foundations (AC2.12–AC2.13)
The core owns grammar, type/target semantics and admission; the library owns estimator/distribution/performance/uncertainty definitions and reusable design contracts; UI owns report presentation. The runtime acts on authorized scientific stopping decisions, never invents them from resource limitations. Existing foundations: I3E–F dependencies; I5A–B addresses/allocation/backend; I5C sampling; I5D declarations; I5E serial; I6D orchestration, trusted-local checkpointing, continuation and disputes; I6E evidence/reporting. Large distributed execution, crash-atomic persistence and cross-platform numerical equivalence remain unqualified.

### Adopted invariants

| ID | Invariant |
|---|---|
| RI1 | Physical execution assignment must not redefine scientific identity. |
| RI2 | Logical randomization must be independent of incidental scheduling decisions. |
| RI3 | Computational dependencies must be respected. |
| RI4 | Execution attempts must remain distinct from scientific replications. |
| RI5 | Infrastructure retries must preserve the applicable logical task and stochastic identity. |
| RI6 | Operational recovery must not silently change statistical procedures or study populations. |
| RI7 | Persistence and continuation must preserve the authorized study identity. |
| RI8 | Conflicting execution evidence must not be silently resolved by arrival order or statistical desirability. |
| RI9 | Execution completeness must remain distinct from scientific completeness. |
| RI10 | Operational provenance must remain distinguishable from scientific outcomes. |
| RI11 | Scheduling independence must be distinguished from numerical equivalence. |
| RI12 | Resource constraints must not silently redefine scientific stopping rules. |

## AC3 — Scientific Standard Library

**Adopted normative statement**

> The SimLang scientific standard library supplies reusable mathematical, probabilistic and statistical functionality through explicit operation and scientific contracts. It provides mathematical operations, probability laws, statistical structures and procedures, performance evaluation, Monte Carlo uncertainty, scientific comparisons and scientific design components. It preserves mathematical meaning, scientific applicability, evaluation populations and numerical requirements independently of particular computational implementations. It cooperates with the core language to enforce scientific validity and with the execution runtime to realize authorized computations, while supporting controlled external extensions without requiring all statistical methods to be implemented natively.

### Purpose and modules (AC3.1–AC3.2)
Supply reusable mathematical, probabilistic and statistical functionality, with explicit semantics, applicability, numerical requirements and limitations. Eight conceptual modules: mathematics; probability; statistical structures; statistical procedures; performance evaluation; Monte Carlo uncertainty; scientific comparisons; scientific design. These are not eight packages or immediate implementation commitments.

### Responsibilities (AC3.3)
| ID | Responsibility |
|---|---|
| SL1 | Supply reusable mathematical operations |
| SL2 | Define probability distribution contracts |
| SL3 | Supply statistical structures and reference constructions |
| SL4 | Provide common statistical procedures |
| SL5 | Define scientifically meaningful performance measures |
| SL6 | Provide Monte Carlo uncertainty procedures |
| SL7 | Define scientific comparison procedures |
| SL8 | Supply reusable scientific design and stopping contracts |
| SL9 | Establish operation-specific applicability conditions |
| SL10 | Declare numerical realization requirements |
| SL11 | Supply explicit outcome and failure contracts |
| SL12 | Support controlled extension and operation registration |
| SL13 | Maintain operation identity and version provenance |
| SL14 | Provide independently verifiable reference examples |

### Mathematics (AC3.4)
Scalar, vector, matrix, tensor, structured-matrix, reduction, transformation and numerical mathematics contracts. Numerical algorithms may vary if qualified. Do not silently clip, jitter, regularize or otherwise change the requested problem: solving $(A+\lambda I)x=b$ is generally not solving $Ax=b$.

### Probability (AC3.5)
A law is a coherent object with canonical identity, parameterization, carrier, support, applicable mass/density/probability, moments, quantiles, sampling and numerical requirements. Not every law has every operation. Distinguish variance from standard deviation. Library defines the law; runtime supplies authorized randomization; sampling implementation realizes the law and retains provenance.

### Statistical structures and procedures (AC3.6–AC3.7)
Supply parameters, parameter spaces, models, target/reference constructions, hypotheses and contrasts. An estimand is illustratively a mapping from probability laws to a target space. The core owns scientific identities. Procedures include estimation, tests, intervals, prediction, fitting, resampling and model comparison. Structured results preserve applicable method/target/input identity, uncertainty, numerical diagnostics, limitations and dispositions. Do not mandate irrelevant fields. Common methods can be native; specialist methods enter through AC6 controlled extensions.

### Performance evaluation (AC3.8)
Preserve the contribution–aggregation–transformation architecture: $C_r=c(Z_r)$, $M=\mathcal A(C_1,\ldots,C_R)$, $\widehat\Psi=g(M)$. This is illustrative, not a substitute for Book I evaluation algebra. Reuse common aggregation rather than disconnected metric engines. For complete equally weighted cohorts: bias averages errors; MSE averages squared errors; RMSE transforms MSE by square root; coverage averages membership indicators; rejection probability averages decisions; mean interval length averages endpoint differences. Broader measures may require vector contributions or other aggregation. Null rejection and alternative rejection require different scientific applicability despite identical arithmetic. Preserve population, denominator, completeness and admission contracts.

### Monte Carlo uncertainty (AC3.9)
For applicable IID contributions with finite second moments and R>1, estimate covariance of the mean by empirical contribution covariance divided by R. For differentiable transformations use the applicable delta-method covariance $J_g\widehat\Sigma_C J_g^\top/R$. Bias and RMSE use joint contributions $(e_r,e_r^2)$ and transformation $(u,\sqrt v)$; at zero MSE ordinary RMSE delta uncertainty is nonregular. Preserve cross-metric covariance. Paired, nested, dependent, weighted, adaptive and sequential designs require appropriate distinct uncertainty contracts; do not apply IID formulas indiscriminately. Unsupported/nonregular outcomes remain explicit.

### Scientific comparisons and design (AC3.10–AC3.11)
Preserve pairing, coupling, target compatibility, evaluation populations and failures. For IID paired losses, $D_r=L_{Ar}-L_{Br}$, with variance of the mean difference $(\sigma_A^2+\sigma_B^2-2\operatorname{Cov}(L_A,L_B))/R$. Positive correlation may improve precision; negative correlation may reduce it. Support declared contrasts rather than subtract unrelated summaries. Design contracts cover scenario construction, fixed replication, coupling, nesting, conditional/adaptive experiments, precision and stopping. A precision criterion must account for data-dependent stopping and applicability; resource interruption is not scientific stopping.

### Common contracts and boundaries (AC3.12–AC3.15)
Record identity, semantic version, signature, mathematical/scientific semantics, domain, numerical requirements, information requirements, outcome contract, implementation bindings and qualification evidence as applicable. Distinguish semantic changes (e.g., denominator or estimand) from numerical implementation revisions. Categories: core primitives; official standard library; controlled scientific extensions. Do not own grammar, general identity/authorization, IR, final admission, RNG allocation, scheduling, checkpoints, worker management or presentation/public APIs. Supply operation-specific rules for the core to enforce. Phase 4 foundations: mathematics I3C/I4B–C; probability I4D/I5B–C; structures I3A–B/I3D; procedures I4D/I5D/I6A; performance I6A–B; uncertainty I6C; comparisons identity/joint moments; design I3E–F/I5A–E/I6D. This is not qualification of eight complete modules.

### Adopted invariants

| ID | Invariant |
|---|---|
| LI1 | Library operations must have explicit mathematical or scientific semantics. |
| LI2 | Distribution parameterizations must be unambiguous. |
| LI3 | Numerical realizations must preserve the requested mathematical problem. |
| LI4 | Statistical procedures must preserve their declared scientific targets. |
| LI5 | Performance measures must respect their declared evaluation populations and denominators. |
| LI6 | Monte Carlo uncertainty procedures must respect the applicable scientific design. |
| LI7 | Scientific comparisons must preserve relevant pairing, coupling and target relationships. |
| LI8 | Unsupported, unavailable and nonregular outcomes must be represented explicitly. |
| LI9 | Scientific stopping criteria must remain distinct from operational resource limitations. |
| LI10 | Library operations must not bypass information authorization or scientific admission. |
| LI11 | Semantic revisions must remain distinguishable from implementation revisions. |
| LI12 | External extensions must not receive automatic scientific qualification merely because they are computationally executable. |
| LI13 | New library functionality must reuse existing mathematical and statistical abstractions where appropriate. |
| LI14 | Qualification claims must remain limited to demonstrated mathematical, numerical and scientific scope. |

## AC4 — User Interfaces

**Adopted normative statement**

> The SimLang user interface layer provides access to the scientific language, execution runtime and scientific standard library through native source programs, host-language interfaces, command-line tools, interactive environments, diagnostics, reporting, reproducibility mechanisms and developer tooling. It preserves the mathematical and scientific meaning of programs independently of presentation conventions and host-language behavior. It exposes operational controls without silently redefining scientific studies, communicates computational and scientific outcomes faithfully, and maintains documented public interfaces that remain distinguishable from internal implementation details.

### Purpose and subsystems (AC4.1–AC4.2)
Expose the core, runtime and library without changing meaning. SimLang remains an independent language, not merely an R package. Seven conceptual subsystems: native source, host-language interfaces, command line, interactive environment, diagnostics/monitoring, reporting/reproducibility, developer tooling. These are long-term responsibilities, not immediate implementation commitments.

### Responsibilities (AC4.3)
| ID | Responsibility |
|---|---|
| UI1 | Provide access to native SimLang source programs |
| UI2 | Support scientific project organization |
| UI3 | Expose documented programmatic interfaces |
| UI4 | Support program inspection and validation |
| UI5 | Expose authorized execution controls |
| UI6 | Support interactive scientific exploration |
| UI7 | Communicate structured diagnostics |
| UI8 | Present execution progress and computational outcomes |
| UI9 | Expose scientifically admitted results |
| UI10 | Present statistical performance and Monte Carlo uncertainty |
| UI11 | Support reproducible scientific reporting |
| UI12 | Support portable result and evidence export |
| UI13 | Provide developer and extension-author tooling |
| UI14 | Maintain stable and documented public interfaces |
| UI15 | Preserve scientific meaning across different interfaces |

### Native source, host and CLI (AC4.4–AC4.6)
Native source is a first-class artifact independent of host scripts. Distinguish scientific definition (generating mechanisms, targets, methods, evaluation, replication, stopping, coupling) from operational/presentation settings (workers, memory, backend subject to compatibility, checkpoint path, logging). Distinguish source fingerprint, parsed representation, elaborated representation and governing contracts. Formatting may change fingerprints without semantic change; core establishes equivalence. R is the initial host interface; future CLI and other bindings use shared contracts. Do not silently apply host recycling, coercion, missing-value rules, ambient RNG or arbitrary external code, or drop scientific identity. File extension, project layout, API names and CLI commands remain undecided. A future native executable need not redefine source semantics.

### Interactive environment (AC4.7)
Support inspection of expressions, types, laws, targets, dependencies, scenarios, results and authorized subsets. Exploratory computations do not automatically enter registered populations, or modify registered randomization or identities. Interactive execution must enforce the same applicable semantics.

### Diagnostics and monitoring (AC4.8–AC4.9)
Structured diagnostics identify applicable condition ID, category, severity/disposition, source location, explanation, scientific context, evidence and possible resolution. Originating component determines meaning, UI presents it in R conditions, CLI, editors, machine records or reports. Message suppression must not suppress validation. Display registered replications, terminal dispositions, admitted outcomes, attempts, failures, running/pending counts distinctly. Pausing, resuming, worker adjustments and recovery are subject to runtime contracts; changes to scientific design, populations or stopping require scientific authorization.

### Reporting, presentation and interchange (AC4.10–AC4.12)
Present study identity/design, admitted evaluation measures, denominators, uncertainty, dispositions, qualification, provenance and reproduction evidence. Supporting records may carry detail. Do not fill withheld complete-cohort results using available cases; a separately declared available-case estimand is distinct. Rounding, formatting, graphical scales and transparent selection for display do not change retained scientific values. Do not silently change denominators, replace missing results by zero, recompute under different assumptions or select favorable outcomes. Preserve retained precision. CSV/tabular export alone may lose identities, populations, assumptions and provenance; distinguish it from complete scientific interchange. Serialization choices remain open under AC5–AC6.

### Developer tooling and public interfaces (AC4.13–AC4.15)
Future tools include highlighting, formatting, completion, static diagnostics, contract inspection, dependency visualization, documentation, extension and qualification tools. Obtain scientific diagnostics from the core, not alternative editor semantics. Public APIs should shield users from milestone-specific internal names. Preserve qualified internals where possible. Distinguish language, public API and internal compatibility. Provide accessible scientific, statistical, computational, developer and audit views of the same underlying records, not competing versions of truth.

### Foundations and exclusions (AC4.16–AC4.17)
Reuse I1–2 source processing; I3 elaboration; I4 inspection; I3–6 diagnostics; I5E serial interface; I6D execution/continuation; I6A–C evaluation; I6E reporting/export/verification and existing qualification utilities. No general installable package, CLI or editor capability is claimed. UI does not own syntax, types, identities, authorization/admission, mathematical/statistical definitions, evaluation/MC calculations, RNG allocation, scheduling, persistence or evidence reconciliation. It exposes those functions through their authoritative contracts.

### Adopted invariants

| ID | Invariant |
|---|---|
| UI-I1 | The scientific meaning of a SimLang program must be independent of the interface used to access it. |
| UI-I2 | Native SimLang source programs must remain independent of host-language conventions. |
| UI-I3 | Host-language conversion must preserve applicable mathematical and scientific contracts. |
| UI-I4 | Public interfaces must not bypass authorization or validation. |
| UI-I5 | Exploratory computations must remain distinguishable from registered scientific execution. |
| UI-I6 | Diagnostic presentation must preserve the underlying diagnostic meaning and disposition. |
| UI-I7 | Suppressing diagnostic messages must not suppress scientific or numerical validation. |
| UI-I8 | Operational progress must remain distinguishable from scientific completeness. |
| UI-I9 | Presentation transformations must not silently redefine scientific quantities. |
| UI-I10 | Scientific reporting must preserve applicable evaluation populations and uncertainty assumptions. |
| UI-I11 | Portable scientific exports must preserve the required scientific identities and provenance. |
| UI-I12 | Public interfaces must remain distinguishable from internal implementation details. |
| UI-I13 | Unsupported functionality must not be hidden through silent substitution. |
| UI-I14 | Interface compatibility must remain distinguishable from language and backend compatibility. |
| UI-I15 | Different levels of user inspection must remain consistent with the same underlying scientific records. |

## AC5 — Inter-layer Dependencies and Communication

**Adopted normative statement**

> SimLang's four functional layers cooperate through explicit, stable and scientifically meaningful architectural contracts. Information ownership, scientific authority, authorization, realization requirements, outcome dispositions and provenance must remain distinguishable across component boundaries. Concrete implementation dependencies must be controlled to prevent unnecessary coupling and circularity. Scientific and operational state must be managed under their respective contracts, and communication mechanisms must preserve scientific meaning independently of implementation language, execution environment and physical representation. Architectural separation must support efficient computation without requiring unnecessary physical separation, duplication, serialization or repeated validation.

### Purpose and dependency direction (AC5.1–AC5.5)
Functional ownership is not a simple vertical dependency hierarchy. Use explicit shared language, mathematical, scientific, operation, authorization, realization, outcome, execution, evidence, evaluation, diagnostic and interchange contracts. Shared use does not create shared authority. Interfaces access the system through documented public contracts; core does not depend on particular statistical implementations; library does not depend on scheduling/persistence; runtime does not redefine semantics. Composition explicitly assembles available components. Dependency inversion lets the core resolve a contract without containing every algorithm. Substitutability requires semantic and numerical evidence, not merely equal signatures. Shared contracts and composition are not additional functional layers.

### Composition and registration (AC5.6)
Identify language profile, operation/library/extension registries, backends, runtime and public interface at assembly. Preserve canonical identity/version, contracts, implementation bindings, capability/qualification profiles and explicit registration/replacement policies. Do not depend indefinitely on arbitrary sourcing order or uncontrolled global mutation. Name collisions must not silently replace operations. Registered studies retain their governing registry/contract configuration.

### Ownership and access (AC5.7–AC5.8)
Core owns source semantics, identities, IR, general authorization and admission. Library or extension owns specific mathematical/statistical definitions; library owns evaluation/uncertainty definitions. Runtime owns logical execution, RNG allocation, attempts and reconciliation under contracts. Originating implementation and validation mechanism own numerical evidence. UI owns presentation settings and report presentation; qualification records are cross-cutting. Storage location does not determine authority. Ownership does not grant unrestricted access: estimators receive authorized inputs; evaluators may receive references not available to estimators. Changing interface, backend, host or extension must not grant extra privileges. Technical isolation is distinct (AC6).

### Requests and outcomes (AC5.9)
Illustrative request inventory: operation identity, authorized typed operands, applicable context, numerical requirements and authorization. Outcome inventory: disposition, value when available, evidence and provenance. Do not replace adopted IR or wire schemas with this abstraction. Runtime dispatches authorized implementations, outcomes return for validation/admission. Evidence granularity must be proportionate; elementary operations need not each generate enormous receipts.

### State and ambient dependencies (AC5.10–AC5.11)
Scientific definitions and IR remain stable within applicable identities. Contracts are versioned; values retain scientific identity/provenance; allocations persist under runtime control; progress/outcomes mutate only under authorized transitions; presentation preferences may change without changing meaning; caches replaceable only under validated equivalence. Distinguish changing workers/checkpoint paths/colors from changing estimator, law or denominator. Authorized replication extension and backend substitution follow applicable identity/compatibility rules. Control or record scientifically relevant global RNG, hidden references, working directory, loaded packages, tolerance, registry, host options, worker identity, hardware and numerical library dependencies.

### Diagnostics and boundary validation (AC5.12–AC5.13)
Origin establishes condition/evidence, governing contract establishes consequences, UI presents. Zero, NaN, unavailable and scientifically inadmissible are not interchangeable. Validate source, elaboration, realization, outcome, admission and reporting boundaries as applicable. Reuse verified immutable evidence only under integrity/compatibility conditions; value-dependent obligations require realized-value checks.

### Interchange and efficiency (AC5.14–AC5.15)
Preserve values/types/shapes/precision, canonical scientific identities, structured metadata, operation/version identities, dispositions, randomization, numerical provenance, evaluation/population/uncertainty and integrity. Internal, persistence and portable interchange representations serve different purposes and need not coincide. Trusted-local RDS is not by itself a general interchange format. Choose technologies only after requirements. Permit read-only views/shared buffers, validated immutable references, batches, caches, native kernels and streaming reductions where meaning and integrity are preserved. Avoid unnecessary copying, serialization, processes and repeated expensive validation. Logical separation does not require physical separation.

### Cooperation and migration (AC5.16–AC5.17)
An illustrative workflow moves from UI source/request through core elaboration, library contracts, runtime allocation/dispatch, registered realization, core admission, library evaluation/uncertainty and UI reporting. Control flow can revisit components without cyclic concrete dependencies. Phase 4 foundations span I3 registries/types/authorization/IR, I4 realization, I5 stochastic execution, I6 admission/evaluation/runtime/reporting. S0C classifications: reuse unchanged, wrap, separate, extend, refactor where demonstrated coupling warrants it, preserve historically. Do not refactor merely to match milestone names; no physical package structure or source restructuring is adopted by AC5.

### Adopted invariants

| ID | Invariant |
|---|---|
| DI1 | Architectural responsibilities must have identifiable owners. |
| DI2 | Components must communicate through explicit applicable contracts. |
| DI3 | Shared contracts must not create ambiguous scientific authority. |
| DI4 | Concrete implementations must not introduce uncontrolled circular dependencies. |
| DI5 | Scientific identities and authorization must survive inter-layer communication. |
| DI6 | A computational request must preserve its applicable semantics and numerical requirements. |
| DI7 | Returned outcomes must preserve their dispositions and required provenance. |
| DI8 | Operational state changes must not silently redefine scientific state. |
| DI9 | Mutable registries and implementation selection must be controlled and identifiable. |
| DI10 | Scientifically relevant ambient dependencies must be controlled or recorded. |
| DI11 | Internal validation evidence may be reused only under applicable integrity and compatibility conditions. |
| DI12 | Scientific interchange must preserve required meaning independently of physical representation. |
| DI13 | Architectural separation must not impose unnecessary copying or serialization. |
| DI14 | Computational control flow must remain distinguishable from implementation dependency structure. |
| DI15 | Logical architectural boundaries must not prematurely dictate physical package boundaries. |
| DI16 | Architectural restructuring must preserve previously qualified behavior within its registered scope. |

## AC6 — External Extensions and Backend Independence

**Adopted normative statement**

> SimLang supports external scientific extensions and alternative computational backends through explicit, identifiable and versioned contracts. Scientific operations, statistical methods, numerical implementations and execution technologies remain distinguishable. Extensions must preserve applicable mathematical semantics, scientific identities, information authorization, randomization relationships, numerical requirements and structured outcome dispositions. Backend substitution is permitted only under the relevant compatibility and qualification contracts. Registration does not establish scientific validity, and declared authorization does not imply technically enforced isolation. SimLang remains independent of any particular host language, numerical library or computational backend while accommodating their scientifically governed use.

### Purpose and subsystems (AC6.1–AC6.3)
Distinguish scientific operation (what), implementation (how), and backend (environment). Support external procedures, alternative realizations and native backends without importing host-language semantics. Six conceptual subsystems: extension registry, scientific method adapters, backend adapters, authorization/isolation, compatibility/selection, extension qualification. These are cross-cutting mechanisms, not a new layer or approved plugin package.

### Extension categories and contracts (AC6.4–AC6.7)
Support mathematical, probability, statistical-method, performance, uncertainty, scientific-design, computational and interface extensions under proportionate requirements. An external method declares identity/version, inputs, target relationship, information requirements, applicability, outputs, numerical and failure requirements and implementation provenance. A function wrapper alone does not establish scientific interoperability. Distinguish operation, semantic contract, method, implementation, backend and origin identities. Namespaces must comply with Book II or explicitly approved revision; illustrative `standard::mean` is not adopted grammar. Registration must not silently replace operations or meanings, install incompatible revisions into registered studies, bypass contracts or promote experimental implementations to qualified status.

### Authorization, trust and randomization (AC6.8–AC6.10)
External methods receive only scientifically authorized information under their contract. Declared authorization is not a security sandbox. Trusted integrated extensions operate under explicit trust assumptions; restricted extensions have technically enforced selected restrictions; isolated extensions operate within independently controlled boundaries with established properties. These profiles do not prove scientific correctness. Control or document access to references, files, global state, RNG, network, environment and services. Initial R integration should use a clearly documented trusted-extension profile before claiming secure isolation. For stochastic methods, runtime allocates authorized logical resources; adapter binds those resources and records actual guarantees. Hidden randomness prevents unsupported reproducibility/coupling claims. Host RNG management must be authorized and controlled.

### Backend independence and capabilities (AC6.11–AC6.12)
R remains the scoped reference and initial host; Rust is the intended native engine; C++ supplies specialized numerical kernels where justified. No requirement to implement all operations in all three languages. Do not migrate merely because another technology exists. Capability profiles identify recognition, realization, operand domain, numerical requirements, qualified environments and limitations. Explicit refusal rather than unsupported approximation.

### Equivalence and numerical evidence (AC6.13–AC6.15)
Distinguish semantic, structural, numerical, stochastic, scientific and operational equivalence. Binary64 evaluation order may change a sum even when mathematical meaning is identical. Numerical agreement under absolute/relative tolerances is not proof of accuracy. Use operation-specific exact/high-precision references, residuals/conditioning, feasibility/stationarity/optimality, integration enclosures or appropriate stochastic evidence. No universal tolerance or silent weakening. Distinguish bitwise RNG, stream allocation, sampling algorithm, distributional and scientific coupling equivalence. Correct marginal laws do not ensure required shared datasets or joint behavior. Require bitwise agreement where specified, not universally.

### Implementation selection and failure (AC6.16–AC6.18)
Resolve contract; identify implementations; check domain/type, numerical/scientific requirements, authorization and qualification. Eligible choices may use authorized resource/performance preferences. Otherwise refuse explicitly. Fallback must be authorized, satisfy contract and qualification, preserve stochastic/scientific relationships and record actual implementation. Never silently substitute a constrained estimator for an unrestricted one. Preserve errors, nonfinite values, convergence warnings, partial estimates, missing evidence, incompatible shapes, unauthorized substitutions and infrastructure interruptions under applicable dispositions. Adapters preserve facts; scientific contracts govern admission. Algorithm revision differs from method revision: changing penalty, objective, estimand or admissible domain may change the method/model.

### Conversion (AC6.19)
Preserve scalar values and types, integer range/exactness, required precision, array shape/index/order, structured membership, identity/role/provenance, explicit unavailable dispositions and stochastic state. Do not silently transpose or lose identity precision. Efficient shared buffers, ownership transfer, references, batches and native interfaces are permitted under validity/integrity contracts. Select specific interchange/FFI technology later.

### Extension qualification (AC6.20)
| Level | Meaning |
|---|---|
| E0 — Declared | Identity and intended functionality supplied |
| E1 — Registered | Required interface and registration contracts satisfied |
| E2 — Structurally verified | Input, output, type and authorization interfaces checked |
| E3 — Computationally verified | Numerical or stochastic realization tested within a stated scope |
| E4 — Scientifically verified | Relevant scientific behavior and admission contracts independently assessed |
| E5 — Qualified for declared use | Applicable evidence and acceptance requirements satisfied |
Each level has scope-dependent requirements; no automatic promotion. Identify operation, implementation, domain, profile and evidence; no blanket qualification of packages/backends. AC7 governs evidence.

### Provenance, native scope and foundations (AC6.21–AC6.23)
Record extension identity, semantic/software version, origin, environment, configuration, RNG, qualification and integrity as relevant; avoid redundant per-operation storage. Native authority governs core semantics, foundational operations, identities/admission, performance, uncertainty and RNG. Standard library supplies common laws/procedures; specialized fitting and new research methods may be external; numerical kernels may be native or external under contracts. Reuse I3 identity/authorization, I4 mathematical realization, I5 stochastic contracts, I6 admission/evaluation/provenance. General external-method integration, secure isolation, Rust/C++ backends, portable interchange and comprehensive equivalence are not established by Phase 4.

### Adopted invariants

| ID | Invariant |
|---|---|
| EI1 | Scientific operations must remain distinguishable from their concrete implementations. |
| EI2 | External extensions must have identifiable and applicable contracts. |
| EI3 | Registration must not automatically establish computational or scientific qualification. |
| EI4 | Extensions must preserve declared scientific identities and target relationships. |
| EI5 | Extensions must not bypass information authorization. |
| EI6 | Declared authorization must remain distinguishable from technically enforced isolation. |
| EI7 | External stochastic methods must preserve the applicable randomization and coupling contracts. |
| EI8 | Backend substitution must preserve applicable mathematical and scientific semantics. |
| EI9 | Numerical equivalence must remain distinguishable from bitwise equality. |
| EI10 | Agreement between implementations must not be treated as independent proof of correctness. |
| EI11 | Backend capability and qualification profiles must remain explicit. |
| EI12 | Unsupported operations must not be silently approximated or substituted. |
| EI13 | Implementation fallback must preserve the requested scientific and numerical contracts. |
| EI14 | External failures and diagnostics must retain their relevant meaning and provenance. |
| EI15 | Interoperability must preserve mathematical representation and scientific identity. |
| EI16 | Changes to scientific methods must remain distinguishable from numerical implementation revisions. |
| EI17 | Extension and backend qualification must remain limited to demonstrated scope. |
| EI18 | The use of external software must not redefine SimLang's language semantics. |

## AC7 — Scientific, Numerical and Computational Qualification

**Adopted normative statement**

> SimLang establishes scientific, mathematical, numerical, stochastic, operational and software reliability through explicit, scope-dependent qualification contracts. Qualification distinguishes specification, implementation, independent verification, integration and release readiness. It preserves the distinction between mathematical correctness, numerical accuracy, scientific admission, statistical validity and software reliability. Qualification decisions require identifiable acceptance criteria, appropriate independent evidence, retained provenance and explicit limitations. Previously qualified evidence may be inherited where its applicability is established, while affected capabilities must undergo proportionate reassessment. Qualification is a continuous, cross-cutting architectural responsibility governing all SimLang development and release decisions.

### Purpose and dimensions (AC7.1–AC7.2)
Qualification is cross-cutting and applies to language, mathematics, statistics, numerical/stochastic realization, runtime, extensions/backends and public interfaces. Eight dimensions: mathematical, language, numerical, stochastic, scientific, operational, interoperability, interface/reporting. Evidence requirements are proportionate to claim, scope and scientific consequences.

### Responsibilities (AC7.3)
| ID | Responsibility |
|---|---|
| QA1 | Establish explicit qualification scopes |
| QA2 | Map implementation capabilities to authoritative specifications |
| QA3 | Define acceptance criteria before evaluating evidence |
| QA4 | Verify mathematical and scientific correctness |
| QA5 | Verify language and operation conformance |
| QA6 | Assess numerical realization and stability |
| QA7 | Assess randomization and stochastic behavior |
| QA8 | Verify scientific admission and evaluation contracts |
| QA9 | Assess execution, persistence and recovery |
| QA10 | Verify external extension compatibility |
| QA11 | Assess cross-backend equivalence |
| QA12 | Verify user interfaces and reporting fidelity |
| QA13 | Preserve qualification evidence and provenance |
| QA14 | Protect previously qualified behavior |
| QA15 | Distinguish unsupported and unresolved capabilities |
| QA16 | Establish explicit release acceptance decisions |

### Correctness and scope (AC7.4–AC7.5)
Distinguish mathematical correctness, semantic correctness, numerical accuracy, stochastic correctness, scientific validity and software reliability. Accurately calculating a Normal-critical-value interval does not prove its nominal coverage; simulation software must be capable of evaluating deliberately imperfect methods. Separate qualification of the system from qualification of the method investigated. Scope records identify capability, mathematical and implemented domains, contracts, numerical representation, implementation, evidence, acceptance conditions and exclusions. Illustrative qualification tuple is not a replacement for adopted formal definitions.

### Maturity framework (AC7.6)
| Level | Meaning |
|---|---|
| Q0 — Specified | The applicable mathematical, scientific or computational contract is identified. |
| Q1 — Mapped | The intended implementation and required obligations are mapped. |
| Q2 — Implemented | An implementation exists for a declared scope. |
| Q3 — Independently verified | Applicable structural, mathematical, numerical or stochastic evidence is established. |
| Q4 — Integration qualified | The capability satisfies its applicable contracts within representative integrated workflows. |
| Q5 — Release qualified | Applicable evidence, regression, documentation and release requirements are satisfied. |
Maturity applies within scope. E0–E5 from AC6 and Q0–Q5 are complementary, not automatically equivalent; E5 for a particular study need not imply Q5 public release. Reuse evidence satisfying both frameworks.

### Mathematical and language qualification (AC7.7–AC7.8)
Use Books I–III and appropriate independent authority, derivations, proofs, counterexamples, existence/domain and limiting/boundary analysis. Finite tests do not prove general mathematical claims; proofs alone do not establish floating-point accuracy. Maintain specification-to-implementation conformance for lexical rules, grammar, AST, types, identities, scopes, authorization, operation contracts, dependencies, IR and realization. Record recognition, static validation, deterministic/stochastic realization, scientific admission, end-to-end execution and scoped qualification separately; they need not form a universal linear sequence.

### Numerical and stochastic qualification (AC7.9–AC7.10)
Use operation-appropriate exact references, high-precision comparisons or bounds, linear-algebra residuals/conditioning, integration estimates/enclosures, optimization feasibility/stationarity/optimality evidence, probability identities/tail behavior and fitting-specific checks. Distinguish agreement on tested cases, empirical domain-sample accuracy, estimated error, certified bounds and uniform guarantees. A finite test set does not prove uniform accuracy. Verify RNG algorithm/state, logical address allocation, stream contracts, sampler law/parameters, coupling, retry and scheduling behavior. Histograms and empirical moments alone do not establish the full sampling law. Assess worker count, order, retries, new scientific replication, backend substitution and coupling changes under their respective contracts.

### Scientific and uncertainty qualification (AC7.11–AC7.12)
Verify target/reference compatibility, authorization, admission, evaluation population, denominator and applicable transformation. Separate investigated statistical method, evaluation procedure and system. For IID Bernoulli outcomes, variance of the mean is p(1-p)/R and the ordinary plug-in MCSE uses the empirical proportion; zero observed events do not establish a zero true probability. Assess formula, design applicability, numerical stability, finite-sample behavior, joint dependence, boundaries, incomplete/disputed populations and adaptive stopping. A correct MCSE formula alone does not establish nominal confidence-interval coverage.

### Operational qualification (AC7.13)
Verify logical task construction, dependency readiness, scheduling, persistence, continuation, retries, duplicates, disputes, recovery, resources and distributed coordination under declared conditions. Fault tests include interruption, duplicate/conflicting delivery, corruption, missing dependencies, incompatible versions and partial transfers. Trusted-local checkpoint evidence does not establish crash atomicity or distributed fault tolerance.

### Interoperability and reporting (AC7.14–AC7.15)
Verify cross-language representations, authorized method operands, scientific interchange, backend equivalence categories, stochastic substitution and state migration. R is an executable reference only within qualified scope, not an unquestionable numerical oracle; authoritative contracts and independent evidence resolve disagreements. Verify source reading, validation, controls, diagnostics, operational versus scientific progress, tables, figures, exports, provenance and public API fidelity. Correct arithmetic with misleading labels or silently changed denominators is a scientific defect.

### Independent evidence and tests (AC7.16–AC7.18)
Distinguish internal tests, independent reference verification, independent implementation verification and independent scientific assessment. References may include analytical solutions, hand-derived examples, rational/high-precision arithmetic, separate algorithms, identities, published results, stochastic experiments and adversarial cases. Positive, negative, boundary, adversarial, metamorphic and mutation tests are complementary. Correct refusal is a PASS for refusal behavior, not implementation of the refused capability. Unavailable evidence is unresolved. Predeclare scope, authority, cases, tolerances, failure policy, evidence and closure criteria. Changes to criteria require justification/versioning and preservation of earlier attempts. Account for stochastic variability, sensitivity, multiplicity and false failures; do not rerun until passing.

### Evidence reuse and efficiency (AC7.19–AC7.21)
Assess actual change impact. Inherit unaffected evidence when implementation identity or justified equivalence, contracts, dependencies, environmental assumptions and provenance remain applicable. Interface changes require targeted integration checks; scientific/numerical changes require requalification of affected scope. Fingerprints alone do not prove applicability. Regression follows real dependencies: documentation, refactoring, algorithms, signatures, semantics, RNG, persistence, backend and public API changes have different obligations. Stage checks: static preflight; focused smoke; independent references; targeted stress/integration; required release regression. Stop costly campaigns when preflight reveals a material defect; avoid repeating unaffected work.

### Evidence records and decisions (AC7.22–AC7.24)
Record capability ID, authority, implementation version, dimension, scope, acceptance criteria, reference methodology, results, limitations, environment, evidence location and decision. Preserve unique evidence, plans, fingerprints, ledgers, receipts, failed attempts/corrections and final decisions. Reconstruct derived evidence only when justified. Maturity and decision are distinct.

| Decision | Meaning |
|---|---|
| GO | All applicable registered acceptance obligations are satisfied within the stated scope |
| CONDITIONAL GO | A specifically limited use is accepted, with explicit outstanding conditions or exclusions |
| NO-GO | One or more required acceptance obligations are not satisfied |
| UNRESOLVED | The available evidence is insufficient to determine the applicable outcome |
| NOT APPLICABLE | A particular obligation does not apply to the capability |
Conditional GO cannot bypass a material known failure; absence of demonstrated contradiction is not proof. Implementation, registered tests, numerical qualification, reproducibility, statistical properties, backend compatibility and public release each require relevant evidence. R CMD check alone does not establish scientific correctness.

### Continuous qualification, foundations and governance (AC7.25–AC7.27)
Qualify throughout Phases 4–6 and consolidate system-wide evidence in Phase 7. Phase 4 I1–I6 provides scoped lexical, grammar, elaboration, numerical, stochastic, admission, performance, uncertainty, orchestration and reporting evidence. Its 23/23 milestones and 14,378 operator-reported I4–I6 assertions do not establish broad conformance or Q5 release readiness. Map existing evidence during S0D/S0F rather than automatically promote or reopen qualified components. Author approves objectives, scope revisions and final acceptance; ChatGPT and Codex share implementation; native execution identifies environment; independent references and review are distinct from implementation and evidence production. Distinguish directly verified, operator-reported and inferred evidence. An implementation agent must not be sole authority for scientific qualification.

### Adopted invariants

| ID | Invariant |
|---|---|
| QI1 | Every qualification claim must identify its applicable scope. |
| QI2 | Implementation must remain distinguishable from qualification. |
| QI3 | Mathematical correctness must remain distinguishable from numerical accuracy. |
| QI4 | Numerical agreement must not be treated as independent proof of accuracy. |
| QI5 | Empirical numerical evidence must remain distinguishable from certified guarantees. |
| QI6 | Scientific admission must remain distinguishable from statistical method validity. |
| QI7 | Stochastic qualification must preserve the applicable randomization and coupling contracts. |
| QI8 | Language recognition must remain distinguishable from realization and execution support. |
| QI9 | Qualification must assess required refusal behavior as well as successful realization. |
| QI10 | Acceptance criteria must not be silently weakened after observing failures. |
| QI11 | Unsupported, unavailable and unresolved capabilities must remain explicit. |
| QI12 | Qualification evidence must be sufficiently independent for the corresponding claim. |
| QI13 | Previously qualified evidence may be inherited only under justified applicability conditions. |
| QI14 | Regression requirements must follow the actual impact of changes. |
| QI15 | Qualification decisions must preserve relevant provenance and limitations. |
| QI16 | Operational success must remain distinguishable from scientific completeness. |
| QI17 | Backend qualification must identify the applicable equivalence properties. |
| QI18 | Release qualification must not be inferred solely from aggregate test counts. |
| QI19 | Qualification must be proportionate, efficient and continuous throughout development. |
| QI20 | No scientific, mathematical or computational claim may exceed its supporting evidence. |

## Source reconciliation and change control

S0B is accepted for inventory completeness, not architectural conformance. S0C shall decide ownership at appropriate component granularity, S0D shall establish conformance, S0E shall design the integrated package, and S0F shall qualify the integrated baseline. Preserve the Phase 4 archive and failed historical revisions. Do not restructure or expand functionality before the applicable review. Maintain explicit author approval for normative revisions and distinguish evidence inheritance from new verification. See ROADMAP.md and DECISIONS.md.
