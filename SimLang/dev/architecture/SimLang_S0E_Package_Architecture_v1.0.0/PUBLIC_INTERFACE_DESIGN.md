# Public programming interfaces
S0E.4 | Adopted with native-language priority refinement

Native syntax in Book II remains the sole primary scientific language. The R package is a host access interface, not a competing grammar. Proposed extension: .simlang. Alternative R-native declaration syntax is deferred optional interoperability; do not spend S0F or initial scientific development on a second syntax. If later justified, prefer named components and reusable declarations, no overloaded additive chaining, and translate to the same scientific IR with controlled name resolution. No ordinary ambient eval of scientific expressions. Standalone runtime is a future architectural objective.

## Lifecycle
Source ingestion -> parse -> scientific elaboration -> validation -> execution -> inspection/report. Proposed host names include sl_read, sl_parse, sl_compile, sl_validate, sl_run, sl_report, sl_inspect, sl_capabilities. These are illustrative names, not promised exports or executable interfaces. Verify actual inherited signatures before adding minimal wrappers. Proposed object families sl_source, sl_ast, sl_study, sl_ir, sl_validation, sl_execution, sl_result, sl_report are similarly nonbinding sketches. Do not imply arbitrary native programs can run in the restricted baseline.

Separate scientific declarations from operational configuration: backend, worker assignment, store path, checkpoint frequency. Logical randomization and registered replication policy remain scientific. Preview, qualification and production are distinct scopes; reduced preview is explicitly labeled. Validation retains satisfied, violated and unresolved obligations, with readiness assessed independently of syntactic validity. Unsupported capabilities are explicit; capability queries should derive from registered contracts and qualification evidence.

## Results and continuation
Results retain identities, scenarios, units/attempts, outcomes/admission, performance populations, uncertainty applicability, diagnostics and provenance. Familiar print/summary/data-frame projection and explicit scientific accessors are useful; projections are not authoritative full evidence. Reporting must not change scientific results. Checkpoint saves state; resume continues the same compatible scientific revision; extend creates a revision subject to evidence-specific reuse checks. Broad extension deferred.

## Developer interface
Future versioned external adapters declare procedure identity, authorized inputs, output types, target relationship, dependencies, and provenance. Registration is not scientific admission. Trusted R callbacks are not securely sandboxed by restricting formal arguments. Do not claim isolation of untrusted host code. Avoid generic export conflicts (e.g. methods); use explicit namespaced exports and documented stability levels. AG01–AG12 apply by scope; general declaration constructors, adapters, advanced classes, parallel execution are not S0F deliverables.
