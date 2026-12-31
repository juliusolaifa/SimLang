# RC1 common scientific public contract

Baseline 0.0.0.9201 at 7fc151ca45a26f07a2df8181eaaa3887d4866b64.

- `sl_read()` supplies raw source bytes. Use `sl_compile(source, namespace, revision, study, capability = "common_scientific")` for the verified static candidate. The optional final argument selects the common route. Omitted capability keeps both existing compile behaviors.
- `sl_validate(..., capability = "common_scientific")` checks the selected study and returns a prospective plan. This value carries neither dispatch authority nor scientific admission.
- `sl_execute()` and `sl_report()` retain their signatures. For `common_scientific`, pass `NULL` for the two separate source arguments. The study, serial execute request and report request are in the same authenticated module. Pass the exact declared store label and snapshot label and an explicit trusted local path. This route derives metadata from the source. It accepts no host-supplied nominal metadata or checkpoint anchor.
- The existing C5 event engine owns start, explicit slot runs, restore, recovery, and selected audit. Reporting validates the effective retained prefix. A report call performs no sampling or method dispatch.
- RC1 admits typed represented estimates with source-bound target and operand identities. This admission supports the existing complete-cohort, no-uncertainty bias evaluation. It grants no calibration, consistency, SE, confidence-set or test-decision claim. The historical procedure-specific interfaces retain their existing guards and evidence.
- The new path reuses the current fixed scalar Normal and identity bivariate Normal sampling profiles. Structured target constructors and coordinate carriers remain bounded. The auxiliary scope is explicit, deterministic and per unit, with typed scalar output ports and observed/public operands. Compatible methods name the producer and port in their formal binding. No dynamic sharing or external registration is implied.
- The existing 38 exports and legacy validation, lifecycle and report routes remain available.

Authorities include Book I F2–F4 and F11, Book II L1 §§2–6, L3 typed expression contracts, L4 scientific judgments, L5 execution and effective outcomes, adopted grammar G scopes for operations and invocation arguments, and Book III I3–I9. Adopted revisions are installed in `inst/provenance/specification-revisions.tsv`.
