# P6-M1 checked scientific plans and source binding

## Authority and baseline

The owner authorized adoption of M1 foundations, integration of qualified PR #6
and continuation with checked scientific plans and source binding on
2027-01-01. PR #6 is merged. This increment implements the next bounded part of
the already adopted Book IV architecture.

| Record | Exact identity |
| --- | --- |
| Adopted foundations / current main | `e3760731b70c684971959a44ab2ee6200717abe5` |
| Qualified foundations candidate | `da480d254ade1d1c0b43515696bfb8b683b2a030` |
| Frozen R reference | `0.0.0.9214`, `ee38b7f630baa7f152c7fde92af88762432a3879` |
| Frozen R package tree | `66c0f8a02c523af97a73e98a0a19958871182e6b` |
| Adopted Book IV | `v1.0.0`, `4bf25f870b01f627a5acda1436beddf816824083` |
| Book IV canonical freeze | `701d5dfc4111e63b65aee8237e7e822ec4bfbbc6` |
| Native candidate | `0.1.0-dev.2` |
| Feature branch | `phase6/m1-checked-plans` |

The adoption receipt is retained in `planning/phase6/adoptions/m1-foundations.md`.
The existing C01 frontend and R01 primitive service remain prerequisites. This
increment adds bounded C02 type/signature checking and C03 descriptor, graph and
source binding services through the common Rust engine and U01 CLI.

## Implemented scope

1. `check FILE [--study NAME]` and `plan FILE [--study NAME]` accept one combined
   source module and use the same checked engine path. Multiple studies require
   explicit selection. Checking covers the selected study and its referenced
   method definitions. Duplicate declarations and duplicate or dangling request
   associations refuse.
2. A bounded scalar Normal planning profile supports finite scalar factors,
   public context, one shared Normal producer, observation projections, nominal
   targets, generic method declarations, dependent vector inputs, scalar
   arithmetic and the mean/variance/Student interval operations in the examples.
3. Exact literals and arithmetic retain domains and dimensions without a
   binary64 intermediary. Unsupported representations/operations refuse. Method
   names do not select hidden implementations. Inputs resolve through formal
   bindings; ambient, private, unobserved and truth-bearing sources remain
   unavailable to methods under the retained information policy.
4. Plans retain seven scientific roles, scenario/replication recipes, operation
   revisions, typed ports, producer identities and exact information grants.
   A separate verifier checks graph closure, types, shapes, targets, grants and
   acyclicity. Equal values do not merge targets, producers or permissions.
5. Output roles include typed Estimate, StandardError and ConfidenceSet
   candidates; evaluations cover bias, RMSE and coverage with uncertainty none.
   Domain and scientific procedure obligations remain explicit. Runtime
   realization must discharge value-dependent conditions. Procedure/calibration
   qualification remains required for admission. A type, identifier or quantile
   argument supplies no nominal-confidence witness in this generic profile.
6. Successful checking produces an opaque verified inspection object. Source,
   scientific plan, execution request, report request and aggregate operational
   binding have separate versioned canonical domains. Printed JSON retains
   canonical bytes for independent inspection. Caller-provided JSON and hashes
   cannot construct a verified source-bound object.
7. Optional serial execute and table-report declarations bind to the selected
   study. Paired store names must agree. These are prospective requests. Binding
   does not authenticate a live store, snapshot, runtime environment, protocol
   session or dispatch grant.

Success states `purpose: inspection`, `scientific_typing: true` and
`plan_verified: true`, with `plan_ready`, `runtime_ready`, `dispatch_authorized`,
`scientific_execution` and `scientific_admission` all false.

The CLI reads only supplied source. Store access, stream registration, random
draws, task attempts, fits, scientific admission, report materialization and
recovery are absent. `run FILE` refuses before source/store I/O. Multi-file
binding and executable plan loading are outside this increment.

## Exact profiles and bounds

The target is Ubuntu 24.04 x86_64 with Rust 1.101.0. The CLI has no R/Python
runtime dependency and no third-party Rust dependency. Frozen R 4.5.2 serves
only the independent static/reference qualification harness.

| Resource | Bound |
| --- | ---: |
| Source / tokens | 1 MiB / 131,072 |
| Parser recursion / AST edge depth | 100 / 100 |
| Factors / method invocations | 16 / 16 |
| Cartesian scenarios | 256 |
| Normal draw count per unit | 4,096 |
| Replications / required units | 1,000,000 / 1,000,000 |
| Graph nodes / dependency edges | 16,384 / 65,536 |
| Exact decimal coefficient digits / exponent magnitude | 39 / 38 |
| Seed (inclusive) | 0–2,147,483,647 |
| Expanded descriptor budget | 32 MiB |
| Canonical bytes / nested value depth | 4 MiB / 256 |
| Logical identity / source locator bytes | 8,192 |

The rational envelope has numerator magnitude at most `2^127 - 1` and positive
denominator at most `2^127 - 1`. Decimal lexical limits apply before
normalization. An overflowing value or intermediate refuses. Integer powers
are limited to exponents -32 through 32. AST depth counts from the module root
at zero. Limits cause refusal, never selection or truncation. See
`IDENTITY_SCHEMA.md` for exact encodings and boundaries.

The population recipe stays compact: every scenario and a fixed replication
range reconstruct every prospective unit. Planning never creates a million
result records. Normal word counts are obligations, with no allocation or
consumption receipt.

## Qualification requirements

- Preserve all 306 frozen package blobs, the exact package tree, all 218
  original source-manifest hashes and copied Unicode data/notices.
- Pin the native, qualification, workflow and planning inventory in this
  increment's manifest. Retain the foundations manifest as historical evidence
  of its original commit.
- Run formatting, strict lint checks, all native tests and standalone CLI
  controls. Replay the adopted R frontend and primitive RNG comparisons.
- Compare supported static projections with actual frozen R: the common-
  probability route for SampleMean/RMSE and the retained M1 elaboration route
  for Normal location/variance. Keep the routes and different scientific
  witness scopes explicit.
- Use refusal sentinels for realized effects in the R oracle. Preserve R RNG
  state and all source. Avoid the allocation-building graph-plan route.
- Pin and retain the `digest` 0.6.39 oracle dependency source and SHA-256; verify
  before installing to an isolated qualification library. Preserve frozen R
  source and the installed production package.
- Independently rebuild canonical bytes in Python and compare exact bytes and
  SHA-256. Check source changes, record ordering, ordered arrays, nominal
  roles/targets, report/execution separation and exact values beyond binary64
  integer precision. Use standard digest vectors for functional correctness.
- Exercise source refusals and malformed graph candidates: duplicate/dangling
  nodes/ports, type/target/shape disagreement, missing/misbound grants, cycles,
  false realized claims and resource overflow. Structural graph verification
  alone cannot construct a trusted source-bound document.
- Run check/plan with host R/Python unavailable and a blocking store sentinel.
  Preserve source and filesystem contents. Refuse `run` before input/output.
- Retain exact commit, toolchains, command logs, reference outputs, independent
  comparisons, binary identity and evidence manifest. Use one 20-minute Linux
  job per attempt. Preserve failures, diagnose and requalify corrections.

Scientific units, fitted models, Normal samples, planning stream assignments
and planning primitive consumption are **zero**. The separate deterministic
primitive regression retains its adopted fixture scope.

## Acceptance and continuation

Qualification requires the completed Linux workflow at the exact candidate,
inspected logs/artifact hashes, frozen R custody and completed independent
review. Owner adoption and integration remain separate. Main stays at the
adopted foundations while the candidate is implemented and reviewed.

The next M1 work adds governed realization, scientific admission, durable
evidence and reporting through these checked contracts. Initial M1 acceptance
still requires the A1-shaped standalone source-to-report and recovery path.
Complete M1 retains all mandatory serial rows, including bounded A3/A4 fitting
and inference. This increment closes neither boundary and does not open M2–M4.
