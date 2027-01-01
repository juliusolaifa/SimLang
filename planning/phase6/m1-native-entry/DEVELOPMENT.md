# Native foundations development corrections

This record preserves issues found before the first published candidate. These
local checks do not replace qualification of the exact GitHub commit.

## RNG test expectations

The initial isolated run passed 16 of 18 RNG contract tests. Independent
inspection corrected two fixture expectations: the byte-prefix length of the
schema label and one manually evaluated recurrence numerator. The production
RNG implementation did not change. All 18 tests then passed. The independent
Python oracle derives recurrence and jump values separately, and frozen R
comparison remains mandatory in the published qualification suite.

## Long expression depth

Review reproduced a process stack abort on a valid 80,016-byte module containing
20,000 flat additions. Parser recursion alone did not bound the resulting AST
depth. The corrected frontend checks a cached AST depth before publishing each
node, with limit 100 and diagnostic `AST_DEPTH_LIMIT`. This controls long binary
and postfix chains as well as recursively parsed nesting. The unchanged long
fixture then returned exit 3, no stdout and a structured refusal, with scientific
typing, plan readiness and dispatch authority all false.

The frontend test suite retains the long-chain control. Original local failure
and correction logs are retained in the development evidence accompanying the
review. Every subsequent published candidate must satisfy the complete source,
CLI, frozen R and independent arithmetic qualification at its exact commit.

## Strict lint preflight

Strict Clippy inspection initially identified an oversized diagnostic error
value, three frontend style issues and one indexed matrix loop. Immutable
diagnostic text now uses boxed strings; the control-flow and iterator changes
preserve the implemented contracts. The corrected formatting and strict lint
checks passed, followed by 44 native test functions and the release build.
The initial lint reports remain in the local development evidence.
