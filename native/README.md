# SimLang native engine — checked scientific plans

This Rust workspace implements the adopted Phase 6 M1 foundations and the next
checked-plan increment. It contains one engine library and a standalone CLI,
with no third-party Rust dependencies. The native development version is
`0.1.0-dev.2`; the frozen R reference remains `0.0.0.9214` at
`ee38b7f630baa7f152c7fde92af88762432a3879`.

## Build and check an example

Use the pinned Rust `1.101.0` toolchain:

```sh
cd native
cargo build --release --locked --offline
./target/release/simlang capabilities
./target/release/simlang check examples/SampleMeanDemo.sl
./target/release/simlang plan examples/NormalLocationAndVariance.sl
./target/release/simlang check --syntax-only examples/SampleMeanDemo.sl
```

The Linux qualification artifact contains `simlang` and a `simLang` alias for
the same executable, both examples and the identity schema. The artifact is for
Ubuntu 24.04 x86_64. R and Python serve as independent qualification tools; the
native binary has no R or Python runtime dependency.

`check FILE` resolves and checks a selected scientific study and its referenced
method definitions. `plan FILE` returns its inspection descriptor, typed graph,
information grants, population recipe, resource obligations and separate
source, scientific, execution-request and report-request identities. Both
commands verify the plan for **inspection**, with runtime readiness, dispatch
and scientific admission flags false. They open only the source file. They
create no store, allocate no random streams and execute no scientific unit.

Source binding covers **one combined module**. If the module declares multiple
studies, use `--study NAME`. Execute and report declarations bind by the selected
study name; each is optional, unique and checked within this module. Their stores
must agree when both requests are present. They remain prospective requests.
Multi-file loading and live store binding are subsequent work. Unreferenced
method bodies and unselected study bodies are outside the selected scientific
type-check scope.

## Supported scientific planning profile

The `scalar-normal-inspection-v0.1` profile covers finite scalar factor designs,
one shared scalar Normal draw per unit, explicit public factors and observation
projections, scalar targets, generic declared methods, dependent vector inputs,
scalar arithmetic and `mean`, `sd`, `sqrt`, `Normal`, `StudentT`, `quantile` and
`interval`. Methods resolve through declarations and formal inputs; the spelling
`SampleMean` has no privileged implementation.

Typed output candidates include `Estimate`, `StandardError` and
`ConfidenceSet`. Method inputs must be explicitly supplied and permitted. Target
identities remain distinct from numeric values, truth-bearing factors remain
restricted, and equal-valued targets or producers retain distinct identities.
The graph records exact producer-port-consumer grants and is checked for type,
shape, target and dependency closure, including cycles.

The bounded evaluation profile includes bias, RMSE and coverage with
`uncertainty = none`, fixed seed and replication count, a prospective serial
execution request and explicit table reports. Pending domain checks and
procedure/calibration evidence appear as obligations. A confidence-set type or
an output named `interval95` supplies no nominal-level or coverage qualification
witness. No mean, standard error, interval or metric value is realized.

`NormalLocationAndVariance.sl` is a byte-exact copy of the frozen R example.
Its two scenarios, four replications per scenario and two methods produce a
plan for eight units. The 96 Normal primitive-word obligations are calculated
without registering or consuming any words.

## Exact values, identities and public limits

Static literals and arithmetic use reduced bounded rational values with a
symmetric signed 128-bit numerator and a positive 128-bit denominator. Decimal
coefficients have at most 39 digits and decimal exponent magnitude at most 38;
a value or intermediate outside the envelope refuses explicitly. Static value
checking performs no binary64 conversion.

The versioned, typed canonical encoding retains exact bytes and distinct
identity domains. Raw source and its locator remain provenance; the locator is
excluded from source content identity. Operational requests and build identity
are outside the scientific plan identity. Canonical bytes and SHA-256 indices
are inspectable. This JSON is a diagnostic/planning transport, with no
deserialization route to a trusted runtime plan.

| Resource | Limit |
| --- | ---: |
| Source bytes / tokens | 1 MiB / 131,072 |
| Parser recursion / AST depth | 100 / 100 |
| Factors / method invocations | 16 / 16 |
| Scenarios | 256 |
| Draw extent per unit | 4,096 |
| Replications / total units | 1,000,000 / 1,000,000 |
| Graph nodes / dependency edges | 16,384 / 65,536 |
| Seed (inclusive) | 0–2,147,483,647 |
| Expanded descriptor budget | 32 MiB |
| Canonical bytes / nesting depth | 4 MiB / 256 |
| Logical identity or locator bytes | 8,192 |

AST depth counts edges from the module root at depth zero. The separate AST
limit also controls long operator and postfix chains. Limits produce a
structured refusal; they never truncate the population or graph. See
[the identity schema](../planning/phase6/m1-checked-plans/IDENTITY_SCHEMA.md)
for exact encoding and equivalence rules.

## Commands and exit statuses

`check --syntax-only` retains the original located token/AST inspection without
claiming scientific typing. `capabilities`, `--help` and `--version` describe
this build. `run FILE` returns `NATIVE_EXECUTION_UNAVAILABLE` before reading
source or accessing a store.

| Exit status | Meaning |
| --- | --- |
| 0 | Requested inspection or discovery succeeded |
| 2 | Invalid command or arguments |
| 3 | Source, static, binding or plan refusal |
| 4 | Requested native capability/profile unavailable |
| 5 | Input/output failure |

## Engine services and qualification

- `frontend`: bounded UTF-8 ingestion, pinned Unicode 15.1 normalization,
  located syntax and staged diagnostics.
- `exact`, `identity`: bounded exact arithmetic, versioned canonical descriptor
  bytes and independent content indices.
- `source`, `checked`: declaration/input binding, typed descriptors, explicit
  obligations, graph verification and opaque verified inspection plans.
- `rng`: the adopted reference-compatible primitive/stream service. Planning
  does not call it. Primitive conformance supplies no Normal-transform or
  scientific independence qualification.

Run `python3 tools/run_p6_m1_checked_qualification.py --help` from the repository
root. The Linux workflow preserves the complete frozen R package, replays the
adopted frontend and primitive RNG comparisons, compares supported static
projections with the actual R reference, independently reconstructs canonical
identities and checks refusals, scopes and absence of store effects. It retains
native/reference logs, exact source identities and published artifact hashes.

The controlling scope is
[the increment contract](../planning/phase6/m1-checked-plans/CONTRACT.md).
Scientific realization, admission, durable evidence, recovery and reporting are
subsequent M1 work. Initial M1 acceptance still requires the adopted A1-shaped
source-to-report path; complete M1 retains the full mandatory capability matrix,
including the bounded A3/A4 fitting and inference rows.

Unicode-derived data retain their existing notices under `profiles/unicode`.
