# Checked scientific plans and source binding qualification

This suite qualifies the bounded native **inspection** increment following the
adopted M1 foundations. It compares actual frozen R static elaboration with native
source-derived plans and independently checks identity bytes, exact premises,
graph closure, source selection, and request binding. It performs no scientific
execution, RNG assignment, primitive draw, fit, result-store creation, or report
materialization. It does not close the source-to-report M1 acceptance gate.

## Independent reference

The reference remains SimLang `0.0.0.9214`, production commit
`ee38b7f630baa7f152c7fde92af88762432a3879`, package tree
`66c0f8a02c523af97a73e98a0a19958871182e6b`.

`oracle_common.R` first reuses the foundations' immutable reference custody
checks, then verifies all **218 entries** of the pinned integrated-source
manifest and all **157 R modules** in its exact `Collate` order. It sources those
unchanged files into a private environment. A single resource-location adapter
maps the package's installed-resource lookup to the hash-verified source
package's `inst` directory. The Normal procedure witness has a separate exact
SHA-256 check. No frozen R scientific function is edited or replaced to produce
an expected result.

The private environment also installs refusal sentinels at allocation,
randomization, execution, fit, and reporting entry points. Any such call aborts
qualification. The exporter checks that R's global RNG state remains unchanged.
It calls static elaboration directly and never calls the R graph-plan entry,
which would construct an allocation registry.

The two reference profiles are intentionally different:

| Source | Frozen static entry | Compared evidence |
|---|---|---|
| `native/examples/SampleMeanDemo.sl` | `sl_rc2_static_local`, common probability | Scalar estimator, bias/RMSE, public and observed inputs, exact finite premises |
| `SimLang/inst/examples/m1/NormalLocationAndVariance.siml` | `sl_c16a_elaborate(..., m1=TRUE)` | Two Normal scenarios, shared observation, mean/variance estimates, standard errors, represented confidence-set port, bias/coverage |

The frozen common probability route uses the RC1 scalar Estimate-only method
port profile. The Normal fixture's separate M1 route has body-witness procedure
metadata for its confidence-set port. The native increment checks a generic
closed-interval candidate and keeps its procedure and nominal-level obligations
pending. The comparator explicitly maps R `Set(Real)` to the native closed
`Interval` carrier for this representation comparison; it does **not** transfer
the R procedure witness, a 95% calibration claim, or scientific admission into
the native plan.

Both original sources and method-definition renamings are accepted through the
actual R static check. A renamed local in the SampleMean body is also accepted.
Refusal controls cover unresolved method/local/target names, target-as-value use,
private context, missing observations, mismatched shape, nonpositive design
membership, and coverage requested from an Estimate port. Frozen and native
diagnostic *spellings* need not match: the suite records each actual refusal and
checks the same bounded source control.

## Dependency installation

Only `digest` **0.6.39** is needed in addition to the R runtime and base/recommended
packages. Its source archive must match:

```text
8bf048b49b2d17077138fae758bda56bbd53278d9437f2fdeaedf979c90a13c9
```

`install_oracle_dependency.R` downloads that exact archive from a configured
CRAN mirror, verifies its SHA-256 and DESCRIPTION, installs it in the supplied
isolated library, and retains the source archive, installed-file hash manifest,
and dependency receipt. It has no fallback to a different version. Where a
host has already configured `SSL_CERT_FILE` but not `CURL_CA_BUNDLE`, the installer
passes that existing trust bundle to R's downloader; TLS verification remains
enabled. MASS is not installed or invoked by this suite.

```sh
Rscript --vanilla qualification/p6-m1-checked-plans/install_oracle_dependency.R \
  --library /absolute/local/r-oracle-library \
  --output /absolute/evidence/digest-dependency.json

R_LIBS_USER=/absolute/local/r-oracle-library \
Rscript --vanilla qualification/p6-m1-checked-plans/export_r_checked.R \
  --repo-root /absolute/checkout \
  --output /absolute/evidence/r-checked.json

python3 -B qualification/p6-m1-checked-plans/verify_checked.py \
  --reference /absolute/evidence/r-checked.json \
  --executable /absolute/build/simlang \
  --output /absolute/evidence/checked-verification.json
```

Use a fresh evidence directory for each verifier attempt. Input sources and both
process output channels are retained under `checked-cases`; a failed attempt is
not overwritten. The repository coordinator runs the same commands, the prior
frontend and RNG interoperability suites, native unit tests, formatting and
lint checks, and standalone runtime-boundary checks.

## Independent native checks

`canonical.py` implements the published typed canonical format independently in
Python. For every successful case, `verify_checked.py` reconstructs canonical
bytes from the public descriptors, compares those bytes to the retained hex,
and computes SHA-256 with Python `hashlib`. It checks the source, scientific,
execution-request, report-request, and aggregate binding domains separately.
Raw source bytes and byte lengths are checked independently. Native identifiers
are never equated with historical R/RDS digests.

The verifier uses Python `Fraction` for exact normalized premises and arithmetic
assertions. It independently checks producer-port closure, complete type and
shape equality, each required information grant, grant ownership, and an
acyclic prerequisite graph. It checks that every method input referring to an
observation uses that scenario's exact shared projection producer; separate
method owners remain separate. Target keys remain distinct even when their
mathematical definition values are equal.

Metamorphic controls distinguish identities deliberately:

- A new source locator preserves all identity domains while retaining new
  provenance.
- Comments, CRLF layout, and equivalent exact literal spelling preserve the
  scientific and request identities but change raw-source and aggregate
  custody binding identities.
- Store paths, report labels, and report column order preserve scientific
  identity while changing the appropriate operational identities.
- A report-only change preserves execution-request identity; removing an
  execution request preserves report-request identity.
- Seed, replication, target key, and observation producer changes alter
  scientific identity.
- Reversing finite design levels retains the requested row order and changes
  scientific identity; required rows are not dropped.
- Explicit selection binds one study from a module containing two studies.
  Ambiguous or absent selection and stale request names are refused.

Additional source controls cover ambient method access, truth-bearing public
inputs, duplicated formals and requests, incompatible target carriers,
non-numeric estimates, standard-error association, report bindings, exact
division by zero, and an oversized complete unit population. `run` remains an
explicit unavailable-capability refusal. The original `--syntax-only` path can
still inspect structurally valid source with a scientific type error.

Review-driven controls also reject qualified expressions masquerading as formal
targets in each output role, preserve grouped target references, enforce the
adopted RNG seed boundaries and preserve scope-correct operation shadowing.
The comparator checks per-scenario graph lifting across the complete replicate
range and the exact Estimate producer/port association of every StandardError.

The native commands run with no R or Python executable in `PATH`, using an
initially empty working directory. The suite checks that the directory remains
empty after every command. Every successful document must keep realization,
admission, runtime readiness, store access, and dispatch flags false and primitive
consumption at zero. Planned units and primitive-word obligations are complete
counts, not allocated streams or executed work.

Finally, deliberate corruption of a retained identity digest and a producer
reference must be rejected by the independent verifier. These controls establish
that the comparator would detect those false evidence claims.
