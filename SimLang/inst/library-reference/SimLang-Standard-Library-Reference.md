# SimLang Standard Library Reference

Software version 0.0.0.9207, bounded R reference profile. This is package documentation for the candidate, separate from adopted language and mathematical specifications and from the live private reference.

Use capability common_probability with the common source and host workflow. Compile and validate return a static candidate and prospective plan. They do not grant scientific admission or dispatch. Pass the raw single-module source and NULL for the separate execution and report source arguments to sl_execute and sl_report. Use the matching labels from the embedded requests and a trusted local path.

## Existing native operations

- Scalar arithmetic and elementary functions, compatible elementwise array operations, explicit vector and matrix constructors, ordered indexing, matrix products, transpose and trace use the existing numerical witnesses.
- Sum, product and mean on finite arrays retain ordered reduction semantics. The compatible finite indices binder supports sum and product; expectation and probability keep their separately registered analytic scopes. Sample SD is available in the RC2 profile and needs at least two usable sample values. Its historical procedure-specific rules remain in the earlier profiles.
- Determinant and inverse preserve historical exact small-matrix witnesses and add a bounded represented numerical path. Ill-conditioning and unsupported resource cases are explicit.
- Quantile uses the adopted quantile(D, p) convention for supported finite scalar interior results. The mathematical endpoint remains distinct from this finite real profile.

## Probability realization and law operations

| Descriptor | Parameters | RC2 laboratory methods |
|---|---|---|
| Normal | Mean and strictly positive variance | Fixed Box–Muller, density, CDF, quantile, mean, variance |
| Bernoulli | Probability | Explicit represented grid threshold, mass, CDF, quantile, mean, variance |
| PointMass | Ordered scalar | Deterministic, mass, CDF, quantile, mean, variance |
| StudentT | Positive degrees of freedom | Fixed inverse CDF, density, CDF, quantile and moments when finite |
| MVNormal | Compatible mean vector and PSD covariance | Rank-aware factor with standard Gaussian components, vector mean, covariance and full-dimensional density for PD only |
| Binomial | Exact nonnegative trials and probability | Fixed discrete inverse CDF, mass, CDF, quantile, mean, variance |
| Poisson | Nonnegative scalar rate | Fixed discrete inverse CDF, mass, CDF, quantile, mean, variance |
| Uniform | Distinct ordered endpoints | Fixed affine transform, density, CDF, quantile, mean, variance |
| Exponential | Positive rate | Fixed stable inverse transform, density, CDF, quantile, mean, variance |

The software's capability records give versioned realization identities. Numeric selection is on the represented law; source intent and approximation are retained. Valid parameters outside the numerical bands are withheld by the bounded profile. Exact degeneracies consume zero primitive steps. A rounded probability endpoint or rate zero cannot select a deterministic case. StudentT requires df above one for its mean, above two for its variance, and above four for its fourth moment.

## Native mathematical callables

These deterministic calls are available in the `common_probability` expression profile. Pass a compatible law descriptor or numeric operand. `mean(x)` retains the collection reduction; a law passed to the same formal selects the registered population moment. `variance(x)` uses divisor n−1 for a complete numeric vector of 2–4096 items. A scalar law passed to `variance` selects the finite population central second moment. StudentT variance requires degrees of freedom above two, independently of its fourth moment.

| Call | Arguments and result |
|---|---|
| `density(D, x)` | Lebesgue density for Normal, StudentT, Uniform, Exponential or PD MVNormal. Supply a finite scalar or a compatible Gaussian vector. Uniform includes both endpoints in this density version. Exponential includes zero. The result is a nonnegative real. |
| `mass(D, x)` | Probability at a query point under Bernoulli, Binomial, Poisson or numeric scalar PointMass. Off-support mass is zero when the support comparison is resolved. |
| `cdf(D, x)` | Right-continuous lower-tail probability at a finite scalar threshold for the eight scalar laws. An atom at the threshold is included. |
| `mean(x)` with a law | Finite scalar population mean or a Euclidean vector of the MVNormal mean's extent. |
| `variance(x)` | Nonnegative sample variance for a vector, or nonnegative finite population variance for an ordered scalar law. |
| `covariance(D)` | The ordinary real q by q covariance matrix of a qualified MVNormal descriptor, with the descriptor's PSD evidence. Singular and rank-zero covariances are included. |
| `solve(A, b)` | The unique solution vector for a square real matrix and compatible numeric vector RHS. The numerical profile requires order 1–16, operand magnitudes at most 10¹², reciprocal one-norm condition at least 2⁻³⁰, and an accepted residual. |

A source-side moment boundary, a discontinuous comparison, or a numerical failure can withhold a result. The result retains its represented-law and approximation evidence. Pure evaluation grants no target, port or uncertainty admission. The reduced-rank covariance factor continues to serve MVNormal internally. The native factor result shape, Gamma, product-law queries, multivariate CDF and quantile, and general integration and optimization remain outside this profile.

The following native expressions are checked as written by the focused qualification. The two uses of `mean` retain separate operation identities.

```simlang
density(Uniform(0, 0.5), 0.25)
mass(Binomial(2, 0.5), 1)
cdf(PointMass(2), 2)
mean(vector([1, 2, 3])) + mean(Normal(4, 1))
variance(vector([1, 2, 3]))
variance(StudentT(3))
mean(MVNormal(vector([1, -1]), matrix([[1, 0.5], [0.5, 1]])))
covariance(MVNormal(vector([0, 0]), matrix([[1, 1], [1, 1]])))
solve(matrix([[2, 1], [1, 1]]), vector([5, 3]))
```

Use the installed `examples/rc2s/callables.siml` module for a complete source-bound example. It applies the native solve and collection mean to a fixed PointMass experiment. Read the module with `sl_read`, use capability `common_probability`, and pass `NULL` for the separate execute and report sources. The embedded store and snapshot labels are `results/rc2s-callables` and `rc2s-callables`. Supply a trusted local ledger path, start it, then run the one declared slot (slot 0). The retained bias for the declared target of 4 is zero within the solve tolerance. This draw uses zero random primitive transitions.

## Exercising the installed examples

Read the modules in examples/rc2 with sl_read. The normal example uses a rounded variance premise. The Gaussian example has correlated and singular scenarios. The conditional example binds two releases from a shared private latent parent; it does not release that parent. Binary and count regressions use registered stats::glm configurations with explicit family and link. The fit is a trusted operation on authenticated observed operands. A numerical coefficient is evaluated under its declared estimate target and establishes no confidence calibration. The earlier stats::lm and MASS::rlm contracts remain available.

Exact parameter domains, algorithm ceilings, consumption profiles and qualification dependencies are recorded with the RC2 review evidence. The full mathematical domains govern the language independently of these numerical limits.


## Common scientific metric evaluation

The installed `examples/rc3/CommonNormalMetrics.siml` module uses ordinary `common_probability` source and report requests. Each evaluation binds a source port and the exact reference for its scientific target. Scalar `bias`, `mse`, `rmse` and `mae` use complete eligible cohorts. A typed root-expectation template uses the existing squared-error contribution and population transformation. Missing required results withhold the complete-cohort point. A declared terminal failure remains distinct from interruption, unresolved evidence or an unavailable numerical result.

~~~simlang
Bias = bias(First.point)
Risk = rmse(First.point)
MeanSquare = mse(First.point, uncertainty = none)
Absolute = mae(First.point, uncertainty = none)
Staged = RootError(T = targets.location, fit = First.point, truth = reference(targets.location))
OtherBias = bias(Second.point, uncertainty = none)
Paired = paired_difference(Bias, OtherBias)
BiasMCSE = mcse(Bias)
RiskMCSE = mcse(Risk)
StagedMCSE = mcse(Staged)
PairedMCSE = mcse(Paired)
~~~

These declarations are executable in the installed example's `evaluate` block. Use `sl_read`, `sl_validate`, and the existing `sl_execute` and `sl_report` arguments. The example uses store `results/rc3-common-metrics` and snapshot `rc3-common-metrics`. A start and report with a fresh ledger leaves its outer units pending. The bounded qualification explicitly runs slots 0–2 once. Report evaluation consumes that verified prefix.

`paired_difference` uses distinct preceding eligible scalar bias evaluations with the same target, exact reference and ordered scenario roster. It pairs corresponding units and retains covariance. Separate `mcse` requests on registered fixed-iid direct Normal sample means give model-conditional empirical uncertainty. Bias and RMSE on the same admitted error record can share joint covariance, with sample covariance divisor R−1 and Monte Carlo divisor R. Numerical availability, model applicability and scientific claim scope are reported separately. One available replication can supply a point estimate while withholding sample covariance. At an observed zero risk, the RMSE derivative is unavailable. An observed zero standard error does not establish population zero variance.

A vector estimate and compatible exact target use one joint cohort. Vector `bias` returns ordered mean errors. Vector `mse` returns the full symmetric mean error outer-product matrix. Its contribution and uncertainty coordinates list the upper triangle in row order. Vector `rmse` returns the square root of mean squared Euclidean error and carries that mean as `quadratic_risk`. There is no division by vector dimension. `paired_difference` can subtract two compatible bias vectors on the same ordered units. The registered fixed-iid multivariate Normal model supports an exactly witnessed affine transformation of a released uniform row mean. `mcse` also requires complete retained records and exact reference alignment, and root-risk uncertainty requires both positive population risk and positive represented risk. The fixed weighted route uses the prespecified scientific measure and requires every scenario value. Its supplied-covariance arithmetic is a model preview with explicit premises. In particular, scenario labels or unequal replication counts do not establish independence. Qualified legacy testing, prediction, interval, bounded-reference and failure policies retain their original routes.
# Integrated common probability lifecycle

The installed `examples/rc4/IntegratedStudy.siml` combines conditional Normal observations, two uses of one shared auxiliary result, and a trusted observed-data binomial fit. The auxiliary operation reads the released `Z` vector. `gate` remains inside the generation graph. The fit uses the same fixed formula, observed operands and coefficient contract as the existing binomial logit adapter.

~~~~simlang
    fit = stats::glm(RFormula("y ~ x"), data = data(x, y), family = "binomial", link = "cloglog")
    operation Summary {
        output average : ℝ = mean(Z)
    }
        LocationMCSE = mcse(LocationBias)
~~~~

The example uses a mixture for the location estimate. Its report withholds MCSE because the registered direct Normal sample-mean contract does not apply to this conditional graph and shared producer.

```r
library(SimLang)
src <- sl_read(system.file("examples", "rc4", "IntegratedStudy.siml", package = "SimLang"))
ns <- "reference-guide"
revision <- "r1"
cap <- "common_probability"
store <- "results/rc4-integrated"
label <- "rc4-integrated"
live <- tempfile("simlang-live-")
resumed <- tempfile("simlang-resumed-")
seal <- tempfile("simlang-seal-")
dir.create(seal)
sl_execute(src, NULL, NULL, ns, revision, cap, store, label, live, "start")
sl_execute(src, NULL, NULL, ns, revision, cap, store, label, live, "run", slots = 1L)
anchor <- sl_snapshot(src, NULL, NULL, ns, revision, cap, store, label, seal, "seal", path = live)
sl_snapshot(src, NULL, NULL, ns, revision, cap, store, label, seal, "continue",
            path = resumed, anchor = anchor)
sl_execute(src, NULL, NULL, ns, revision, cap, store, label, resumed, "run", slots = 0L)
sl_report(src, NULL, NULL, ns, revision, cap, store, label, resumed)
```

Publish the completed prefix in a separate seal directory to reuse both units. The same revision, scientific definitions and randomization allocation prefix are required. The destination below requests a new metric from the already admitted `Second.point` port. It performs no generation or fitting.

```r
complete_seal <- tempfile("simlang-complete-")
dir.create(complete_seal)
complete_anchor <- sl_snapshot(src, NULL, NULL, ns, revision, cap, store, label,
                               complete_seal, "seal", path = resumed)
edited <- sub("LocationMCSE = mcse(LocationBias)", "LocationMAE = mae(Second.point)",
              rawToChar(src), fixed = TRUE)
edited <- sub("table(LocationBias, SlopeBias, LocationMCSE)",
              "table(LocationBias, SlopeBias, LocationMAE)", edited, fixed = TRUE)
sl_extend(src, charToRaw(enc2utf8(edited)), NULL, NULL, ns, revision, revision,
          store, store, label, "extend_retained", capability = cap,
          origin_snapshot_label = label, origin_path = complete_seal,
          origin_checkpoint_anchor = complete_anchor)$report
```

## Explicit resource limits and affine uncertainty

The optional `resources` argument of the common probability lifecycle binds a host work envelope to the same scientific plan. Pass the same named limits to validation, request binding, execution, report, inspection, export and snapshot operations. Use `origin_resources` and `resources` for compatible extension. The scientific declaration supplies the entire cohort. Each serial call still accepts at most 24 distinct slots.

The envelope uses exact nonnegative integers. `max_scenarios` (1–256), `max_units` and `max_streams` (1–1,000,000), `max_elements_per_unit` (0–4,096), `max_observations`, `max_elements`, `max_primitives`, `max_methods`, `max_shared`, `max_fits`, `max_attempts` (1–8) and `reserve_units` (0–1,000,000) are all required. Total work limits cover the conservative prospective bound across attempts. A zero reserve requests the exact roster capacity. A positive reserve includes the original declared units and is available for the composed single-scenario lineage. Appending requires the same explicit capacity and immutable allocation prefix. This resource contract authorizes no scientific audit replay. Ledger and seal format limits still apply.

For successive extensions, use `sl_extend` with `action = "extend_and_seal"`, an explicit reservation and `extension_seal_store`. Supply the complete set of pending appended slots within the existing dispatch bound. The predecessor must be complete and independently anchored. Each new seal binds the predecessor, the exact destination source and the appended event chain. It retains original receipt versions and issuing plans. Use `sl_snapshot(action = "restore_extension")` to reconstruct the report, or pass the new producer anchor as `origin_checkpoint_anchor` for the next strictly larger cohort. To inspect, publish or verify this report, pass `extension = TRUE` with `seal_store` and `snapshot_anchor`. Include `path` for live custody, where the append ledger must match the anchored boundary byte for byte. The existing one-hop extension and ordinary report modes remain available.

Under the explicit contract, source-derived applicability supports a finite affine expression of an authorized direct or shared mean of a nonempty scalar Normal observation vector with fixed scenario parameters. An MCSE still requires compatible references, the complete aligned admitted cohort, finite population moments under the registered conditional model and a regular transformation. Bias and compatible paired bias require a second moment, and MSE and RMSE require a fourth moment. Zero observed variation does not establish population degeneracy. Unsupported models and unresolved evidence withhold uncertainty. No-envelope calls retain their previously qualified scope.


## Dependent matrix construction in the common probability profile

`identity(n)` uses the existing call grammar and returns an ordinary Real
matrix with exact ones on its diagonal and zeros elsewhere. The mathematical
extent is a positive integer. This realization accepts exact verified extents
of 1 through 64 under the 4,096-cell bound. Available ordinary values alone
cannot supply a missing or unauthorized dependent extent. Row-major
realization follows Book II Chapter 9 and Book III Chapter 4. Book II Chapter
13 uses the identity matrix as a representative mathematical construction.

~~~simlang
identity(3)
identity(3)[:, 1]
identity(3) @ (1 + zero(3))
covariance(MVNormal(vector([1, 1]), matrix([[1, 0.6], [0.6, 1]])))
~~~

The strict-PD covariance profile keeps the exact decimal source matrix and
binary64 operand evidence separately. A bounded exact principal-minor
certificate and a checked entrywise enclosure prove represented PD before
factorization. Outside the certificate profile, membership can remain
unresolved. The exact dyadic route also permits represented singular and
rank-zero covariances. The factorization residual is a represented numerical
check. No native covariance-factor callable is introduced.

For an authorized verified 2D or 3D row array `X` with sample size `n`,
the vector row mean is `(transpose(X) @ (1 + zero(n))) / n`. A single
source-authored shared output can supply this vector to multiple compatible
methods. Their declared input shape, producer identity and authorization
are checked through the common execution path.

### Ordered independent response rows

The `common_probability` interface accepts a bounded, ordered product of
scalar laws. Each component has its own verified parameter record and consumes
its registered scalar sampler's primitive operands in row order. A single draw
binds the vector and its observation receipt. A separate repeat count is
outside this product profile.

```simlang
IndependentNormal(vector([0, 1, 2]), 1)
IndependentPoisson(vector([0, 1, 2]))
repeat_blocks(4, -1, 1)
```

`repeat_blocks(n, left, right)` requires an authorized positive even extent.
It constructs an ordered real vector with the first value repeated for the
first half and the second value for the second half. `IndependentRows(model,
mean, variance)` specializes a draw from an exact public scenario selector.
Code 1 uses independent Normal rows with the stated common positive variance.
Code 2 uses independent Poisson rows with positive represented rates obtained
by exponentiating the row predictors and requires the variance formal to be
one. Each rate retains its approximation provenance. Product-law queries
remain outside the native probability-analysis profile.

### Trusted fixed-design regression

In a reusable method with the authorized observed vectors `x` and `y`, use
the exact registered formula, column order and public model configuration.

```simlang
fit = stats::regression(RFormula("y ~ x"), data = data(x, y), model = model)
output point : Estimate(coefficients) = coefficients(fit)
output se : StandardError(coefficients) = model_standard_errors(fit)
```

The registered intercept-only formula is `"y ~ 1"`. Both estimates have
coordinates `(intercept, slope)`. The restricted slope is structurally fixed
at exactly zero. Its associated SE port contains only the estimated intercept
coordinate. Both ports bind the same effective fit receipt. Gaussian SEs use
the working-model residual scale and Poisson SEs use fitted information.
Withhold an unavailable SE independently of a valid point.

The Poisson profiles establish mathematical rank and finite-estimator
existence before fitting. The intercept-only model requires a positive total.
For the full model, the response-weighted predictor mean must be interior to
the range. In a two-level design this requires positive totals in both groups.
A convergence flag supplies numerical evidence after that test. Numerical
scope refusals and missing information remain distinct from mathematical
nonexistence.

`failure_rate(Method.point)` uses the full registered scenario cohort. It
counts terminal scientific dispositions once and withholds when pending or
unresolved cases prevent a complete denominator. Under the qualified
Gaussian fixed-design model, compatible linear coefficient maps can support
the existing scalar, joint and paired MCSE reducers when reference, cohort,
moment and regularity checks pass. Poisson coefficient MCSE is withheld.
Unconditional Poisson coefficient performance is withheld under a generating
law with positive probability of nonexistence. Statistical SE and MCSE have
separate scientific meanings and admission conditions.

### Scoped fixed-design regression inference

The common probability route resolves registered hypothesis targets alongside coefficient estimands. It checks a case's observed fit provenance before it projects individual coordinates. A coordinate SE refers to the estimated coordinate of that same fit. An intercept-only model has a structural zero slope and no estimated slope SE. Residual degrees of freedom use the observed row count and authenticated fitted rank. Nominal significance and confidence levels are exact source declarations.

Use these forms inside the bounded regression inference profile:

```simlang
slope_value = coefficient_coordinate(full, "slope")
slope_se = standard_error_coordinate(full, "slope")
df = residual_degrees_of_freedom(full)
t_value = slope_value / slope_se
p_value = 2 * cdf(StudentT(df), -abs(t_value))
```

A confidence interval uses ordered endpoints, the registered critical quantile and the associated slope SE. In the qualified independent fixed-design Gaussian model the Student t reference has exact finite-sample calibration. The Normal Wald reference uses the same estimate and SE with a Normal tail and critical value. Its calibration is approximate when the variance is estimated.

A Poisson likelihood ratio uses `likelihood_ratio_statistic(full, restricted)` on authenticated full and intercept-only log-link fits of the exact same balanced observed case. Its one-degree-of-freedom asymptotic upper tail can be expressed using `2 * cdf(Normal(0, 1), -sqrt(lr))`. Unsupported nesting, nonexistence of a finite fit and unresolved likelihood ordering keep explicit outcomes. A scenario guard with a `not_applicable()` branch selects the registered restricted fit without calling it outside its active family.

Inferential report requests operate on the complete registered applicable cohort. A size or power request requires independently established hypothesis classification. Inference failure rates use their own outcome contract. The applicable MCSE uses sample variance divided by the replication count. Paired contrasts preserve aligned contributions and covariance. A zero observed variance does not establish zero population uncertainty.

### Certified scalar evaluation and explicit successful cohorts

With the common-probability `certified_scalar_r1` evaluation profile, the same
author-defined method ports can feed `bias`, `mse` and `rmse` over the complete
eligible cohort or the explicitly successful cohort. An estimate with a proved,
registered mathematical domain failure has a resolved failure indicator and
no estimator value. Pending, unavailable or unresolved scientific operands
withhold the affected complete-cohort reduction.

```simlang
evaluate {
    OrdinaryBias = bias(Ordinary.point)
    RestrictedBias = bias(Restricted.point)
    RestrictedSuccessBias = bias(Restricted.point, cohort = successful)
    RestrictedFailure = failure_rate(Restricted.point)
    JointSuccessContrast = paired_difference(RestrictedBias, OrdinaryBias, cohort = successful)
    JointSuccessMCSE = mcse(JointSuccessContrast)
}
```

The paired form uses compatible base eligible evaluations. It recomputes the
contrast over their joint success event on the same identified units. A
missing reference does not change which methods succeeded. The report gives
the realized number of successes as the divisor and withholds an empty
selected cohort. The two-argument paired form continues to use the usual
eligible cohort. Book II's jointly available contract retains its separate
semantics.

Under this profile, a source-bound scalar exponential with an exact argument
in [-2, 0] can have a certified numerical enclosure. The reported representative
point remains a binary64 approximation when the reference is Bounded. The
interval for a numerical reference effect and the plug-in MCSE describe
different quantities. MCSE for successful cohorts is available only under a
verified fixed independent outer model, compatible references, sufficient
moments, positive conditioning probability and transform regularity. A
successful count of one cannot supply the selected sample variance. The
qualified hierarchical-count witness uses the original independent outer
replication and conditional observation graph.
