# SimLang Standard Library Reference

Software version 0.0.0.9204, bounded R reference profile. This is package documentation for the candidate, separate from adopted language and mathematical specifications and from the live private reference.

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

A source-side moment boundary, a discontinuous comparison, or a numerical failure can withhold a result. The result retains its represented-law and approximation evidence. Pure evaluation grants no target, port or uncertainty admission. The reduced-rank covariance factor continues to serve MVNormal internally. Native factor result shape and Gamma, IndependentPoisson, multivariate CDF and quantile, and general integration and optimization remain outside this profile.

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
