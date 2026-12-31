# SimLang Standard Library Reference

Software version 0.0.0.9203, bounded R reference profile. This is package documentation for the candidate, separate from adopted language and mathematical specifications and from the live private reference.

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

The qualified library interfaces for density, mass, CDF, moments, sample variance, linear-system solving and covariance factors do not define new native callable signatures. Those signatures are reserved for separate owner review. Gamma, IndependentPoisson, general multivariate CDF and quantile, and general integration and optimization remain outside RC2.

## Exercising the installed examples

Read the modules in examples/rc2 with sl_read. The normal example uses a rounded variance premise. The Gaussian example has correlated and singular scenarios. The conditional example binds two releases from a shared private latent parent; it does not release that parent. Binary and count regressions use registered stats::glm configurations with explicit family and link. The fit is a trusted operation on authenticated observed operands. A numerical coefficient is evaluated under its declared estimate target and establishes no confidence calibration. The earlier stats::lm and MASS::rlm contracts remain available.

Exact parameter domains, algorithm ceilings, consumption profiles and qualification dependencies are recorded with the RC2 review evidence. The full mathematical domains govern the language independently of these numerical limits.
