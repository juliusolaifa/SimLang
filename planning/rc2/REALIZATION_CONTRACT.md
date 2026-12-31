# RC2 bounded realization contract

The mathematical domains are those in Book I v0.4.1 F2–F3, Book II v0.5.0-rc8 plus the adopted editorial revision, Chapter 9 and Chapter 10, and Book III v1.0.0 I4–I5. Exact membership precedes numerical covariance factorization. Numerical results on represented inputs do not by themselves establish exact or ideal-law scientific evidence.

| Operation | Initial numerical realization | Refusal or unresolved boundary |
|---|---|---|
| Arithmetic, indexing, arrays and finite index binders | Existing I4E kernels. Finite product uses the same scoped ordered fold as sum, initialized to one. | Existing carrier, shape and evaluator guards. No general integration or nested binders. |
| Sample mean, sample variance and sample SD | Existing mean, SD and two-pass variance with divisor n−1. Numeric finite vector of 2–4096 entries for variance and SD. | Incomplete, nonfinite or unavailable operands. Distinct from population moments. |
| Determinant, inverse, vector right-hand-side solve | Preserve historical exact witnesses. Square orders 1–16 use R LAPACK factorizations. Absolute entries at most 10^12 and reciprocal one-norm condition at least 2^-30 for inversion or solve. | Singular and ill-conditioned operations are refused or withheld. No repair. |
| PSD/PD covariance factor | Exactly symmetric dyadic covariance, order 1–4. Establish membership and rank by exact principal minors on a shared dyadic grid with integer entries of magnitude at most 512 and denominator at most 2^16. Use R Cholesky and triangular solve on the certified independent principal block. Check represented reconstruction residual. | Proven nonsymmetry or indefiniteness is invalid. Insufficient exact evidence and numerically unstable factorization are unresolved. Rank zero has an empty factor. |
| Real parameters | Keep original law, parameter expression, represented bits, operand values and per-item exactness. Reconstruct exact literal domain evidence. | Integer identity fields require exactness. An inexact boundary cannot establish deterministic consumption. No reference promotion from rounded inputs. |

| Law | Represented numerical profile | Primitive steps per sample | Algorithm identity |
|---|---|---:|---|
| Normal | Absolute mean ≤ 10^6, variance in [2^-30, 10^6] | 2 | normal-box-muller-represented-v1 |
| Bernoulli | Exact 0 or 1, or resolved interior probability | 0 or 1 | bernoulli-represented-grid-v1 |
| PointMass | Finite ordered scalar | 0 | scalar-point-mass-represented-v1 |
| StudentT | df in [0.25, 10^4] | 1 | student-inverse-cdf-v1 |
| MVNormal | Mean absolute coordinates ≤ 10^6, qualified PSD order 1–4 | 2 per covariance rank | factor-mvnormal-box-muller-v1 |
| Binomial | Exact trials 0–4096, resolved probability | 0 at deterministic cases, otherwise 1 | binomial-inverse-cdf-v1 |
| Poisson | Rate 0 or [2^-30, 1024] | 0 at exact zero, otherwise 1 | poisson-inverse-cdf-v1 |
| Uniform | Ordered endpoints with absolute values ≤10^6 and gap ≥2^-30 | 1 | affine-uniform-v1 |
| Exponential | Rate [2^-30, 10^6] | 1 | exponential-log1p-inverse-v1 |

The common graph reserves each draw's upper bound with the existing CMRG allocator. Scientific evidence records actual primitive numerators, consumption, algorithm, and law and parameter evidence. There is no implicit retry. Statistical inverse functions use the open CMRG grid. Discrete quantiles are checked against adjacent CDF values, with unresolved near-jump comparisons. Historical sampler algorithms retain their identities.

The library evaluates applicable scalar density or mass, CDF, finite interior quantile and moments. MVNormal mean and covariance use its realized descriptor. Density requires certified positive-definite covariance. StudentT mean, variance and fourth moment require df above 1, 2 and 4. Only adopted native callable conventions are used. Density and mass refer to different reference measures.

The source-bound graph uses explicit parent declarations, separate registered streams and authenticated observed values. Methods may read their bound observed projections and authorized public inputs only. The trusted regression scope uses fixed formula pattern y ~ x and aligned observed columns. Binomial logit and Poisson log-link IRLS fit the defined slope under a closed registration. Convergence and finite coefficients do not establish a calibration or consistency claim.

## R implementation references

Both discrete inverse contracts use the adjacent-CDF condition and explicitly handle R's ordinary numerical result as a represented candidate. The implementation calls the scalar functions without allowing their general host argument recycling. [R Binomial documentation](https://stat.ethz.ch/R-manual/R-patched/library/stats/html/Binomial.html) · [R Poisson documentation](https://stat.ethz.ch/R-manual/R-patched/library/stats/html/Poisson.html)

The covariance realization verifies symmetry and rank before calling Cholesky on a positive-definite principal block. It does not use LAPACK's numerical rank as mathematical membership evidence. The GLM receipt binds the family object, controlled formula, data, fit settings and dependency fingerprint. [R Cholesky documentation](https://stat.ethz.ch/R-manual/R-patched/library/base/html/chol.html) · [R GLM documentation](https://stat.ethz.ch/R-manual/R-patched/library/stats/html/glm.html)
