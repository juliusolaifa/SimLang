# Authenticated likelihood and nesting boundary

## Scope and operands

Limit the first qualified comparison to the existing unweighted Poisson log-link full intercept-plus-slope model and restricted intercept-only model on the same ordered balanced two-group design. Reuse the registered validity checks and the trusted Poisson optimizer. The restricted subspace is embedded by keeping the intercept and fixing the slope to exact zero. Verify the active model dimensions 2 and 1 and the observed ranks. This certifies a dimension difference of one. Equal observation counts or an equal response hash alone cannot establish nesting or compatibility.

Both operands must be effective fit receipts for the exact plan, scenario, scientific unit, attempt and authenticated observation and operand versions. Validate their registered adapter and coordinate revisions, ordered model matrices, same row order and reference offsets, weights and exposure conventions, identical response carrier, family, link and normalization. This profile uses unit weights and no offsets or other transformations. Require distinct named full and restricted fit nodes in their expected roles. A response permutation, cross-unit result with identical numerical values, wrong rank, same-size nonnested design, changed model convention or stale fit receipt is a compatibility or custody refusal. Such a refusal happens before comparing values.

The finite full estimator in the balanced Poisson design exists exactly when both observed group totals are positive. The restricted estimator exists exactly when the combined total is positive. These cases remain explicit terminal scientific dispositions when independently identified by the qualified prefit validity check. Numerical range, optimizer failure, warnings, unmet regularity or missing likelihood evidence remain unresolved or numerical failures under the existing distinctions. Both likelihood operands require valid finite fits, and converged optimizer status does not itself certify the maximum objective value.

## Registered fitted quantities

For the inference-capable receipt, retain the likelihood convention `sum(y log(lambda) - lambda - log(y!))` and a finite represented log-likelihood value derived from the trusted fit on the identical observed rows. Preserve the final fitted means or an exact reconstruction of them from the registered predictors and fit, plus their numerical evidence and observed-operand identity. Both full and restricted likelihoods refer to the same normalization; use the same data-dependent factorial term only once when evaluating the difference. Public access to a host fit object or arbitrary host `logLik` calls is outside the proposal.

For each group of size m with positive total S, the mathematical optimum fitted mean is S/m. The independent reference uses the exact integer totals. Let S = S₋ + S₊. The ideal LR statistic is

```text
D* = 2 [S₋ log(2 S₋ / S) + S₊ log(2 S₊ / S)]
```

Its sign is mathematically positive for unequal group totals and zero for exactly equal totals. This follows from strict convexity of t log(t) for positive t. At any proposed fitted mean λ and optimum λ* > 0, the group objective shortfall is the nonnegative quantity `S_g [λ/λ* − 1 − log(λ/λ*)]`. Apply the corresponding one-group expression to the restricted fit. These give a closed-form check on the optimizer gap without a new optimization run. The actual paired fitted objective difference and the mathematical optimum difference are related by those signed gaps. Keep both evidence bases explicit.

Implement only the bounded likelihood and comparison evidence needed by the registered profile. Compute and qualify a conservative outward envelope for the comparison using exact sufficient statistics and bounded evaluations of the positive-rational logarithms. A finite fallback suitable for qualification range-reduces the arguments by powers of two, then sets u = (x − 1)/(x + 1) for x in [1, 2] and uses 2 times the sum of u^(2j+1)/(2j+1) for j = 0 through 31. The omitted tail is bounded by 2|u|^65/[65(1 − u²)], with |u| ≤ 1/3. Widen each represented arithmetic operation using an independently qualified outward rule, including the scale factor times the separately bounded log(2). The same narrow witness can check objective gaps at authenticated represented fitted rates. Verify the outward rounding and tail bounds on the exact installed backend; an empirical tolerance, default host convergence threshold or agreement between approximate implementations cannot supply such a certificate. If the projected fitted-rate or rounding error cannot be bounded on the registered domain, withhold rather than generalize the numerical backend. Existing centered arithmetic and fitted predictions can provide represented values separately from this witness.

## Ordering and decision gates

| Evidence | Disposition |
|---|---|
| Operands incompatible, not nested, structure or fitted receipt inconsistent | Reject the scientific comparison before tail evaluation. Preserve fit receipts and other valid outputs. |
| Finite MLE absent under the registered mathematical domain | Withhold LR result as a registered scientific failure, without an optimizer call for that fit. |
| Comparison enclosure wholly negative | The compared fitted objectives violate expected numerical ordering. Record numerical or contract failure according to the failed premise, with signed evidence. |
| Negative represented difference with a bound overlapping zero, or disagreement between authenticated fitted and reference evidence that cannot be resolved | Withhold as unresolved. Preserve the negative value and envelope. A nominal decimal tolerance never changes the sign. |
| Exact equality witness and both fitted likelihoods pass custody and optimum-compatibility checks | A certified structural zero can be represented as zero. The proof establishes equality independently of rounding. Absent that proof, an interval crossing zero remains unresolved. |
| Positive ordering verified and qualified finite accuracy | Use the available qualified nonnegative statistic and its approximation provenance. Evaluate the χ²₁ upper tail as twice the standard Normal lower tail at the negative square root. |
| Tail/decision at numerical boundary | Apply the registered strict comparison on its certified scope. Withhold an ideal decision if the evidence straddles the threshold. |

In all cases separate validity of evaluating the statistic, numerical realization, and calibration. The asymptotic χ²₁ reference assumes identifiable nested regular models, an interior null, and increasing fixed-design information in both groups. The finite balanced pilot does not establish those asymptotic errors to be negligible. No profile-likelihood interval or additional optimizer is required.
