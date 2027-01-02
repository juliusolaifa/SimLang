# M1-S2a supplied balanced fitting and inference numerics

Qualification is confined to ordered predictors with equal blocks at
exactly −1 and +1 and the frozen A3/A4 sample sizes 20 and 40. Coefficient
axes have order (intercept, slope). The intercept-only slope is
structurally fixed at zero. A coefficient can remain available when its
associated SE is unavailable. Non-finite or incompatible carriers and
noninteger or negative counts are invalid. Exact full-model rank
deficiency and nonexistence of the finite Poisson MLE are terminal
scientific dispositions. A valid configuration outside the realized
design or the historical upper count bound of 4096 is unresolved.
[Book IV bounded profiles](https://github.com/juliusolaifa/SimLang-Execution/blob/4bf25f870b01f627a5acda1436beddf816824083/review/phase6-authority/12-bounded-native-fitting.md)

The balanced Gaussian fit uses equal group means for the intercept
and their half-difference for the slope. Residual scale uses the
group or common fitted means and residual degrees of freedom n−2 or
n−1. Diagonal covariance is residual variance divided by n. The
Poisson log-link optimum uses two positive group totals for the full
fit and a positive overall total for the restricted fit. Full diagonal
inverse information is one quarter of the sum of reciprocal group
totals. Restricted information is the overall total.

The supplied Gaussian Student slope interval calls the existing frozen
native Student quantile at 0.975 with the same fit's residual degrees of
freedom. Gaussian and Poisson Wald slope intervals use the standard
Normal critical value 1.959963984540054 at the registered 95% level.
The Poisson LR calculation binds both numerical fits to the same
supplied operand pair. Equal exact counts certify structural zero.
Unequal counts use the matching grouped likelihood with the factorial
terms cancelled. Near zero the positive series avoids subtractive
cancellation. For |delta| ≤ 1/4, the discarded terms beyond the 16th are
bounded by `2 * 0.25^34 / (34 * 33 * (1 - 0.25^2))` before multiplication
by the count total. A nonpositive or non-finite represented statistic
for unequal counts yields an unresolved result.

## Registered independent comparisons

Four previously verified A3 slots, 0, 4, 8 and 12, provide observed
ordered pairs and eight original R coefficient and SE references.
The extraction script reads archived data and existing comparison
witnesses. It calls neither an R optimizer nor a scientific generator.
The original A3 run is 53010193841 at source
`42a184dfd597da3dbe14658203616125c2d5d630`. SHA-256 fingerprints of
the original artifacts and the origin-specific observation and fit
receipts are retained with the supplied TSVs. Only observed x/y enter
the native fits.
[Original A3 verification](https://github.com/juliusolaifa/SimLang/actions/runs/53010193841/job/164137810012)

The frozen A3 comparator is `2e-8 * max(1, abs(reference))` for
coefficients and statistical SEs. Analytical fixtures additionally
require 3e-12 absolute/relative accuracy for Gaussian, Wald and
Student numerical quantities and the moderate Poisson LR case. The
near-equal LR fixture uses a 2e-12 relative tolerance with no large
absolute floor. These fixtures use exact group totals or balanced
dyadic responses with known residual sums. Deficiency, invalid
counts, finite MLE, structural-zero, unavailable SE and mismatched
observed-operand decisions are exact.

This increment qualifies supplied numerical candidates only. The
current CLI has no declared regression execution profile. Registered
row-law generation, typed source model registration and observed-operand
authentication, scientific admission, inference probabilities and
decisions, original-store fit custody and integrated A3/A4 evaluation
and reporting are separate open gates.
