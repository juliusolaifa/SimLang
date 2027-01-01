# Student tail comparator correction

The first numerical comparison was retained as a failure. The absolute and
relative thresholds remain `2e-12 + 2e-10*abs(reference)`; the native numerical
implementation and frozen R package were not changed in response.

At `df=0.25`, default R `stats::qt(p,df)` for extreme upper probabilities
disagreed with both its negated small lower-tail counterpart and an independent
high-precision inversion. The input probabilities are exact binary64 values.

| Input upper probability | Native bits | Default R bits | Relative native error vs high precision | Relative default R error vs high precision |
| --- | --- | --- | --- | --- |
| `1-2^-20` | `449174c0543a25cc` | `449174c054545480` | `3.7204e-16` | `3.4922e-10` |
| `1-2^-32` | `479174c0543a25d0` | `479174c1f72c4680` | `1.1861e-15` | `1.4305e-6` |

The independent diagnosis uses mpmath 1.3.0 at 100 decimal digits and inverts
the Student survival probability
`I_(df/(df+t^2))(df/2,1/2)/2` by 360 bisection steps. A separate leading-tail
power formula provides a cross-check; both formulations use mpmath's beta
evaluation. The first candidate is two ULPs from the nearest high-precision
binary64 value. The negated lower-tail R evaluation has relative error about
`-1.5096e-14` in these two cases. These are high-precision numerical comparisons,
not directed-rounding enclosures or a general accuracy proof.

The retained diagnosis is `development/numeric-diagnosis/diagnosis.json`,
SHA-256 `9395f6b143e7bff444774655d58ba46377336dcef87b57815b46514f151cf15c`.
Its sibling Python/R scripts, raw outputs and README record the numerical
environment, inputs, source hashes and executable identity. The original
failed verifier is `development/native-verification-01/verification.json`.

Rounding in a CDF close to one can become a substantial relative error when
interpreted as a very small tail, and a small-degree-of-freedom inverse magnifies
that error. The observed pattern is consistent with that mechanism. The
diagnosis establishes the limitation of these reference evaluations; it does
not identify the exact internal R implementation step. Merely supplying
`lower.tail=FALSE` reproduces the inaccurate values in these cases.

The numerical boundary oracle therefore uses the specific formulation
`stats::qt(p,df)` for `p<=0.5` and `-stats::qt(1-p,df)` for `p>0.5`. The latter
subtraction is exact for these represented probabilities. It retains the
default R output for every available Student row, names the transformed input
and target, and reports default-route disagreements separately. Source-driven
method realizations still use their actual unchanged frozen R entrypoints and
original arguments. No registered scientific confidence, admission, or
continuation claim follows from this correction.
