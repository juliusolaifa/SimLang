# M1-S2b supplied A4 probability numerics

The frozen A4 source specifies the two-sided Gaussian Wald and Student
probabilities at the zero slope null, and the asymptotic `χ²(1)` upper
tail for the same-data Poisson likelihood ratio. Gaussian Student uses
the supplying fit's residual rank. Model and SE gates match the interval
candidate. The null coefficient and 0.05 threshold are fixed here. The
Wald and Student represented probabilities give a strict comparison at
0.05, retaining on equality. Poisson LR structural zero gives exact
probability one. For positive LR, a numerical probability candidate
can be returned while the decision remains withheld pending a certified
likelihood enclosure and its decision ordering. No scientific inference
port is admitted in this supplied-operand increment.
[Frozen A4 declarations](https://github.com/juliusolaifa/SimLang/blob/ee38b7f630baa7f152c7fde92af88762432a3879/qualification/a4/A4_StatisticalInference.siml)
[Adopted fitting and inference contract](https://github.com/juliusolaifa/SimLang-Execution/blob/4bf25f870b01f627a5acda1436beddf816824083/review/phase6-authority/12-bounded-native-fitting.md)

For Student, evaluate the existing incomplete beta survival fraction
directly. For Normal, compute the positive tail integral after scaling
by the greater of one and the absolute standardized statistic. Use
16-point Gauss–Legendre quadrature on half-unit panels over [0,48].
For |z| ≤ 1 the scaled exponent is −|z|u−u²/2. For |z| ≥ 1 it is
−u−u²/(2z²). The omitted normalized integral is bounded by the Gaussian tail
bound for the first case and exp(−48) for the second. Within complex
radius one of each panel midpoint, the integrand modulus is ≤ exp(1.5).
The Taylor remainder beyond degree 31 within that panel is therefore
at most exp(1.5)×(1/4)^32/(1−1/4). The positive quadrature weights sum
to the panel length, yielding at most 2×48 times that remainder for the
exact quadrature error. These analytic bounds exclude floating-point
rounding. Retain a nonzero normal binary64 probability or return an
unresolved result outside that numerical envelope.

Predeclared independent native comparisons use base R pnorm, pt and
pchisq on supplied operands. Check exact zero, signs, representability,
analytical contrast cases and the immediately adjacent binary64 values
around the represented decision threshold. For positive reference tails
the relative tolerance is 3e-12 with no absolute floor. P-values and
decision ordering remain distinct. The supplied reference script
generates only analytic fixture values and consumes no RNG transitions
or statistical fits.
