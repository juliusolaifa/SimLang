# M1-S3C supplied Poisson LR decision ordering

For the admitted paired nested balanced two-group fits, let the exact
positive group totals be L and R and set t = L+R and d = |L−R|/t.
Under the frozen likelihood normalization the optimum deviance is
`t ((1−d) log(1−d) + (1+d) log(1+d))`. It is structurally zero for
equal totals. For unequal totals it is the positive series
`2t sum(d^(2k)/((2k)(2k−1)), k=1,…)`.
[Adopted likelihood convention](https://github.com/juliusolaifa/SimLang-Execution/blob/4bf25f870b01f627a5acda1436beddf816824083/review/phase6-authority/12-bounded-native-fitting.md)

Use outward binary64 interval arithmetic on the first 32 terms,
starting from the exact integer totals. The omitted tail is bounded by
`2t d^66 / (66×65×(1−d²))`. The lower bound drops this positive
remainder. Every elementary arithmetic result is moved to the next
outward floating point number. Nonnegative quantities remain
nonnegative below representable positive precision. Accepted group
totals are far below the exact binary64 integer limit. Positive totals
give d < 1, including the minimum-positive group case.

At exact registered alpha 0.05, the two-sided standard Normal cutoff
squared is the asymptotic chi-square-one LR cutoff. The independent
exact-rational verifier brackets that cutoff inside
[3.84145882069410, 3.84145882069415]. It brackets pi using Machin's
formula and the Normal integral using the alternating Taylor series.
It authenticates the threshold constants used by the Rust kernel.
Decide only if the entire likelihood enclosure is on one side of the
certified cutoff. An enclosure that overlaps the cutoff withholds.
Also withhold if the numerically represented tail gives a different
decision. An unrepresentable tail keeps its existing unresolved
numerical disposition. This contract only closes supplied mathematical
ordering. Public source-authorized inference additionally needs a
registered joint fit receipt and the hypothesis/role custody.

The finite qualifying controls include unequal exact totals close to
both sides, structurally equal totals, overlap and equality at bound
values, unequal-but-numerically-equal foreign operand attribution
refusals from S2a, exact rank and finite-MLE tests, normalized LR,
and represented probability underflow. The independent near-cutoff
totals are (40393,40952) and (31645,32140). Freeze exact decisions
before running the Rust candidate. Preserve the adopted A4 reference
tolerances for likelihood and probability. No stochastic units are
dispatched.
