# Ordered fitted output prerequisite for A4 procedures

The original A4 method declares whole-fit coefficient and statistical-SE
ports as well as inferential ports. The ordered fit projection is shared with
the frozen A3 study. Book IV's bounded native fitting and inference contract
at `4bf25f870b01f627a5acda1436beddf816824083` requires a complete coefficient
vector, the exact associated fit and estimated-coordinate statistical SEs.

The checked `coefficients(fit)` output retains `Real(2)` in intercept/slope
order. The associated `model_standard_errors(fit)` output has two coordinate
positions with explicit estimated and fixed dispositions and an optional
represented SE for estimated coordinates. The source contract requires the
same already committed fit for both ports. The intercept-only slope remains
exact zero, fixed, and without an estimated SE. Neither projection invokes a
new fit.

Verification reuses the adopted native governed-fit fixture and exercises both
registered model families with scalar comparison outputs and the additional
fit projections. It inspects exact native candidate and commit links and
compares all projected values to independent balanced-design calculations.
It runs ordinary checking on the unchanged frozen A3 and A4 sources to locate
remaining gates. This prerequisite leaves native hypothesis procedures,
structured evaluation, and original A3/A4 acceptance open.
