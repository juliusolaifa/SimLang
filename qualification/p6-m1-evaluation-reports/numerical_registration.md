# Evaluation numerical registration

The primary sources, operand projection, fixed cohort denominators, and all
primary R comparison thresholds are unchanged. The native aggregate profile is
`exact-represented-mean-scaled-error-rmse-closed-membership-v1`. Its mean is the
nearest-even binary64 result of the exact sum of the already represented
per-unit error factors divided by the complete declared cohort count. Per-unit
subtraction remains represented binary64 subtraction. RMSE scales those signed
error factors before squaring; this does not register staged squared-error RMSE.

Before any candidate driver execution, a reducer-only check of the unchanged
frozen R 4.5.2 source found that `mean(c(1e16, 1, -1e16))` returns binary64
`3fd55aaaaaaaaaab` (approximately 0.33365885416666669). The nearest-even exact
represented mean is `3fd5555555555555` (approximately 0.33333333333333331).
Book IV, Chapter 3's reduction and numerical-qualification contract permits
proven exact accumulators over a finite domain, with independent cancellation,
tie, subnormal and range controls. The scientific bias functional is unchanged.

This named ill-conditioned component case is therefore retained as
`NumericallyDifferent` R characterization. It is excluded from R numeric-parity
success counts and must pass the independent Python Fraction/nearest-even
native invariant. All other registered component gates and all eight unchanged
primary source-matched R gates remain in force. No universal finite-input R
parity, ideal mathematical observation exactness, uncertainty or calibration
claim is made.

`qualification_profile.initial.json` retains the pre-characterization profile.
Local oracle attempt 01, its exact R result and the profile hash are retained in
the delivery evidence. Exact-head qualification regenerates all primary R
operands, the deterministic projection and this reducer-only oracle; it adds no
R sampling, primitive stream allocation or method execution. Its actual scalar,
coverage and membership reduction calls are counted separately.
