# M1-S1 bounded fitting and closure reconciliation

Main adoption \`b26c1798072e521219bc33a29e240a90fd6ca0f8\` has the byte-identical
tree \`c313295fcd8f11bebcb983e070e007e8d9a61619\` of the qualified R2B head.
Scientific scope is governed by Book IV at
\`4bf25f870b01f627a5acda1436beddf816824083\`.
[Adopted M1 scope](https://github.com/juliusolaifa/SimLang-Execution/blob/4bf25f870b01f627a5acda1436beddf816824083/review/phase6-authority/07-adoption-and-m1-contract.md)
[28-row capability matrix](https://github.com/juliusolaifa/SimLang-Execution/blob/4bf25f870b01f627a5acda1436beddf816824083/review/phase6-authority/08-native-capability-matrix.tsv)

## Existing native execution

The native checker and realization preflight admit scalar Normal
generation. The governed consumer evaluator realizes scalar arithmetic,
mean, SD, square root, Student quantile and intervals from verified scalar
declarations and observed vectors. Evaluation implements eligible full
cohort bias, MSE, RMSE and closed interval coverage. It binds the exact
producer, target and port and reports withheld values when appropriate.
The initial A1-shaped path and complete serial closure are distinct.
[Native source gate](https://github.com/juliusolaifa/SimLang/blob/b26c1798072e521219bc33a29e240a90fd6ca0f8/native/crates/simlang-engine/src/source.rs#L2268)
[Native numerical lowering](https://github.com/juliusolaifa/SimLang/blob/b26c1798072e521219bc33a29e240a90fd6ca0f8/native/crates/simlang-engine/src/realization.rs#L697)

## Bounded A3/A4 operations

A3 uses the balanced ordered \`−1,+1\` design at sample sizes 20 and 40.
The adopted model registry requires four actual native fits for the
registered profile. The Gaussian full/restricted fit needs residual
rank, ordered coefficient axes, residual variance, associated statistical
SE and explicit unavailable-SE handling. The Poisson log-link fit
requires nonnegative integer responses in its admitted numerical
envelope, positive total for the restricted fit, and positive totals in
both groups for the full balanced fit. A zero group makes the finite full MLE
nonexistent. A restricted slope is exactly zero and structurally fixed.
[Bounded-fit authority](https://github.com/juliusolaifa/SimLang-Execution/blob/4bf25f870b01f627a5acda1436beddf816824083/review/phase6-authority/12-bounded-native-fitting.md)
[Frozen R adapter](https://github.com/juliusolaifa/SimLang/blob/ee38b7f630baa7f152c7fde92af88762432a3879/SimLang/R/regression-contract.R)

A4 requires same-fit coefficient and SE association, residual-rank
validation, Student and Wald inference for the Gaussian model, Wald for
Poisson and the bounded LR procedure on authenticated matched fits over
the same ordered observations. LR requires the registered likelihood
normalization, a separate structural-zero case and sign-indeterminate
withholding. Its chi-square-one reference is asymptotic. Model-based SE,
Monte Carlo SE and primary/descriptive Poisson performance have distinct
scientific dispositions.
[Frozen A4 source](https://github.com/juliusolaifa/SimLang/blob/ee38b7f630baa7f152c7fde92af88762432a3879/qualification/a4/A4_StatisticalInference.siml)

The native binder, row generator, method evaluation carriers and
contribution/report services currently lack the authenticated regression
and inference paths required for those profiles. Scalar Student intervals
and historical R acceptance cannot supply those missing native receipts.
A new standalone numerical kernel can qualify supplied arithmetic before
changing scientific dispatch. A3/A4 integrated acceptance also needs the
registered ordered row-law generator, fit value/port and producer
contracts, same-observation model comparison, structured failure-aware
evaluation and corresponding original-store custody.

## Final M1 dependencies

Complete M1 adds the other CL and SUP rows in the accompanying TSV, a
signed finite workload and runner registration, performance evidence and
the final owner adoption decision. Existing full-history R2B custody
does not demonstrate the separately registered indexed warm-restore
criterion. The bounded original fixtures here do not measure that
criterion, and no signed new measured workload or acceptance cap has
been inferred. The MASS and legacy R interfaces remain REF. Live RP09
dispatch and M2–M4 are outside this assignment.
[Adopted performance protocol](https://github.com/juliusolaifa/SimLang-Execution/blob/4bf25f870b01f627a5acda1436beddf816824083/review/phase6-authority/10-performance-qualification.md)
