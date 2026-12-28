# W1C1 — Operation contracts v0.1.0

Parent SimLang 0.0.0.9003, operator-reported W1B3 native PASS (104 assertions). Candidate 0.0.0.9004. Book II rc8 chapters 4, 9 and 13 inspected; chapter 13 explicitly requires sample SD, quantile and interval contracts. The detailed new operation conventions are implementation proposals, not edits to the books.

The opt-in catalog extends 52 inherited signatures with three revision-r1 signatures. `sl_w1c_infer` uses the same static expression checker, with three new rules reachable only through the extended catalog. Default catalog, structural/semantic study elaboration, IR, numerical runtime and public interface are unchanged. No execution or scientific admission is permitted by this work. W1B study obligations remain pending until subsequent integration.

- sd(x): numeric rank-one vector, count >=2, sample divisor n-1. Unknown count unresolved; constant samples mathematically valid. No realization.
- quantile(D,p): lower generalized inverse of a CDF, initial finite-real profile only Normal(mean, variance>0) and StudentT(df>0), 0<p<1. Other law descriptors and endpoint requests are outside this profile, not universal language restrictions. Distribution parameter obligations remain. Open probability is unresolved for a merely declared Probability. No numerical backend or precision claim.
- interval(a,b): closed real interval, including singleton, ordered endpoints. Existing Set(Real) mathematical carrier; ordering checked using bounded exact rationals when available; otherwise unresolved. Not a scientific ConfidenceSet, no inferred nominal level.

Native tests: `python3 run_native.py` in extracted directory. `--verify-only` checks bundle and source hashes without R. Native runner uses isolated library and fixed registered tests; no RNG draws or scientific execution. R not available in preparation environment. Only static integrity has been verified here. Archive not a release.
