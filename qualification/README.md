# W1C3 Normal and Student quantiles v0.1.0

Parent W1C2 v0.1.1 (reported native 416 assertions, 52 cases). Original failure preserved separately. SimLang 0.0.0.9006 adds one opt-in R file; no inherited R changes.

Run `python3 run_native.py` on R >=4.5.2 with digest installed. `--verify-only` verifies hashes without R.

96 exact binary64 reference cases: 5 Normal configurations and 7 Student degrees of freedom, each at eight probabilities. Independent mpmath 70-digit Normal inverse erf and Student beta-tail bisection (200 steps). Empirical relative tolerance 5e-11; exact zero separately. No certified error bound. Native R execution pending. References and tests concern represented input, not exact decimal probability. Replayed law parameters require inherited exact evidence. Backend warnings, nonfinite values and unresolved zero are withheld. Only top-level quantile over inherited expressions; no arbitrary composition or scientific execution.
