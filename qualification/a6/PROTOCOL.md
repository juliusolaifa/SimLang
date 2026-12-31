# A6 predispatch protocol

The frozen three serial sources specify one Normal(1, 1) scenario, ten observations per unit, one shared mean, and mean and 0.8-shrinkage estimators of the same target. The seed, namespace, resource envelope and declaration key revision are fixed across all three stages. The planned plan identifiers are distinct. Compatibility is established by the allocator prefix and an authenticated source-pair relationship. The stage sources differ only in replication count and execution/report custody labels.

| Registered stage | Slots | New units | Previously completed units required | New observations | New primitive transitions | New shared means | New methods |
|---|---|---:|---:|---:|---:|---:|---:|
| 4 replications | 0–3 | 4 | 0 | 40 | 80 | 4 | 8 |
| 8 replications | 4–7 | 4 | 4 | 40 | 80 | 4 | 8 |
| 16 replications | 8–15 | 8 | 8 | 80 | 160 | 8 | 16 |

The qualified scalar Normal sampler consumes two primitive transitions per observation. The limits reserve 16 stream slots, allow one attempt per unit and cover the complete planned cohort. Retries, replacements, fits, independent optimization and scientific replay each have a zero budget.

`verify.R` performs native static planning, deterministic supplied-operand report checks and empty-ledger custody controls. `supplied.R` sends 16 fixed arrays through the qualified generator walk, shared mean and method evaluator, without passing them to the sampler. It runs the complete-cohort point reducers and tests the numerical MCSE kernels against separate base R covariance and delta calculations. These are supplied operand checks. The arrays have no qualified randomization receipts and cannot support native scientific MCSE admission or a sealed scientific result. The custody controls use separately initialized empty ordinary ledgers, including negative inputs, and have no scientific dispatch.
