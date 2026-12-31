# Proposed deterministic budget and fixture

The read-only diagnosis used zero fit calls, optimizer calls, scientific unit attempts and RNG transitions. The numbers below request a finite implementation qualification budget. Original A4 execution remains held.

| Meter | Deterministic qualification total | Original A4 held ceiling |
|---|---:|---:|
| Unique scientific units and attempts | 4 each | 32 each |
| Response arrays | 4 | 32 |
| Response rows | 80 | 960 |
| Primitives | 0 | 1,440 |
| Applicable native fit boundaries | 6 | 48 |
| Native host optimizer entries | at most 5, with 5 expected | at most 48 |
| Independent optimizer entries | 0 | 0 proposed |
| Inference procedure dispositions | 8, with 6 expected numerically available | 64 |
| Retries, replacement datasets, scientific replays | 0 each | 0 each |

The zero independent-optimizer ceiling uses balanced-design closed forms and base R distribution and likelihood calculations. The four previously supplied Q3 response arrays and eight retained A3-R1 fits are read and checked with their original receipt hashes. Six of those fit receipts supply A4's procedures across the four cases. Neither the receipt reads nor pure supplied-operand arithmetic registers a scientific unit. No historical regression may consume a fit under this proposal.

## D4 integration fixture

Use the existing A3-R1 deterministic PointMass vector execution protocol, with four scenarios, one n=20 unit each, fixed covariates −1 for the first ten rows and +1 for the second ten. The vector PointMass path has an allocation identity with zero sampling transitions. The generator is a test fixture and supplies no stochastic calibration witness. Inferential arithmetic and typed procedure evidence use the same profile as the frozen study. Scientific MCSE must remain withheld on this deterministic singleton evidence.

Let x be the ordered covariate and r be the alternating −1,+1 residual pattern within each group. These exact base-binary response vectors and declared reference values give the following expected checks.

| Unit | Deterministic response and slope truth | Expected dispositions |
|---|---|---|
| Gaussian null | y = 0.5 + (15/32)x + r, truth 0 | One full fit, positive SE, and two applicable procedures. The statistic lies between the Normal and t critical values. Wald rejects, Student retains. Student covers truth, Wald does not. This makes paired contrast orientation observable. |
| Gaussian alternative | y = 0.5 + (11/16)x + r/2, truth 0.5 | One full fit, two available procedures, both reject and both intervals cover truth. Known alternative membership exercises power routing. |
| Poisson positive | y = 1 on the lower group and 3 on the upper group, truth slope 0.5 | Both fits succeed. Compare Wald and LR, comparable full/restricted log likelihoods, numerical ordering and fixed restricted slope. Wald interval covers truth. |
| Poisson nonexistence | y = 0 on the lower group and 2 on the upper group, truth slope 0 | Full-fit validity rejects pre-optimizer. Restricted fit succeeds. Wald and LR retain terminal failure through the expected same-unit report disposition. No generated replacement. |

Register all six fit boundary slots before execution. The negative prefit case must trip the fixture check before any unauthorized optimizer entry, even if total budget remains. Its permitted restricted optimization still runs. Two Gaussian and two Poisson units consume exactly five expected host fits. Replay verifies the same outputs and sealed receipts without issuing any optimizer or sampler call. Use a two-unit prefix, verify the 4-event prefix, restore it and continue on a fresh ledger path. Verify the terminal 8-event snapshot and exported report. Record elapsed time, RSS, each fit boundary and host count, note actual ledger and checkpoint bytes and compare them with the existing trusted store limits. No new size threshold is introduced by this proposal. Stop on unexpected failure and preserve the prefix and attempted-work telemetry. Additional attempts require a separate owner decision.

The original pilot keeps the frozen bytes. It would use eight scenarios under the declared stochastic row laws, four replications each, at most 48 native fitting calls and 64 procedure evaluations. No part of the proposed custody fixture supplies A4 stochastic acceptance.

The fixture arithmetic ledger lists the signed slope statistic for Wald in all three valid cases. Its secondary probability is Student t for Gaussian and the chi-squared LR tail for Poisson. The LR statistic is computed separately from the group totals. These values were derived without fitting or scientific execution.

The deterministic PointMass plan counts four vector observations in the allocation inventory. The generated response vectors contain 80 response rows, counted separately during custody. The original row-law plan counts its 960 scalar response observations in the allocation inventory.
