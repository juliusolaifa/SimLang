# Phase 6 handoff evidence from RP09

These measurements come from the adopted original RP09 scenario `n=20, μ=0, σ=2` on the Linux R reference. They are a measured baseline for the already adopted Book IV qualification framework. They do not set a performance threshold or authorize work. Production is SimLang `0.0.0.9214` at `ee38b7f630baa7f152c7fde92af88762432a3879`. The controller is `944094d22bca54be2396e07f15df01a55de37e7a`. The package tree is `66c0f8a02c523af97a73e98a0a19958871182e6b`. [Qualified terminal publication](https://github.com/juliusolaifa/SimLang/actions/runs/53151714364/artifacts/18409022941) · [Adopted performance qualification framework](https://github.com/juliusolaifa/SimLang-Execution/blob/4bf25f870b01f627a5acda1436beddf816824083/p6-p0/10-performance-qualification.md)

## Measured R cost

The 33 autonomous blocks each produced 1,000 scientific attempts, 20,000 Normal observations, 40,000 primitive RNG transitions, 1,000 Student evaluations, 1,000 coverage contributions and 2,000 new ledger events. Measurements are elapsed wall seconds. The first autonomous worker ended at 4,000 and the last ended at 36,000. Each timed suboperation retains its original scope. Receipt validation, method, I/O and full-look timers overlap.

| Operation | N = 4,000 | N = 36,000 | Median of 33 | Sum of 33 |
| --- | ---: | ---: | ---: | ---: |
| Original worker process, including native invocation and external preparation | 733.390 | 1,227.440 | 882.350 | 30,078.750 |
| Native registered look | 719.890 | 1,194.231 | 858.900 | 29,391.395 |
| Typed Student evaluation | 562.137 | 430.381 | 430.381 | 14,734.618 |
| Normal sampling | 5.954 | 5.194 | 4.936 | 169.393 |
| Native starting full-ledger scan | 61.358 | 686.822 | 359.561 | 12,021.678 |
| Compact receipt validation, including overlapping calls | 31.165 | 155.804 | 88.394 | 3,051.480 |
| Event append, including validation and write | 13.455 | 12.074 | 11.778 | 396.021 |
| Checked event file write and publish | 0.876 | 0.786 | 0.816 | 27.215 |
| Inline independent unit checks and evidence | 8.673 | 6.930 | 7.195 | 241.700 |

Student evaluation varied from 296.162 to 618.185 seconds per block. It measures typed method realization, including the normal statistical/interpreter path, so it does not isolate the quantile function or one machine instruction. The starting scan varied from 58.262 to 734.367 seconds. It exceeded Student time in the terminal block, taking about 58% of the native look there. For all autonomous looks combined, the starting scan accounted for 12,021.678 seconds and the Student path 14,734.618 seconds within 29,391.395 native look seconds. The retained registered grid inversion was 0.001 s in the first autonomous block and 0.003 s in the terminal block at the recorded timer precision. The public next-look path delegates to a full trusted scan of ordered event files and its receipt validation. There were **1,254,000 derived starting-prefix event visits** across these 33 runs, based on one measured full scan per run and two events per completed prior unit. This derived count excludes report scans and byte-inventory checks. [Student method source](https://github.com/juliusolaifa/SimLang/blob/ee38b7f630baa7f152c7fde92af88762432a3879/SimLang/R/w2f-realization.R#L74) · [Next-look path](https://github.com/juliusolaifa/SimLang/blob/ee38b7f630baa7f152c7fde92af88762432a3879/SimLang/R/w4d-ledger.R#L165-L176) · [Full event validation](https://github.com/juliusolaifa/SimLang/blob/ee38b7f630baa7f152c7fde92af88762432a3879/SimLang/R/serial.R#L242-L263)

## Custody, checkpoint restore and report cost

| Measured quantity | Existing result |
| --- | --- |
| Complete store at N = 3,000 | 6,002 files, 12,585,111 logical bytes and 24,788,992 allocated filesystem bytes on that Linux runner |
| Complete store at N = 36,000 | 72,002 files including binding and header, 150,990,365 logical bytes, or about 144.0 MiB |
| Store growth over the 33 autonomous looks | 138,405,254 logical bytes. Adjacent autonomous measured increments ranged from 4,194,062 to 4,194,140 bytes per 1,000 new units |
| Sum of cumulative store sizes at the 33 retained looks | 2,768,197,065 logical bytes. This sum describes retained snapshot inputs and is separate from compressed upload size and hosting billing |
| Native anchored restore, prefix N = 1,000 / 2,000 / 3,000 | 29.380 s / 45.458 s / 62.692 s, each on its qualified historical verification job |
| Native report reconstruction, prefix N = 1,000 / 2,000 / 3,000 | 26.691 s / 43.426 s / 58.409 s |
| Native public publication and verification at N = 3,000 | 51.533 s publication, 51.473 s verification |
| Terminal complete native restore and public report stage | 2,296.198 s combined at N = 36,000. Retained timing gives no separate duration for each terminal suboperation |
| Terminal independent native receipt audit | 5.837 s for the new suffix. Terminal native audit process elapsed 2,306.23 s inclusive, with 20,256 assertions and zero scientific work |
| Terminal output sizes | Native public report 5,526,158 bytes, independent anchor 11,198,313 bytes, consolidated review ZIP 63,619,107 bytes |
| Terminal uploaded artifacts | Scientific execution 90,653,017 bytes. GitHub publication 122,414,542 bytes, which includes the consolidated review ZIP and standalone evidence copies |
| Native worker peak RSS | 244,100 KiB at N = 4,000, 562,396 KiB at N = 36,000, median 403,220 KiB across 33 workers |
| Terminal native qualification peak RSS | 986,916 KiB inclusive of terminal restore and public report operations |

Native publication and verification call qualified report reconstruction from the trusted store. Small-prefix timers separately show the cost of this repeated validation. The terminal combined measurement must remain distinct from an isolated report or checkpoint timing. The independently anchored live store passed terminal restore, report publication, report verification and postcheck of all 72,002 unchanged files. The W4 native single-file seal still permits at most 2,048 events, up to 32 MiB of total event bytes and 1 MiB per member. The existing public report readback has a separate 64 MiB byte limit. The accepted terminal route uses external anchored live custody and a native report, with the W4 seal boundary preserved. Neither carrying the archive nor verifying its hashes qualifies cross-build execution or a new seal format. [First-look custody](https://github.com/juliusolaifa/SimLang/actions/runs/53070218630) · [Second-look custody](https://github.com/juliusolaifa/SimLang/actions/runs/53074349751/job/164353074260) · [Third-look custody](https://github.com/juliusolaifa/SimLang/actions/runs/53083526870/job/164381554712) · [Terminal native qualification](https://github.com/juliusolaifa/SimLang/actions/runs/53151714364/job/164600537873) · [Seal and event limits](https://github.com/juliusolaifa/SimLang/blob/ee38b7f630baa7f152c7fde92af88762432a3879/SimLang/R/serial.R#L330-L386)

## Measured autonomous orchestration

The first A2 workflow was created at 04:28:18 UTC, and the terminal publication job finished at 15:31:45 UTC on 2027-01-01. The resulting A2 wall span was **39,807 s (11 h 03 m 27 s)**, including setup, orchestration, scientific work, retained evidence, terminal report and publication. All 33 exact-head workflows and all 99 original worker, qualification and publication jobs had successful GitHub conclusions.

| GitHub clock component | Across 33 runs |
| --- | --- |
| Workflow creation to original worker start | 215 s total, median 6 s, range 4–8 s |
| Worker end to independent-qualification start | 96 s total, median 3 s |
| Qualification end to publication start | 98 s total, median 3 s |
| Worker jobs | 33,449 s summed. The 3,370.25 s difference from the measured worker subprocess sum includes runner setup, dependency install, wrapper steps and artifact publication |
| Qualification jobs | 5,560 s summed, median 99 s. Terminal qualification took 2,429 s including heavy terminal validation and report work |
| Publication jobs | 500 s summed, median 14 s. The terminal publication step took 51 s end to end |
| Automatic successor creation | Each of the 32 successors was created 2–5 s before its parent publication job finished. Aggregate overlap was 111 s, already excluded by the direct campaign wall span |

The clock gaps measure coordination at this observed workload. They must remain separate from receipt/scientific validation, numerical evaluation, file I/O, dependency setup and archive costs. The register and independent publication checks made expected state transitions externally observable. Workflow-level concurrency, append-only registration and a create-only scientific dispatch fence protect the qualified one-scenario path. The campaign had zero retries or replays. The previously qualified deterministic checkpoint and refused-duplicate controls supply separate evidence for those behaviors. [First autonomous look](https://github.com/juliusolaifa/SimLang/actions/runs/53088485171) · [Observed successor](https://github.com/juliusolaifa/SimLang/actions/runs/53090062722) · [Terminal workflow](https://github.com/juliusolaifa/SimLang/actions/runs/53151714364)

## Use at the already adopted handoff

Preserve the same source, plan, logical task and RNG allocation identities, scope-limited admission, complete contributions, per-scenario stopping rule, authenticated predecessor references, verified outcome commitment and precise refusal semantics. Book IV and P6-P0 already call for separate profiles of cold verification, warm restore, repeated report work, numerical and method realization, scientific execution and scheduling. The final R evidence provides concrete comparison inputs to that existing protocol. Additional runs, hardware targets, storage backends and any performance claims require their separate authorizations. The evidence covers one exact R/Linux scenario through 36,000 units. It supplies no measured six-scenario scaling, 100,000-unit end-to-end timing, cross-host reproducibility or Rust/C++ speedup.

The reconciliation archive retains the two per-look measurement tables, raw source timing records in the unchanged terminal ZIP, published metadata, a timestamp reduction and the known historical failures. The eight backend boundaries maintain their original P6 dispositions. No R optimization or Phase 6 implementation was performed for this handoff. [Phase 6 custody and performance protocol](https://github.com/juliusolaifa/SimLang-Execution/blob/4bf25f870b01f627a5acda1436beddf816824083/p6-p0/05-execution-and-custody.md#rp09-bottlenecks-and-performance-evidence) · [Original eight backend boundaries](https://github.com/juliusolaifa/SimLang/blob/1cda84b1247e3a8cb46cae62455648dfaa6e836b/planning/phase5-closure/c7-7/AUTHORIZED_PHASE6_BOUNDARIES.tsv)
