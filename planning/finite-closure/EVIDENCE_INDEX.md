# Reconciliation evidence index

## Original records

Original inventory rows ST03, ST15, ST26, ST31 and OP55 are in the Phase 5 requirements table. Their scoped retention and E7–E9/RP09 dependencies remain legible in the original records. The active register in this directory records the new dispositions. [Original requirements](https://github.com/juliusolaifa/SimLang/blob/bf0602f5539ab35ed1cbd0ce18a90a35ad31f45b/planning/phase5-closure/v0.1.0/REQUIREMENTS.tsv), [E10C review](https://github.com/juliusolaifa/SimLang/blob/bf0602f5539ab35ed1cbd0ce18a90a35ad31f45b/planning/phase5-closure/c7-6e10c/REQUIREMENT_DECISIONS.tsv), [frozen scope](https://github.com/juliusolaifa/SimLang/blob/1cda84b1247e3a8cb46cae62455648dfaa6e836b/planning/phase5-closure/c7-7/RETAINED_OBLIGATIONS.tsv)

## Adopted books

- Book I v0.4.1 at `2c66c329b5306e13939987e94a61680d5de8adbe`. [Adopted foundations](https://github.com/juliusolaifa/SimLang-Foundations/tree/2c66c329b5306e13939987e94a61680d5de8adbe)
- Book II v0.5.0-rc8 with the adopted editorial correction at `01b2ce76db129d47c4cc937dc9a6f8f6e287c9a3`. [Adopted language](https://github.com/juliusolaifa/SimLang-Language/tree/01b2ce76db129d47c4cc937dc9a6f8f6e287c9a3)
- Book III v1.0.0 at `47ff47a9b9100c2edc96b943152f07273c9cf11b`. [Adopted interpreter](https://github.com/juliusolaifa/SimLang-Interpreter/tree/47ff47a9b9100c2edc96b943152f07273c9cf11b)

## Qualified implementation and native evidence

| Evidence | Exact source and native receipts |
|---|---|
| Phase 4 corrected admission | Book III ch. 10 describes corrected I6A v0.1.1 canonical producer checking and the 23 scoped Phase 4 qualifications. [Phase 4 record](https://github.com/juliusolaifa/SimLang-Interpreter/blob/47ff47a9b9100c2edc96b943152f07273c9cf11b/10-verification-conformance.qmd#sec-qualification-phase-four) |
| Frozen .9196 | Commit `1cda84b1247e3a8cb46cae62455648dfaa6e836b`, manifest `95f66a430d71ab7922c9e737c00dba51d90494cba680c6b1286ab8cdb59cb353`. The E3C 96, E5D-R2 78 and E6C 108 focused assertions support structured errors, procedure/interval roles and SE association respectively. [Freeze qualification index](https://github.com/juliusolaifa/SimLang/blob/1cda84b1247e3a8cb46cae62455648dfaa6e836b/planning/phase5-closure/c7-7/FINAL_QUALIFICATION.tsv), [E3C](https://github.com/juliusolaifa/SimLang/actions/runs/52835945433/job/163557191667), [E5D-R2](https://github.com/juliusolaifa/SimLang/actions/runs/52835945433/job/163557191465), [E6C](https://github.com/juliusolaifa/SimLang/actions/runs/52835945433/job/163557191486) |
| M1 .9197 | Commit `df0a751b4ea32b54a2c279df5ea26c4bf19e1600`, manifest `a96962584db76b04280ad7d942aff9938b4d35471ef45513bc564a984e5dfe3b`. Actual original and rebound native Normal fixtures, independently checked sample moments, SEs, Student t endpoints/coverage, identity controls, recovery and custody. [R implementation](https://github.com/juliusolaifa/SimLang/tree/df0a751b4ea32b54a2c279df5ea26c4bf19e1600/SimLang/R), [integration](https://github.com/juliusolaifa/SimLang/actions/runs/52850053161/job/163605146770), [lifecycle](https://github.com/juliusolaifa/SimLang/actions/runs/52850053161/job/163605147066) |
| M2 .9198 | Commit `908e32cc5d312b0e8c04096a3742eed6066c822f`, manifest `45202c835638e552502385c96b8cf2cd86c4bdac539a0b36193a4903273b1463`. Q01–Q16 pass on the committed candidate with eleven qualifying native jobs across two attempts. The M1 integration job retried during the later attempt on the same source after the first attempt stalled in R setup. Includes native structured values, exact axes, per-estimator SEs, independent 161 PSD controls, signed errors and rechecked legacy routes, with local macOS and Linux package checks OK. [R implementation](https://github.com/juliusolaifa/SimLang/tree/908e32cc5d312b0e8c04096a3742eed6066c822f/SimLang/R), [native run](https://github.com/juliusolaifa/SimLang/actions/runs/52862845628), [M2 integration job](https://github.com/juliusolaifa/SimLang/actions/runs/52862845628/job/163648483311), [M2 native artifact](https://github.com/juliusolaifa/SimLang/actions/runs/52862845628/artifacts/18287423898), [independent verifier and controls](https://github.com/juliusolaifa/SimLang/tree/908e32cc5d312b0e8c04096a3742eed6066c822f/qualification/m2) |

Read-only reconciliation rechecked all 168 frozen, 175 M1 and 181 M2 committed package payloads, along with 189 payloads in the M2 evidence bundle. The archived Phase 5 verification retained fourteen separately passing jobs with 1,670 focused assertions. Assertion counts describe the scope of archived verification.

## ST31 read-only covariance SE verification

The live trace joins the covariance estimate and SE by variant, outer unit, producer, definition and observation fingerprint. Both original and rebound modules admit the three covariance SE coordinates (11, 12, 22) in each of four units. Independent arithmetic recomputed the sample covariance and all three SEs from the saved oracle observations. It matched all 24 values in each platform archive within the registered absolute scale-aware band `5e-12 * max(1, abs(reference))`. The maximum absolute discrepancy was `8.88e-16` for each platform. The recheck used saved values and did not invoke SimLang or an RNG. The original native verifier additionally checks the known arithmetic fixture and scientific identity controls.

| Platform | Archived trace SHA-256 | Saved independent numeric reference SHA-256 |
|---|---|---|
| Linux | `283d2786788a5b68e252fbb65becc0512178db565aeefbef9638e154dff5a5d9` | `7cbba10cc7d59373f783144effa7454c70844a6ad12cd02c92f595f5578bae69` |
| macOS | `d58c2d30920a88c831504347eb7cadbc2ef25970eeab17ba7fc89004cf0cc35b` | `eacb952a72b3b2e49d5c458c080af5aa25eae830be1d6a5b62e08ed8d782fa0d` |

Joint covariance of the estimator remains unqualified. The vector contains one sampling SE per supported entry.

## Separate RP09 evidence

Historical .9165 C7.6D produced 949/1,000 and 1,897/2,000 memberships in one original scenario, with registered outward widths 0.0668 and 0.0457. The two archived grids and 2,000 membership decisions were verified without execution. Both looks were nonterminal. The adaptive registration, exact stopping/cap and full custody remain required for an actual terminal qualification. [Historical native run](https://github.com/juliusolaifa/SimLang/actions/runs/52772036294), [frozen terminal scope](https://github.com/juliusolaifa/SimLang/blob/1cda84b1247e3a8cb46cae62455648dfaa6e836b/planning/phase5-closure/c7-7/MANDATORY_GATE_DISPOSITION.tsv)
