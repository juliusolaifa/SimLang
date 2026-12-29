# STL-R1 documentation qualification route

Preserved first increment: 1d52df144d883ddcec70198100a324d764f04c8e, branch feature/stdlib-reference-r1.

Native workflow run 52417270506 attempt 1 was cancelled after 15m37s. The logs show 97 verified source hashes, 76 R files, successful build/install, five reduced studies with 60 recorded units, then cancellation during inherited W1G3. No failed scientific assertion was observed and no overall PASS is claimed. Evidence: https://github.com/juliusolaifa/SimLang/actions/runs/52417270506/artifacts/18100788209

The dedicated docs/stdlib-reference-* branch family avoids the existing feature/** native trigger; the existing native workflow is unchanged. The new workflow fails closed if any path outside reference/ and its own workflow differs from the frozen W2H baseline. The reference and installed package identities are checked before rendering and before native execution.

The example qualification reuses the existing W2D3 runner unchanged, with its twelve reduced units, six coverage references, and incomplete/custody controls. It is not a full W2H requalification. The rendered HTML is retained as a private Actions artifact only; there is no deployment. Visual review remains separate from structural HTML checks. Future reference increments need their own reconciled qualified baseline and example coverage; this initial workflow is intentionally scoped to STL-R1.

Local commands (from a clean committed checkout): python3 reference/verify_scope.py; python3 reference/verify_reference.py; quarto render reference; python3 reference/verify_rendered.py.

Native run and rendering status must be taken from actual workflow logs, not inferred from this design record.

## R1 evidence and R2 candidate

R1 commit 84813c6037160f12332c5af2ff7636fdf0252ffb, run 52420291723 attempt 1: both jobs PASS, 159 W2D3 assertions, 12 reduced units, six coverage references, 8 entries, 96 links, 14 math elements and 3 negative link controls. HTML artifact 18101463663 SHA256 da4cd0eeb6af32684b125801adb3db269dbb912a7f0dd39ef1cdcbeaee357b82; native artifact 18101418974 SHA256 73e574b995a94fc0a0505809fc2714b7f1b55e8272ebb6a1d1c1f11a351b4ea6. The actual HTML archive digest was independently verified. Browser access in the review environment was blocked; human visual review remains open. No merge or publication authorized by these technical results.

R2 adds a separate scalar page, 20 registered forms (including the scalar sqrt form already discussed in R1), 18 control expressions, a focused native scalar replay, and HTML checks. The R1 native runner remains unchanged and is replayed in the same installed package. The frozen baseline and native scientific CI remain unchanged. R2 disposition is pending actual job logs.

## R2 evidence and R3 candidate

R2 commit b7a81936b7db9eb306088d5e95e230c0f5082e81 run 52421580427 attempt 1: 127 scalar assertions, 20 forms, 18 controls, 159 inherited W2D3 assertions, 5 HTML pages, 173 links, 24 scalar math elements. HTML artifact 18102407733 SHA256 89935279bb532be62c057a3f27bd0c37a6296ca191119c48efdad3f853ea991c; native artifact 18101059564 SHA256 eee89e1f0b93bf5a2a8249b7d7e189cc087b7fa3390d8115c0613886a4116929. Both jobs passed; human visual review still open.

R3 candidate adds the 13 additional I4C catalog forms, 17 focused controls including a supplied rank-three tensor. The R1/R2 native checks are retained. No generic tensor constructor, arbitrary tensor contraction or new runtime implementation. R3 status pending actual CI evidence.

## R3 evidence and R4 candidate

R3 commit 22cb01d19b2f8a266a9b29e960f21e7dbe3b19c3, run 52422701682 attempt 1: 135 array assertions, 13 forms, 17 controls; inherited 127 scalar and 159 W2D3 assertions; 6 pages, 221 local links. HTML artifact 18104310496 SHA256 12f3d3ba52ba8bec091a15803f8b7070d8c58ada9f21122f6f67172dbf76fac2; native artifact 18102303641 SHA256 90e651caea9209d266c1392f130d95464f0ad5b337f6b7d38af8c641d23977b8. Both jobs passed. Operator reported private deployment of R3; signed-in verification was pending in the reported update.

R4 candidate adds 11 law descriptors and 4 additional statistical forms, 10 control expressions and 6 bounded sampler batches. Native sampler and scientific qualification scope remain unchanged. No deployment until exact candidate is qualified and approved.

## R4 evidence and R5 candidate

R4 commit 0d9df5c239aa27df262b101e65ecb7d0d2a92717, run 52426325970 attempt 1: 92 probability assertions, 11 descriptors, 4 additional forms, 10 controls, 6 sampler batches; inherited 421 assertions; 7 pages, 275 local links. HTML artifact 18105656027 SHA256 14e65206740c5247a4eced377fe090c745055de7ebe478fefebbcb860287a5e7; native artifact 18103339779 SHA256 dab06145898fe218bf7e25a5ea803c39da28c68995ab5bd245bf621c15178976. Both jobs passed. Deployment approval and live verification are separate.

R5 candidate adds six role examples and three exact native study programs. Reuses W2B3 and W2C3 frozen runners, with inherited W1 estimation replay and W2D3 coverage; reduced cohorts only. No software implementation changes. R5 disposition pending actual CI logs.

## R5 evidence and R6 candidate

R5 commit 43c610bc8460b3103001fa711a7a2787f31f3c68, run 52427241846 attempt 1: 192 W2B3 and 113 W2C3 assertions plus inherited 513; 8 pages, 332 links, 6 role examples and 3 exact programs. HTML artifact 18105975976 SHA256 aa09d62f15f22ed65f269129fa7ab016345c26b359e0f69335156a7f5f22b601; native artifact 18106290786 SHA256 f16cf458df53476ef0940e38c7cc1387cffc280130e400df8d9fef3d56e6e05c. Both jobs passed. Deployment not verified here.

R6 candidate documents 14 native examples including explicit eligible/available cohorts, joint success, failure rate, completion bounds, and the registered custom RMSE and spread guard. Reuses R1–R5 runners and adds W2E3/W2F3 plus small deterministic reducer controls. Bias fixture is source-backed and the new check is reducer-only, not a fresh I6 end-to-end run. Paired and MCSE coverage deferred to R7. No implementation changes. Pending actual CI logs.

## R6 evidence and R7 candidate

R6 commit f6b22e2afc944fa19d4504157c6635abb8242818, run 52428745526 attempt 1: 19 deterministic performance assertions, 105 W2E3 assertions, 1157 W2F3 assertions (216 exhaustive fixed cohort cases); inherited 818 assertions, total 2099; 9 pages, 391 links. HTML artifact 18105693755 SHA256 6f06084049ab9626148bc6aa3e43253b3113e55b9dac786edfe9e0fc78894114; native artifact 18106780979 SHA256 c417601c851ff3e3597cb6a0e369d2994653ba8889e36d47d18ec4430f5c7c8f. Both jobs passed; live deployment not verified here.

R7 candidate documents five source-backed forms, deterministic paired-count/covariance/root-expectation examples and the inherited explicit I6C joint uncertainty profile. Adds bounded W1F4/W2E4/W2F4 replay and deterministic numerical checks. Testing and failure-aware comparisons remain point-only; no new software functionality, full campaign, or general uncertainty dispatch. The separate landing-page design is intentionally untouched. Pending actual CI logs.

## R7 evidence and R8A Wave 3 synchronization

R7 commit 4c546c9e3d59a29e275ecfb3d1198ffd1a931e87, run 52432197928 attempt 1: 44 focused uncertainty, 115 W1F4, 93 W2E4, 1563 W2F4 assertions, inherited 2099; total 3914, 10 pages, 446 links. HTML artifact 18105754459 SHA256 9bcd3506074535821227af17cabf8d8d9f13b1ddd850c98c4faa5513e7d9e5d0; native artifact 18108173095 SHA256 05ff2c57797ceae6008f8530f2fc3bd566c75aeac20b1970f23930ee63e82850. Both jobs passed. R7 remains an immutable Wave 2 reference candidate; live deployment not verified.

R8A combines frozen Wave 3 base 736c244fcee3e0ea8fbb6b91f0928578fe1c88a0 (0.0.0.9067) and exact R7 documentation ancestry. The allowlist now protects the entire Wave 3 package and scientific qualification tree. Historical entries retain their 0.0.0.9049 scope; the added chapter documents 18 source-backed examples and all nine exact Wave 3 source blocks. The full inherited reference suite and W3F integration runner are requested on the new base to establish compatibility once, not to repeat production experiments. Landing page and integrated editorial/index audit remain separate R8 work. No public deployment, no unapproved software changes.

## R8A evidence and R8B candidate

R8A commit f0e6eb456b5e2d1400b12c7a706cb2445f17462a, run 52435316101 attempt 1, passed both jobs: 3914 inherited plus 462 W3F assertions (4376 total), 113 source fingerprints, 92 R files, 11 pages, 541 links. HTML artifact 18108707813 SHA256 69b02a86b4a5a290c741d37d3e0c15fe8415762ffc35429ae65a6b627d697f6f; native artifact 18107974361 SHA256 7e97d0fa8c0a24ed698c55ce850899f37c167fa685f6cc59322ac8f30576b33f. R8B adds 99 indexed entries and reconciles all 60 S0D rows. It reuses R8A scientific evidence only after exact diff allowlist comparison, runs a new native catalog audit and renders all pages. Other branches retain the full native workflow. Editorial and visual integration plus deployment approval remain open.

### R8B first attempt and targeted correction

Run 52444141266 attempt 1, commit 7db361f45064bd1dc8f13e5cca8f07a4d29267ed: static source and index inventory checks passed, 13 pages rendered, 816 general local link checks passed, inherited rendered example checks passed. New exact string href assertion failed at scalar.qmd#scalar-add; native audit was skipped. No failed rendered artifact was retained. A likely cause is equivalent relative href spelling; actual failed HTML was unavailable for direct inspection. The correction compares exact resolved local HTML path and decoded fragment, with positive equivalent-relative URL controls and negative wrong-page, wrong-fragment, source-extension, escape, absolute, external, query and missing-fragment controls. Existing full-site link/anchor checks remain unchanged. Failure preserved; targeted requalification required.

## R8B corrected evidence and R8C editorial candidate

R8B corrected commit ea2b25d3468f1eb91e49e9d21696340df3bf1ca9, run 52444501384 attempt 1: both jobs PASS, 13 pages, 817 links, 99 exact resolved index links, 60 historical audit rows, 10 new native audit assertions, 4376 inherited assertions by exact input preservation. HTML artifact 18113052052 SHA256 122b4d9d1dcaa586fe5dd779a41fa955d0f09da57333d9e015e1e23fe3d1d232; native artifact 18112621860 SHA256 c54a7388944c66367768557d4b0e3a80e5541010e5b500e913fe96b78bd5ae12. Original failed run preserved.

R8C editorial source pass updates stale pending language, links the chapters, distinguishes historical and current reproduction commands, and corrects the initial operation register runner pointer to the actual W2D3 runner. The R8A native evidence and R8B index audit inputs remain unchanged except this corrected documentation metadata. A separate editorial verifier preserves all edited chapter code blocks, mathematical markup and explicit anchors and checks exact changed-file scope. The focused catalog audit is replayed, not the expensive study tests. The isolated Codex landing-page patch was not present in GitHub at inspection; no CSS, hosting or authentication changes are included. Visual integration and final deployment approval remain open.

## R8C closure and R9 Wave 4 synchronization candidate

R8C exact commit 497a31c4c8839e4004e5926ecc605988bbd8087f, run 52485569255 attempt 1, both jobs PASS; 10 edited pages, 121 code blocks, 192 math spans, 119 anchors preserved, 99 index entries, 13 pages, 827 links, 10 focused native catalog assertions, inherited 4376 assertions. HTML artifact 18128829346 SHA256 53aa909e2a912c7de40d49dd687cbfba08762c6124a3958bad2f5d61b0f67ee1; native artifact 18128818193 SHA256 54c9437c009422ccc8c82afd05e94a7c9cdd02d15de1725ca423842be1fd87eb. R8D live private deployment and signed-in verification reported by operator; local receipt not independently inspected here. Approved versioned landing overlay remains external to this documentation source and is not modified.

R9 frozen Wave 4 baseline 1f8f3a9cd65567cbcc650d3034a0aa36c3cd8428 (0.0.0.9082); W4E tested commit 23fe9f23e52bb573fff87b47a7d54ccddca83572, run 52488368032 attempt 1, job 162379997016, artifact 18130409376 SHA256 1f94e9f4e430ce1b219d52610d4b9d704a145cc180a17127bbe3c9e6de972d59; actual log 262 scoped assertions, 125 source hashes, 104 R files, 24 outer units, 12 scenarios, 36 streams, 11988 inner resamples, 30 evaluation/disposition references. The Wave 4 reference adds 14 source-backed forms and six complete blocks, yielding 113 index entries. Earlier examples and source identities preserved. Shared implementation changes (including W1G ledger, W2E realization, W2F contracts, W2G plan/ledger and W3B contracts/W3E report) justify bounded compatibility replay on the new version. The exact W3F integration runner is recovered from its frozen commit; W4E uses the current runner. No production campaign, actual first adaptive look or unrestricted scientific stopping is claimed. R9 qualification pending; private live site remains on Wave 3 until exact release approval.

## R9 closure and R10 Wave 5 synchronization candidate

R9 exact commit 0a5afe43796d504cbe7ccf4900948151354ec59f, run 52493836699 attempt 1, both jobs PASS; 4376 compatibility plus 262 W4E plus 10 catalog assertions = 4648 actually replayed native assertions, 125 hashes, 104 R files, 113 entries, 14 pages, 932 links. HTML artifact 18132133790 SHA256 525db318effb7018e741efdf81548fc9ab3146c212a0a4cb38b374c2d26faba3; native artifact 18133713717 SHA256 a7a454ab69c9b25faf283385b2da046dd1068a111d070d2d1326058d2788aeb5. R9 private live verification reported by operator; local receipt not independently inspected. Landing overlay remains external and unchanged.

R10 frozen Wave 5 baseline 19dcaf43fb2c9f53b4ccc62e76af276787090e77 (0.0.0.9091); W5E tested commit 3f4818411b13a047c4725927ab42f3143209b12f, run 52500834210 attempt 1, job 162422037856, artifact 18135423145 SHA256 457f001719a46a02605adfe6a2928c51129069f3346561a921aa6441aaf2f278. Actual log verifies 131 hashes, 110 R files, 95 final focused and 167 inherited rerun assertions, two origin datasets/methods, six destination units, two retained and four new datasets, two retained and ten new methods, twelve independent method references, three test-only cohort reductions, fresh-process restore, explicit origin audit and corruption refusal. 9000 destination slots are prospective only. R10 adds nine recognized source-request forms (not newly qualified public operations) and six exact source blocks, yielding 122 indexed entries. The only changed shared R source from the Wave 4 baseline is w1d-methods.R (optional selected-method path preserves default behavior); selected method-dependent W2D3/W2B3/W1F4 and W3F/W4E integration suites, W5E and catalog are replayed. Unrerun prior suites retain their historical R9 evidence, not fresh Wave 5 qualification. Exact prior integration runners recovered by frozen commit. No full campaign, scientific admission, parallel or native execute/report dispatch or cross-build migration claimed. R10 qualification pending; R9 remains live until exact release approval.
