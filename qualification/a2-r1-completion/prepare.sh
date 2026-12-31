#!/usr/bin/env bash
set -euo pipefail

evidence="$RUNNER_TEMP/a2r1-custody"
mkdir -p "$evidence"
test "$(git -C candidate rev-parse HEAD)" = "$CANDIDATE_COMMIT"
test "$(git -C candidate rev-parse HEAD:SimLang)" = "$CANDIDATE_TREE"
test "$(git rev-parse HEAD:SimLang)" = "$CANDIDATE_TREE"
python3 candidate/tools/run_qualification.py --verify-only
printf 'workflow_commit=%s\ncandidate_commit=%s\npackage_tree=%s\nmanifest_sha256=%s\ntarball_sha256=%s\n' \
    "$(git rev-parse HEAD)" "$CANDIDATE_COMMIT" "$CANDIDATE_TREE" "$CANDIDATE_MANIFEST" "$CANDIDATE_TARBALL" | tee "$evidence/source-identity.txt"

failed_artifact=simlang-native-d1dc7f78d4d5fe57e06d7a4810376d7fb35e3fc2-1-a2r1
corrected_artifact="simlang-native-${CANDIDATE_COMMIT}-1-a2r1-static-recovery"
gh run download 52974033452 --repo "$GITHUB_REPOSITORY" --name "$failed_artifact" --dir "$RUNNER_TEMP/failed-custody"
gh run download 52975324159 --repo "$GITHUB_REPOSITORY" --name "$corrected_artifact" --dir "$RUNNER_TEMP/corrected-custody"
failed="$RUNNER_TEMP/failed-custody/simlang-evidence/d1dc7f78d4d5_pdu11xe6"
corrected="$RUNNER_TEMP/corrected-custody/simlang-evidence/cb02b8ef0ff9_nvqfvonu"
grep -Fx 'commit=d1dc7f78d4d5fe57e06d7a4810376d7fb35e3fc2' "$failed/source-identity.txt"
grep -Fx "commit=$CANDIDATE_COMMIT" "$corrected/source-identity.txt"
grep -Fx "manifest_sha256=$CANDIDATE_MANIFEST" "$corrected/source-identity.txt"
grep -Fx 'Status: OK' "$corrected/SimLang.Rcheck/00check.log"
printf '%s  %s\n' "$CANDIDATE_TARBALL" "$corrected/SimLang_0.0.0.9208.tar.gz" | sha256sum -c -
printf '%s  %s\n' "$CANDIDATE_MANIFEST" candidate/SimLang/inst/provenance/integrated-source.sha256 | sha256sum -c -
cp "$corrected/SimLang_0.0.0.9208.tar.gz" "$RUNNER_TEMP/SimLang_0.0.0.9208.tar.gz"

mkdir "$evidence/retained-failed" "$evidence/retained-corrected-empty"
cp "$failed"/a2r1-evidence/custody-ledger/*.rds "$evidence/retained-failed/"
cp "$corrected"/a2r1-evidence/custody-ledger/*.rds "$evidence/retained-corrected-empty/"
cp "$failed/source-identity.txt" "$evidence/retained-failed-source-identity.txt"
cp "$corrected/source-identity.txt" "$evidence/retained-corrected-empty-source-identity.txt"
(
    cd "$evidence"
    sha256sum -c - <<'SUMS'
d8357c1ed3cc0f38d1c308e5825dc300a3c91d989a8bd77b6eb7441f459cc2e8  retained-failed/header.rds
d25d39f860e0f85ce032e24e02f084f70f6780a93a85f27dce0623278c25ad98  retained-failed/e-000001.rds
66e22031045982042766ebe98ba5f0ca213cc9d08b3a958a34d982855bf86613  retained-failed/e-000002.rds
ca0f8238c705357a51948499e386c117884fdc0dc219f6164882e4354ea651d1  retained-failed-source-identity.txt
45b3ba3288f2c88f65356ddcd219d6c4bd4f50c83c17c1eea68d45211b55baf3  retained-corrected-empty/header.rds
97bcf98cae554be2c21ba80149e750edbbb79a58699de5258672f3ab309282bb  retained-corrected-empty-source-identity.txt
SUMS
)
