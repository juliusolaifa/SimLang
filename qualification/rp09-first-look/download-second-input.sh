#!/usr/bin/env bash
set -euo pipefail

function download_rp09_artifact() {
  local id=$1 digest=${2#sha256:} run=$3 head=$4 destination=$5
  mkdir -p "$destination"
  gh api "repos/$GITHUB_REPOSITORY/actions/artifacts/$id" > "$destination.metadata.json"
  jq -e --arg run "$run" --arg head "$head" --arg digest "sha256:$digest" \
    '(.workflow_run.id|tostring)==$run and .workflow_run.head_sha==$head and .digest==$digest and (.expired|not)' "$destination.metadata.json"
  gh api --allow-escape-sequences "repos/$GITHUB_REPOSITORY/actions/artifacts/$id/zip" > "$destination.zip"
  python3 qualification/rp09-first-look/custody.py extract "$destination.zip" "$destination" "$digest"
}

function download_rp09_predecessor() {
  local path=$1
  local first_head=a8948ad9f2dc57834e090060e386aabf5c816830
  download_rp09_artifact 18373580325 ffd23e5b9ba8ef01f9a3c3217d7d8d85b32b861d40c982b77f99a41ff812c0a6 53068511055 "$first_head" "$path/first"
  download_rp09_artifact 18373062657 dbd83317f0d003d46fcfd2135a1c415f5b3a25d1277109003bf852017d7c2d30 53068511055 "$first_head" "$path/first-anchor"
  download_rp09_artifact 18372253826 ced7f840f9976a65d710ba5a2e17470d674a9ab3f2ecff45f7609c05601dcc37 53070218630 a0742e30755970e7a882cdabb8a3c9cc7e6f77bd "$path/first-final"
}

function install_rp09_build() {
  local original=$1 library=$2 log=$3
  mkdir -p "$library" "$log"
  printf '%s  %s\n' 0e11c4ea64f8a42c19fbaf3e4c9d61028ed5ae6e8ccbf415b33870a5270f5058 \
    "$original/SimLang_0.0.0.9214.tar.gz" | sha256sum -c | tee "$log/package-checksum.log"
  Rscript --vanilla tools/install_qualification_dependencies.R 2>&1 | tee "$log/dependencies.log"
  diff -u <(cut -f1-4 "$RUNNER_TEMP/simlang-dependencies.tsv") <(cut -f1-4 "$original/simlang-dependencies.tsv")
  cp "$RUNNER_TEMP/simlang-dependencies.tsv" "$log/"
  R CMD INSTALL --library="$library" "$original/SimLang_0.0.0.9214.tar.gz" 2>&1 | tee "$log/package-install-linux.log"
}

function manifest_rp09_result() {
  mkdir -p "$1"
  (cd "$1"; find . -type f ! -path './MANIFEST.sha256' -print0 | sort -z | xargs -0 -r sha256sum > MANIFEST.sha256)
}
