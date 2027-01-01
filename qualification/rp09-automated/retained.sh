#!/usr/bin/env bash
set -euo pipefail
base=$1
source qualification/rp09-first-look/download-second-input.sh
download_rp09_artifact 18373580325 ffd23e5b9ba8ef01f9a3c3217d7d8d85b32b861d40c982b77f99a41ff812c0a6   53068511055 a8948ad9f2dc57834e090060e386aabf5c816830 "$base/first"
third_head=980ff9c03e882102d394672170bec547db3d4761
third_run=53083526870
third_digest=sha256:122c01a04bf406d313347dbb3f1767bde9484ecfc5c100cd3413c5f238dfbb84
download_rp09_artifact 18379756608 "$third_digest" "$third_run" "$third_head" "$base/third"
download_rp09_artifact 18379368196 sha256:9c0f8dc9952f5a832cfaa76d52894a7dc2361ea1b406ce83f2103da9139fd45c "$third_run" "$third_head" "$base/third-anchor"
download_rp09_artifact 18379172450 sha256:2db68f007ba3ee978ad2ab774a3ec3cdf67079385a8c67e8e4178024a15b3a44 "$third_run" "$third_head" "$base/third-final"
python3 qualification/rp09-first-look/third.py issue "$base/third" "$base/anchor" "$third_run" "$third_head" 18379756608 "${third_digest#sha256:}" | tee "$base/result/independent-third.log"
anchor=THIRD_LOOK_BOUNDARY.json
cmp "$base/third-anchor/$anchor" "$base/anchor/$anchor"
cmp "$base/third-final/$anchor" "$base/anchor/$anchor"
printf '%s  %s\n' a31cf1739f4fe2ed0a35de0f4048cf5909e95397803acf11eb608a69f9b64f10 "$base/anchor/$anchor" | sha256sum -c
cp "$base/anchor/$anchor" "$base/result/"
cp "$base/third-final/public-report-verification.tsv" "$base/result/accepted-third-report.tsv"
cmp "$base/third-final/verified-prefix-before.json" "$base/third-final/verified-prefix-after.json"
install_rp09_build "$base/first" "$base/library" "$base/result"
grep -Fx 'Status: OK' "$base/first/inherited/r-cmd-check-linux.log" | tee "$base/result/inherited-package-check.log"
python3 qualification/rp09-first-look/custody.py refusal "$base/third" "$base/anchor/$anchor" "$base/result/external-custody-verification.json"
sha256sum "$base/anchor/$anchor" | awk '{print $1}' > "$base/result/accepted-boundary.sha256"
grep -Fx 'RP09.3 ANCHORED RESTORE AND PUBLIC REPORT PASS' "$base/third-final/VERIFICATION_PASS"
printf '%s  %s\n' 96bd45f3bd50489d69d81ffdbf9f39189d9baac462ddca7404609028d18eac15   "$base/third-final/rp09-third-look-public.rds" | sha256sum -c | tee "$base/result/inherited-native-report.log"
chmod -R a-w "$base/first" "$base/third" "$base/anchor"
python3 qualification/rp09-first-look/third.py verify "$base/third" "$base/anchor/$anchor" "$base/result/authenticated-third.json"
cmp "$base/third-final/verified-prefix-after.json" "$base/result/authenticated-third.json"
mkdir -p "$base/next"
python3 qualification/rp09-automated/original.py prepare "$base/third" "$base/anchor/$anchor"   a31cf1739f4fe2ed0a35de0f4048cf5909e95397803acf11eb608a69f9b64f10 "$base/next"
sha256sum "$base/next/predecessor/ACCEPTED_BOUNDARY.json"
chmod -R a-w "$base/next/live-store"
/usr/bin/time -v -o "$base/result/prospective-process.txt" Rscript --vanilla qualification/rp09-first-look/execute.R   "$PWD" "$base/next" "$base/library" campaign-static "$PWD/qualification/rp09-first-look"   "$base/next/predecessor" 3000 a31cf1739f4fe2ed0a35de0f4048cf5909e95397803acf11eb608a69f9b64f10   2>&1 | tee "$base/result/native-prospective.log"
test ! -e "$base/next/EXECUTION_PASS"
cat "$base/next/computational-accounting.tsv" | tee "$base/result/prospective-accounting.tsv"
cmp "$base/third/plan-identities.tsv" "$base/next/plan-identities.tsv"
cp "$base/next/allocation.tsv" "$base/result/prospective-allocation.tsv"
/usr/bin/time -v -o "$base/result/independent-native-resources.txt" Rscript --vanilla qualification/rp09-automated/native-audit.R   "$base/result" "$base/third" "$base/library" third 2>&1 | tee "$base/result/independent-native.log"
