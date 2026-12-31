set -euo pipefail
phase="$1"
evidence="$A2_PILOT/evidence"
/usr/bin/time -v -o "$evidence/time-$phase.txt" \
  Rscript --vanilla qualification/a2-pilot/PILOT.R "$phase" "$evidence" "$A2_PILOT/library" \
  qualification/a2-r1/A2_MultivariateEstimatorComparison.siml 2>&1 | tee "$evidence/native-$phase.log"
