set -euo pipefail
phase="$1"
/usr/bin/time -v -o "$A1_ROOT/evidence/time-$phase.txt" \
  Rscript --vanilla qualification/a1-pilot/PILOT.R "$phase" \
  "$A1_ROOT/evidence" "$A1_ROOT/library" qualification/a1-r1/A1_EstimatorComparison.siml \
  2>&1 | tee "$A1_ROOT/evidence/native-$phase.log"
