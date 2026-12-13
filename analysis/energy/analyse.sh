#!/bin/bash
#
# analyse.sh - runs the whole energy analysis
#
# usage: analysis/energy/analyse.sh <frameworks dir> <output dir>
#   e.g. analysis/energy/analyse.sh frameworks analysis-out

if [ $# -lt 2 ]; then
  echo "usage: $0 <frameworks dir> <output dir>"
  exit 1
fi

SCRIPT_DIR=$(cd "$(dirname "$0")" && pwd)
INPUT=$1
OUT=$2
ALL="${OUT}/all-runs.csv"

set -e
mkdir -p "${OUT}"

echo "== collect"
Rscript "${SCRIPT_DIR}/collect-runs.R" "${INPUT}" "${ALL}"

echo "== framework reports"
Rscript "${SCRIPT_DIR}/framework-report.R" "${INPUT}" "${OUT}/frameworks"

# the sections do not depend on each other: one failing does not stop the rest
set +e
for section in a-energy-vs-time b-frameworks c-scaling d-noise e-explain; do
  echo "== ${section}"
  Rscript "${SCRIPT_DIR}/${section}.R" "${ALL}" "${OUT}/${section%%-*}" || echo "!! ${section} failed"
done

echo "== methodology"
Rscript "${SCRIPT_DIR}/methodology.R" "${ALL}" "${OUT}/methodology" "${INPUT}" || echo "!! methodology failed"

echo "done: results in ${OUT}"