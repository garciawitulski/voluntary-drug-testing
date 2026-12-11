#!/usr/bin/env bash
# Runs the persistence analysis in order, or only the steps whose prefixes are given (bash persistence/run_all.sh p05 p08).
# Needs data/base_panel.parquet, which step 01 of the root pipeline writes (bash run_all.sh 01).
set -euo pipefail
cd "$(dirname "$0")"
export PERSISTENCE_ROOT="${PERSISTENCE_ROOT:-$(pwd)}"
export PIC_ROOT="${PIC_ROOT:-$(cd .. && pwd)}"
PYTHON="${PYTHON:-python3}"
if [ ! -f "$PIC_ROOT/data/base_panel.parquet" ]; then
  echo "data/base_panel.parquet is missing: run 'bash run_all.sh 01' at the root of the repository first" >&2; exit 1
fi
STEPS="p01_decisions p02_persistence p03_stay_decomposition p04_heterogeneity p05_expectations p06_uspa_rules p07_tables
p08_values p09_figures"
mkdir -p data output figures/png paper/tables
for s in $STEPS; do
  if [ "$#" -gt 0 ]; then
    want=0; for n in "$@"; do [ "${s%%_*}" = "$n" ] && want=1; done
    [ "$want" -eq 1 ] || continue
  fi
  echo "== $s"; start=$(date +%s)
  "$PYTHON" "code/$s.py"
  echo "   $(( $(date +%s) - start )) s"
done
