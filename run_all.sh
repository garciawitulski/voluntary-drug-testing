#!/usr/bin/env bash
# Runs every step of the first stage in order and then the paper's analysis (persistence/run_all.sh), or only the steps of the
# first stage whose numbers are given (bash run_all.sh 09 15).
set -euo pipefail
cd "$(dirname "$0")"
export PIC_ROOT="${PIC_ROOT:-$(pwd)}"
PYTHON="${PYTHON:-python3}"; RSCRIPT="${RSCRIPT:-Rscript}"
STEPS="01_build_base.py 02_expectations.py 03_prepare_ladders.py 04_ladders.R 05_dcdh_rps.py 08_descriptives.py
09_bootstrap.py 10_opener_passthrough.py 11_checks.R 12_persistence.py 13_dynamic.R 15_prediction.py 16_simulation.py
24_contrasts.py 25_seqtest_check.py 26_choice_set_diagnostics.py 17_fig_data.py 18_figures.R 23_power.py 19_values.py
22_tables_si.py"
mkdir -p "$PIC_ROOT/data" "$PIC_ROOT/output/samples" "$PIC_ROOT/figures" "$PIC_ROOT/paper/tables"
for s in $STEPS; do
  if [ "$#" -gt 0 ]; then
    want=0; for n in "$@"; do [ "${s%%_*}" = "$n" ] && want=1; done
    [ "$want" -eq 1 ] || continue
  fi
  echo "== $s"; start=$(date +%s)
  case "$s" in
    *.R) "$RSCRIPT" "code/$s" ;;
    *) "$PYTHON" "code/$s" ;;
  esac
  echo "   $(( $(date +%s) - start )) s"
done
if [ "$#" -eq 0 ]; then
  PYTHON="$PYTHON" bash persistence/run_all.sh
fi
