#!/bin/bash
# =============================================================================
# pop_check.sh - population inside each city footprint vs population in the
# AccessMod stats (R/pop_vs_stats.R). The difference is population with no
# travel time (cells on barriers or cut off from green space, plus edge losses).
# Usage: bash pop_check.sh <results_dir>
#   results_dir: one run folder, i.e. <output_dir>/<run_name> from run.sh
# Output: <results_dir>/pop_vs_stats.csv (resumes if interrupted); summarise
# it with R/summarize_pop_stats.R.
# Image: $RUN_DIR/images/accessmodinputs.sif, or set GETINPUTS_IMAGE.
# =============================================================================

if [ -z "$1" ] || [ ! -d "$1" ]; then
    echo "Usage: $0 <results_dir>  (a run folder created by run.sh)"
    exit 1
fi
RESULTS_DIR=$(realpath "$1")

RUN_DIR=$(realpath $(dirname $0))
GETINPUTS_IMAGE="${GETINPUTS_IMAGE:-$RUN_DIR/images/accessmodinputs.sif}"
POP_CACHE_BASE="$RUN_DIR/data/inputs/pop_cache"
CITY_FOOTPRINT="$RUN_DIR/data/inputs/ghs_ucdb_theme_general_characteristics_globe_r2024a.gpkg"

for f in "$GETINPUTS_IMAGE" "$CITY_FOOTPRINT" "$RUN_DIR/R/pop_vs_stats.R"; do
    [ -f "$f" ] || { echo "Not found: $f. Exiting."; exit 1; }
done
[ -d "$POP_CACHE_BASE" ] || { echo "Not found: $POP_CACHE_BASE. Exiting."; exit 1; }

SLURM_DIR="$RESULTS_DIR/slurm_reports_check_pop"
mkdir -p "$SLURM_DIR"

sbatch \
    --job-name="pop_check" \
    --partition="shared-cpu" \
    --time="12:00:00" \
    --ntasks=1 \
    --cpus-per-task=1 \
    --mem="16G" \
    --output="$SLURM_DIR/pop_check_%j.out" \
    --wrap="apptainer run -B $RUN_DIR:/UGA -B $RESULTS_DIR:/out $GETINPUTS_IMAGE Rscript /UGA/R/pop_vs_stats.R"
