#!/bin/bash
# Population inside city boundary vs AccessMod zonal stats.
# Usage (same first argument as run.sh):  ./pop_check.sh <output_directory>
# Place next to run.sh; pop_vs_stats.R goes in $RUN_DIR/R/.

if [ -z "$1" ] || [ ! -d "$1" ]; then
    echo "Usage: $0 <output_directory>  (same as run.sh)"
    exit 1
fi
OUTPUT_DIR=$1

# Same derivations as run.sh
RUN_DIR=$(realpath $(dirname $0))
TIMESTAMP="20260901"
RESULTS_DIR="$OUTPUT_DIR/$TIMESTAMP"
GETINPUTS_IMAGE="/home/users/t/timoner/images/accessmodinputs_v2.sif"
POP_CACHE_BASE="$RUN_DIR/data/inputs/pop_cache"
CITY_FOOTPRINT="$RUN_DIR/data/inputs/ghs_ucdb_theme_general_characteristics_globe_r2024a.gpkg"

for f in "$GETINPUTS_IMAGE" "$CITY_FOOTPRINT" "$RUN_DIR/R/pop_vs_stats.R"; do
    [ -f "$f" ] || { echo "Not found: $f. Exiting."; exit 1; }
done
for d in "$RESULTS_DIR" "$POP_CACHE_BASE"; do
    [ -d "$d" ] || { echo "Not found: $d. Exiting."; exit 1; }
done

mkdir -p "$OUTPUT_DIR/slurm_reports_check_pop"

sbatch \
    --job-name="pop_check" \
    --partition="shared-cpu" \
    --time="12:00:00" \
    --ntasks=1 \
    --cpus-per-task=1 \
    --mem="16G" \
    --output="$OUTPUT_DIR/slurm_reports_check_pop/pop_check_%j.out" \
    --wrap="apptainer run -B $RUN_DIR:/UGA -B $RESULTS_DIR:/out $GETINPUTS_IMAGE Rscript /UGA/R/pop_vs_stats.R"