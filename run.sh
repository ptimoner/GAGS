#!/bin/bash
# =============================================================================
# run.sh - submit the whole pipeline as a Slurm job array
# Usage: bash run.sh <output_dir> <config.csv> [run_name]
#   config.csv: one row per city with columns ID_UC_G0, iso3, task_id
#   run_name:   results folder inside output_dir (default: YYYYMMDDHHMMSS)
#   One array task per task_id runs sh/analysis.sh (get_inputs + AccessMod).
# MODE=metrics bash run.sh ...: runs sh/metrics.sh instead (green-space
#   summary and metrics only, no AccessMod); use a new run_name.
# Images: $RUN_DIR/images/{accessmod,accessmodinputs}.sif by default, or set
#   ACCESSMOD_IMAGE / GETINPUTS_IMAGE to other paths.
# =============================================================================

# Check if argument is provided
if [ -z "$1" ]; then
    echo "Usage: $0 <output_directory> <config_file_path> [run_name]"
    exit 1
fi

# Check if directory exists
OUTPUT_DIR=$1
if [ ! -d "$OUTPUT_DIR" ]; then
    echo "Output directory $OUTPUT_DIR does not exist. Exiting."
    exit 1
fi

# Check second argument for csv file path
if [ -z "$2" ]; then
    echo "Usage: $0 <output_directory> <config_file_path> [run_name]"
    exit 1
fi

CONFIG_FILE=$2
if [ ! -f "$CONFIG_FILE" ]; then
    echo "Config file $CONFIG_FILE does not exist. Exiting."
    exit 1
fi

# City hulls with iso3 and task_id: cities_iso_task.gpkg next to the config
# (data/inputs/cities_iso_task.gpkg; R/make_remaining_config.R writes its
# config in the same folder)
DIR_CONFIG=$(dirname "$CONFIG_FILE")
GPK_FILE="$DIR_CONFIG/cities_iso_task.gpkg"


# Extract unique task IDs from CSV (column 3), remove quotes
TASK_ID=$(tail -n +2 "$CONFIG_FILE" \
          | cut -d',' -f3 \
          | tr -d '"\r' \
          | grep -v '^$' \
          | sort -u \
          | paste -sd, -)

TASK_ID=$(echo "$TASK_ID" | sed 's/^,*//; s/,*$//')
# Check if TASK_ID is empty
if [ -z "$TASK_ID" ]; then
    echo "No task IDs found. Exiting."
    exit 1
fi

# Script location
RUN_DIR=$(realpath $(dirname $0))

# Full pipeline (default) or metrics only
MODE="${MODE:-full}"
case "$MODE" in
    full)    TASK_SCRIPT="$RUN_DIR/sh/analysis.sh"; JOB_NAME="uga" ;;
    metrics) TASK_SCRIPT="$RUN_DIR/sh/metrics.sh";  JOB_NAME="uga_metrics" ;;
    *) echo "Unknown MODE=$MODE (full or metrics). Exiting."; exit 1 ;;
esac

# Is slurm management available (cluster)
if command -v sinfo >/dev/null 2>&1
then
  echo "Slurm Workload Manager is installed"
else
  echo "Slurm Workload Manager is not installed. Exiting."
  exit 1
fi

# Apptainer images (override with environment variables)
ACCESSMOD_IMAGE="${ACCESSMOD_IMAGE:-$RUN_DIR/images/accessmod.sif}"
GETINPUTS_IMAGE="${GETINPUTS_IMAGE:-$RUN_DIR/images/accessmodinputs.sif}"

# Check if images exist
if [ ! -f "$ACCESSMOD_IMAGE" ]; then
    echo "AccessMod image not found at $ACCESSMOD_IMAGE. Exiting."
    exit 1
fi

if [ ! -f "$GETINPUTS_IMAGE" ]; then
    echo "GetInputs image not found at $GETINPUTS_IMAGE. Exiting."
    exit 1
fi


# Results go to $OUTPUT_DIR/$TIMESTAMP (name of this run), Slurm logs to
# $RESULTS_DIR/slurm_reports/
TIMESTAMP="${3:-$(date +%Y%m%d%H%M%S)}"
RESULTS_DIR="$OUTPUT_DIR/$TIMESTAMP"
SLURM_DIR="$RESULTS_DIR/slurm_reports"
mkdir -p "$SLURM_DIR"


# A <cache>.lock folder left in the WorldPop cache by a killed task means
# the country's files may be incomplete: remove that country's cache so it is
# downloaded again (see worldpop_fill_cache() in R/functions.R).
# Do not submit a new run while another run is still downloading.
POP_CACHE_BASE="$RUN_DIR/data/inputs/pop_cache"
# Only proceed if the main pop cache folder exists
if [ -d "$POP_CACHE_BASE" ]; then
    # Loop over first-level subfolders (ISO3 folders)
    for iso_dir in "$POP_CACHE_BASE"/*/; do
        [ -d "$iso_dir" ] || continue          # skip if no folder matched
        iso_dir="${iso_dir%/}"                  # remove trailing slash

        # Check if any folder inside ends with .lock
        if compgen -G "$iso_dir"/*.lock > /dev/null; then
            rm -rf "$iso_dir"                   # remove entire ISO3 folder
        fi
    done
fi

# City footprint folder (used for clipping travel time rasters)
CITY_FOOTPRINT="$RUN_DIR/data/inputs/ghs_ucdb_theme_general_characteristics_globe_r2024a.gpkg"
# Check if exists
if [ ! -f "$CITY_FOOTPRINT" ]; then
    echo "City footprint file not found at $CITY_FOOTPRINT. Exiting."
    exit 1
fi

# Parent folder of the per-task tmp input folders (see sh/analysis.sh)
MAIN_TMP_DIR="$RUN_DIR/data/inputs/tmp/"
mkdir -p "$MAIN_TMP_DIR"
# Inputs left there by an earlier run are reused (get_inputs.R skips those
# cities). Empty this folder after changing the code, the release or the data.
N_OLD=$(find "$MAIN_TMP_DIR" -mindepth 2 -maxdepth 2 -type d | wc -l)
if [ "$N_OLD" -gt 0 ]; then
    echo "Note: $N_OLD city input folder(s) from earlier runs in $MAIN_TMP_DIR will be reused."
fi

# Slurm job configuration (per array task). Can be set from the environment,
# e.g. for very large cities:
#   JOB_TIME=24:00:00 PART_NAME=public-cpu JOB_MEM=60G bash run.sh ...
# ARRAY_MAX: maximum number of tasks running at once (empty = no limit)
JOB_TIME="${JOB_TIME:-4:00:00}"
PART_NAME="${PART_NAME:-shared-cpu}"
JOB_NTASKS=1
JOB_CPUS_TASK="${JOB_CPUS_TASK:-3}"
JOB_MEM="${JOB_MEM:-30G}"
ARRAY_SPEC="$TASK_ID${ARRAY_MAX:+%$ARRAY_MAX}"
# Count how many tasks
TASK_COUNT=$(echo "$TASK_ID" | tr ',' '\n' | wc -l)

# Set JOB_MAIL depending on count
if [ "$TASK_COUNT" -gt 5 ]; then
    JOB_MAIL="NONE"
else
    JOB_MAIL="END,FAIL"
fi

PARAM=()
PARAM[0]=$CONFIG_FILE
PARAM[1]=$GPK_FILE
PARAM[2]=$GETINPUTS_IMAGE
PARAM[3]=$ACCESSMOD_IMAGE
PARAM[4]=$RUN_DIR
PARAM[5]=$RESULTS_DIR
PARAM[6]=$POP_CACHE_BASE
PARAM[7]=$CITY_FOOTPRINT
PARAM[8]=$MAIN_TMP_DIR

echo "Submitting job with the following parameters:"
echo "CONFIG_FILE: ${PARAM[0]}"
echo "GPK_FILE: ${PARAM[1]}"
echo "GETINPUTS_IMAGE: ${PARAM[2]}"
echo "ACCESSMOD_IMAGE: ${PARAM[3]}"
echo "RUN_DIR: ${PARAM[4]}"
echo "RESULTS_DIR: ${PARAM[5]}"
echo "POP_CACHE_BASE: ${PARAM[6]}"
echo "CITY_FOOTPRINT: ${PARAM[7]}"
echo "MAIN_TMP_DIR: ${PARAM[8]}"
echo "MODE: $MODE ($TASK_SCRIPT)"
echo "SLURM: partition $PART_NAME, time $JOB_TIME, memory $JOB_MEM, $JOB_CPUS_TASK CPUs, max running: ${ARRAY_MAX:-no limit}"
# Count the number of items in the parameter array
NUM_JOBS=$(echo "$TASK_ID" | tr ',' '\n' | wc -l)
echo "NUMBER OF JOBS: $NUM_JOBS"

sbatch \
    --array="$ARRAY_SPEC" \
    --output="$SLURM_DIR/%A_%a.out" \
    --job-name="$JOB_NAME" \
    --partition="$PART_NAME" \
    --time="$JOB_TIME" \
    --ntasks="$JOB_NTASKS" \
    --mem="$JOB_MEM" \
    --cpus-per-task="$JOB_CPUS_TASK" \
    --mail-type="$JOB_MAIL" \
    "$TASK_SCRIPT" "${PARAM[@]}"
