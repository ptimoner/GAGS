#!/bin/bash
# =============================================================================
# analysis.sh - one Slurm array task (submitted by run.sh)
#   1. get_inputs.R (accessmodinputs image): inputs for the task's cities,
#      written to a unique tmp folder under data/inputs/tmp/
#   2. accessmod.R (AccessMod image): travel time and stats for every city
#      folder found there; accessmod.R deletes each city folder when done
# Arguments: the PARAM array built in run.sh (the task id is appended here).
# =============================================================================

# Start time
start=$(date +%s)

# Retrieve parameters
PARAM=("${@}")

# Parameters
CONFIG_FILE=${PARAM[0]}
GPK_FILE=${PARAM[1]}
GETINPUTS_IMAGE=${PARAM[2]}
ACCESSMOD_IMAGE=${PARAM[3]}
RUN_DIR=${PARAM[4]}
RESULTS_DIR=${PARAM[5]}
MAIN_TMP_DIR=${PARAM[8]}
PARAM[9]=$SLURM_ARRAY_TASK_ID

# Unique tmp folder for this task
TMP_DIR=$(mktemp -d "$MAIN_TMP_DIR/XXXXXXXX")
mkdir -p "$TMP_DIR"

# 1. Inputs (Overture, WorldCover, DEM, WorldPop)
apptainer run \
  -B $RUN_DIR:/UGA \
  -B $TMP_DIR:/inputs \
  -B $RESULTS_DIR:/out \
  -B $CONFIG_FILE:/config.csv \
  -B $GPK_FILE:/cities.gpkg \
  $GETINPUTS_IMAGE Rscript /UGA/R/get_inputs.R "${PARAM[@]}"

INPUT_DIR="$TMP_DIR"

# 2. AccessMod
# AccessMod working folder
TEMP_DIR=$(mktemp -d)

# Temporary GRASS database (AccessMod project) for this task
mkdir -p "$TEMP_DIR/dbgrass"
mkdir -p "$TEMP_DIR/cache"
mkdir -p "$TEMP_DIR/logs"

# Files to be binded
DATA_DIR="$TEMP_DIR"

echo "Launching Accessmod..."

apptainer run \
  -B $RUN_DIR:/UGA \
  -B $DATA_DIR:/data \
  -B $INPUT_DIR:/in \
  -B $RESULTS_DIR:/out \
  -B $CONFIG_FILE:/config.csv \
  --pwd /app \
  $ACCESSMOD_IMAGE Rscript /UGA/R/accessmod.R "${PARAM[@]}"

# End time
end=$(date +%s)

# Calculate elapsed time
elapsed=$(( end - start ))

# Convert to hours, minutes, seconds
hours=$(( elapsed / 3600 ))
minutes=$(( (elapsed % 3600) / 60 ))
seconds=$(( elapsed % 60 ))

echo "Time spent: ${hours}h ${minutes}m ${seconds}s"

# Clean up: the GRASS database of this task, and the task's tmp input folder
# if accessmod.R processed (and deleted) every city in it. City folders left
# there (AccessMod failed) are reused by the next run of the same cities.
rm -rf "$TEMP_DIR"
rmdir "$TMP_DIR" 2>/dev/null
