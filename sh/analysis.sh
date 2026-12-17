#!/bin/bash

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

# Check if tmp folder exists, if so remove it to avoid issues with previous runs
TMP_DIR=$(mktemp -d "$MAIN_TMP_DIR/XXXXXXXX")
mkdir -p "$TMP_DIR"

# Run image with binded inputs and launch R script
  apptainer run \
  -B $RUN_DIR:/UGA \
  -B $TMP_DIR:/inputs \
  -B $RESULTS_DIR:/out \
  -B $CONFIG_FILE:/config.csv \
  -B $GPK_FILE:/cities.gpkg \
  $GETINPUTS_IMAGE Rscript /UGA/R/get_inputs.R "${PARAM[@]}"

# exit "Done with get_inputs_greenspaces.R"

# Debug
# mkdir -p "$RUN_DIR/data/inputs/tmp/${PARAM[7]}"
# INPUT_DIR="$TMP_DIR/${PARAM[9]}"
INPUT_DIR="$TMP_DIR"

# Count number of subdirectories in the temp directory
# SUBDIR_COUNT=$(find "$INPUT_DIR" -mindepth 1 -maxdepth 1 -type d | wc -l)
SUBDIR_COUNT=$(find "$INPUT_DIR" -mindepth 1 -maxdepth 1 -type d \
  -exec test -f "{}/dem.tif" \; -print | wc -l)

# Doesn't matter if doesn't match, as long as there is at least one subdirectory. Accessmod will process all subdirectories it finds.
# # Read nrow.txt and check if it matches the number of subdirectories
# NROW=$(cat "$INPUT_DIR/nrow.txt")
# if [ "$NROW" -ne "$SUBDIR_COUNT" ]; then
#     echo "Error: nrow.txt value ($NROW) does not match the number of subdirectories ($SUBDIR_COUNT). Exiting."
#     exit 1
# fi

# # If there are no subdirectories, exit with an error (commented because if
# we have inputs in other directories, Accessmod will process those, so it doesn't necessarily need to be in the new temp directory)
# if [ "$SUBDIR_COUNT" -eq 0 ]; then
#     echo "Error: No input found in $INPUT_DIR. Exiting."
#     exit 1
# fi

# ACCESSMOD
# Make a tempdir for Accessmod DB
TEMP_DIR=$(mktemp -d)

# # Make temporary directory for GRASS database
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

# Delete tmp dir
# rm -rf "$TMP_DIR"





