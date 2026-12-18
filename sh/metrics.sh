#!/bin/bash
# =============================================================================
# metrics.sh - one Slurm array task of a metrics-only run (run.sh, MODE=metrics)
#   get_inputs.R with METRICS_ONLY=1: green-space queries, summary and metrics
#   only (no DEM, WorldPop, barriers or AccessMod). Write to a results folder
#   separate from the full run, then compare before copying anything over.
# Arguments: the PARAM array built in run.sh (the task id is appended here).
# =============================================================================

start=$(date +%s)

PARAM=("${@}")
CONFIG_FILE=${PARAM[0]}
GPK_FILE=${PARAM[1]}
GETINPUTS_IMAGE=${PARAM[2]}
RUN_DIR=${PARAM[4]}
RESULTS_DIR=${PARAM[5]}
MAIN_TMP_DIR=${PARAM[8]}
PARAM[9]=$SLURM_ARRAY_TASK_ID

# Unique tmp folder for this task (only empty city folders are created there)
TMP_DIR=$(mktemp -d "$MAIN_TMP_DIR/XXXXXXXX")

APPTAINERENV_METRICS_ONLY=1 apptainer run \
  -B $RUN_DIR:/UGA \
  -B $TMP_DIR:/inputs \
  -B $RESULTS_DIR:/out \
  -B $CONFIG_FILE:/config.csv \
  -B $GPK_FILE:/cities.gpkg \
  $GETINPUTS_IMAGE Rscript /UGA/R/get_inputs.R "${PARAM[@]}"

end=$(date +%s)
elapsed=$(( end - start ))
echo "Time spent: $(( elapsed / 3600 ))h $(( (elapsed % 3600) / 60 ))m $(( elapsed % 60 ))s"

rm -rf "$TMP_DIR"
