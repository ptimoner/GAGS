# =============================================================================
# init.R - shared set-up for get_inputs.R (sourced at its start)
# Loads packages and helpers, reads the cities and the task config, selects the
# cities of this Slurm array task and creates the tmp input folder.
# Command-line arguments are those of sh/analysis.sh: [7] population cache,
# [8] GHS-UCDB footprint gpkg, [10] task id.
# =============================================================================

# libraries ----------------------------------------------------------------
library(sf)
library(dplyr)
library(terra)
library(elevatr)
library(glue)
library(rstac)
library(purrr)
library(stringr)
library(DBI)
library(duckdb)
library(isocountry)
library(tidyr)
library(landscapemetrics)
source("/UGA/R/functions.R")

log_error_file <- "/out/log_errors.txt"
no_green_space_file <- "/out/no_green_space.txt"

# Load cities and config file
cities <- st_read("/cities.gpkg")
# Config is just used to make sure the job array is correct
config_file <- read.csv("/config.csv")

# Check that city IDs match between config file and cities file
if (!all(config_file$ID_UC_G0 %in% cities$ID_UC_G0)) {
  stop("City IDs in config file and cities file do not match.")
}

# Get task ID
task_id <- as.numeric(commandArgs(trailingOnly = TRUE)[10])
message("Task ID: ", task_id)
config_file_task <- config_file[config_file$task_id == task_id, ]
cities_chunk <- cities[cities$ID_UC_G0 %in% config_file_task$ID_UC_G0, ]
message("Number of cities in this chunk: ", nrow(cities_chunk))

# Set up population cache directory
pop_cache_base <- commandArgs(trailingOnly = TRUE)[7]

# Create population cache directory if it doesn't exist
if (!dir.exists(pop_cache_base)) {
    dir.create(pop_cache_base, showWarnings = FALSE, recursive = TRUE)
}
message("Population cache directory: ", pop_cache_base)
# Create temporary directory for this task
tmp_dir <- file.path("/inputs")
# Remove if it already exists (from a previous failed run)
if (dir.exists(tmp_dir)) {
    unlink(tmp_dir, recursive = TRUE)
}
dir.create(tmp_dir, showWarnings = FALSE, recursive = TRUE)
message("Temporary directory created: ", tmp_dir)

# Path to the actual footprint of cities (used for clipping travel time rasters)
footprint_path <- commandArgs(trailingOnly = TRUE)[8]
footprint <- st_read(footprint_path)