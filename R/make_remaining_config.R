# =============================================================================
# make_remaining_config.R - status of a run and config for the cities left
# -----------------------------------------------------------------------------
# Run manually between two submissions of run.sh, to see how many cities are
# done or missing and to choose how many cities go in each Slurm task.
#
#   Rscript R/make_remaining_config.R <results_dir> <config.csv> <cities_per_task> [max_cities] [out.csv]
#
#   results_dir      a run folder created by run.sh (<output_dir>/<run_name>)
#   config.csv       the full city list of the run (ID_UC_G0, iso3, task_id),
#                    e.g. data/inputs/cities_iso_task.csv
#   cities_per_task  cities per Slurm array task in the new config
#   max_cities       optional: keep only the first N missing cities (0 = all)
#   out.csv          optional, default: remaining_cities.csv next to config.csv
#                    (run.sh expects cities_iso_task.gpkg in the same folder)
#
# Status of each city:
#   complete        every green-space definition with green space (metrics file
#                   written by get_inputs.R) has its 6 travel-time rasters,
#                   6 stats files and pop_breakdown.csv
#   no_green_space  listed in <results_dir>/no_green_space.txt and no results
#                   (cities whose downloads or queries failed are written to
#                   log_errors.txt instead and count as missing)
#   missing         anything else (not started, failed, or partial)
#
# Writes <results_dir>/city_status.csv (one row per city) and out.csv (missing
# cities with a new task_id), and prints a summary.
# Base R only: runs in either image or any R installation.
# =============================================================================

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 3) {
  stop("Usage: Rscript make_remaining_config.R <results_dir> <config.csv> <cities_per_task> [max_cities] [out.csv]")
}
results_dir     <- args[1]
config_path     <- args[2]
cities_per_task <- as.integer(args[3])
max_cities      <- if (length(args) >= 4) as.integer(args[4]) else 0L
out_csv         <- if (length(args) >= 5) args[5] else
  file.path(dirname(config_path), "remaining_cities.csv")
stopifnot(dir.exists(results_dir), file.exists(config_path), cities_per_task >= 1)

config <- read.csv(config_path, stringsAsFactors = FALSE)
config$city_key <- paste0(config$iso3, "_", config$ID_UC_G0)

scenarios <- c("65plus_lower", "65plus_normal", "65plus_upper",
               "under65_lower", "under65_normal", "under65_upper")

# Status of one definition: "complete", "partial" or "none" (no green space
# of this definition, i.e. no metrics file from get_inputs.R)
definition_status <- function(city_dir, def) {
  d <- file.path(city_dir, def)
  if (!file.exists(file.path(d, paste0("greenspace_city_metrics_", def, ".csv")))) return("none")
  needed <- c(file.path(d, paste0("travel_time_", scenarios, ".tif")),
              file.path(d, paste0("stats_", scenarios, ".csv")),
              file.path(d, "pop_breakdown.csv"))
  if (all(file.exists(needed))) "complete" else "partial"
}

# Cities reported without green space (file is appended to on every run)
ngs_file <- file.path(results_dir, "no_green_space.txt")
ngs_keys <- if (file.exists(ngs_file)) {
  l <- readLines(ngs_file, warn = FALSE)
  unique(regmatches(l, regexpr("[A-Z]{3}_[0-9]+", l)))
} else character(0)

status <- data.frame(city_key = config$city_key, ID_UC_G0 = config$ID_UC_G0,
                     iso3 = config$iso3, conservative = NA_character_,
                     wide = NA_character_, status = NA_character_,
                     stringsAsFactors = FALSE)
for (i in seq_len(nrow(status))) {
  city_dir <- file.path(results_dir, status$city_key[i])
  cons <- definition_status(city_dir, "conservative")
  wide <- definition_status(city_dir, "wide")
  status$conservative[i] <- cons
  status$wide[i]         <- wide
  defs <- c(cons, wide)
  status$status[i] <- if (any(defs == "complete") && !any(defs == "partial")) {
    "complete"
  } else if (status$city_key[i] %in% ngs_keys && all(defs == "none")) {
    "no_green_space"
  } else {
    "missing"
  }
}
write.csv(status, file.path(results_dir, "city_status.csv"), row.names = FALSE)

# Summary ---------------------------------------------------------------------
n <- nrow(status)
tab <- table(factor(status$status, c("complete", "no_green_space", "missing")))
cat("\nRun:", results_dir, "\nCities in config:", n, "\n")
for (s in names(tab)) cat(sprintf("  %-15s %6d  (%5.1f %%)\n", s, tab[[s]], 100 * tab[[s]] / n))
miss <- status[status$status == "missing", ]
if (nrow(miss) > 0) {
  partial <- sum(miss$conservative == "partial" | miss$wide == "partial")
  cat("  of the missing:", partial, "with partial results,", nrow(miss) - partial, "with none\n")
  top <- sort(table(miss$iso3), decreasing = TRUE)
  cat("  missing by country (top 10):",
      paste0(names(top)[1:min(10, length(top))], "=", top[1:min(10, length(top))], collapse = " "), "\n")
}

# New config for the missing cities -------------------------------------------
if (nrow(miss) == 0) {
  if (file.exists(out_csv)) file.remove(out_csv)   # no stale config left behind
  cat("\nNothing left to run.\n")
} else {
  if (max_cities > 0 && nrow(miss) > max_cities) miss <- miss[seq_len(max_cities), ]
  out <- data.frame(ID_UC_G0 = miss$ID_UC_G0, iso3 = miss$iso3,
                    task_id = ceiling(seq_len(nrow(miss)) / cities_per_task))
  write.csv(out, out_csv, row.names = FALSE)
  cat(sprintf("\nWrote %s: %d cities in %d tasks of up to %d cities.\n",
              out_csv, nrow(out), max(out$task_id), cities_per_task))
  cat("Next: bash run.sh <output_dir>", out_csv, basename(results_dir), "\n")
}
