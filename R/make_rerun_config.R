#!/usr/bin/env Rscript
# -----------------------------------------------------------------------------
# Build a run.sh config for the cities to rerun after the barrier fix:
# every city with > 10 % population missing in either definition.
#
#   Rscript make_rerun_config.R [pop_missing_by_city.csv] [threshold] [cities_per_task] [config_out.csv]
#
# Writes:
#   config_out.csv           same format as the run.sh config
#                            (ID_UC_G0, iso3, task_id, result, result_both);
#                            default: /home/users/t/timoner/UGA/data/inputs/remaining_cities.csv
#   cities_rerun_keys.txt    next to the input CSV, one ISO_ID per line
#                            (for moving old outputs)

# apptainer exec -B /home/users/t/timoner \
#   /home/users/t/timoner/images/accessmodinputs_v2.sif \
#   Rscript /home/users/t/timoner/UGA/R/make_rerun_config.R \
#   /home/users/t/timoner/test/20260707/pop_missing_by_city.csv 10 1
# -----------------------------------------------------------------------------

suppressPackageStartupMessages(library(dplyr))

args            <- commandArgs(trailingOnly = TRUE)
in_csv          <- if (length(args) >= 1) args[1] else
  "/home/users/t/timoner/test/20260707/pop_missing_by_city.csv"
threshold       <- if (length(args) >= 2) as.numeric(args[2]) else 10
cities_per_task <- if (length(args) >= 3) as.integer(args[3]) else 1
out_dir         <- dirname(in_csv)
config_path     <- if (length(args) >= 4) args[4] else
  "/home/users/t/timoner/UGA/data/inputs/remaining_cities.csv"

rerun <- read.csv(in_csv, stringsAsFactors = FALSE) |>
  filter(pct_missing_total > threshold) |>          # either definition
  distinct(city_key, city_id, iso3) |>
  arrange(iso3, city_id)

config <- rerun |>
  transmute(ID_UC_G0    = as.integer(city_id),
            iso3        = iso3,
            task_id     = (row_number() - 1) %/% cities_per_task + 1,
            result      = 0L,
            result_both = 0L)

write.csv(config, config_path, row.names = FALSE)
writeLines(rerun$city_key, file.path(out_dir, "cities_rerun_keys.txt"))

cat("Cities to rerun (>", threshold, "% missing in either definition):", nrow(config), "\n")
cat("Tasks:", max(config$task_id), "(", cities_per_task, "city per task )\n")
cat("Written:", config_path, "\n")
cat("        ", file.path(out_dir, "cities_rerun_keys.txt"), "\n")