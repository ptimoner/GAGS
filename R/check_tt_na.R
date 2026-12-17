#!/usr/bin/env Rscript
# For cities with ~100 % population missing, check whether their travel-time
# rasters are entirely NA.
#
#   Rscript check_tt_na.R [path/to/pop_missing_by_city.csv]
# City folders are expected next to the CSV (the pipeline's /out directory).

suppressPackageStartupMessages({
  library(terra)
  library(dplyr)
})

args    <- commandArgs(trailingOnly = TRUE)
in_csv  <- if (length(args) >= 1) args[1] else
  "/home/users/t/timoner/test/20260707/pop_missing_by_city.csv"
res_dir <- dirname(in_csv)

cities <- read.csv(in_csv) |>
  filter(pct_missing_total >= 99.9) |>
  distinct(city_key, definition, pct_missing_total)
message(nrow(cities), " city x definition combinations at ~100 %")

out <- lapply(seq_len(nrow(cities)), function(i) {
  key <- cities$city_key[i]; def <- cities$definition[i]
  files <- list.files(file.path(res_dir, key, def),
                      pattern = "^travel_time_.*\\.tif$", full.names = TRUE)
  if (length(files) == 0) {
    return(tibble(city_key = key, definition = def, scenario = NA,
                  n_cells = NA, n_values = NA, n_zero = NA, tt_max = NA))
  }
  bind_rows(lapply(files, function(f) {
    r <- rast(f)
    v <- values(r, mat = FALSE)
    ok <- !is.na(v)
    tibble(city_key = key, definition = def,
           scenario = sub("^travel_time_(.*)\\.tif$", "\\1", basename(f)),
           n_cells  = length(v),
           n_values = sum(ok),              # cells with a travel time
           n_zero   = sum(ok & v == 0),     # green space cells
           tt_max   = if (any(ok)) max(v[ok]) else NA_real_)
  }))
})

res <- bind_rows(out) |>
  left_join(cities, by = c("city_key", "definition"))

summary_city <- res |>
  group_by(city_key, definition) |>
  summarise(all_na = all(n_values == 0, na.rm = FALSE),
            max_values = max(n_values),
            max_zero   = max(n_zero),
            .groups = "drop")

write.csv(res, file.path(res_dir, "check_tt_na.csv"), row.names = FALSE)

cat("\nCities at ~100 % missing:\n")
cat("  travel time all NA     :", sum(summary_city$all_na %in% TRUE), "\n")
cat("  travel time has values :", sum(summary_city$all_na %in% FALSE), "\n")
cat("  no travel_time file    :", sum(is.na(summary_city$all_na)), "\n\n")
print(as.data.frame(summary_city |> arrange(all_na, city_key)), row.names = FALSE)
cat("\nDetail per scenario:", file.path(res_dir, "check_tt_na.csv"), "\n")