#!/usr/bin/env Rscript
# -----------------------------------------------------------------------------
# Combine pop_vs_stats.csv from the original run and the fixed rerun
# (rerun replaces original for every city it contains), and compare old vs new
# for the rerun cities.
#
#   Rscript combine_and_compare.R [old_dir] [new_dir] [out_dir]
#
# Writes to out_dir:
#   pop_vs_stats.csv          combined, ready for summarise_pop_vs_stats.R
#   rerun_old_vs_new.csv      per city x definition, old vs new % missing
# -----------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
})

args    <- commandArgs(trailingOnly = TRUE)
old_dir <- if (length(args) >= 1) args[1] else "/home/users/t/timoner/test/20260707"
new_dir <- if (length(args) >= 2) args[2] else "/home/users/t/timoner/test/20261216_fix_no_barriers"
out_dir <- if (length(args) >= 3) args[3] else "/home/users/t/timoner/test/combined"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

old <- read.csv(file.path(old_dir, "pop_vs_stats.csv"), stringsAsFactors = FALSE) |>
  mutate(source = "original")
new <- read.csv(file.path(new_dir, "pop_vs_stats.csv"), stringsAsFactors = FALSE) |>
  mutate(source = "rerun")

# 1. Combine: rerun replaces original city by city ------------------------------
combined <- bind_rows(new, filter(old, !city_key %in% new$city_key))
write.csv(select(combined, -source), file.path(out_dir, "pop_vs_stats.csv"), row.names = FALSE)

# 2. Old vs new for rerun cities (total population, normal scenarios) ----------
city_pct <- function(d) {
  d |>
    filter(grepl("normal", scenario)) |>
    group_by(city_key, definition) |>
    summarise(pop_city = sum(pop_city), pop_missing = sum(pop_missing), .groups = "drop") |>
    mutate(pct_missing = 100 * pop_missing / pop_city)
}

cmp <- full_join(city_pct(filter(old, city_key %in% new$city_key)),
                 city_pct(new),
                 by = c("city_key", "definition"), suffix = c("_old", "_new")) |>
  mutate(change = pct_missing_new - pct_missing_old) |>
  arrange(desc(abs(change)))
write.csv(cmp, file.path(out_dir, "rerun_old_vs_new.csv"), row.names = FALSE)

# Cities planned for rerun but without new results
keys_file <- file.path(old_dir, "cities_rerun_keys.txt")
planned   <- if (file.exists(keys_file)) readLines(keys_file) else character(0)
missing_rerun <- setdiff(planned, new$city_key)

# 3. Print -----------------------------------------------------------------------
cat("\n=== Combined results ===\n")
cat("Original cities:", n_distinct(old$city_key),
    "| rerun cities:", n_distinct(new$city_key),
    "| combined:", n_distinct(combined$city_key), "\n")
if (length(planned)) {
  cat("Planned reruns:", length(planned), "| with new results:",
      length(intersect(planned, new$city_key)), "\n")
  if (length(missing_rerun))
    cat("  No new results (still using original):", paste(missing_rerun, collapse = ", "), "\n")
}
new_only <- setdiff(new$city_key, old$city_key)
if (length(new_only))
  cat("Cities only in rerun (new):", length(new_only), "\n")

both <- filter(cmp, !is.na(pct_missing_old), !is.na(pct_missing_new))
cat("\n=== Rerun cities: old vs new % missing (total pop) ===\n")
for (def in unique(both$definition)) {
  b <- filter(both, definition == def)
  cat(sprintf("\n-- %s (%d cities) --\n", def, nrow(b)))
  cat(sprintf("  median %% missing: old %.1f -> new %.1f\n",
              median(b$pct_missing_old), median(b$pct_missing_new)))
  cat(sprintf("  at 100%%   : old %d -> new %d\n",
              sum(b$pct_missing_old >= 99.9), sum(b$pct_missing_new >= 99.9)))
  cat(sprintf("  > 50%%     : old %d -> new %d\n",
              sum(b$pct_missing_old > 50), sum(b$pct_missing_new > 50)))
  cat(sprintf("  > 10%%     : old %d -> new %d\n",
              sum(b$pct_missing_old > 10), sum(b$pct_missing_new > 10)))
  changed <- filter(b, abs(change) > 1)
  cat(sprintf("  changed by > 1 point: %d cities", nrow(changed)))
  if (nrow(changed))
    cat(sprintf(" (lowest old %% among them: %.1f)", min(changed$pct_missing_old)))
  cat("\n")
}

cat("\nStill > 50 % after rerun:\n")
still <- filter(cmp, pct_missing_new > 50) |>
  transmute(city_key, definition,
            old = round(pct_missing_old, 1), new = round(pct_missing_new, 1))
if (nrow(still)) print(as.data.frame(still), row.names = FALSE) else cat("  none\n")

cat("\nWritten to", out_dir, ": pop_vs_stats.csv, rerun_old_vs_new.csv\n")
cat("Next: Rscript summarise_pop_vs_stats.R", file.path(out_dir, "pop_vs_stats.csv"), "\n")