#!/usr/bin/env Rscript
# -----------------------------------------------------------------------------
# Summary of pop_vs_stats.csv (population missing from AccessMod zonal stats).
#
#   Rscript summarise_pop_vs_stats.R [path/to/pop_vs_stats.csv]
#
# Writes next to the input file:
#   pop_missing_by_city.csv      one row per city x definition (65+, u65, total)
#   pop_missing_overall.csv      distribution + population-weighted share
#   pop_missing_by_country.csv   per ISO3
#   pop_missing_flags.csv        cities to inspect (negative, >10 %, >50 %)
# and prints the key numbers.
# -----------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
})

args   <- commandArgs(trailingOnly = TRUE)
in_csv <- if (length(args) >= 1) args[1] else
  "/home/users/t/timoner/test/20260707/pop_vs_stats.csv"
out_dir <- dirname(in_csv)

d <- read.csv(in_csv, stringsAsFactors = FALSE)

# 1. Collapse speed scenarios (lower/normal/upper) -----------------------------
# They should give the same unreached cells; record the spread to check.
by_group <- d |>
  group_by(city_key, city_id, iso3, definition, pop_group) |>
  # scenario_range must come before pop_stats is overwritten by its mean
  summarise(scenario_range = max(pop_stats) - min(pop_stats),
            n_scenarios   = n(),
            pop_city      = first(pop_city),
            pop_stats     = mean(pop_stats),
            .groups = "drop") |>
  mutate(pop_missing = pop_city - pop_stats)

scen_spread <- max(by_group$scenario_range, na.rm = TRUE)

# 2. One row per city x definition, with 65+, u65 and total --------------------
by_city <- by_group |>
  select(city_key, city_id, iso3, definition, pop_group, pop_city, pop_stats, pop_missing) |>
  pivot_wider(names_from = pop_group,
              values_from = c(pop_city, pop_stats, pop_missing)) |>
  mutate(pop_city_total    = pop_city_65plus + pop_city_u65,
         pop_missing_total = pop_missing_65plus + pop_missing_u65,
         pct_missing_65plus = 100 * pop_missing_65plus / pop_city_65plus,
         pct_missing_u65    = 100 * pop_missing_u65    / pop_city_u65,
         pct_missing_total  = 100 * pop_missing_total  / pop_city_total) |>
  arrange(definition, desc(pct_missing_total))

write.csv(by_city, file.path(out_dir, "pop_missing_by_city.csv"), row.names = FALSE)

# 3. Overall: distribution across cities + population-weighted share -----------
long <- by_city |>
  select(city_key, iso3, definition,
         starts_with("pop_city_"), starts_with("pop_missing_")) |>
  pivot_longer(-c(city_key, iso3, definition),
               names_to = c(".value", "group"),
               names_pattern = "(pop_city|pop_missing)_(.*)") |>
  mutate(pct = 100 * pop_missing / pop_city)

overall <- long |>
  group_by(definition, group) |>
  summarise(n_cities        = n(),
            pop_city        = sum(pop_city, na.rm = TRUE),
            pop_missing     = sum(pop_missing, na.rm = TRUE),
            pct_pop_weighted = 100 * pop_missing / pop_city,
            pct_mean        = mean(pct, na.rm = TRUE),
            pct_p10         = quantile(pct, 0.10, na.rm = TRUE),
            pct_p25         = quantile(pct, 0.25, na.rm = TRUE),
            pct_median      = median(pct, na.rm = TRUE),
            pct_p75         = quantile(pct, 0.75, na.rm = TRUE),
            pct_p90         = quantile(pct, 0.90, na.rm = TRUE),
            pct_p99         = quantile(pct, 0.99, na.rm = TRUE),
            pct_max         = max(pct, na.rm = TRUE),
            n_negative      = sum(pct < 0, na.rm = TRUE),
            n_over_10       = sum(pct > 10, na.rm = TRUE),
            n_over_50       = sum(pct > 50, na.rm = TRUE),
            .groups = "drop") |>
  mutate(group = factor(group, levels = c("total", "u65", "65plus"))) |>
  arrange(definition, group)

write.csv(overall, file.path(out_dir, "pop_missing_overall.csv"), row.names = FALSE)

# 4. By country (total population) ---------------------------------------------
by_country <- long |>
  filter(group == "total") |>
  group_by(definition, iso3) |>
  summarise(n_cities         = n(),
            pop_city         = sum(pop_city, na.rm = TRUE),
            pop_missing      = sum(pop_missing, na.rm = TRUE),
            pct_pop_weighted = 100 * pop_missing / pop_city,
            pct_median       = median(pct, na.rm = TRUE),
            pct_max          = max(pct, na.rm = TRUE),
            .groups = "drop") |>
  arrange(definition, desc(pct_pop_weighted))

write.csv(by_country, file.path(out_dir, "pop_missing_by_country.csv"), row.names = FALSE)

# 5. Flags: cities to inspect ----------------------------------------------------
# negative : edge noise (100 m cache vs 20 m layers) larger than the barrier effect
# > 50 %   : suspicious, e.g. the empty-barrier bug in get_inputs.R
#            (landcover set to 0 when no water/rail/runway layer exists)
flags <- by_city |>
  mutate(flag = case_when(pct_missing_total < 0  ~ "negative",
                          pct_missing_total > 50 ~ "over_50",
                          pct_missing_total > 10 ~ "over_10",
                          TRUE ~ NA_character_)) |>
  filter(!is.na(flag)) |>
  select(flag, city_key, iso3, definition, pop_city_total,
         pop_missing_total, pct_missing_total) |>
  arrange(flag, desc(abs(pct_missing_total)))

write.csv(flags, file.path(out_dir, "pop_missing_flags.csv"), row.names = FALSE)

# 6. Print ----------------------------------------------------------------------
fmt <- function(x, k = 2) formatC(x, format = "f", digits = k, big.mark = ",")
cat("\n=== pop_vs_stats summary ===\n")
cat("Input:", in_csv, "\n")
cat("Cities:", n_distinct(d$city_key), " | countries:", n_distinct(d$iso3), "\n")
cat("Max spread between speed scenarios (people):", fmt(scen_spread, 4),
    if (scen_spread < 1) "-> scenarios identical, as expected\n" else "-> CHECK: scenarios differ\n")

for (def in unique(overall$definition)) {
  cat("\n--", def, "--\n")
  o <- overall |> filter(definition == def)
  for (i in seq_len(nrow(o))) {
    cat(sprintf("  %-7s missing %s of %s people (%.2f %% pop-weighted) | city median %.2f %% [IQR %.2f-%.2f], p90 %.2f %%, max %.1f %%\n",
                o$group[i], fmt(o$pop_missing[i], 0), fmt(o$pop_city[i], 0),
                o$pct_pop_weighted[i], o$pct_median[i], o$pct_p25[i], o$pct_p75[i],
                o$pct_p90[i], o$pct_max[i]))
  }
  t <- o |> filter(group == "total")
  cat(sprintf("  cities: %d negative, %d > 10 %%, %d > 50 %%\n",
              t$n_negative, t$n_over_10, t$n_over_50))
}

cat("\nTop 10 cities by % missing (total population, conservative):\n")
print(by_city |>
        filter(definition == "conservative") |>
        slice_max(pct_missing_total, n = 10) |>
        transmute(city_key,
                  pop = round(pop_city_total),
                  missing = round(pop_missing_total),
                  pct = round(pct_missing_total, 2)),
      row.names = FALSE)

cat("\nFiles written to", out_dir, ":\n",
    " pop_missing_by_city.csv\n  pop_missing_overall.csv\n",
    " pop_missing_by_country.csv\n  pop_missing_flags.csv\n")


# apptainer exec -B /home/users/t/timoner \
#   /home/users/t/timoner/images/accessmodinputs_v2.sif \
#   Rscript /home/users/t/timoner/UGA/R/summarize_pop_stats.R \
#   /home/users/t/timoner/test/20260707/pop_vs_stats.csv