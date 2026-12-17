#!/usr/bin/env Rscript
# -----------------------------------------------------------------------------
# Population inside each city boundary vs population in the AccessMod zonal
# stats. Difference = population with no travel time (cells on barriers or
# cut off from all green space) plus an edge effect: the reference counts
# 100 m cells whose centre is in the footprint, AccessMod counts the 20 m
# (bilinear-reprojected) population masked at 20 m. On a sample of 52 cities
# this edge loss was ~1.2 % of the city population (median 1.25 %).
#
# Launched by pop_check.sh inside the get_inputs image, with the same binds as
# analysis.sh:  $RUN_DIR -> /UGA,  $RESULTS_DIR -> /out
#
# Sources (all from the pipeline):
#   population : /UGA/data/inputs/pop_cache/<ISO3>/2025_Population_100m/
#                pop_total.tif + pop_age_{65..90}.tif   (cache from get_inputs.R)
#                u65 = total - 65+, exactly as get_inputs.R
#   boundary   : /UGA/data/inputs/ghs_ucdb_..._r2024a.gpkg (CITY_FOOTPRINT in
#                run.sh; city_boundary.shp was cut from it), matched on ID_UC_G0
#   stats      : /out/<ISO3>_<ID>/{conservative,wide}/stats_<scenario>.csv
# Output       : /out/pop_vs_stats.csv  (resumes if interrupted)
# -----------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(sf)
  library(terra)
  library(dplyr)
})

results_dir    <- "/out"
pop_cache_base <- "/UGA/data/inputs/pop_cache"
footprint_path <- "/UGA/data/inputs/ghs_ucdb_theme_general_characteristics_globe_r2024a.gpkg"
pop_subdir     <- "2025_Population_100m"          # pop_year _ pop_project _ pop_res
age_codes_65pl <- c("65", "70", "75", "80", "85", "90")
out_csv        <- file.path(results_dir, "pop_vs_stats.csv")

print(out_csv)

footprint <- st_read(footprint_path, quiet = TRUE)
sf::sf_use_s2(FALSE)

# Population column in AccessMod's zonal table (r.univar -t calls it "sum")
stats_sum <- function(f) {
  st <- read.csv(f)
  col <- intersect(c("sum", "popSum", "pop_sum"), names(st))[1]
  if (!is.na(col)) return(sum(st[[col]], na.rm = TRUE))
  if (all(names(st) %in% c("city_id", "iso_code"))) return(0)  # empty placeholder from accessmod.R
  stop("no population column in ", f, " (columns: ", paste(names(st), collapse = ", "), ")")
}

city_keys <- basename(list.dirs(results_dir, recursive = FALSE))
city_keys <- city_keys[grepl("^[A-Za-z]+_[0-9]+$", city_keys)]
done <- if (file.exists(out_csv)) unique(read.csv(out_csv)$city_key) else character(0)
city_keys <- setdiff(city_keys, done)
message(length(city_keys), " cities to process (", length(done), " already done)")

for (key in city_keys) {
  iso3    <- sub("_.*$", "", key)
  city_id <- sub("^[A-Za-z]+_", "", key)

  stats_files <- list.files(file.path(results_dir, key, c("conservative", "wide")),
                            pattern = "^stats_.*\\.csv$", full.names = TRUE)
  if (length(stats_files) == 0) next

  rows <- tryCatch({
    b <- footprint[as.character(footprint$ID_UC_G0) == city_id, ]
    if (nrow(b) == 0) stop("city not in footprint file")
    b <- st_make_valid(b)

    cache     <- file.path(pop_cache_base, iso3, pop_subdir)
    r_total   <- rast(file.path(cache, "pop_total.tif"))
    age_paths <- file.path(cache, paste0("pop_age_", age_codes_65pl, ".tif"))
    if (!all(file.exists(age_paths))) stop("incomplete 65+ cache for ", iso3)

    v <- vect(st_transform(b, crs(r_total)))
    city_sum <- function(r) global(mask(crop(r, v), v), "sum", na.rm = TRUE)[1, 1]
    pop_65 <- sum(sapply(age_paths, \(p) city_sum(rast(p))))
    pop_city <- c(`65plus` = pop_65, u65 = city_sum(r_total) - pop_65)

    bind_rows(lapply(stats_files, function(f) {
      scen <- sub("^stats_(.*)\\.csv$", "\\1", basename(f))
      grp  <- if (grepl("65plus", scen)) "65plus" else "u65"   # as in accessmod.R
      ps   <- stats_sum(f)
      pc   <- unname(pop_city[[grp]])
      tibble(city_key = key, city_id = city_id, iso3 = iso3,
             definition = basename(dirname(f)), scenario = scen, pop_group = grp,
             pop_city = pc, pop_stats = ps,
             pop_missing = pc - ps,
             pct_missing = 100 * (pc - ps) / pc)
    }))
  }, error = function(e) {
    message(key, " failed: ", conditionMessage(e))
    NULL
  })

  if (!is.null(rows)) {
    write.table(rows, out_csv, sep = ",", row.names = FALSE,
                col.names = !file.exists(out_csv), append = file.exists(out_csv))
  }
}
message("Done: ", out_csv)