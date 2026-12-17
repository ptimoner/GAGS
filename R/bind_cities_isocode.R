# =============================================================================
# bind_cities_isocode.R - add an ISO3 country code to every city hull
# Input : data/inputs/cities.gpkg (city hulls, GHS-UCDB R2024A attributes)
#         data/inputs/global_level0_1km_2000_2020.tif (country raster)
# Output: data/inputs/cities_iso.gpkg (ID_UC_G0, iso3)
# The ISO3 code is taken at a point on the city surface; missing codes are
# filled per GHS country name, and countries with several codes are forced to
# one (iso_fix). Note: Hong Kong cities get CHN, but WorldPop's CHN raster does
# not cover Hong Kong: run them with iso3 = HKG.
# Run once, before create_config_table.R, inside the accessmodinputs image.
# =============================================================================

# libraries ----------------------------------------------------------------
library(sf)
library(dplyr)
library(terra)
library(stringr)
library(isocountry)

cities_hulls <- st_read("/UGA/data/inputs/cities.gpkg")
countries_iso <- rast("/UGA/data/inputs/global_level0_1km_2000_2020.tif")
cities_hulls <- st_transform(cities_hulls, "EPSG:4326")

# Match CRS to raster
cities_hulls <- st_transform(cities_hulls, crs(countries_iso))

# ISO table (official ISO 3166-1 alpha-3)
iso_tbl <- isocountry::isocountry 

# City representative points
cities_cent <- st_point_on_surface(cities_hulls)

# Extract country code from raster
cities_with_code <- tryCatch(
  terra::extract(countries_iso, cities_cent),
  error = function(e) stop(e)
)

# Clean extracted column
names(cities_with_code)[2] <- "country_code"
cities_with_code$country_code <- cities_with_code$country_code %>%
  as.character() %>%
  str_pad(width = 3, side = "left", pad = "0")

# Join ISO table (mainly for validation / consistency)
cities_with_iso <- left_join(cities_with_code, iso_tbl, by = "country_code")

# Merge the 
cities_hulls$iso3 <- cities_with_iso$alpha_3

# Fill in missing ISO3 codes based on country name
# Rows with missing iso3
na_rows <- which(is.na(cities_hulls$iso3))

for (r in na_rows) {
  country <- cities_hulls$GC_CNT_GAD_2025[r]
  if (country == "Kosovo") {
    message("Filling missing ISO3 for country: ", country, " with ISO3: XKX")
    cities_hulls$iso3[r] <- "XKX"
    next
  }
  if (country == "Maldives") {
    message("Filling missing ISO3 for country: ", country, " with ISO3: MDV")
    cities_hulls$iso3[r] <- "MDV"
    next
  }
  # Find all iso3 values for that country
  iso3_vals <- unique(cities_hulls$iso3[cities_hulls$GC_CNT_GAD_2025 == country])
  iso3_vals <- iso3_vals[!is.na(iso3_vals)]
  
  if (length(iso3_vals) == 0) {
    stop("No ISO3 found for country: ", country)
  } else if (length(iso3_vals) > 1) {
    stop("Multiple ISO3 codes found for country: ", country)
  } else {
    message("Filling missing ISO3 for country: ", country, " with ISO3: ", iso3_vals)
    # only one value → fill in all rows with this country and NA iso3
    cities_hulls$iso3[cities_hulls$GC_CNT_GAD_2025 == country & is.na(cities_hulls$iso3)] <- iso3_vals
  }
}

# Check for countries with multiple ISO3 codes
tmp <- cities_hulls[!is.na(cities_hulls$iso3), ]
# Table of ISO3 codes by country
iso_by_country <- tapply(
  tmp$iso3,
  tmp$GC_CNT_GAD_2025,
  function(x) unique(x)
)
# Find countries with more than one ISO3 code
bad <- iso_by_country[sapply(iso_by_country, length) > 1]
# Print countries with multiple ISO3 codes
if (length(bad) > 0) {
  for (ctry in names(bad)) {
    cat(ctry, ":", paste(bad[[ctry]], collapse = ", "), "\n")
  }
} else {
  cat("No countries with multiple ISO3 codes found\n")
}

iso_fix <- c(
  "Bolivia"       = "BOL",
  "China"         = "CHN",
  "India"         = "IND",
  "Nigeria"       = "NGA",
  "South Sudan"   = "SSD",
  "Spain"         = "ESP"
)
idx <- cities_hulls$GC_CNT_GAD_2025 %in% names(iso_fix)

cities_hulls$iso3[idx] <-
  iso_fix[cities_hulls$GC_CNT_GAD_2025[idx]]

check <- tapply(
  cities_hulls$iso3,
  cities_hulls$GC_CNT_GAD_2025,
  function(x) length(unique(x))
)
any(check > 1)  # should be FALSE now
any(is.na(cities_hulls$iso3))  # should be FALSE now
st_write(cities_hulls[, c("ID_UC_G0", "iso3")], "/UGA/data/inputs/cities_iso.gpkg", append = FALSE)
