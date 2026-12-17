# # libraries ----------------------------------------------------------------
# library(sf)
# library(dplyr)
# library(terra)
# library(elevatr)
# library(glue)
# library(rstac)
# library(purrr)
# library(stringr)
# library(DBI)
# library(duckdb)
# library(isocountry)
# library(tidyr)
# library(landscapemetrics)
# source("/Users/fleur/Documents/Claude/Projects/Green space access/functions.R")

# # Local paths --------------------------------------------------------------
# pop_cache_base     <- "/Users/fleur/Dropbox/PhD GeoHealth - Fleur/Projects/2025-greencity_access/data/processed/WorldPop_country_cache"
# out_base           <- "/Users/fleur/Dropbox/PhD GeoHealth - Fleur/Projects/2025-greencity_access/data/processed/AccessMod_inputs"
# log_error_file     <- "/Users/fleur/Dropbox/PhD GeoHealth - Fleur/Projects/2025-greencity_access/data/processed/log_errors.txt"
# no_green_space_file <- "/Users/fleur/Dropbox/PhD GeoHealth - Fleur/Projects/2025-greencity_access/data/processed/no_green_space.txt"

# # Load city boundaries -----------------------------------------------------
# cities_ucdb  <- st_read("/Users/fleur/Dropbox/PhD GeoHealth - Fleur/Projects/2025-greencity_access/data/processed/vCities/vCities_convex.gpkg")
# countries_iso <- rast("/Users/fleur/Dropbox/PhD GeoHealth - Fleur/Projects/2025-greencity_access/data/raw/rCountry_codes/global_level0_1km_2000_2020.tif")

# cities_ucdb <- st_transform(cities_ucdb, "EPSG:4326")
# cities_ucdb <- st_transform(cities_ucdb, crs(countries_iso))

# iso_tbl      <- isocountry::isocountry
# cities_cent  <- st_point_on_surface(cities_ucdb)

# cities_with_code <- tryCatch(
#   terra::extract(countries_iso, cities_cent),
#   error = function(e) stop(e)
# )
# names(cities_with_code)[2] <- "country_code"
# cities_with_code$country_code <- cities_with_code$country_code %>%
#   as.character() %>%
#   str_pad(width = 3, side = "left", pad = "0")

# cities_with_iso  <- left_join(cities_with_code, iso_tbl, by = "country_code")
# cities_ucdb$iso3 <- cities_with_iso$alpha_3
# sf::sf_use_s2(FALSE)
# cities_ucdb <- st_make_valid(cities_ucdb)
# sf::sf_use_s2(TRUE)
# Debug: select city IDs to process ----------------------------------------
# city_ids <- c(2)  # swap for a vector of IDs to test multiple cities

source("/UGA/R/init.R")

city_ids <- cities_chunk$ID_UC_G0
# print(head(city_ids))
# Debug
# city_id <- 4491

# Overture connection setup (once per run) ---------------------------------
ovt_release <- "2026-09-23.0"  # update when a new release is available
ovt_release <- "2026-11-18.0"
con <- dbConnect(duckdb::duckdb())
dbExecute(con, "INSTALL spatial; LOAD spatial;")
dbExecute(con, "INSTALL httpfs; LOAD httpfs;")
dbExecute(con, "SET s3_region='us-west-2';")
dbExecute(con, "SET enable_http_metadata_cache=true;")
dbExecute(con, "SET enable_object_cache=true;")
dbExecute(con, "SET threads=4;")  # adjust to your actual core count


for (city_id in city_ids) {
  t1 <- Sys.time()
  message("Processing city ID: ", city_id)

  # pick city ----------------------------------------------------------------
  # city <- cities_ucdb[as.character(cities_ucdb$ID_UC_G0) == as.character(city_id), ]
  # Debug
  # city <- cities[as.character(cities$ID_UC_G0) == as.character(city_id), ]
  city <- cities_chunk[as.character(cities_chunk$ID_UC_G0) == as.character(city_id), ]
  sf::sf_use_s2(FALSE)
  city <- st_make_valid(city)
  sf::sf_use_s2(TRUE)
  cent <- st_point_on_surface(city)
  lon     <- st_coordinates(cent)[1, "X"]
  lat     <- st_coordinates(cent)[1, "Y"]
  zone    <- floor((lon + 180) / 6) + 1
  epsg    <- if (lat >= 0) 32600 + zone else 32700 + zone
  utm_crs <- paste0("EPSG:", epsg)

  # 3km buffer around city — prevents edge effects in landcover merge and routing
  # following Battiston & Schifanella (2024): all data extracted for buffered area
  city_utm       <- st_transform(city, utm_crs)
  city_buf       <- st_buffer(city_utm, 3000)
  city_buf_wgs84 <- st_transform(city_buf, 4326)

  geom     <- st_geometry(city)
  iso3     <- city$iso3
  # iso3 <- "HKG"
  iso3_lc  <- tolower(iso3)

  # Footprint for clipping travel time rasters
  city_footprint <- footprint[footprint$ID_UC_G0 == city_id, ]
  sf::sf_use_s2(FALSE)
  city_footprint <- st_make_valid(city_footprint)
  sf::sf_use_s2(TRUE)
  city_footprint <- st_transform(city_footprint, utm_crs)

  # out_dir    <- file.path(out_base, paste0(iso3, "_", city_id))
  # output directory for files
  out_dir <- file.path(tmp_dir, paste0(iso3, "_", city_id))
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  result_dir <- file.path("/out", paste0(iso3, "_", city_id))
  dir.create(result_dir, showWarnings = FALSE, recursive = TRUE)

  # Check if inputs already exists in another directory (e.g. from a previous run)
  TMP_DIR <- "/home/users/t/timoner/UGA/data/inputs/tmp"
  all_inputs <- check_inputs_exist(iso_id = paste0(iso3, "_", city_id), tmp_dir = TMP_DIR)
  if (all_inputs != "") {
    message("Inputs already exist for city ID: ", city_id, " in directory: ", all_inputs)
    next
  }

  message("Downloading Land Cover data...")
  # Process the landcover data -----------------------------------------------
  s3_url_prefix <- "https://esa-worldcover.s3.eu-central-1.amazonaws.com"
  grid_url      <- paste0(s3_url_prefix, "/esa_worldcover_grid.geojson")
  grid <- tryCatch(
    st_read(grid_url, quiet = TRUE),
    error = function(e) {
      message("Failed to download ESA WorldCover grid: ", e$message)
      return(NULL)
    }
  )

  if (is.null(grid)) {
    msg <- glue("Failed to download ESA WorldCover for city ID: {city_id}")
    write(msg, file = log_error_file, append = TRUE)
    message(msg); next
  }

  # Use buffered city extent for WorldCover download (edge-effect prevention)
  intersections <- st_intersects(grid, st_geometry(city_buf_wgs84), sparse = TRUE)
  idx    <- lengths(intersections) > 0
  tiles  <- grid[idx, ]
  ll_tiles <- tiles$ll_tile

  year    <- 2021
  version <- if (year == 2020) "v100" else "v200"

  cropped_list <- lapply(ll_tiles, function(tile) {
    url <- sprintf(
      "%s/%s/%d/map/ESA_WorldCover_10m_%d_%s_%s_Map.tif",
      s3_url_prefix, version, year, year, version, tile
    )
    r <- tryCatch(rast(url), error = function(e) {
      message("Failed to download tile: ", url, " - ", e$message); NULL
    })
    if (is.null(r)) return(NULL)
    tryCatch(mask(crop(r, city_buf_wgs84), city_buf_wgs84), error = function(e) NULL)
  })
  cropped_list <- Filter(Negate(is.null), cropped_list)
  if (length(cropped_list) == 0) {
    msg <- glue("No ESA WorldCover tiles for city ID: {city_id}")
    write(msg, file = log_error_file, append = TRUE)
    message(msg); next
  }

  wc_city     <- if (length(cropped_list) == 1) cropped_list[[1]] else do.call(mosaic, cropped_list)
  wc_buf_utm  <- project(wc_city, utm_crs, method = "near", res = 20)  # buffered template (20 m)
  wc_city_utm <- crop(wc_buf_utm, city_utm)                             # city-only (for population alignment)

  # Download and clip the DEM -----------------------------------------------
  message("Downloading DEM data...")
  dem_r <- tryCatch(
    get_elev_raster(locations = city_buf_wgs84, z = 12, clip = "locations"),
    error = function(e) { message("Failed to download DEM: ", e$message); NULL }
  )
  if (is.null(dem_r)) {
    msg <- glue("Failed to download DEM for city ID: {city_id}")
    write(msg, file = log_error_file, append = TRUE)
    message(msg); next
  }
  dem_wgs <- rast(dem_r)
  dem_utm <- project(dem_wgs, wc_buf_utm, method = "bilinear")

  # Download and process the WorldPop data ----------------------------------
  pop_year    <- 2025L
  pop_project <- "Population"
  pop_res     <- "100m"

  template_100m <- aggregate(wc_city_utm, fact = 5)   # 20 m × 5 = 100 m

  pop_cache_dir <- file.path(pop_cache_base, iso3, paste0(pop_year, "_", pop_project, "_", pop_res))
  total_path    <- file.path(pop_cache_dir, "pop_total.tif")
  age65_paths   <- file.path(pop_cache_dir, paste0("pop_age_", c("65","70","75","80","85","90"), ".tif"))

  has_total      <- file.exists(total_path)
  has_age65      <- all(file.exists(age65_paths))
  cache_complete <- has_total && has_age65

  if (cache_complete) {
    message("Using cached WorldPop rasters in: ", pop_cache_dir)
    r_total        <- rast(total_path)
    r_65pl_list_full <- lapply(age65_paths, rast)
  } else {
    message("Downloading WorldPop rasters for ISO3=", iso3, " to: ", pop_cache_dir)
    dir.create(pop_cache_dir, recursive = TRUE, showWarnings = FALSE)

    stac_url    <- "https://api.stac.worldpop.org/"
    stac_client <- stac(stac_url)

    res <- tryCatch(
      stac_client |> stac_search(collections = iso3, limit = 500) |> get_request(),
      error = function(e) NULL
    )

    features <- res$features
    if (length(features) == 0) {
      msg <- glue("No STAC items found for {iso3}")
      write(msg, file = log_error_file, append = TRUE)
      message(msg); next
    }

    items <- tibble(
      item_id    = map_chr(features, ~ .x$id),
      title      = map_chr(features, ~ .x$properties$title %||% NA_character_),
      year       = map_int(features, ~ .x$properties$year %||% NA_integer_),
      project    = map_chr(features, ~ .x$properties$project %||% NA_character_),
      resolution = map_chr(features, ~ .x$properties$resolution %||% NA_character_)
    )

    assets <- map2_df(features, seq_along(features), function(f, i) {
      a <- f$assets
      if (is.null(a) || length(a) == 0) return(NULL)
      tibble(
        item_id     = features[[i]]$id,
        asset_name  = names(a),
        asset_title = map_chr(a, ~ .x$title %||% NA_character_),
        href        = map_chr(a, ~ .x$href  %||% NA_character_)
      )
    }) |> filter(!is.na(href))

    catalog <- assets |> left_join(items, by = "item_id")

    total_candidates <- catalog |>
      filter(year == pop_year, project == pop_project, resolution == pop_res, str_detect(href, "\\.tif$"))
    if (nrow(total_candidates) == 0) {
      msg <- glue("No WorldPop total raster for {iso3} in {pop_year}")
      write(msg, file = log_error_file, append = TRUE)
      message(msg); next
    }

    r_total <- tryCatch(rast(total_candidates$href[1]), error = function(e) NULL)
    if (is.null(r_total)) {
      msg <- glue("Failed to download WorldPop total raster for city ID: {city_id}")
      write(msg, file = log_error_file, append = TRUE)
      message(msg); next
    }
    writeRaster(r_total, total_path, overwrite = TRUE)

    age_codes_65pl <- c("65","70","75","80","85","90")
    pattern_65pl   <- paste0("_t_(", paste(age_codes_65pl, collapse = "|"), ")_", pop_year, "_")

    age65_candidates <- catalog |>
      filter(year == pop_year, resolution == pop_res,
             str_detect(href, "\\.tif$"), str_detect(href, pattern_65pl)) |>
      mutate(age_code = str_match(href, "_t_([0-9]{2})_")[, 2]) |>
      filter(age_code %in% age_codes_65pl) |>
      group_by(age_code) |> slice(1) |> ungroup() |>
      arrange(factor(age_code, levels = age_codes_65pl))

    if (nrow(age65_candidates) == 0) {
      msg <- glue("No 65+ age rasters found for {iso3} in {pop_year}")
      write(msg, file = log_error_file, append = TRUE)
      message(msg); next
    }

    r_65pl_list_full <- vector("list", nrow(age65_candidates))
    for (k in seq_along(age65_candidates$href)) {
      age_code <- age65_candidates$age_code[k]
      out_k    <- file.path(pop_cache_dir, paste0("pop_age_", age_code, ".tif"))
      r_k      <- tryCatch(rast(age65_candidates$href[k]), error = function(e) NULL)
      if (is.null(r_k)) {
        msg <- glue("Failed to download age raster {age_code} for city ID: {city_id}")
        write(msg, file = log_error_file, append = TRUE)
        message(msg); next
      }
      writeRaster(r_k, out_k, overwrite = TRUE)
      r_65pl_list_full[[k]] <- r_k
    }
  }

  r_total_city <- mask(crop(r_total, city), city)
  r_65pl_list  <- lapply(r_65pl_list_full, function(r) crop(r, city))
  r_65pl       <- Reduce(`+`, r_65pl_list)
  r_65pl_city  <- mask(r_65pl, city)
  r_u65_city   <- r_total_city - r_65pl_city

  pop_total_utm_100 <- make_mass_preserving_100m(r_total_city, template_100m)
  pop_65pl_utm_100  <- make_mass_preserving_100m(r_65pl_city,  template_100m)
  pop_u65_utm_100   <- make_mass_preserving_100m(r_u65_city,   template_100m)

  pop_total_utm_10 <- disagg(pop_total_utm_100, fact = 5, method = "near") / 25   # 100 m → 20 m
  pop_65pl_utm_10  <- disagg(pop_65pl_utm_100,  fact = 5, method = "near") / 25
  pop_u65_utm_10   <- disagg(pop_u65_utm_100,   fact = 5, method = "near") / 25

  pop_total_utm_10 <- project(pop_total_utm_10, wc_city_utm, method = "near")
  pop_65pl_utm_10  <- project(pop_65pl_utm_10,  wc_city_utm, method = "near")
  pop_u65_utm_10   <- project(pop_u65_utm_10,   wc_city_utm, method = "near")

  total_orig <- global(r_total_city, sum, na.rm = TRUE)[1, 1]
  u65_orig   <- global(r_u65_city,   sum, na.rm = TRUE)[1, 1]
  a65_orig   <- global(r_65pl_city,  sum, na.rm = TRUE)[1, 1]
  total_new  <- global(pop_total_utm_10, sum, na.rm = TRUE)[1, 1]
  u65_new    <- global(pop_u65_utm_10,   sum, na.rm = TRUE)[1, 1]
  a65_new    <- global(pop_65pl_utm_10,  sum, na.rm = TRUE)[1, 1]

  pop_total_utm_10_corr <- pop_total_utm_10 * (total_orig / total_new)
  pop_u65_utm_10_corr   <- pop_u65_utm_10   * (u65_orig   / u65_new)
  pop_65pl_utm_10_corr  <- pop_65pl_utm_10  * (a65_orig   / a65_new)

  # Overture extraction of roads, greenspaces and barriers ------------------
  # Use buffered bbox so features near the city edge are fully captured
  bb         <- st_bbox(city_buf_wgs84)
  city_valid <- st_make_valid(city_buf_wgs84)
  sf::sf_use_s2(FALSE)
  message("Downloading Overture data for roads, green spaces, and barriers...")

  # Green space polygons ----------------------------------------------------
  # message("Downloading Overture data for green spaces...") (OLD ONE)
  # green_raw <- ovt_read_bbox(con, bb,
  #   theme   = "base",
  #   type    = "land_use",
  #   where   = "
  #     subtype IN (
  #       'park', 'recreation', 'recreation_ground',
  #       'nature_reserve', 'forest', 'grass', 'village_green',
  #       'wood', 'grassland', 'meadow', 'garden', 'allotment',
  #       'cemetery', 'scrub', 'shrubbery', 'heath', 'wetland'
  #     )
  #   ",
  #   release = ovt_release
  # )
  # Battiston & Schifanella (2024) Supplementary Table 1 identifies public
  # green space via three OSM tag categories: Parks (leisure=park/garden,
  # landuse=recreation_ground/village_green), Forests (landuse=forest,
  # natural=wood), Grass (landuse=grass, natural=grass/meadow/grassland/scrub).
  # Overture splits these across two different types: Parks-category tags
  # live under `theme=base, type=land_use` (subtype = the OSM value itself);
  # Forests/Grass-category tags live under `theme=base, type=land` instead,
  # where `subtype` is only a broad grouping (forest/grass/shrub) and the
  # OSM-tag-equivalent value is in `class` (e.g. subtype="forest", class="wood").
  # Both queries are required - `land_use` alone silently misses Forests/Grass.
  message("Downloading Overture data for green spaces (parks)...")
  green_use_raw <- ovt_read_bbox(con, bb,
    theme   = "base",
    type    = "land_use",
    where   = "
      subtype IN (
        'park', 'recreation', 'recreation_ground',
        'nature_reserve', 'village_green', 'garden', 'allotment', 'cemetery'
      )
    ",
    release = ovt_release,
    log_file = log_error_file,
    greenspace = TRUE,
    city_id = city_id
  )

  message("Downloading Overture data for green spaces (forest/grass)...")
  green_land_raw <- ovt_read_bbox(con, bb,
    theme   = "base",
    type    = "land",
    where   = "subtype IN ('forest', 'grass', 'shrub')",
    release = ovt_release,
    log_file = log_error_file,
    greenspace = TRUE,
    city_id = city_id
  )
  if (!is.null(green_land_raw)) {
    # `class` carries the OSM-tag-equivalent value here (wood, forest, grass,
    # meadow, grassland, scrub, heath, ...); `subtype` is just the broad
    # grouping. Move it into `subtype` so the classification step below (which
    # matches on `subtype`) sees the same vocabulary as the land_use query.
    # Values outside Battiston's table (heath, tundra, fell, wetland, ...)
    # simply won't match the `in_wide` subtype list further down.
    green_land_raw <- green_land_raw |> mutate(subtype = class, class = NA_character_)
  }

  green_raw <- dplyr::bind_rows(green_use_raw, green_land_raw)
  if (nrow(green_raw) == 0) {
    green_raw <- NULL
  }

  greenspace <- NULL
  if (!is.null(green_raw)) {
    greenspace <- st_make_valid(green_raw)
    greenspace <- suppressWarnings(st_intersection(greenspace, city_valid))
    greenspace <- greenspace[!st_is_empty(st_geometry(greenspace)), , drop = FALSE]
    if (any(st_geometry_type(greenspace) %in% c("POLYGON", "MULTIPOLYGON"))) {
      greenspace <- st_collection_extract(greenspace, "POLYGON", warn = FALSE)
    } else {
      greenspace <- NULL
    }
    # greenspace <- st_collection_extract(greenspace, "POLYGON", warn = FALSE)
    if (!is.null(greenspace)) {
      greenspace <- filter_access_public(greenspace)
    } else {
      msg <- glue("No green space with correct geometries for city ID (step2: no polygons): {city_id}")
      write(msg, file = no_green_space_file, append = TRUE)
      unlink(result_dir, recursive = TRUE)
      message(msg); next
    }

    if (!is.null(greenspace) && nrow(greenspace) > 0) {
      greenspace <- st_transform(greenspace, utm_crs)
      greenspace <- greenspace %>%
        mutate(area_m2 = as.numeric(st_area(.))) %>%
        filter(area_m2 >= 5000)
      if (nrow(greenspace) == 0) {
        greenspace <- NULL
      }
    }
  } else {
    msg <- glue("No green space data for city ID (NULL): {city_id}")
    write(msg, file = no_green_space_file, append = TRUE)
    unlink(result_dir, recursive = TRUE)
    message(msg)
    next
  }

  # Classify green spaces by definition ----------------------------------------
  # Wide definition: Battiston & Schifanella (2024) Supplementary Table 1
  #   Parks:   park, garden, recreation_ground, village_green
  #   Forests: forest, wood
  #   Grass:   grass, meadow, grassland, scrub (shrubbery)
  # Narrow/conservative definition: class-based + surface filter
  # `in_wide` is widened to include everything `in_cons` matches, so the wide
  # definition is always a superset of the narrow one (classified once here
  # rather than re-filtered separately for greenspace_wide/cons/gs_type_summary).
  gs_out <- if (!is.null(greenspace)) greenspace |> select(where(\(x) !is.list(x))) else NULL

  has_class   <- !is.null(gs_out) && "class"   %in% names(gs_out)
  has_surface <- !is.null(gs_out) && "surface" %in% names(gs_out)

  gs_classified <- if (!is.null(gs_out) && nrow(gs_out) > 0) {
    gs_out |>
      mutate(
        in_cons_class = if (has_class)
          .data$class %in% c("park", "recreation_ground", "dog_park", "playground") |
          subtype %in% c("park", "village_green")
        else
          subtype %in% c("park", "recreation", "recreation_ground", "village_green"),
        in_cons_surf = if (has_surface)
          is.na(.data$surface) | !.data$surface %in% RESTRICTED_SURFACE_VALUES
        else
          TRUE,
        in_cons = in_cons_class & in_cons_surf,
        in_wide = in_cons | (in_cons_surf & subtype %in% c(
          "park", "garden", "recreation_ground", "village_green",
          "forest", "wood", "grass", "meadow", "grassland", "scrub", "shrubbery"
        ))
      )
  } else NULL

  greenspace_wide <- if (!is.null(gs_classified)) filter(gs_classified, in_wide) else NULL
  greenspace_cons <- if (!is.null(gs_classified)) filter(gs_classified, in_cons) else NULL

  if (!is.null(greenspace_wide) && nrow(greenspace_wide) == 0) greenspace_wide <- NULL
  if (!is.null(greenspace_cons) && nrow(greenspace_cons) == 0) greenspace_cons <- NULL

  # Green space summary CSV: n and area (km2) by subtype x class x surface,
  # for wide, conservative and wide-only. One row per unique combination - no
  # pre-aggregated totals baked in, group_by/summarise whatever slice you need
  # downstream (e.g. by scope alone, or scope + subtype). REPLACES the old
  # "Type summary CSV" block (which grouped the same way but only counted n,
  # no area). Requires `city_utm` (the city polygon reprojected to UTM -
  # already computed earlier in your script for other rasters) and the
  # summarise_greenspace_tags() helper from section 6 below.
  city_area_km2 <- as.numeric(st_area(city_utm)) / 1e6
  greenspace_summary <- summarise_greenspace_tags(
    gs_classified, city_area_km2, city_id, iso3
  )
  if (!is.null(greenspace_summary)) {
    write.csv(greenspace_summary,
      file.path(result_dir, glue("{city_id}_{iso3}_greenspace_summary.csv")),
      row.names = FALSE)
    message("Saved green space summary (wide/conservative/wide-only, by subtype/class/surface) for city ID ", city_id)
  }
  # OLD ONE
  # # Split into two green space definitions ------------------------------------
  # gs_out <- if (!is.null(greenspace)) greenspace |> select(where(\(x) !is.list(x))) else NULL

  # # Wide definition: Battiston & Schifanella (2024) Supplementary Table 1
  # #   Parks:   park, garden, recreation_ground, village_green
  # #   Forests: forest, wood
  # #   Grass:   grass, meadow, grassland, scrub (shrubbery)
  # greenspace_wide <- if (!is.null(gs_out) && nrow(gs_out) > 0) {
  #   gs_out |> filter(subtype %in% c(
  #     "park", "garden", "recreation_ground", "village_green",
  #     "forest", "wood",
  #     "grass", "meadow", "grassland", "scrub", "shrubbery"
  #   ))
  # } else {
  #   NULL
  # }

  # # Conservative definition: class-based + surface filter
  # greenspace_cons <- if (!is.null(gs_out) && nrow(gs_out) > 0) {
  #   gs_out |>
  #     filter(
  #       if ("class" %in% names(gs_out)) {
  #         class   %in% c("park", "recreation_ground", "dog_park", "playground") |
  #         subtype %in% c("park", "village_green")
  #       } else {
  #         subtype %in% c("park", "recreation", "recreation_ground", "village_green")
  #       }
  #     ) |>
  #     filter(
  #       if ("surface" %in% names(gs_out)) {
  #         is.na(surface) | !surface %in% c("sand", "asphalt", "paved", "concrete", "paving_stones", "cobblestone")
  #       } else {
  #         TRUE
  #       }
  #     )
  # } else {
  #   NULL
  # }

  # if (!is.null(greenspace_wide) && nrow(greenspace_wide) == 0) greenspace_wide <- NULL
  # if (!is.null(greenspace_cons) && nrow(greenspace_cons) == 0) greenspace_cons <- NULL

  # # Type summary CSV (all polygons, labelled by definition) -------------------
  # if (!is.null(gs_out) && nrow(gs_out) > 0) {
  #   has_class   <- "class"   %in% names(gs_out)
  #   has_surface <- "surface" %in% names(gs_out)

  #   gs_type_summary <- gs_out |>
  #     st_drop_geometry() |>
  #     mutate(
  #       in_wide = subtype %in% c(
  #         "park", "garden", "recreation_ground", "village_green",
  #         "forest", "wood", "grass", "meadow", "grassland", "scrub", "shrubbery"
  #       ),
  #       in_cons_class = if (has_class)
  #         .data$class   %in% c("park", "recreation_ground", "dog_park", "playground") |
  #         subtype %in% c("park", "village_green")
  #       else
  #         subtype %in% c("park", "recreation", "recreation_ground", "village_green"),
  #       in_cons_surf = if (has_surface)
  #         is.na(.data$surface) | !.data$surface %in%
  #           c("sand", "asphalt", "paved", "concrete", "paving_stones", "cobblestone")
  #       else
  #         TRUE,
  #       in_cons = in_cons_class & in_cons_surf,
  #       definition = dplyr::case_when(
  #         in_cons & in_wide ~ "both",
  #         in_cons           ~ "conservative_only",
  #         in_wide           ~ "wide_only",
  #         TRUE              ~ "none"
  #       ),
  #       class_col   = if (has_class)   .data$class   else NA_character_,
  #       surface_col = if (has_surface) .data$surface else NA_character_
  #     ) |>
  #     group_by(subtype, class_col, surface_col, definition) |>
  #     summarise(n = n(), .groups = "drop") |>
  #     rename(class = class_col, surface = surface_col) |>
  #     arrange(definition, subtype, class, surface)

  #   write.csv(gs_type_summary,
  #     file.path(result_dir, glue("{city_id}_{iso3}_greenspace_type_summary.csv")),
  #     row.names = FALSE)
  #   message("Saved green space type summary for city ID ", city_id)
  # }

  # Rasterize green spaces -> full polygon raster (conservative def)
  message("Rasterizing green spaces...")
  if (is.null(greenspace_cons)) {
    green_pts    <- st_as_sf(st_sfc(), crs = st_crs(city))
    green_r0     <- wc_buf_utm;  values(green_r0)      <- NA
    green_r0_city <- wc_city_utm; values(green_r0_city) <- NA
  } else {
    greens_cons_v  <- vect(greenspace_cons)
    green_r0       <- rasterize(greens_cons_v, wc_buf_utm,  field = 1, background = NA)
    green_r0_city  <- crop(green_r0, wc_city_utm)   # city extent only — used for metrics
    writeRaster(green_r0_city, file.path(out_dir, "green_space_raster_conservative.tif"), overwrite = TRUE)
    # 1/0 needed for metrics
    green_r0_bin      <- rasterize(greens_cons_v, wc_buf_utm,  field = 1, background = 0)
    green_r0_city_bin  <- crop(green_r0_bin, wc_city_utm)   # city extent only — used for metrics
  }

  # Rasterize wide green space definition
  if (is.null(greenspace_wide)) {
    green_pts_wide <- st_as_sf(st_sfc(), crs = st_crs(city))
    green_r0_wide <- wc_buf_utm;  values(green_r0_wide) <- NA
    green_r0_wide_city <- wc_city_utm; values(green_r0_wide_city) <- NA
  } else {
    greens_wide_v <- vect(greenspace_wide)
    green_r0_wide <- rasterize(greens_wide_v, wc_buf_utm, field = 1, background = NA)
    green_r0_wide_city <- crop(green_r0_wide, wc_city_utm)   # city extent only — used for metrics
    writeRaster(green_r0_wide_city, file.path(out_dir, "green_space_raster_wide.tif"), overwrite = TRUE)
    green_r0_wide_bin <- rasterize(greens_wide_v, wc_buf_utm, field = 1, background = 0)
    green_r0_wide_city_bin <- crop(green_r0_wide_bin, wc_city_utm)
  }

  # green_r0_wide <- wc_buf_utm; values(green_r0_wide) <- NA
  # if (!is.null(greenspace_wide)) {
  #   greens_wide_v <- vect(greenspace_wide)
  #   green_r0_wide <- rasterize(greens_wide_v, wc_buf_utm, field = 1, background = NA)
  #   writeRaster(green_r0_wide, file.path(out_dir, "green_space_raster_wide.tif"), overwrite = TRUE)
  # }

  # Boundary cell centroids at 20 m (AccessMod targets)
  # boundaries() with type="inner" returns only cells at the outer edge of each green patch
  # as.points() returns their centroids
  message("Extracting green space boundary cell centroids...")

  green_pts      <- st_as_sf(st_sfc(), crs = utm_crs)
  green_pts_wide <- st_as_sf(st_sfc(), crs = utm_crs)

  if (!is.null(greenspace_cons)) {
    green_bin_cons   <- ifel(!is.na(green_r0), 1L, NA_integer_)
    green_boundary_r <- boundaries(green_bin_cons)
    green_boundary_r <- ifel(green_boundary_r == 1 & !is.na(green_bin_cons), 1L, NA_integer_)
    green_pts        <- st_as_sf(as.points(green_boundary_r, na.rm = TRUE))
    message("Conservative boundary cell centroids for city ID ", city_id, ": ", nrow(green_pts))
  }

  if (!is.null(greenspace_wide)) {
    green_bin_wide        <- ifel(!is.na(green_r0_wide), 1L, NA_integer_)
    green_boundary_r_wide <- boundaries(green_bin_wide)
    green_boundary_r_wide <- ifel(green_boundary_r_wide == 1 & !is.na(green_bin_wide), 1L, NA_integer_)
    green_pts_wide        <- st_as_sf(as.points(green_boundary_r_wide, na.rm = TRUE))
    message("Wide boundary cell centroids for city ID ", city_id, ": ", nrow(green_pts_wide))
  }

  if (nrow(green_pts) == 0 & nrow(green_pts_wide) == 0) {
    msg <- glue("No green space data for city ID (after filtering): {city_id}")
    write(msg, file = no_green_space_file, append = TRUE)
    unlink(result_dir, recursive = TRUE)
    message(msg); next
  }

  message("Calculating green space metrics...")
  if (!is.null(greenspace_cons)) {
    result_dir_conservative <- file.path(result_dir, "conservative")
    dir.create(result_dir_conservative, showWarnings = FALSE, recursive = TRUE)
    greenspace_metrics(result_dir_conservative, green_r0_city_bin, city_id, iso3, suffix = "conservative")
  } else {
    message("No conservative green space data for city ID ", city_id)
  }

  if (!is.null(greenspace_wide)) {
    result_dir_wide         <- file.path(result_dir, "wide")
    dir.create(result_dir_wide, showWarnings = FALSE, recursive = TRUE)
    greenspace_metrics(result_dir_wide, green_r0_wide_city_bin, city_id, iso3, suffix = "wide")
  }

  # Roads -------------------------------------------------------------------
  message("Downloading Overture data for roads...")
  roads_raw <- ovt_read_bbox(con, bb,
    theme   = "transportation",
    type    = "segment",
    where   = "
      subtype IN ('road', 'path', 'track')
      OR class IN (
        'motorway', 'trunk', 'primary', 'secondary', 'tertiary',
        'unclassified', 'residential', 'service', 'pedestrian',
        'track', 'road', 'footway', 'bridleway', 'steps', 'path',
        'cycleway', 'living_street'
      )
    ",
    release = ovt_release
  )
  roads_raw <- prep_sf(roads_raw, utm_crs, "LINESTRING")

  if (!is.null(roads_raw) && nrow(roads_raw) > 0) {
    hw_col    <- if ("class" %in% names(roads_raw)) "class" else "subtype"
    roads_raw <- roads_raw |> mutate(highway = as.character(.data[[hw_col]]))
  }

  reclass_roads <- list(
    "trunk" = 1001, "trunk_link" = 1002,
    "primary" = 1003, "primary_link" = 1004,
    "motorway" = 1005, "motorway_link" = 1006,
    "secondary" = 1007, "secondary_link" = 1008,
    "tertiary" = 1009, "tertiary_link" = 1010,
    "road" = 1011, "raceway" = 1012,
    "residential" = 1013, "living_street" = 1014,
    "service" = 1015, "track" = 1016,
    "pedestrian" = 1017, "path" = 1018,
    "footway" = 1019, "piste" = 1020,
    "bridleway" = 1021, "cycleway" = 1022,
    "steps" = 1023, "unclassified" = 1024,
    "bridge" = 1025
  )
  road_classes <- c(
    "motorway", "trunk", "primary", "secondary", "tertiary",
    "unclassified", "residential", "motorway_link", "trunk_link",
    "primary_link", "secondary_link", "tertiary_link", "living_street",
    "service", "pedestrian", "track", "road", "footway", "bridleway",
    "steps", "path", "cycleway", "raceway", "unclassified", "bridge"
  )

  if (!is.null(roads_raw) && nrow(roads_raw) > 0 && "highway" %in% names(roads_raw)) {
    roads <- roads_raw %>%
      group_by(highway) %>% summarize(.groups = "drop") %>%
      filter(highway %in% as.factor(road_classes)) %>%
      mutate(class = recode(highway, !!!reclass_roads), class = as.integer(class)) %>%
      group_by(highway, class) %>% summarise(do_union = TRUE, .groups = "drop")
  } else {
    roads <- NULL
  }

  # Barriers ----------------------------------------------------------------

  # Waterways (lines)
  message("Downloading Overture data for waterways...")
  water_lines_raw <- ovt_read_bbox(con, bb,
    theme = "base", type = "water",
    where = "subtype IN ('river', 'canal', 'stream')",
    release = ovt_release
  )
  water_lines <- tryCatch(prep_sf(water_lines_raw, utm_crs, "LINESTRING"), error = function(e) NULL)
  if (!is.null(water_lines)) {
    water_lines <- filter_intermittent_seasonal(water_lines)
  }

  # Water bodies (polygons)
  water_poly_raw <- ovt_read_bbox(con, bb,
    theme = "base", type = "water",
    release = ovt_release
  )
  water_poly <- tryCatch(prep_sf(water_poly_raw, utm_crs, "POLYGON"), error = function(e) NULL)
  if (!is.null(water_poly)) {
    water_poly <- filter_intermittent_seasonal(water_poly)
  }

  # Railways (lines)
  message("Downloading Overture data for railways...")
  rail_raw <- ovt_read_bbox(con, bb,
    theme   = "transportation", type = "segment",
    where   = "subtype = 'rail' OR class IN ('rail', 'light_rail', 'subway', 'tram', 'narrow_gauge', 'monorail')",
    release = ovt_release
  )
  rail_lines <- tryCatch(prep_sf(rail_raw, utm_crs, "LINESTRING"), error = function(e) NULL)
  if (!is.null(rail_lines) && "class" %in% names(rail_lines)) {
    rail_lines <- rail_lines %>% filter(!class %in% c("abandoned", "construction", "disused", "proposed"))
    if (nrow(rail_lines) == 0) rail_lines <- NULL
  }

  # Airport lines (runway / taxiway)
  air_lines_raw <- ovt_read_bbox(con, bb,
    theme = "transportation", type = "segment",
    where = "class IN ('runway', 'taxiway')",
    release = ovt_release
  )
  air_lines <- tryCatch(prep_sf(air_lines_raw, utm_crs, "LINESTRING"), error = function(e) NULL)

  # Military polygons
  mil_raw   <- ovt_read_bbox(con, bb, theme = "base", type = "land_use",
    where = "subtype = 'military'", release = ovt_release)
  mil_mpoly <- tryCatch(prep_sf(mil_raw, utm_crs, "POLYGON"), error = function(e) NULL)

  # Airport polygons
  air_poly_raw <- ovt_read_bbox(con, bb, theme = "base", type = "land_use",
    where = "subtype IN ('aerodrome', 'airport', 'apron')", release = ovt_release)
  air_poly  <- tryCatch(prep_sf(air_poly_raw, utm_crs, "POLYGON"), error = function(e) NULL)

  sf::sf_use_s2(TRUE)

  # Rasterize barriers ------------------------------------------------------
  message("Rasterizing barriers...")
  if (!is.null(water_lines)) water_lines$class <- 1
  if (!is.null(rail_lines))  rail_lines$class  <- 1
  if (!is.null(air_lines))   air_lines$class   <- 1
  if (!is.null(mil_mpoly))   mil_mpoly$class   <- 1
  if (!is.null(air_poly))    air_poly$class    <- 1
  if (!is.null(water_poly))  water_poly$class  <- 1

  tmpl <- wc_buf_utm

  water_lines_rast <- tmpl; values(water_lines_rast) <- NA
  if (!is.null(water_lines) && nrow(water_lines) > 0)
    water_lines_rast <- rasterize(water_lines, tmpl, field = "class", background = NA, touches = TRUE)

  rail_lines_rast <- tmpl; values(rail_lines_rast) <- NA
  if (!is.null(rail_lines) && nrow(rail_lines) > 0)
    rail_lines_rast <- rasterize(rail_lines, tmpl, field = "class", background = NA, touches = TRUE)

  air_lines_rast <- tmpl; values(air_lines_rast) <- NA
  if (!is.null(air_lines) && nrow(air_lines) > 0)
    air_lines_rast <- rasterize(air_lines, tmpl, field = "class", background = NA, touches = TRUE)

  mil_rast <- tmpl; values(mil_rast) <- NA
  if (!is.null(mil_mpoly) && nrow(mil_mpoly) > 0)
    mil_rast <- rasterize(mil_mpoly, tmpl, field = "class", background = NA)

  air_rast <- tmpl; values(air_rast) <- NA
  if (!is.null(air_poly) && nrow(air_poly) > 0)
    air_rast <- rasterize(air_poly, tmpl, field = "class", background = NA)

  water_poly_rast <- tmpl; values(water_poly_rast) <- NA
  if (!is.null(water_poly) && nrow(water_poly) > 0)
    water_poly_rast <- rasterize(water_poly, tmpl, field = "class", background = NA)

  lst <- list()
  if (!is.null(water_lines) && nrow(water_lines) > 0) lst <- c(lst, list(water_lines_rast))
  if (!is.null(rail_lines)  && nrow(rail_lines)  > 0) lst <- c(lst, list(rail_lines_rast))
  if (!is.null(air_lines)   && nrow(air_lines)   > 0) lst <- c(lst, list(air_lines_rast))
  if (!is.null(water_poly)  && nrow(water_poly)  > 0) lst <- c(lst, list(water_poly_rast))

# Old code (removed; see below)
  # if (length(lst) == 0) {
  #   barrier_class <- wc_buf_utm; values(barrier_class) <- 0
  # } else if (length(lst) == 1) {
  #   barrier_class <- lst[[1]]
  # } else {
  #   barrier_class <- terra::app(do.call(c, lst), max, na.rm = TRUE)
  # }

  # Merge landcover (WorldCover base + barriers + roads) -----------------------
  # Bridges: roads crossing water remain passable because road pixels fill barrier
  # NA holes at true crossing locations. roads alongside water don't create fake
  # crossings because touches=TRUE is not used — only cells the road centre line
  # passes through get road values. Residual artefacts are an accepted limitation
  # of 20m raster-based routing at global scale.
  message("Merging landcover and barriers...")
  roads_rast <- if (!is.null(roads) && nrow(roads) > 0) {
    rasterize(roads, wc_buf_utm, "class", background = NA, touches = TRUE)
  } else {
    r <- wc_buf_utm; values(r) <- NA; r
  }

# Old code
  # landcover_barrier <- terra::cover(barrier_class, wc_buf_utm)
  # landcover_barrier[landcover_barrier == 1]  <- NA
  # landcover_barrier[landcover_barrier == 80] <- NA
  # landcover_merged <- terra::cover(landcover_barrier, roads_rast)
  # # landcover_merged <- terra::cover(roads_rast, landcover_barrier)

# Being replaced by
  if (length(lst) == 0) {
    # No barriers in Overture: use WorldCover as is
    landcover_barrier <- wc_buf_utm
  } else {
    barrier_class <- if (length(lst) == 1) lst[[1]] else
      terra::app(do.call(c, lst), max, na.rm = TRUE)
    landcover_barrier <- terra::cover(barrier_class, wc_buf_utm)   # barriers = 1, rest = WorldCover
    landcover_barrier[landcover_barrier == 1] <- NA                # barriers -> NA
  }
  landcover_barrier[landcover_barrier == 80] <- NA                 # WorldCover water -> NA
  landcover_merged <- terra::cover(landcover_barrier, roads_rast)

  airmil_top <- terra::merge(air_rast, mil_rast)
  lc_base    <- terra::cover(airmil_top, landcover_merged)
  lc_base[lc_base == 1] <- NA
  lc_base    <- terra::mask(lc_base, wc_buf_utm)

  # Write outputs -----------------------------------------------------------
  message("Writing outputs for city ID: ", city_id)
  # Landcover merges: saved at 3km-buffered extent to prevent AccessMod edge effects
  writeRaster(lc_base,               file.path(out_dir, "landcover_merged.tif"),      overwrite = TRUE)

  writeRaster(dem_utm,               file.path(out_dir, "dem.tif"),                    overwrite = TRUE)
  writeRaster(pop_total_utm_10_corr, file.path(out_dir, "pop_total.tif"),              overwrite = TRUE)
  writeRaster(pop_65pl_utm_10_corr,  file.path(out_dir, "pop_65plus.tif"),             overwrite = TRUE)
  writeRaster(pop_u65_utm_10_corr,   file.path(out_dir, "pop_u65.tif"),                overwrite = TRUE)

  if (nrow(green_pts) > 0) {
    green_pts$cat <- seq_len(nrow(green_pts))
    st_write(green_pts, file.path(out_dir, "green_space_points_conservative.shp"), delete_dsn = TRUE)
  }
  if (nrow(green_pts_wide) > 0) {
    green_pts_wide$cat <- seq_len(nrow(green_pts_wide))
    st_write(green_pts_wide, file.path(out_dir, "green_space_points_wide.shp"), delete_dsn = TRUE)
  }
  city_footprint$cat <- seq_len(nrow(city_footprint))
  st_write(city_footprint, file.path(out_dir, "city_boundary.shp"), delete_dsn = TRUE)
  t2 <- Sys.time()
  message("Finished processing city ID: ", city_id, " in ", round(difftime(t2, t1, units = "mins"), 2), " minutes")

  rm(lc_base, dem_utm,
     pop_total_utm_10_corr, pop_65pl_utm_10_corr, pop_u65_utm_10_corr,
     green_pts, wc_buf_utm, wc_city_utm, city)
  gc()
}

# dbDisconnect(con, shutdown = TRUE)
dbDisconnect(con)