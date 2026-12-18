# =============================================================================
# get_inputs.R - build the AccessMod inputs for one Slurm array task
# -----------------------------------------------------------------------------
# Called by sh/analysis.sh inside the accessmodinputs image. For every city of
# the task (see init.R) it writes to /inputs/<ISO3>_<ID>/:
#   landcover_merged.tif   20 m, 3 km buffer: ESA WorldCover 2021 + Overture
#                          roads (class 1001-1025); barriers (water, rail,
#                          runways, military, airports) set to NA
#   dem.tif                elevation (elevatr, z = 12), same grid
#   pop_total.tif, pop_65plus.tif, pop_u65.tif
#                          WorldPop 2025 100 m, mass-preserving to 20 m
#   green_space_raster_{conservative,wide}.tif
#   green_space_points_{conservative,wide}.shp
#                          centres of green-space edge cells = AccessMod start
#                          points ("facilities")
#   city_boundary.shp      GHS-UCDB footprint, used to clip the results
# and to /out/<ISO3>_<ID>/ the green-space summary and metrics.
# Cities whose inputs already exist in a tmp folder are skipped: empty
# data/inputs/tmp/ before a run with changed code or data.
#
# Logs (results folder, appended by all tasks, see log_city() in functions.R):
#   log_errors.txt      a download or query failed: the city is skipped, its
#                       result and input folders are removed, so it shows as
#                       "missing" in make_remaining_config.R and can be rerun
#   no_green_space.txt  every query worked but the city has no green space
#                       (>= 0.5 ha) of either definition: nothing to compute
#
# Metrics-only mode (METRICS_ONLY=1, set by sh/metrics.sh; see run.sh, MODE=
# metrics): only the green-space summary and metrics are written to /out; no
# DEM, WorldPop, barriers or AccessMod inputs. Use a separate results folder.
# =============================================================================

source("/UGA/R/init.R")
metrics_only <- Sys.getenv("METRICS_ONLY") == "1"
if (metrics_only) message("METRICS_ONLY mode: green-space summary and metrics only")

city_ids <- cities_chunk$ID_UC_G0

# Overture connection setup (once per run) ---------------------------------
# Overture removes old releases from S3 after a few months: record the release
# used with the results. All cities of a run must use the same release.
ovt_release <- "2026-11-18.0"
con <- dbConnect(duckdb::duckdb())
dbExecute(con, "INSTALL spatial; LOAD spatial;")
dbExecute(con, "INSTALL httpfs; LOAD httpfs;")
dbExecute(con, "SET s3_region='us-west-2';")
dbExecute(con, "SET enable_http_metadata_cache=true;")
dbExecute(con, "SET enable_object_cache=true;")
dbExecute(con, "SET threads=4;")  # adjust to your actual core count

# Columns needed by the filters (see ovt_read_bbox() in functions.R)
GREEN_COLS <- "id, subtype, class, surface, source_tags, sources, bbox"
WATER_COLS <- "id, subtype, class, is_intermittent, source_tags, sources, bbox"

# Overture query for the current city (uses `bb`). A failure is stored in
# `ovt_error` instead of returning NULL as if there were no features; once a
# query has failed the next ones are not sent. The loop checks `ovt_error`
# and skips the city.
ovt_get <- function(...) {
  if (!is.null(ovt_error)) return(NULL)
  args <- list(...)
  tryCatch(ovt_read_bbox(con, bb, release = ovt_release, ...), error = function(e) {
    ovt_error <<- paste0("Overture ", args$theme, "/", args$type, ": ", conditionMessage(e))
    NULL
  })
}

# Skip the current city: log it and remove its result and input folders
skip_city <- function(file, step, msg) {
  log_city(file, city_key, step, msg)
  if (!metrics_only) unlink(result_dir, recursive = TRUE)
  unlink(out_dir, recursive = TRUE)
}

for (city_id in city_ids) {
  t1 <- Sys.time()
  message("Processing city ID: ", city_id)
  ovt_error <- NULL

  # City hull and local UTM zone --------------------------------------------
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
  iso3_lc  <- tolower(iso3)
  city_key <- paste0(iso3, "_", city_id)

  # Footprint for clipping travel time rasters
  city_footprint <- footprint[footprint$ID_UC_G0 == city_id, ]
  sf::sf_use_s2(FALSE)
  city_footprint <- st_make_valid(city_footprint)
  sf::sf_use_s2(TRUE)
  city_footprint <- st_transform(city_footprint, utm_crs)

  # Output folders: AccessMod inputs (tmp) and per-city results
  # (the empty input folder is needed even when inputs are reused: accessmod.R
  # finds the city through it and then looks up the existing inputs)
  out_dir <- file.path(tmp_dir, city_key)
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  result_dir <- file.path("/out", city_key)

  # Check if inputs already exists in another directory (e.g. from a previous run)
  TMP_DIR <- "/UGA/data/inputs/tmp"   # = $RUN_DIR/data/inputs/tmp (bound in analysis.sh)
  all_inputs <- if (metrics_only) "" else check_inputs_exist(iso_id = city_key, tmp_dir = TMP_DIR)
  if (all_inputs != "") {
    message("Inputs already exist for city ID: ", city_id, " in directory: ", all_inputs)
    next
  }
  dir.create(result_dir, showWarnings = FALSE, recursive = TRUE)

  message("Downloading Land Cover data...")
  # Process the landcover data -----------------------------------------------
  s3_url_prefix <- "https://esa-worldcover.s3.eu-central-1.amazonaws.com"
  grid_url      <- paste0(s3_url_prefix, "/esa_worldcover_grid.geojson")
  grid <- tryCatch(st_read(grid_url, quiet = TRUE), error = function(e) conditionMessage(e))
  if (is.character(grid)) {
    skip_city(log_error_file, "worldcover", paste("tile grid download failed:", grid)); next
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
    skip_city(log_error_file, "worldcover", "no tile could be read"); next
  }

  wc_city     <- if (length(cropped_list) == 1) cropped_list[[1]] else do.call(mosaic, cropped_list)
  wc_buf_utm  <- project(wc_city, utm_crs, method = "near", res = 20)  # buffered template (20 m)
  wc_city_utm <- crop(wc_buf_utm, city_utm)   # bounding rectangle of the city hull (not masked); grid of the population rasters

  if (!metrics_only) {
  # Download and clip the DEM -----------------------------------------------
  message("Downloading DEM data...")
  dem_r <- tryCatch(
    get_elev_raster(locations = city_buf_wgs84, z = 12, clip = "locations"),
    error = function(e) conditionMessage(e)
  )
  if (is.character(dem_r)) {
    skip_city(log_error_file, "dem", paste("download failed:", dem_r)); next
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

  # Manual-download fallback for countries the WorldPop STAC API does not serve
  # (e.g. Kosovo, XKX). Put the WorldPop files, with their original names, in
  # data/inputs/worldpop_manual/<iso3 lower case>/:
  #   <iso3>_pop_2025_CN_100m_R2025A_v1.tif
  #   <iso3>_agesex_structures_2025_CN_100m_R2025A_v1/<iso3>_t_<65..90>_2025_CN_100m_R2025A_v1.tif
  age_codes_65pl <- c("65", "70", "75", "80", "85", "90")
  manual_dir     <- file.path("/UGA/data/inputs/worldpop_manual", iso3_lc)
  manual_total   <- file.path(manual_dir, paste0(iso3_lc, "_pop_", pop_year, "_CN_100m_R2025A_v1.tif"))
  manual_age65   <- file.path(manual_dir,
    paste0(iso3_lc, "_agesex_structures_", pop_year, "_CN_100m_R2025A_v1"),
    paste0(iso3_lc, "_t_", age_codes_65pl, "_", pop_year, "_CN_100m_R2025A_v1.tif"))

  # Country cache: downloaded once per country (see worldpop_fill_cache())
  if (!all(file.exists(c(total_path, age65_paths)))) {
    pop_err <- tryCatch({
      worldpop_fill_cache(iso3, pop_cache_dir, total_path, age65_paths, age_codes_65pl,
                          pop_year, pop_project, pop_res, manual_total, manual_age65)
      ""
    }, error = function(e) conditionMessage(e))
    if (nzchar(pop_err)) {
      skip_city(log_error_file, "worldpop", pop_err); next
    }
  }
  message("Using cached WorldPop rasters in: ", pop_cache_dir)
  r_total          <- rast(total_path)
  r_65pl_list_full <- lapply(age65_paths, rast)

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
  }  # end if (!metrics_only): DEM and WorldPop

  # Overture extraction of roads, greenspaces and barriers ------------------
  # Use buffered bbox so features near the city edge are fully captured
  bb         <- st_bbox(city_buf_wgs84)
  city_valid <- st_make_valid(city_buf_wgs84)
  sf::sf_use_s2(FALSE)
  message("Downloading Overture data for roads, green spaces, and barriers...")

  # Green space polygons ----------------------------------------------------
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
  green_use_raw <- ovt_get(
    theme   = "base",
    type    = "land_use",
    where   = "
      subtype IN (
        'park', 'recreation', 'recreation_ground',
        'nature_reserve', 'village_green', 'garden', 'allotment', 'cemetery'
      )
    ",
    select_cols = GREEN_COLS
  )

  message("Downloading Overture data for green spaces (forest/grass)...")
  green_land_raw <- ovt_get(
    theme   = "base",
    type    = "land",
    where   = "subtype IN ('forest', 'grass', 'shrub')",
    select_cols = GREEN_COLS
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

  if (!is.null(ovt_error)) {
    sf::sf_use_s2(TRUE)
    skip_city(log_error_file, "overture", ovt_error); next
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
    if (!is.null(greenspace)) {
      greenspace <- filter_access_public(greenspace)
    } else {
      sf::sf_use_s2(TRUE)
      skip_city(no_green_space_file, "no_polygons", "green-space features found but none is a polygon in the city"); next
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
    sf::sf_use_s2(TRUE)
    skip_city(no_green_space_file, "none_found", "no green-space feature in the Overture queries"); next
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

  # Green space summary CSV: number and area (km2) of polygons by
  # subtype x class x surface, for wide, conservative and wide-only
  # (summarise_greenspace_tags() in functions.R).
  # Areas inside the GHS-UCDB footprint only (the polygons were clipped to the
  # 3 km buffer around the hull), so that pct_city_area refers to the same
  # area as the metrics and the zonal stats.
  city_area_km2 <- as.numeric(st_area(city_footprint)) / 1e6
  gs_in_city <- NULL
  if (!is.null(gs_classified)) {
    gs_in_city <- suppressWarnings(st_intersection(gs_classified, st_geometry(city_footprint)))
    gs_in_city$area_m2 <- as.numeric(st_area(gs_in_city))
    gs_in_city <- gs_in_city[gs_in_city$area_m2 > 0, ]
  }
  greenspace_summary <- summarise_greenspace_tags(
    gs_in_city, city_area_km2, city_id, iso3
  )
  if (!is.null(greenspace_summary)) {
    write.csv(greenspace_summary,
      file.path(result_dir, glue("{city_id}_{iso3}_greenspace_summary.csv")),
      row.names = FALSE)
    message("Saved green space summary (wide/conservative/wide-only, by subtype/class/surface) for city ID ", city_id)
  }
  # Rasterize green spaces -> full polygon raster (conservative def)
  message("Rasterizing green spaces...")
  footprint_v <- vect(city_footprint)   # metrics are computed inside the footprint
  if (is.null(greenspace_cons)) {
    green_pts    <- st_as_sf(st_sfc(), crs = st_crs(city))
    green_r0     <- wc_buf_utm;  values(green_r0)      <- NA
    green_r0_city <- wc_city_utm; values(green_r0_city) <- NA
  } else {
    greens_cons_v  <- vect(greenspace_cons)
    green_r0       <- rasterize(greens_cons_v, wc_buf_utm,  field = 1, background = NA)
    green_r0_city  <- crop(green_r0, wc_city_utm)   # hull rectangle, NA background: AccessMod input (not the metrics)
    writeRaster(green_r0_city, file.path(out_dir, "green_space_raster_conservative.tif"), overwrite = TRUE)
    # Metrics raster: 1 = green, 0 = not green inside the footprint, NA outside.
    # crop() only cuts to the bounding rectangle: mask() to the footprint so
    # landscapemetrics (which ignores NA) uses the footprint as the landscape.
    # touches = FALSE keeps cells whose centre is inside, as r.mask does.
    green_r0_bin      <- rasterize(greens_cons_v, wc_buf_utm,  field = 1, background = 0)
    green_r0_city_bin <- mask(crop(green_r0_bin, wc_city_utm), footprint_v, touches = FALSE)
  }

  # Rasterize wide green space definition
  if (is.null(greenspace_wide)) {
    green_pts_wide <- st_as_sf(st_sfc(), crs = st_crs(city))
    green_r0_wide <- wc_buf_utm;  values(green_r0_wide) <- NA
    green_r0_wide_city <- wc_city_utm; values(green_r0_wide_city) <- NA
  } else {
    greens_wide_v <- vect(greenspace_wide)
    green_r0_wide <- rasterize(greens_wide_v, wc_buf_utm, field = 1, background = NA)
    green_r0_wide_city <- crop(green_r0_wide, wc_city_utm)   # hull rectangle, NA background: AccessMod input (not the metrics)
    writeRaster(green_r0_wide_city, file.path(out_dir, "green_space_raster_wide.tif"), overwrite = TRUE)
    green_r0_wide_bin <- rasterize(greens_wide_v, wc_buf_utm, field = 1, background = 0)
    green_r0_wide_city_bin <- mask(crop(green_r0_wide_bin, wc_city_utm), footprint_v, touches = FALSE)
  }

  # Boundary cell centroids at 20 m = AccessMod start points ("facilities")
  # boundaries() flags the edge cells of each green patch; we keep the ones
  # inside the patch and take their centres. Green cells themselves get travel
  # time 0 later in accessmod.R.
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
    sf::sf_use_s2(TRUE)
    skip_city(no_green_space_file, "none_after_filtering",
              "no green space >= 0.5 ha of either definition (after access, area and class filters)"); next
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

  if (metrics_only) {
    sf::sf_use_s2(TRUE)
    unlink(out_dir, recursive = TRUE)
    message("Metrics done for city ID: ", city_id, " in ", round(difftime(Sys.time(), t1, units = "mins"), 2), " minutes")
    next
  }

  # Roads -------------------------------------------------------------------
  message("Downloading Overture data for roads...")
  roads_raw <- ovt_get(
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
    "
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
  water_lines_raw <- ovt_get(
    theme = "base", type = "water",
    where = "subtype IN ('river', 'canal', 'stream')",
    select_cols = WATER_COLS
  )
  water_lines <- tryCatch(prep_sf(water_lines_raw, utm_crs, "LINESTRING"), error = function(e) NULL)
  if (!is.null(water_lines)) {
    water_lines <- filter_intermittent_seasonal(water_lines)
  }

  # Water bodies (polygons)
  water_poly_raw <- ovt_get(
    theme = "base", type = "water",
    select_cols = WATER_COLS
  )
  water_poly <- tryCatch(prep_sf(water_poly_raw, utm_crs, "POLYGON"), error = function(e) NULL)
  if (!is.null(water_poly)) {
    water_poly <- filter_intermittent_seasonal(water_poly)
  }

  # Railways (lines)
  message("Downloading Overture data for railways...")
  # Overture rail classes are gauges/types (standard_gauge, subway, tram, ...);
  # tunnels and bridges are flags (rail_flags), possibly on part of a segment
  # only: those stretches are cut out (rail_keep_parts() in functions.R).
  # All other rail, including abandoned, disused or under construction, is a
  # barrier.
  rail_raw <- ovt_get(
    theme   = "transportation", type = "segment",
    where   = "subtype = 'rail' OR class IN ('rail', 'light_rail', 'subway', 'tram', 'narrow_gauge', 'monorail')",
    select_cols = paste("id, subtype, class, sources, bbox,", RAIL_CUT_SQL)
  )
  rail_lines <- tryCatch(prep_sf(rail_raw, utm_crs, "LINESTRING"), error = function(e) NULL)
  rail_lines <- rail_keep_parts(rail_lines)

  # Airport lines (runway / taxiway)
  air_lines_raw <- ovt_get(
    theme = "transportation", type = "segment",
    where = "class IN ('runway', 'taxiway')"
  )
  air_lines <- tryCatch(prep_sf(air_lines_raw, utm_crs, "LINESTRING"), error = function(e) NULL)

  # Military polygons
  mil_raw   <- ovt_get(theme = "base", type = "land_use",
    where = "subtype = 'military'")
  mil_mpoly <- tryCatch(prep_sf(mil_raw, utm_crs, "POLYGON"), error = function(e) NULL)

  # Airport polygons
  air_poly_raw <- ovt_get(theme = "base", type = "land_use",
    where = "subtype IN ('aerodrome', 'airport', 'apron')")
  air_poly  <- tryCatch(prep_sf(air_poly_raw, utm_crs, "POLYGON"), error = function(e) NULL)

  sf::sf_use_s2(TRUE)

  # A failed road or barrier query would give wrong travel times: skip
  if (!is.null(ovt_error)) {
    skip_city(log_error_file, "overture", ovt_error); next
  }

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

  # Merge landcover (WorldCover base + barriers + roads) -----------------------
  # Order matters:
  #   1. WorldCover; barrier cells (water lines/polygons, rail, runways) -> NA
  #   2. WorldCover water (class 80) -> NA
  #   3. roads on top (classes 1001-1025): road speed wherever there is a
  #      road, and a road crossing a barrier makes it passable (= bridge)
  #   4. airports and military polygons -> NA on top of everything (roads too)
  # NA cells are impassable in AccessMod. Every remaining class must have a
  # speed in data/inputs/scenarios/*.csv.
  message("Merging landcover and barriers...")
  roads_rast <- if (!is.null(roads) && nrow(roads) > 0) {
    rasterize(roads, wc_buf_utm, "class", background = NA, touches = TRUE)
  } else {
    r <- wc_buf_utm; values(r) <- NA; r
  }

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
  landcover_merged <- terra::cover(roads_rast, landcover_barrier)   # roads on top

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

dbDisconnect(con)