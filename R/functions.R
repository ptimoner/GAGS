# =============================================================================
# functions.R - helpers for get_inputs.R (via init.R) and accessmod.R
#   prep_sf()                       clean geometries and reproject to UTM
#   extract_source_tag()            read an OSM tag from Overture source_tags
#   filter_access_public()          drop green spaces with restricted access
#   filter_intermittent_seasonal()  drop intermittent/seasonal water features
#   summarise_greenspace_tags()     green-space summary table per city
#   ovt_s3(), ovt_read_bbox()       query Overture (OSM-sourced) by bbox
#   worldpop_fill_cache()           download a country's WorldPop rasters once
#   rail_keep_parts()               drop rail tunnel and bridge stretches
#   make_mass_preserving_100m()     reproject population keeping totals
#   check_inputs_exist()            find complete inputs from a previous run
#   greenspace_metrics()            landscape metrics of green space per city
#   log_city()                      append one line to a run log
# =============================================================================

# Run logs (log_errors.txt, no_green_space.txt, log_errors_accessmod.txt in
# the results folder) are shared by all array tasks and only appended to.
# One line per event:  <time> | <ISO3>_<ID> | <step> | <message>
log_city <- function(file, city_key, step, msg) {
  line <- paste(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), city_key, step,
                gsub("[\r\n]+", " ", msg), sep = " | ")
  write(line, file = file, append = TRUE)
  message(line)
}

# Geometry normalisation + reproject — for features only used as rasters.
# Clipping is done implicitly by rasterizing on the buffered landcover grid.
prep_sf <- function(x, utm_crs, geom_type = c("LINESTRING", "POLYGON")) {
  geom_type <- match.arg(geom_type)

  if (is.null(x) || !inherits(x, "sf") || nrow(x) == 0) return(NULL)

  x <- st_make_valid(x)
  x <- st_collection_extract(x, geom_type, warn = FALSE)
  if (nrow(x) == 0) return(NULL)

  st_transform(x, utm_crs)
}

# Read one OSM tag's value out of Overture's `source_tags` column.
# The DuckDB R client returns MAP(VARCHAR, VARCHAR) as a list column, one
# data frame of key/value rows per feature (NULL/0-row where no tags exist).
# Confirmed against live Overture data (release 2026-06-17.0): e.g. park
# polygons carry access=private, water features carry intermittent=yes/no,
# directly in this column even though there's no flat `access` column.
extract_source_tag <- function(x, key) {
  if (!"source_tags" %in% names(x)) return(rep(NA_character_, nrow(x)))
  vapply(x$source_tags, function(m) {
    if (is.null(m) || !is.data.frame(m) || nrow(m) == 0) return(NA_character_)
    v <- m$value[m$key == key]
    if (length(v) == 0) NA_character_ else v[1]
  }, character(1))
}

# access values that mean "not open to the general public": no legal/implicit
# right of entry (private/no), or entry restricted to a specific group rather
# than the public at large (customers of an attached business, agricultural
# workers). 'permissive' is deliberately NOT excluded here - the public can
# currently walk in even without a permanent right of way.
RESTRICTED_ACCESS_VALUES <- c("private", "no", "customers", "agricultural")

# surface values that mean "not a natural/walkable green surface" for the
# narrow/conservative definition (hard paving, sand courts, etc.). Overture
# prefixes surface values for recreation-typed features (e.g. "recreation_
# paved", "recreation_sand") rather than returning the bare OSM value
# ("paved", "sand") - both the bare and recreation-prefixed forms are listed
# here so the exclusion actually matches. "recreation_grass" is deliberately
# NOT excluded - grass is a genuine natural/walkable surface.
RESTRICTED_SURFACE_VALUES <- c(
  "sand", "asphalt", "paved", "concrete", "paving_stones", "cobblestone",
  "recreation_paved", "recreation_sand"
)

# function to filter the accessibility of green spaces
# Overture-sourced data has no flat 'access' column, but the original OSM tag
# is preserved in 'source_tags' (see extract_source_tag()); raw OSM/Overpass
# data exposes it as a flat 'access' column or hstore-style 'other_tags'.
filter_access_public <- function(x) {
  if (is.null(x) || !inherits(x, "sf") || nrow(x) == 0) return(NULL)

  if ("access" %in% names(x)) {
    x <- x |> filter(is.na(access) | !access %in% RESTRICTED_ACCESS_VALUES)
  } else if ("source_tags" %in% names(x)) {
    access_tag <- extract_source_tag(x, "access")
    x <- x |> filter(is.na(access_tag) | !access_tag %in% RESTRICTED_ACCESS_VALUES)
  } else if ("other_tags" %in% names(x)) {
    x <- x |>
      mutate(access_tag = str_match(other_tags, '"access"=>"([^"]+)"')[, 2]) |>
      filter(is.na(access_tag) | !access_tag %in% RESTRICTED_ACCESS_VALUES) |>
      select(-access_tag)
  }

  if (nrow(x) == 0) NULL else x
}

# function to filter the seasonality of waterways
# Overture water features expose 'is_intermittent' as a dedicated boolean
# column; 'seasonal'/'amenity'/'tunnel' have no dedicated column and are only
# recoverable from 'source_tags' (see extract_source_tag()). Raw OSM/Overpass
# data exposes all four as flat columns or hstore-style 'other_tags'.
filter_intermittent_seasonal <- function(x) {
  if (is.null(x) || !inherits(x, "sf") || nrow(x) == 0) return(NULL)

  # ---- intermittent ----------------------------------------------------
  if ("is_intermittent" %in% names(x)) {
    x <- x |> dplyr::filter(is.na(is_intermittent) | !is_intermittent)
  } else if ("intermittent" %in% names(x)) {
    x <- x |> dplyr::filter(is.na(intermittent) | intermittent != "yes")
  } else if ("source_tags" %in% names(x)) {
    intermittent_tag <- extract_source_tag(x, "intermittent")
    x <- x |> dplyr::filter(is.na(intermittent_tag) | intermittent_tag != "yes")
  } else if ("other_tags" %in% names(x)) {
    x <- x |> dplyr::filter(!stringr::str_detect(other_tags, '"intermittent"=>"yes"'))
  }

  # ---- seasonal --------------------------------------------------------
  if ("seasonal" %in% names(x)) {
    x <- x |> dplyr::filter(is.na(seasonal) | !seasonal %in% c("yes", "summer", "winter"))
  } else if ("source_tags" %in% names(x)) {
    seasonal_tag <- extract_source_tag(x, "seasonal")
    x <- x |> dplyr::filter(is.na(seasonal_tag) | !seasonal_tag %in% c("yes", "summer", "winter"))
  } else if ("other_tags" %in% names(x)) {
    x <- x |> dplyr::filter(
      !stringr::str_detect(
        other_tags,
        '"seasonal"=>"yes"|\"seasonal\"=>\"summer\"|\"seasonal\"=>\"winter\"'
      )
    )
  }

  # ---- amenity = fountain (exclude) ------------------------------------
  if ("amenity" %in% names(x)) {
    x <- x |> dplyr::filter(is.na(amenity) | amenity != "fountain")
  } else if ("source_tags" %in% names(x)) {
    amenity_tag <- extract_source_tag(x, "amenity")
    x <- x |> dplyr::filter(is.na(amenity_tag) | amenity_tag != "fountain")
  } else if ("other_tags" %in% names(x)) {
    x <- x |> dplyr::filter(!stringr::str_detect(other_tags, '"amenity"=>"fountain"'))
  }

  # ---- culvert / tunnel logic ------------------------------------------
  if ("tunnel" %in% names(x)) {
    x <- x |> dplyr::filter(is.na(tunnel) | !tunnel %in% c("yes", "culvert"))
  } else if ("source_tags" %in% names(x)) {
    tunnel_tag <- extract_source_tag(x, "tunnel")
    x <- x |> dplyr::filter(is.na(tunnel_tag) | !tunnel_tag %in% c("yes", "culvert"))
  } else if ("other_tags" %in% names(x)) {
    x <- x |> dplyr::filter(
      !stringr::str_detect(other_tags, '"tunnel"=>"yes"|\"tunnel\"=>\"culvert\"')
    )
  }

  if (nrow(x) == 0) NULL else x
}

# Tidy long-format breakdown of green space area/count by wide/conservative/
# wide-only scope, one row per unique subtype x class x surface combination
# (fully granular - no TOTAL/rollup rows; sum/group_by whatever slice you
# need from this directly). Mirrors the dissection used to compare
# definitions across cities (e.g. Kuala Lumpur: wide 235.7 km2 / 13.6% of
# city, conservative 29.3 km2 / 1.7%, wide-only 206.4 km2 dominated by
# wood/forest - all reproducible by summing this table's rows per scope).
# Surfaces tags like class="playground"/"dog_park" that a subtype-only
# grouping would otherwise collapse into "recreation"/"park" totals.
# `gs_classified` must have `subtype`, `area_m2`, `in_wide`, `in_cons`
# columns (as produced by the wide/conservative classification step);
# `class`/`surface` are NA where the underlying data has no such column
# (e.g. natural-cover rows from Overture's `land` type never carry a
# meaningful `class` after harmonisation - see section 4 of the green space
# download).
# Areas are those inside the city hull (get_inputs.R clips the polygons to the
# hull before calling this), so pct_city_area is relative to the same area.
# Overture polygons can overlap (e.g. a park and the grass inside it, from the
# land_use and land queries), so rows of one scope must not be summed to get
# a total green-space share: use greenspace_city_metrics_<def>.csv (pland).
summarise_greenspace_tags <- function(gs_classified, city_area_km2, city_id, iso3) {
  if (is.null(gs_classified) || nrow(gs_classified) == 0) return(NULL)

  has_class   <- "class"   %in% names(gs_classified)
  has_surface <- "surface" %in% names(gs_classified)

  by_scope <- function(df, scope_name) {
    df |>
      sf::st_drop_geometry() |>
      dplyr::mutate(
        class   = if (has_class)   .data$class   else NA_character_,
        surface = if (has_surface) .data$surface else NA_character_
      ) |>
      dplyr::group_by(subtype, class, surface) |>
      dplyr::summarise(n = dplyr::n(), area_km2 = sum(area_m2) / 1e6, .groups = "drop") |>
      dplyr::mutate(scope = scope_name)
  }

  dplyr::bind_rows(
    by_scope(dplyr::filter(gs_classified, in_wide),              "wide"),
    by_scope(dplyr::filter(gs_classified, in_cons),               "conservative"),
    by_scope(dplyr::filter(gs_classified, in_wide & !in_cons),    "wide_only")
  ) |>
    dplyr::mutate(
      city_id       = city_id,
      iso3          = iso3,
      city_area_km2 = city_area_km2,
      pct_city_area = 100 * area_km2 / city_area_km2
    ) |>
    dplyr::relocate(city_id, iso3, scope, subtype, class, surface, n, area_km2, pct_city_area, city_area_km2) |>
    dplyr::arrange(factor(scope, levels = c("wide", "conservative", "wide_only")), subtype, dplyr::desc(area_km2))
}


# Overture helpers --------------------------------------------------------

# Build S3 path for a given Overture theme/type and release
ovt_s3 <- function(theme, type, release) {
  glue::glue("s3://overturemaps-us-west-2/release/{release}/theme={theme}/type={type}/*.parquet")
}

# Bounding-box query against Overture parquet files — OSM-sourced features only.
# con     : active DuckDB connection (with spatial + httpfs loaded)
# bb      : sf bbox for the city (WGS 84)
# release : Overture release string, e.g. "2026-06-17.0"
# select_cols: attribute columns to return. The filters need more than the
#   default: green spaces need `surface` and `source_tags` (OSM access tag),
#   water needs `is_intermittent` and `source_tags` (seasonal, tunnel, ...).
#   A filter whose column is missing silently keeps every feature.
# Geometry is read with ST_AsWKB() to avoid a "reading wkb type 0" error.
# A failed query (network, S3, release removed) stops with an error: the
# caller decides what to do (get_inputs.R skips the city and logs it).
ovt_read_bbox <- function(con, bb, theme, type, where = "TRUE", release,
                          select_cols = "id, subtype, class, sources, bbox") {
  path <- ovt_s3(theme, type, release)
  sql <- glue::glue("
    SELECT {select_cols}, ST_AsWKB(geometry) AS geometry
    FROM read_parquet('{path}')
    WHERE
      bbox.xmin <= {bb['xmax']}
      AND bbox.xmax >= {bb['xmin']}
      AND bbox.ymin <= {bb['ymax']}
      AND bbox.ymax >= {bb['ymin']}
      AND geometry IS NOT NULL
      AND NOT ST_IsEmpty(geometry)
      AND regexp_matches(cast(sources AS VARCHAR), '(?i)openstreetmap|osm')
      AND ({where})
  ")
  x <- DBI::dbGetQuery(con, sql)
  if (nrow(x) == 0) return(NULL)
  geom_col <- intersect(c("geometry", "geom"), names(x))[1]
  if (is.na(geom_col)) { message("No geometry column returned."); return(NULL) }
  geom_sf <- sf::st_as_sfc(x[[geom_col]], EWKB = TRUE, crs = 4326)
  x[[geom_col]] <- NULL
  sf::st_sf(x, geometry = geom_sf, crs = 4326)
}

# Fill the WorldPop cache of one country: total population and the six 65+
# age rasters (65, 70, ..., 90), 100 m, from the WorldPop STAC API or, for
# countries the API does not serve (e.g. Kosovo), from manual_total /
# manual_age65 if those files exist.
# Several array tasks can reach the same country at once. The first one
# creates <cache>.lock (dir.create is atomic) and downloads; the others wait
# until the files are there. Files are written under a temporary name and then
# renamed, so a waiting task never reads a half-written raster. On any
# problem it stops with an error and leaves no lock behind. A lock left by a
# killed task is removed by run.sh at the next submission.
worldpop_fill_cache <- function(iso3, pop_cache_dir, total_path, age65_paths,
                                age_codes, pop_year, pop_project, pop_res,
                                manual_total, manual_age65, wait_min = 90) {
  complete <- function() all(file.exists(c(total_path, age65_paths)))
  lock_dir <- paste0(pop_cache_dir, ".lock")
  dir.create(dirname(lock_dir), recursive = TRUE, showWarnings = FALSE)

  if (!dir.create(lock_dir, showWarnings = FALSE)) {
    message("WorldPop cache for ", iso3, " is being filled by another task, waiting...")
    t0 <- Sys.time()
    while (!complete()) {
      if (!dir.exists(lock_dir) && !complete())
        stop("the task filling the WorldPop cache of ", iso3, " failed")
      if (difftime(Sys.time(), t0, units = "mins") > wait_min)
        stop("timeout (", wait_min, " min) waiting for the WorldPop cache of ", iso3)
      Sys.sleep(20)
    }
    return(invisible(TRUE))
  }
  on.exit(unlink(lock_dir, recursive = TRUE), add = TRUE)
  if (complete()) return(invisible(TRUE))   # filled just before we got the lock
  dir.create(pop_cache_dir, recursive = TRUE, showWarnings = FALSE)

  save_raster <- function(src, dst) {
    tmp <- sub("\\.tif$", ".part.tif", dst)
    writeRaster(rast(src), tmp, overwrite = TRUE)
    if (!file.rename(tmp, dst)) stop("could not write ", dst)
  }

  if (file.exists(manual_total) && all(file.exists(manual_age65))) {
    message("Using manually downloaded WorldPop rasters for ", iso3)
    save_raster(manual_total, total_path)
    for (k in seq_along(age65_paths)) save_raster(manual_age65[k], age65_paths[k])
    return(invisible(TRUE))
  }

  message("Downloading WorldPop rasters for ", iso3, " to: ", pop_cache_dir)
  res <- stac("https://api.stac.worldpop.org/") |>
    stac_search(collections = iso3, limit = 500) |>
    get_request()
  features <- res$features
  if (length(features) == 0) stop("no WorldPop STAC items for ", iso3)

  items <- tibble(
    item_id    = map_chr(features, ~ .x$id),
    year       = map_int(features, ~ .x$properties$year %||% NA_integer_),
    project    = map_chr(features, ~ .x$properties$project %||% NA_character_),
    resolution = map_chr(features, ~ .x$properties$resolution %||% NA_character_)
  )
  assets <- map_df(features, function(f) {
    if (length(f$assets) == 0) return(NULL)
    tibble(item_id = f$id, href = map_chr(f$assets, ~ .x$href %||% NA_character_))
  }) |> filter(!is.na(href))
  catalog <- assets |> left_join(items, by = "item_id")

  total_href <- catalog |>
    filter(year == pop_year, project == pop_project, resolution == pop_res,
           str_detect(href, "\\.tif$")) |>
    pull(href)
  if (length(total_href) == 0) stop("no WorldPop total raster for ", iso3, " in ", pop_year)

  pattern_65pl <- paste0("_t_(", paste(age_codes, collapse = "|"), ")_", pop_year, "_")
  age_hrefs <- catalog |>
    filter(year == pop_year, resolution == pop_res,
           str_detect(href, "\\.tif$"), str_detect(href, pattern_65pl)) |>
    mutate(age_code = str_match(href, "_t_([0-9]{2})_")[, 2]) |>
    group_by(age_code) |> slice(1) |> ungroup()
  missing_ages <- setdiff(age_codes, age_hrefs$age_code)
  if (length(missing_ages) > 0)
    stop("no WorldPop age raster(s) ", paste(missing_ages, collapse = ", "), " for ", iso3)

  message("WorldPop total: ", total_href[1])
  save_raster(total_href[1], total_path)
  for (k in seq_along(age_codes)) {
    href <- age_hrefs$href[age_hrefs$age_code == age_codes[k]]
    message("WorldPop age ", age_codes[k], ": ", href)
    save_raster(href, age65_paths[k])
  }
  invisible(TRUE)
}

# Rail segments: parts that are not barriers ---------------------------------
# Overture gives rail flags per stretch of a segment (`between` = fractions of
# its length, NULL = whole segment). Stretches flagged as tunnel or bridge are
# not barriers (abandoned, disused and under construction rail still are).
# RAIL_CUT_SQL
# returns them as text, e.g. "[[0.0, 1.0]]", "[[0.8, 1.0]]" or "[]".
RAIL_CUT_FLAGS <- c("is_tunnel", "is_bridge")
RAIL_CUT_SQL <- paste0(
  "CAST(list_transform(list_filter(rail_flags, f -> list_has_any(f.values, ['",
  paste(RAIL_CUT_FLAGS, collapse = "','"),
  "'])), f -> coalesce(f.between, [0.0, 1.0])) AS VARCHAR) AS rail_cut")

# Keep the parts of each line outside the stretches in `rail_cut` (projected
# lines, e.g. UTM). Fractions are applied to the projected length, which is
# close enough at segment scale. Lines with no stretch are kept whole;
# multi-part lines are kept whole.
rail_keep_parts <- function(x) {
  if (is.null(x) || nrow(x) == 0 || !"rail_cut" %in% names(x)) return(x)
  num_re <- "[-+]?[0-9]*\\.?[0-9]+([eE][-+]?[0-9]+)?"
  sub_line <- function(m, a, b) {           # m: coordinates, a/b: fractions
    d <- c(0, cumsum(sqrt(rowSums(diff(m)^2)))); L <- d[length(d)]
    at <- function(t) {
      t <- t * L; i <- max(which(d <= t))
      if (i == nrow(m) || d[i + 1] == d[i]) return(m[i, ])
      m[i, ] + (m[i + 1, ] - m[i, ]) * (t - d[i]) / (d[i + 1] - d[i])
    }
    inner <- m[d > a * L & d < b * L, , drop = FALSE]
    st_linestring(rbind(at(a), inner, at(b)))
  }
  geoms <- st_geometry(x); out_geom <- list(); out_idx <- integer(0)
  for (i in seq_len(nrow(x))) {
    s <- x$rail_cut[i]
    v <- if (is.na(s)) numeric(0) else as.numeric(regmatches(s, gregexpr(num_re, s))[[1]])
    g <- geoms[[i]]
    if (length(v) < 2 || !inherits(g, "LINESTRING")) {
      out_geom <- c(out_geom, list(g)); out_idx <- c(out_idx, i); next
    }
    cut <- matrix(pmin(pmax(v, 0), 1), ncol = 2, byrow = TRUE)
    cut <- cut[order(cut[, 1]), , drop = FALSE]
    keep_from <- 0
    for (k in seq_len(nrow(cut))) {         # complement of the cut stretches
      if (cut[k, 1] - keep_from > 1e-6) {
        out_geom <- c(out_geom, list(sub_line(unclass(g), keep_from, cut[k, 1])))
        out_idx <- c(out_idx, i)
      }
      keep_from <- max(keep_from, cut[k, 2])
    }
    if (1 - keep_from > 1e-6) {
      out_geom <- c(out_geom, list(sub_line(unclass(g), keep_from, 1)))
      out_idx <- c(out_idx, i)
    }
  }
  if (length(out_idx) == 0) return(NULL)
  st_sf(st_drop_geometry(x)[out_idx, , drop = FALSE],
        geometry = st_sfc(out_geom, crs = st_crs(x)))
}

make_mass_preserving_100m <- function(r_counts_wgs, template_100m) {
  a <- cellSize(r_counts_wgs, unit = "m")
  r_dens <- r_counts_wgs / a
  r_dens_utm100 <- project(r_dens, template_100m, method = "bilinear")
  a_tgt <- cellSize(r_dens_utm100, unit = "m")
  r_dens_utm100 * a_tgt
}

check_inputs_exist <- function(iso_id, tmp_dir = TMP_DIR) {

  expected_files <- c(
    "city_boundary.dbf",
    "city_boundary.shp",
    "city_boundary.prj",
    "city_boundary.shx",
    "dem.tif",
    "green_space_points_wide.dbf",
    "green_space_points_wide.shp",
    "green_space_points_wide.prj",
    "green_space_points_wide.shx",
    "green_space_raster_conservative.tif",
    "landcover_merged.tif",
    "pop_65plus.tif",
    "pop_u65.tif",
    "pop_total.tif"
  )

  # Find candidate directories
  dirs <- list.dirs(tmp_dir, recursive = TRUE, full.names = TRUE)
  dirs <- dirs[basename(dirs) == iso_id]

  if (length(dirs) == 0) return("")

  for (d in dirs) {
    files_ok <- all(file.exists(file.path(d, expected_files)))
    if (files_ok) {
      return(d)   # return path if found
    }
  }

  return("")
}


# Class-level landscape metrics of green space (class 1) on the 0/1 raster
# masked to the city footprint (NA outside, ignored by landscapemetrics).
# Column `check`: 1 = computed; 2 = no green cell inside the footprint
# (pland, np, pd, lpi, ed, te = 0, the other metrics undefined = NA);
# 0 = the raster failed check_landscape() (all metrics NA).
greenspace_metrics <- function (result_dir, greenspace_raster, city_id, iso3, suffix = "") {
  no_metrics <- tibble(
    city_id = city_id, iso3 = iso3,
    ai = NA_real_, area_mn = NA_real_, area_sd = NA_real_, clumpy = NA_real_,
    cohesion = NA_real_, ed = NA_real_, enn_mn = NA_real_, lpi = NA_real_,
    lsi = NA_real_, np = NA_real_, pd = NA_real_, pland = NA_real_,
    shape_mn = NA_real_, split = NA_real_, te = NA_real_,
    check = 0
  )
  # sanity check
  sanity_check <- check_landscape(greenspace_raster)
  if (sanity_check$OK == "✔") {
    # Define metrics
    metrics_class <- c(
      # ---- core Nature Health metrics ----
      "lsm_c_pland",       # % of landscape (overall coverage)
      "lsm_c_pd",          # patch density (fragmentation)
      "lsm_c_lpi",         # largest patch index (dominance)
      "lsm_c_lsi",         # landscape shape index (shape complexity)
      "lsm_c_split",       # splitting index (fragmentation pattern)

      # ---- complementary metrics ----
      # size
      "lsm_c_area_mn",
      "lsm_c_area_sd",

      # fragmentation / pattern
      "lsm_c_np",

      # aggregation / connectivity
      "lsm_c_ai",
      "lsm_c_clumpy",
      "lsm_c_cohesion",
      "lsm_c_enn_mn",

      # detailed shape / edge
      "lsm_c_shape_mn",
      "lsm_c_ed",
      "lsm_c_te"
    )

    # Compute class-level metrics as defined above
    greenspace_metrics <- calculate_lsm(
      landscape = greenspace_raster,
      level     = "class",
      what      = metrics_class
    )

    # Keep greenspace class only (class = 1)
    greenspace_metrics_city <- greenspace_metrics %>%
      filter(class == 1) %>%
      select(metric, value) %>%
      pivot_wider(names_from  = metric,
                  values_from = value) %>%
      mutate(city_id = city_id,
             iso3 = iso3) %>%
      relocate(city_id, iso3) %>%
      mutate(check = 1)
    # No green cell inside the footprint: no class-1 row from calculate_lsm()
    if (nrow(greenspace_metrics_city) == 0) {
      greenspace_metrics_city <- no_metrics %>%
        mutate(pland = 0, np = 0, pd = 0, lpi = 0, ed = 0, te = 0, check = 2)
    }
  } else {
    greenspace_metrics_city <- no_metrics
  }
  fname <- if (nchar(suffix) > 0) glue("greenspace_city_metrics_{suffix}.csv") else "greenspace_city_metrics.csv"
  write.csv(greenspace_metrics_city, file.path(result_dir, fname), row.names = FALSE)
}
