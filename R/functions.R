# binding sf dataframes (kept for compatibility / potential OSM fallback)
safe_bind_sf <- function(x_list, crs_target) {
  x_list <- Filter(function(x) {
    !is.null(x) &&
      inherits(x, "sf") &&
      nrow(x) > 0 &&
      length(st_geometry(x)) > 0 &&
      !all(st_is_empty(st_geometry(x)))
  }, x_list)

  if (length(x_list) == 0) return(NULL)

  # force same CRS before binding
  x_list <- lapply(x_list, function(x) st_transform(x, crs_target))

  # bind safely
  out <- dplyr::bind_rows(x_list)
  if (!inherits(out, "sf") || nrow(out) == 0) return(NULL)

  out
}

# Clip AND reproject — used only where a clean vector output is needed (greenspace)
clip_clean_sf <- function(x, city_valid, utm_crs, geom_type = c("LINESTRING", "POLYGON", "MULTIPOLYGON")) {
  geom_type <- match.arg(geom_type)

  if (is.null(x) || !inherits(x, "sf") || nrow(x) == 0) return(NULL)

  x <- st_make_valid(x)
  x <- suppressWarnings(st_intersection(x, city_valid))
  x <- x[!st_is_empty(st_geometry(x)), , drop = FALSE]
  if (nrow(x) == 0) return(NULL)

  x <- st_collection_extract(x, geom_type, warn = FALSE)
  if (nrow(x) == 0) return(NULL)

  st_transform(x, utm_crs)
}

# Geometry normalisation + reproject — for features only used as rasters.
# Spatial clipping is handled implicitly by the wc_city_utm raster template.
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

# # function to filter the accessibility of green spaces (OLD ONE)
# # NOTE: Overture OSM-derived data does not carry 'access' or 'other_tags' columns
# # directly; this function passes through silently if those columns are absent.
# filter_access_public <- function(x) {
#   if (is.null(x) || !inherits(x, "sf") || nrow(x) == 0) return(NULL)

#   if ("access" %in% names(x)) {
#     x <- x |> filter(is.na(access) | !access %in% c("private", "no"))
#   } else if ("other_tags" %in% names(x)) {
#     x <- x |>
#       mutate(access_tag = str_match(other_tags, '"access"=>"([^"]+)"')[, 2]) |>
#       filter(is.na(access_tag) | !access_tag %in% c("private", "no")) |>
#       select(-access_tag)
#   }

#   if (nrow(x) == 0) NULL else x
# }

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

# # function to filter the seasonality of waterways (OLD ONE)
# # NOTE: Overture OSM-derived data does not carry 'intermittent', 'seasonal',
# # 'amenity', or 'tunnel' as direct columns; passes through silently if absent.
# filter_intermittent_seasonal <- function(x) {
#   if (is.null(x) || !inherits(x, "sf") || nrow(x) == 0) return(NULL)

#   # ---- intermittent ----------------------------------------------------
#   if ("intermittent" %in% names(x)) {
#     x <- x |> dplyr::filter(is.na(intermittent) | intermittent != "yes")
#   } else if ("other_tags" %in% names(x)) {
#     x <- x |> dplyr::filter(!stringr::str_detect(other_tags, '"intermittent"=>"yes"'))
#   }

#   # ---- seasonal --------------------------------------------------------
#   if ("seasonal" %in% names(x)) {
#     x <- x |> dplyr::filter(is.na(seasonal) | !seasonal %in% c("yes", "summer", "winter"))
#   } else if ("other_tags" %in% names(x)) {
#     x <- x |> dplyr::filter(
#       !stringr::str_detect(
#         other_tags,
#         '"seasonal"=>"yes"|\"seasonal\"=>\"summer\"|\"seasonal\"=>\"winter\"'
#       )
#     )
#   }

#   # ---- amenity = fountain (exclude) ------------------------------------
#   if ("amenity" %in% names(x)) {
#     x <- x |> dplyr::filter(is.na(amenity) | amenity != "fountain")
#   } else if ("other_tags" %in% names(x)) {
#     x <- x |> dplyr::filter(!stringr::str_detect(other_tags, '"amenity"=>"fountain"'))
#   }

#   # ---- culvert / tunnel logic ------------------------------------------
#   if ("tunnel" %in% names(x)) {
#     x <- x |> dplyr::filter(is.na(tunnel) | !tunnel %in% c("yes", "culvert"))
#   } else if ("other_tags" %in% names(x)) {
#     x <- x |> dplyr::filter(
#       !stringr::str_detect(other_tags, '"tunnel"=>"yes"|\"tunnel\"=>\"culvert\"')
#     )
#   }

#   if (nrow(x) == 0) NULL else x
# }


# Overture helpers --------------------------------------------------------

# Build S3 path for a given Overture theme/type and release
ovt_s3 <- function(theme, type, release) {
  glue::glue("s3://overturemaps-us-west-2/release/{release}/theme={theme}/type={type}/*.parquet")
}

# Bounding-box query against Overture parquet files — OSM-sourced features only.
# con     : active DuckDB connection (with spatial + httpfs loaded)
# bb      : sf bbox for the city (WGS 84)
# release : Overture release string, e.g. "2026-06-17.0"
# ovt_read_bbox <- function(con, bb, theme, type, where = "TRUE", release) {
#   path <- ovt_s3(theme, type, release)
#   sql <- glue::glue("
#     SELECT *
#     FROM read_parquet('{path}')
#     WHERE
#       bbox.xmin <= {bb['xmax']}
#       AND bbox.xmax >= {bb['xmin']}
#       AND bbox.ymin <= {bb['ymax']}
#       AND bbox.ymax >= {bb['ymin']}
#       AND regexp_matches(cast(sources AS VARCHAR), '(?i)openstreetmap|osm')
#       AND ({where})
#   ")

#   x <- tryCatch(DBI::dbGetQuery(con, sql), error = function(e) {
#     message("Overture query failed: ", e$message); NULL
#   })
#   if (is.null(x) || nrow(x) == 0) return(NULL)
#   geom_col <- intersect(c("geometry", "geom"), names(x))[1]
#   if (is.na(geom_col)) { message("No geometry column returned."); return(NULL) }
#   geom_sf <- sf::st_as_sfc(x[[geom_col]], EWKB = TRUE, crs = 4326)
#   x[[geom_col]] <- NULL
#   sf::st_sf(x, geometry = geom_sf, crs = 4326)
# }

# # ST_AsWKB(geometry) AS geometry to avoid a "reading wkb type 0" error
# ovt_read_bbox <- function(con, bb, theme, type, where = "TRUE", release) {
#   path <- ovt_s3(theme, type, release)
#   sql <- glue::glue("
#     SELECT * EXCLUDE (geometry), ST_AsWKB(geometry) AS geometry
#     FROM read_parquet('{path}')
#     WHERE
#       bbox.xmin <= {bb['xmax']}
#       AND bbox.xmax >= {bb['xmin']}
#       AND bbox.ymin <= {bb['ymax']}
#       AND bbox.ymax >= {bb['ymin']}
#       AND geometry IS NOT NULL
#       AND NOT ST_IsEmpty(geometry)
#       AND regexp_matches(cast(sources AS VARCHAR), '(?i)openstreetmap|osm')
#       AND ({where})
#   ")
#   x <- tryCatch(DBI::dbGetQuery(con, sql), error = function(e) {
#     message("Overture query failed: ", e$message); NULL
#   })
#   if (is.null(x) || nrow(x) == 0) return(NULL)
#   geom_col <- intersect(c("geometry", "geom"), names(x))[1]
#   if (is.na(geom_col)) { message("No geometry column returned."); return(NULL) }
#   geom_sf <- sf::st_as_sfc(x[[geom_col]], EWKB = TRUE, crs = 4326)
#   x[[geom_col]] <- NULL
#   sf::st_sf(x, geometry = geom_sf, crs = 4326)
# }


# ST_AsWKB(geometry) AS geometry to avoid a "reading wkb type 0" error
ovt_read_bbox <- function(con, bb, theme, type, where = "TRUE", release,
                          select_cols = "id, subtype, class, sources, bbox", log_file = NULL, greenspace = FALSE, city_id = NULL) {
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
  x <- tryCatch(DBI::dbGetQuery(con, sql), error = function(e) {
    if (greenspace) {
      writeLines(paste0("Overture query failed for greenspace (city_id: ", city_id, "): ", e$message), con = log_file)
      message("Overture query failed for greenspace (city_id: ", city_id, "): ", e$message)
      NULL
    } else {
      message("Overture query failed: ", e$message)
      NULL
    }
  })
  if (is.null(x) || nrow(x) == 0) return(NULL)
  geom_col <- intersect(c("geometry", "geom"), names(x))[1]
  if (is.na(geom_col)) { message("No geometry column returned."); return(NULL) }
  geom_sf <- sf::st_as_sfc(x[[geom_col]], EWKB = TRUE, crs = 4326)
  x[[geom_col]] <- NULL
  sf::st_sf(x, geometry = geom_sf, crs = 4326)
}

make_mass_preserving_100m <- function(r_counts_wgs, template_100m) {
  a <- cellSize(r_counts_wgs, unit = "m")
  r_dens <- r_counts_wgs / a
  r_dens_utm100 <- project(r_dens, template_100m, method = "bilinear")
  a_tgt <- cellSize(r_dens_utm100, unit = "m")
  r_dens_utm100 * a_tgt
}

# # safe_osmdata kept for reference / potential fallback
# safe_osmdata <- function(query, max_tries = 5, wait = 10, overpass_urls = NULL, log_file = NULL, city_id = NULL) {
#   if (is.null(overpass_urls)) {
#     overpass_urls <- c(
#       "https://overpass-api.de/api/interpreter",
#       "https://lz4.overpass-api.de/api/interpreter",
#       "https://z.overpass-api.de/api/interpreter"
#     )
#   }
#   overpass_urls <- sample(overpass_urls)
#   for (url in overpass_urls) {
#     message("Trying Overpass server: ", url)
#     ok <- tryCatch({ osmdata::set_overpass_url(url); TRUE }, error = function(e) {
#       message("Server setup failed: ", e$message); FALSE
#     })
#     if (!ok) next
#     for (i in seq_len(max_tries)) {
#       result <- tryCatch(osmdata::osmdata_sf(query), error = function(e) {
#         message("Attempt ", i, " failed: ", e$message); NULL
#       })
#       if (!is.null(result)) { message("OSM query successful!"); return(result) }
#       if (i < max_tries) Sys.sleep(wait)
#     }
#     message("Switching to next Overpass server...")
#   }
#   message("All servers failed.")
#   if (!is.null(log_file)) {
#     write(paste(Sys.time(), "All Overpass servers failed for query. City ID:", city_id), file = log_file, append = TRUE)
#   }
#   return(NULL)
# }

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


check_city_killed <- function(city_ids,
                              folder = "/home/users/t/timoner/test/slurm_reports") {
  files <- list.files(folder, pattern = "\\.out$", full.names = TRUE)
  results <- list()
  for (city_id in city_ids) {
    print(paste0("Checking if city ID ", city_id, " was killed..."))
    pattern_city <- paste0("Processing city ID: ", city_id, "\\b")

    for (f in files) {

      lines <- readLines(f, warn = FALSE)

      proc_idx <- grep(pattern_city, lines)

      if (length(proc_idx) == 0) next

      all_proc_idx <- grep("Processing city", lines)

      for (idx in proc_idx) {

        # next processing line position
        next_idx <- min(all_proc_idx[all_proc_idx > idx], na.rm = TRUE)

        if (is.infinite(next_idx)) {
          next_idx <- length(lines)
        }

        block <- lines[idx:next_idx]

        killed_idx <- grep("Killed", block, ignore.case = TRUE)

        killed_flag <- length(killed_idx) > 0

        results[[length(results) + 1]] <- data.frame(
          file = f,
          processing_line = lines[idx],
          killed = killed_flag,
          killed_line = if (killed_flag) block[killed_idx[1]] else NA_character_,
          stringsAsFactors = FALSE
        )
      }
    }
  }
  do.call(rbind, results)
}

# Using directly the rasterized green space raster instead of landcover_final and greenspace polygons
greenspace_metrics <- function (result_dir, greenspace_raster, city_id, iso3, suffix = "") {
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
  } else {
    greenspace_metrics_city <- tibble(
      city_id = city_id,
      iso3 = iso3,
      ai = NA_real_,
      area_mn = NA_real_,
      area_sd = NA_real_,
      clumpy = NA_real_,
      cohesion = NA_real_,
      ed = NA_real_,
      enn_mn = NA_real_,
      lpi = NA_real_,
      lsi = NA_real_,
      np = NA_real_,
      pd = NA_real_,
      pland = NA_real_,
      shape_mn = NA_real_,
      split = NA_real_,
      te = NA_real_,
      check = 0
    )
  }
  fname <- if (nchar(suffix) > 0) glue("greenspace_city_metrics_{suffix}.csv") else "greenspace_city_metrics.csv"
  write.csv(greenspace_metrics_city, file.path(result_dir, fname), row.names = FALSE)
}
