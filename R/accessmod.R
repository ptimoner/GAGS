# Load accessMod environment
source("global.R")
options(warn=-1)
R_path <- "/UGA/R/"
source(file.path(R_path, "reset_tz.R"))
# Load amProjectFromDem modified so the input dir is not removed
source(file.path(R_path, "modified_amFunctions.R"))
source(file.path(R_path, "functions.R"))
# Load required library
library(fs)
log_error_file <- "/out/log_errors_accessmod.txt"


config_path <- file.path("/UGA", "config.json")
# Parse config with error handling
conf <- tryCatch({
  conf <- amAnalysisReplayParseConf(config_path)
  if (!is.list(conf)) {
    conf <- jsonlite::fromJSON(config_path)
  }
  conf
}, error = function(e) {
  # Fallback to manual JSON parsing if AccessMod function fails
  message("Warning: amAnalysisReplayParseConf failed, using direct JSON parsing")
  jsonlite::fromJSON(config_path)
})


# Get location from argument or default
location <- "default"

# Debug
# in_dir <- "/UGA/data/inputs/tmp/10"
# Input dir
# In analysis.sh in = > "$RUN_DIR/data/inputs/tmp/${PARAM[6]}"; it includes the task ID
in_dir <- "/in"

# Debug
i <- 1
# List of input directories (one per city)
input_dirs <- list.dirs(in_dir, recursive = FALSE, full.names = TRUE)
# To check in other input dir if no DEM
TMP_DIR <- "/home/users/t/timoner/UGA/data/inputs/tmp"
for (i in seq_along(input_dirs)) {
  # Path to inputs
  input_dir <- input_dirs[i]
  message(paste0("Processing city: ", basename(input_dir)))
  dem_path <- file.path(input_dir, "dem.tif")
  merged_land_cover_path <- file.path(input_dir, "landcover_merged.tif")
  pop_65plus_path <- file.path(input_dir, "pop_65plus.tif")
  pop_u65_path <- file.path(input_dir, "pop_u65.tif")
  # green_area_path <- file.path(input_dir, "green_space_points.shp")
  green_space_points_conservative_path <- file.path(input_dir, "green_space_points_conservative.shp")
  green_space_points_wide_path <- file.path(input_dir, "green_space_points_wide.shp")
  green_space_raster_conservative_path <- file.path(input_dir, "green_space_raster_conservative.tif")
  green_space_raster_wide_path <- file.path(input_dir, "green_space_raster_wide.tif")
  city_boundary_path <- file.path(input_dir, "city_boundary.shp")

  # Check that all input files exist in another input directory if no DEM
  if (!file.exists(dem_path)) {
    all_inputs <- check_inputs_exist(basename(input_dir), tmp_dir = TMP_DIR)
    if (all_inputs != "") {
      if (dir.exists(input_dir)) {
        unlink(input_dir, recursive = TRUE)
      }
      input_dir <- all_inputs
      message("DEM file found in another directory: ", input_dir, ", using this directory for inputs...")
      dem_path <- file.path(input_dir, "dem.tif")
      merged_land_cover_path <- file.path(input_dir, "landcover_merged.tif")
      pop_65plus_path <- file.path(input_dir, "pop_65plus.tif")
      pop_u65_path <- file.path(input_dir, "pop_u65.tif")
      # green_area_path <- file.path(input_dir, "green_space_points.shp")
      green_space_points_conservative_path <- file.path(input_dir, "green_space_points_conservative.shp")
      green_space_points_wide_path <- file.path(input_dir, "green_space_points_wide.shp")
      green_space_raster_conservative_path <- file.path(input_dir, "green_space_raster_conservative.tif")
      green_space_raster_wide_path <- file.path(input_dir, "green_space_raster_wide.tif")
      city_boundary_path <- file.path(input_dir, "city_boundary.shp")
    } else {
      msg <- sprintf("DEM file not found for input directory %s, skipping...", input_dir)
      # Unlikely
      if (dir.exists(input_dir)) {
        unlink(input_dir, recursive = TRUE)
      }
      message(msg)
      write(msg, file = log_error_file, append = TRUE)
      next
    }
  }
  if (!file.exists(merged_land_cover_path)) {
    msg <- sprintf("Merged land cover file not found for input directory %s, skipping...", input_dir)
    message(msg)
    write(msg, file = log_error_file, append = TRUE)
    next
  }
  if (!file.exists(pop_65plus_path)) {
    msg <- sprintf("Population 65+ file not found for input directory %s, skipping...", input_dir)
    message(msg)
    write(msg, file = log_error_file, append = TRUE)
    next
  }
  if (!file.exists(pop_u65_path)) {
    msg <- sprintf("Population under 65 file not found for input directory %s, skipping...", input_dir)
    message(msg)
    write(msg, file = log_error_file, append = TRUE)
    next
  }
  # if (!file.exists(green_area_path)) {
  #   msg <- sprintf("Green area file not found for input directory %s, skipping...", input_dir)
  #   message(msg)
  #   write(msg, file = log_error_file, append = TRUE)
  #   next
  # }
  if (!file.exists(green_space_points_conservative_path) && !file.exists(green_space_points_wide_path)) {
    msg <- sprintf("Green space points file not found for input directory %s, skipping...", input_dir)
    message(msg)
    write(msg, file = log_error_file, append = TRUE)
    next
  }

  if (!file.exists(green_space_raster_conservative_path) && !file.exists(green_space_raster_wide_path)) {
    msg <- sprintf("Green space raster file not found for input directory %s, skipping...", input_dir)
    message(msg)
    write(msg, file = log_error_file, append = TRUE)
    next
  }

  if (!file.exists(city_boundary_path)) {
    msg <- sprintf("City boundary file not found for input directory %s, skipping...", input_dir)
    message(msg)
    write(msg, file = log_error_file, append = TRUE)
    next
  }

  # Directory for exporting results
  result_dir <- file.path("/out", basename(input_dir))
  result_dir_wide <- file.path(result_dir, "wide")
  result_dir_conservative <- file.path(result_dir, "conservative")
  # Should be created in get_inputs, but if we only run the accessmod part, we need to make sure it exists
  if (!dir.exists(result_dir_wide)) {
    dir.create(result_dir_wide, showWarnings = FALSE, recursive = TRUE)
  }
  if (!dir.exists(result_dir_conservative)) {
    dir.create(result_dir_conservative, showWarnings = FALSE, recursive = TRUE)
  }
  outputs_files <- list(travel_time_65plus_normal = file.path(result_dir_conservative, "travel_time_65plus_normal.tif"),
                      travel_time_65plus_lower = file.path(result_dir_conservative, "travel_time_65plus_lower.tif"),
                      travel_time_65plus_upper = file.path(result_dir_conservative, "travel_time_65plus_upper.tif"),
                      travel_time_u65_normal = file.path(result_dir_conservative, "travel_time_under65_normal.tif"),
                      travel_time_u65_lower = file.path(result_dir_conservative, "travel_time_under65_lower.tif"),
                      travel_time_u65_upper = file.path(result_dir_conservative, "travel_time_under65_upper.tif"),
                      stats_65plus_normal = file.path(result_dir_conservative, "stats_65plus_normal.csv"),
                      stats_65plus_lower = file.path(result_dir_conservative, "stats_65plus_lower.csv"),
                      stats_65plus_upper = file.path(result_dir_conservative, "stats_65plus_upper.csv"),
                      stats_under65_normal = file.path(result_dir_conservative, "stats_under65_normal.csv"),
                      stats_under65_lower = file.path(result_dir_conservative, "stats_under65_lower.csv"),
                      stats_under65_upper = file.path(result_dir_conservative, "stats_under65_upper.csv"),
                      greenspace_city_metrics = file.path(result_dir_conservative, "greenspace_city_metrics.csv"))
  # Check which files exist
  exists_vec_cons <- all(file.exists(unlist(outputs_files)))

  # Check wide
  outputs_files <- list(travel_time_65plus_normal = file.path(result_dir_wide, "travel_time_65plus_normal.tif"),
                      travel_time_65plus_lower = file.path(result_dir_wide, "travel_time_65plus_lower.tif"),
                      travel_time_65plus_upper = file.path(result_dir_wide, "travel_time_65plus_upper.tif"),
                      travel_time_u65_normal = file.path(result_dir_wide, "travel_time_under65_normal.tif"),
                      travel_time_u65_lower = file.path(result_dir_wide, "travel_time_under65_lower.tif"),
                      travel_time_u65_upper = file.path(result_dir_wide, "travel_time_under65_upper.tif"),
                      stats_65plus_normal = file.path(result_dir_wide, "stats_65plus_normal.csv"),
                      stats_65plus_lower = file.path(result_dir_wide, "stats_65plus_lower.csv"),
                      stats_65plus_upper = file.path(result_dir_wide, "stats_65plus_upper.csv"),
                      stats_under65_normal = file.path(result_dir_wide, "stats_under65_normal.csv"),
                      stats_under65_lower = file.path(result_dir_wide, "stats_under65_lower.csv"),
                      stats_under65_upper = file.path(result_dir_wide, "stats_under65_upper.csv"),
                      greenspace_city_metrics = file.path(result_dir_wide, "greenspace_city_metrics.csv"))
  exists_vec_wide <- all(file.exists(unlist(outputs_files)))

  if (all(c(exists_vec_cons, exists_vec_wide))) {
    message("All output files already exist for input directory: ", input_dir, ", skipping...")
    if (dir.exists(input_dir)) {
      unlink(input_dir, recursive = TRUE)
    }
    next
  }
  # Initialize project paths
  location <- "default"
  # Used for internal output folder
  location_path <- "/data/location"
  project_name <- sprintf("project_gpp_%s", location)
  project_db <- file.path("/data/dbgrass/", project_name)
  if (dir_exists(project_db)) {
    dir_delete(project_db)
  }
  # Create project from DEM
  amGrassNS(
    mapset = "demo",
    location = "demo",
    {
      amProjectCreateFromDem(
        data.frame(
          datapath = dem_path,
          name = basename(dem_path),
          size = 1
        ),
        project_name
      )
    }
  )
  # Import additional layers
  amGrassNS(
    mapset = project_name,
    location = project_name,
    {
      # layer names must
      # - match AccessMod classes in /www/dictionary/classes.json
      # - use two underscore to separate tags from class, and
      #   one between tags e.g. vFacility__test_a
      if (!amRastExists("rLandCoverMerged__pr")) {
        execGRASS(
          "r.in.gdal",
          band = 1,
          input = merged_land_cover_path,
          output = "rLandCoverMerged__pr",
          title = "rLandCoverMerged__pr",
          flags = c("overwrite", "quiet")
        )
      }

      # Wide is optional, so we check if it exists before importing
      if (file.exists(green_space_raster_wide_path)) {
        if (!amRastExists("rGreenSpaceW__pr")) {
          execGRASS(
            "r.in.gdal",
            band = 1,
            input = green_space_raster_wide_path,
            output = "rGreenSpaceW__pr",
            title = "rGreenSpaceW__pr",
            flags = c("overwrite", "quiet")
          )
        }
      }
      if (file.exists(green_space_raster_conservative_path) && !amRastExists("rGreenSpaceC__pr")) {
        execGRASS(
          "r.in.gdal",
          band = 1,
          input = green_space_raster_conservative_path,
          output = "rGreenSpaceC__pr",
          title = "rGreenSpaceC__pr",
          flags = c("overwrite", "quiet")
        )
      }

      if (!amRastExists("rPop65plus__pr")) {
        execGRASS(
          "r.in.gdal",
          band = 1,
          input = pop_65plus_path,
          output = "rPop65plus__pr",
          title = "rPop65plus__pr",
          flags = c("overwrite", "quiet")
        )
      }
      if (!amRastExists("rPopU65__pr")) {
        execGRASS(
          "r.in.gdal",
          band = 1,
          input = pop_u65_path,
          output = "rPopU65__pr",
          title = "rPopU65__pr",
          flags = c("overwrite", "quiet")
        )
      }
      # if (!amVectExists("vGreenAreas__pr")) {
      #   execGRASS("v.in.ogr",
      #     flags = c("overwrite", "w", "2"), # overwrite, lowercase, 2d only,
      #     input = green_area_path,
      #     key = "cat",
      #     output = "vGreenAreas__pr",
      #     snap = 0.0001
      #   )
      # }
      if (file.exists(green_space_points_conservative_path) && !amVectExists("vGreenAreasC__pr")) {
        execGRASS("v.in.ogr",
          flags = c("overwrite", "w", "2"), # overwrite, lowercase, 2d only,
          input = green_space_points_conservative_path,
          key = "cat",
          output = "vGreenAreasC__pr",
          snap = 0.0001
        )
      }
      if (file.exists(green_space_points_wide_path) && !amVectExists("vGreenAreasW__pr")) {
        execGRASS("v.in.ogr",
          flags = c("overwrite", "w", "2"), # overwrite, lowercase, 2d only,
          input = green_space_points_wide_path,
          key = "cat",
          output = "vGreenAreasW__pr",
          snap = 0.0001
        )
      }
      if (!amVectExists("vCityBoundary__pr")) {
        execGRASS("v.in.ogr",
          flags = c("overwrite", "w", "2"), # overwrite, lowercase, 2d only,
          input = city_boundary_path,
          key = "cat",
          output = "vCityBoundary__pr",
          snap = 0.0001
        )
      }
    }
  )
  # Modify config file for this project
  conf$location <- project_name
  conf$mapset <- project_name
  # Loop over travel scenarios
  travel_scenarios_path <- list.files("/UGA/data/inputs/scenarios")
  if (file.exists(green_space_points_wide_path) && file.exists(green_space_points_conservative_path)) {
    green_space_definition <- c("C", "W")
  } else if (file.exists(green_space_points_wide_path)) {
    green_space_definition <- c("W")
  } else {
    green_space_definition <- c("C")
  }

  for (green_space_def in green_space_definition) {
    message("Processing green space definition: ", green_space_def)
    if (green_space_def == "C") {
      conf$args$inputHf <- "vGreenAreasC__pr"
      green_space_raster_label <- "rGreenSpaceC__pr"
      result_dir_def <- result_dir_conservative
    } else if (green_space_def == "W") {
      conf$args$inputHf <- "vGreenAreasW__pr"
      green_space_raster_label <- "rGreenSpaceW__pr"
      result_dir_def <- result_dir_wide
    }
    # result_dir_def <- ifelse(green_space_def == "C", result_dir_conservative, result_dir_wide)
    message("Result directory for green space definition ", green_space_def, ": ", result_dir_def)
    for (j in seq_along(travel_scenarios_path)) {
      t1 <- Sys.time()
      travel_scenario <- read.csv(file.path("/UGA/data/inputs/scenarios", travel_scenarios_path[j]))
      # In case we have other columns in the csv, we only keep the ones needed for AccessMod
      travel_scenario <- travel_scenario[, c("class", "label", "mode", "speed")]
      scenario_name <- gsub("travel_scenario_pop_|\\.csv$", "", travel_scenarios_path[j])
      # Which pop layer for stats
      pop_layer <- ifelse(grepl("65plus", scenario_name), "rPop65plus__pr", "rPopU65__pr")
      # Update config with travel scenario
      conf$args$tableScenario <- travel_scenario

      # Path for travel time raster export
      output_travel_time <- file.path(result_dir_def, paste0("travel_time_", scenario_name, ".tif"))

      # Internal output folder for AccessMod results
      conf_hash <- generate_hash(conf)
      output_folder <- file.path(location_path, location, "output", conf_hash)
      dir.create(output_folder, showWarnings = FALSE, recursive = TRUE)

      # Run AccessMod analysis with replay function
      # amGrassNS(
      #   mapset = project_name,
      #   location = project_name,
      #   {
      #     exportedDirs <- amAnalysisReplayExec(conf, exportDirectory = output_folder)
      #     # Read travel time raster and export to results directory, and compute stats
      #     # travelTime <- read_RAST("rTravelTime__pr")
      #     execGRASS("r.out.gdal",
      #       flags = c("overwrite", "f", "m"),
      #       input = "rTravelTime__pr",
      #       output = output_travel_time,
      #       format = "GTiff",
      #       createopt = "TFW=YES"
      #     )
      #     pop_vs_time <- amGetRasterStatZonal(
      #       pop_layer,
      #       "rTravelTime__pr"
      #     )
      #   }
      # )

      amGrassNS(
        mapset = project_name,
        location = project_name,
        {
          exportedDirs <- amAnalysisReplayExec(
            conf,
            exportDirectory = output_folder
          )
          message("AccessMod analysis completed for scenario: ", scenario_name)
          message("Proceeding to mask travel time raster...")
          execGRASS(
            "r.mapcalc",
            flags = "overwrite",
            expression = paste0("rTravelTime__pr = if(isnull(", green_space_raster_label, "), rTravelTime__pr, 0)")
          )


          # set mask from the boundary vector
          execGRASS("r.mask",
            flags = c("overwrite"),
            vector = "vCityBoundary__pr"
          )

          # clip travel time raster
          execGRASS("r.mapcalc",
            flags = c("overwrite"),
            expression = "rTravelTime_clip__pr = rTravelTime__pr"
          )

          # clip population raster
          execGRASS("r.mapcalc",
            flags = c("overwrite"),
            expression = paste0(pop_layer, "_clip__pr = ", pop_layer)
          )

          # remove mask once both clips are done
          execGRASS("r.mask", flags = c("r"))

          execGRASS(
            "r.out.gdal",
            flags = c("overwrite", "f", "m"),
            input = "rTravelTime_clip__pr",
            output = output_travel_time,
            format = "GTiff",
            createopt = "TFW=YES"
          )

          message("Starting stats computation for scenario: ", scenario_name)
          pop_vs_time <- amGetRasterStatZonal(
            paste0(pop_layer, "_clip__pr"),
            "rTravelTime_clip__pr"
          )
        }
      )

      # Save stats to results directory
      city_id <- gsub("^[A-z]+\\_", "", basename(input_dir))
      iso_code <- toupper(substr(basename(input_dir), 1, 3))
      if (nrow(pop_vs_time) == 0) {
        msg <- sprintf("No pop_vs_time data for scenario %s, skipping stats export for city_id: %s and iso_code: %s...", scenario_name, city_id, iso_code)
        message(msg)
        write(msg, file = log_error_file, append = TRUE)
        # Create an empty stats file to keep the same structure in results, with city_id and iso_code but no stats
        pop_vs_time <- data.frame(city_id = character(1), iso_code = character(1), stringsAsFactors = FALSE)
        pop_vs_time$city_id <- city_id
        pop_vs_time$iso_code <- iso_code
        pop_vs_time_output_path <- file.path(result_dir_def, paste0("stats_", scenario_name, ".csv"))
        write.csv(pop_vs_time, pop_vs_time_output_path, row.names = FALSE)
        next
      }
      pop_vs_time$city_id <- city_id
      pop_vs_time$iso_code <- iso_code
      pop_vs_time <- pop_vs_time[, c("city_id", "iso_code", setdiff(names(pop_vs_time), c("city_id", "iso_code")))]
      pop_vs_time_output_path <- file.path(result_dir_def, paste0("stats_", scenario_name, ".csv"))
      write.csv(pop_vs_time, pop_vs_time_output_path, row.names = FALSE)
      t2 <- Sys.time()
      message("Scenario ", scenario_name, " - ", green_space_def, " completed in ", round(difftime(t2, t1, units = "mins"), 2), " minutes.")
    }
  }
  unlink(input_dir, recursive = TRUE)
}

