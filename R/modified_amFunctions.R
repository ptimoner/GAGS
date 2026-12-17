# =============================================================================
# modified_amFunctions.R - AccessMod functions overridden for this pipeline
# (sourced by accessmod.R after AccessMod's global.R)
#   amProjectCreateFromDem()  as in AccessMod, but does not delete the input dir
#   generate_hash()           name of AccessMod's internal output folder
#   sysEvalFreeMbDisk()       free-disk check that works on the HPC
# reset_tz() (timezone fix for the HPC) is in reset_tz.R.
# =============================================================================

#' Create a new project from a dem raster
#' Was modified so it doesn't delete the input directory after creating the project
#'
#' @param newDem {List} Upload list
#' @param newProjectName {Character} New project name
#' @param onProgress {Function} Callback to update a progress bar. Takes 3 arguments : text, percent
#'
amProjectCreateFromDem <- function(newDem, newProjectName, onProgress = function(text, percent, timout) {}) {
  #
  # Order files by size,
  #
  newDem <- newDem[with(newDem, order(-size)), ]
  tmpDir <- dirname(newDem[1, "datapath"])
  newDem$newPath <- file.path(tmpDir, newDem$name)
  file.rename(newDem$datapath, newDem$newPath)


  #
  # Validate
  #
  amValidateFileExt(newDem$name, "rast")
  #
  # take the first raster (heavier) as the base map
  #
  tmpMapPath <- newDem[1, "newPath"]

  ##### CHANGES HERE TO NOT DELETE THE INPUT DIR #####
  # on_exit_add({
  #   unlink(tmpDir, recursive = T)
  # })

  #
  # Test for projection issues
  # ->wkt2
  #
  r <- rast(tmpMapPath)
  destProj <- crs(r)
  tmpWkt <- tempfile(".wkt")
  writeLines(destProj, tmpWkt)

  onProgress(
    text = "Test data projection",
    percent = 4
  )

  if (isEmpty(destProj)) {
    stop(msgNoProj)
  }

  is_metric <- linearUnits(r) > 0L

  if (!is_metric) {
    stop(
      "No metric parameter found. Please make sure that your data is projected in metric format."
    )
  }

  onProgress(
    text = "Init new project session",
    percent = 10
  )


  execGRASS("g.proj",
    location = newProjectName,
    wkt = tmpWkt,
    flags = "c"
  )

  amGrassSessionUpdate(
    location = newProjectName,
    mapset = "PERMANENT",
    resetRegion = FALSE
  )

  onProgress(
    text = "Importation in database",
    percent = 15
  )

  execGRASS("r.in.gdal",
    input = tmpMapPath,
    band = 1,
    output = config$mapDem,
    flags = c("overwrite", "quiet"),
    title = paste(newProjectName, "DEM")
  )

  execGRASS(
    "r.colors",
    map = config$mapDem,
    color = "elevation"
  )

  amMapsetCreate(
    newProjectName,
    switch = TRUE
  )

  execGRASS("db.connect", driver = "sqlite", database = config$pathSqliteDB)

  onProgress(
    text = "Set colors and remove temp files",
    percent = 80
  )

  onProgress(
    text = "Done",
    percent = 100
  )
}

library(digest)
library(jsonlite)
# Hash of the AccessMod config, used to name its internal output folder
generate_hash <- function(data_list) {
  data_str <- toJSON(data_list)
  return(digest(data_str, algo = "md5"))
}


# Replaces AccessMod's sysEvalFreeMbDisk(): works on the HPC (bind-mounted
# paths, BusyBox df) and falls back to a default instead of failing.
sysEvalFreeMbDisk <- function(path = NULL, default = 100) {
  # Use bind-mounted paths if not specified
  if (is.null(path)) {
    # Try $HOME first
    path <- Sys.getenv("HOME")
    if (path == "") path <- getwd()
  }

  # Normalize path
  path <- normalizePath(path, winslash = "/", mustWork = FALSE)

  # Try to get free disk space via df
  free_mb <- tryCatch({
    # BusyBox and GNU compatible
    cmd <- sprintf("df -m '%s' | tail -1 | awk '{print $4}'", path)
    out <- system(cmd, intern = TRUE)
    as.integer(out)
  }, error = function(e) {
    NA_integer_
  })

  # If NA or unrealistically small, return default
  if (is.na(free_mb) || free_mb < 10) {
    warning(sprintf("Could not determine free disk space on '%s'. Using default = %d MB", path, default))
    free_mb <- default
  }

  return(free_mb)
}
