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
generate_hash <- function(data_list) {
  data_str <- toJSON(data_list)
  return(digest(data_str, algo = "md5"))
}


# amAnisotropicTravelTime <- function(
#   inputSpeed,
#   inputHf,
#   inputCoord = NULL,
#   inputStop = NULL,
#   outputDir = NULL,
#   outputTravelTime = NULL,
#   outputNearest = NULL,
#   towardsFacilities = FALSE,
#   maxTravelTime = 0,
#   minTravelTime = NULL,
#   maxSpeed = 0,
#   knightMove = FALSE,
#   timeoutValue = "null()",
#   roundingMethod = c("ceil", "round", "floor"),
#   getMemDiskRequirement = FALSE,
#   ratioMemory = 1,
#   memory = NULL, # if set, absolute max memory
#   rawMode = FALSE # skip minute conversion; skip value removal above maxTravelTime
# ) {
#   roundingMethod <- match.arg(roundingMethod)

#   flags <- c(
#     c("overwrite", "s"),
#     ifelse(towardsFacilities, "t", ""),
#     ifelse(knightMove, "k", "")
#   )
#   flags <- flags[!flags %in% character(1)]

#   # default memory allocation
#   free <- 300
#   disk <- 10

#   # dynamic memory allocation
#   tryCatch(
#     {
#       free <- as.integer(sysEvalFreeMbMem())
#     },
#     error = function(cond) {
#       warning(cond$message)
#     }
#   )

#   tryCatch(
#     {
#       disk <- as.integer(sysEvalFreeMbDisk())
#     },
#     error = function(cond) {
#       warning(cond$message)
#     }
#   )

#   #
#   # Convert vector line starting point to raster
#   vInfo <- amParseOptions(
#     execGRASS(
#       "v.info",
#       flags = c("t"),
#       map = inputHf,
#       intern = TRUE
#     )
#   )

#   vHasLines <- as.numeric(vInfo$lines) > 0

#   tmpStart <- NULL

#   if (vHasLines) {
#     tmpStart <- amRandomName("tmp__raster_start")
#     on_exit_add({
#       rmRastIfExists(tmpStart)
#     })
#     suppressWarnings({
#       execGRASS(
#         "v.to.rast",
#         input = inputHf,
#         output = tmpStart,
#         use = "val",
#         value = 1
#       )
#     })
#     inputRaster <- tmpStart
#     inputHf <- NULL
#   } else {
#     inputRaster <- NULL
#   }

#   #
#   # set
#   #
#   if (isEmpty(memory)) {
#     memory <- as.integer(free * ratioRessources * ratioMemory)
#   }

#   #
#   # Maximum value  === int32Max
#   #
#   if (maxTravelTime * 60 > int32Max) {
#     warning(sprintf("Maximum travel time reached: use %s seconds as limit", int32Max))
#     maxTravelTime <- int32Max / 60
#   }

#   amParam <- list(
#     elevation = config$mapDem,
#     friction = inputSpeed,
#     output = outputTravelTime,
#     nearest = outputNearest,
#     start_points = inputHf,
#     start_raster = inputRaster,
#     start_coordinates = inputCoord,
#     stop_points = inputStop,
#     outdir = outputDir,
#     memory = as.integer(memory),
#     max_cost = as.integer(maxTravelTime * 60) # max cost in seconds.
#   )

#   amParam <- amParam[!sapply(amParam, isEmpty)]

#   diskRequire <- 0
#   memRequire <- 0
#   tryCatch(
#     {
#       testSysLimit <- execGRASS("r.walk.accessmod",
#         parameters = amParam,
#         flags = c("i", flags),
#         intern = TRUE
#       )
#       # Sample output
#       # [1] "Will need at least 1.02 MB of disk space"
#       # [2] "Will need at least 1.50 MB of memory"
#       # [3] "16 of 16 segments are kept in memory"
#       diskRequire <- as.integer(
#         gsub(
#           "[a-zA-Z]",
#           "",
#           testSysLimit[
#             grepl("disk space", testSysLimit)
#           ]
#         )
#       )
#       memRequire <- as.integer(
#         gsub(
#           "[a-zA-Z]",
#           "",
#           testSysLimit[
#             grepl("of memory", testSysLimit)
#           ]
#         )
#       )
#     },
#     error = function(cond) {
#       warning(cond$message)
#     }
#   )

#   # Debug
#   # print(
#   #   sprintf(
#   #     "Memory required for r.walk.accessmod = %1$s MB. Memory available = %2$s MB. Disk space required = %3$s MB. Disk space available = %4$s MB",
#   #     memRequire,
#   #     free,
#   #     diskRequire,
#   #     disk
#   #   )
#   # )
#   if (!getMemDiskRequirement && diskRequire > disk * ratioRessources) {
#     stop(
#       sprintf(
#         "Insufficient disk space. Required= %1$s MB, Available= %2$s MB",
#         diskRequire,
#         disk
#       )
#     )
#   }
#   if (!getMemDiskRequirement && memRequire > free * ratioRessources) {
#     stop(
#       sprintf(
#         "Insufficient memory. Required= %1$s MB, Available= %2$s MB",
#         memRequire,
#         free
#       )
#     )
#   }

#   if (!getMemDiskRequirement) {
#     amMsg(
#       type = "log",
#       text = sprintf(
#         "Memory required for r.walk.accessmod = %1$s MB. Memory available = %2$s MB. Disk space required = %3$s MB. Disk space available = %4$s MB",
#         memRequire,
#         free,
#         diskRequire,
#         disk
#       )
#     )
#   }

#   if (!getMemDiskRequirement) {
#     if (maxSpeed > 0 && maxTravelTime > 0) {
#       on_exit_add({
#         amSpeedBufferRegionRestore()
#       })
#       if (towardsFacilities) {
#         amSpeedBufferRegionInit(
#           c(inputHf, inputStop),
#           maxSpeed / 3.6,
#           maxTravelTime * 60
#         )
#       } else {
#         amSpeedBufferRegionInit(
#           c(inputHf),
#           maxSpeed / 3.6,
#           maxTravelTime * 60
#         )
#       }
#     }

#     #
#     # Remove stops if not on current region
#     #
#     if (isNotEmpty(inputStop)) {
#       tblStopTest <- amGetRasterValueAtPoint(
#         inputStop,
#         config$mapDem
#       )
#       hasNoStopInRegion <- isEmpty(tblStopTest)

#       if (hasNoStopInRegion) {
#         amParam$stop_points <- NULL
#       }
#     }

#     #
#     # Launch analysis
#     #
#     res <- execGRASS("r.walk.accessmod",
#       parameters = amParam,
#       flags = flags
#     )

#     if (res == 137) {
#       stop("Process used too much ressources.")
#     }

#     if (!rawMode) {
#       amCleanTravelTime(
#         map = outputTravelTime,
#         maxTravelTime = maxTravelTime,
#         minTravelTime = minTravelTime,
#         timeoutValue = timeoutValue,
#         roundingMethod = roundingMethod,
#         convertToMinutes = TRUE
#       )
#     }
#   } else {
#     return(
#       list(
#         required = list(
#           memory = memRequire,
#           disk = diskRequire
#         ),
#         available = list(
#           memory = free,
#           disk = disk
#         )
#       )
#     )
#   }
# }

# New function so it works in HPC as well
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

# Issues in HPC, so we set a default value
reset_tz <- function(default_tz = "Europe/Zurich") {
  # Try to read /etc/timezone
  tz <- tryCatch({
    tz_file <- "/etc/timezone"
    if (file.exists(tz_file)) {
      tz_val <- trimws(readLines(tz_file, warn = FALSE)[1])
      if (nzchar(tz_val)) tz_val else default_tz
    } else {
      default_tz
    }
  }, error = function(e) {
    default_tz
  })

  # Set timezone for R session only
  Sys.setenv(TZ = tz)
  message("Timezone set to: ", tz)
  tz
}