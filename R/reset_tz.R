# Timezone fix for the HPC container: AccessMod calls reset_tz(); here it
# falls back to Europe/Zurich when /etc/timezone is missing (sourced by accessmod.R).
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
