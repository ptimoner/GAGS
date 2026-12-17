FROM rocker/r-ver:4.5.0 AS builder

# Install system dependencies required to build R packages
RUN apt-get update && apt-get install -y --no-install-recommends \
    build-essential \
    libcurl4-openssl-dev libssl-dev libxml2-dev \
    libudunits2-dev libgdal-dev libgeos-dev libproj-dev \
    libfreetype6-dev libfontconfig1-dev libcairo2-dev \
    libpng-dev libtiff5-dev libjpeg-dev \
    && rm -rf /var/lib/apt/lists/*

# Install remotes package first
RUN R -e "install.packages('remotes', repos='https://cloud.r-project.org/')"

# Install CRAN packages that don't need a pinned version
RUN R -e "install.packages('osmdata', dependencies = TRUE)"

# Install CRAN packages at pinned versions (= versions in the image
# ptimoner/accessmodinputs:0.3). terra comes last: installing the other
# packages with their dependencies can pull a newer terra, which the last step
# then replaces with the pinned version.
RUN R -e "\
  pkgs <- c( \
    sf = '1.1-1', \
    dplyr = '1.2.1', \
    elevatr = '0.99.1', \
    glue = '1.8.1', \
    rstac = '1.0.1', \
    purrr = '1.2.2', \
    stringr = '1.6.0', \
    isocountry = '0.6.0', \
    tidyr = '1.3.2', \
    landscapemetrics = '2.2.1', \
    DBI = '1.3.0', \
    duckdb = '1.5.4', \
    terra = '1.9-34' \
  ); \
  for (pkg in names(pkgs)) { \
    remotes::install_version(pkg, version = pkgs[[pkg]], repos = 'https://cloud.r-project.org/', dependencies = TRUE) \
  }"

# Pre-install duckdb extensions into the image: HPC runtimes often mount a
# read-only filesystem, which breaks "INSTALL spatial/httpfs" at run time
RUN R -e "\
  con <- DBI::dbConnect(duckdb::duckdb()); \
  DBI::dbExecute(con, 'INSTALL spatial; INSTALL httpfs;'); \
  DBI::dbExecute(con, 'LOAD spatial; LOAD httpfs;'); \
  DBI::dbDisconnect(con, shutdown = TRUE)"

# Strip debug symbols from compiled package binaries to shrink the image
RUN find /usr/local/lib/R/site-library -name "*.so" -exec strip --strip-unneeded {} + 2>/dev/null || true

FROM rocker/r-ver:4.5.0

# Runtime-only shared libraries (no compilers, no headers, no static libs)
RUN apt-get update && apt-get install -y --no-install-recommends \
    libcurl4t64 libssl3t64 libxml2 \
    libudunits2-0 libgdal34t64 libgeos-c1t64 libproj25 \
    libfreetype6 libfontconfig1 libcairo2 \
    libpng16-16t64 libtiff6 libjpeg8 \
    && rm -rf /var/lib/apt/lists/*

COPY --from=builder /usr/local/lib/R/site-library /usr/local/lib/R/site-library

# Set working directory
WORKDIR /home

# Default command
CMD ["R"]
