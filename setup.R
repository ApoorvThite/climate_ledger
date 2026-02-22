# setup.R
# Run this script once to initialize renv and install all required packages.
#
#   Rscript setup.R
#
# After this completes, the project is fully reproducible via:
#   renv::restore()

# Set CRAN mirror (required for non-interactive / Rscript sessions)
options(repos = c(CRAN = "https://cloud.r-project.org"))

# Bootstrap renv if not already installed
if (!requireNamespace("renv", quietly = TRUE)) {
  install.packages("renv")
}

# Initialize renv for this project (creates renv/ and renv.lock)
renv::init(bare = TRUE)

# Define all required packages
packages <- c(
  # Spatial
  "sf",
  "terra",
  # HTTP
  "httr2",
  # Data wrangling
  "readr",
  "dplyr",
  "tidyr",
  "purrr",
  "stringr",
  "forcats",
  "janitor",
  "lubridate",
  # Geocoding
  "tidygeocoder",
  # Financial data
  "tidyquant",
  # Shiny dashboard
  "shiny",
  "bslib",
  "bsicons",
  "leaflet",
  "plotly",
  "DT",
  "quarto",
  "rsconnect",
  # Visualization
  "ggplot2",
  "scales",
  "ggrepel",
  "viridis",
  # Project paths
  "here",
  # File system
  "fs",
  # Reporting (optional, for /reports)
  "rmarkdown",
  "knitr"
)

# Install packages into the renv project library
renv::install(packages)

# Snapshot the installed versions to renv.lock
renv::snapshot()

message("\n✓ Setup complete. All packages installed and renv.lock written.")
message("  To restore this environment on another machine: renv::restore()")
