# R/run_pipeline.R
# Master pipeline runner for the Climate Risk Portfolio Analyzer.
#
# Orchestrates all data ingestion scripts in sequence.
# Run this file to perform a full data refresh:
#
#   Rscript R/run_pipeline.R
#
# Or source it interactively:
#   source(here::here("R", "run_pipeline.R"))
#
# Configuration is read from .env at the project root.
# See .env.example for required keys.

suppressPackageStartupMessages({
  library(here)
})

# Load environment variables from .env (silently if file doesn't exist)
env_path <- here(".env")
if (file.exists(env_path)) {
  readRenviron(env_path)
} else {
  warning(".env file not found at project root. API-authenticated sources will fail.\n",
          "Copy .env.example to .env and fill in your keys.")
}

source(here("R", "utils.R"))
# source(here("R", "ingest_fema_flood.R"))  # FEMA API currently unavailable (404)
source(here("R", "ingest_nasa_firms.R"))
source(here("R", "ingest_noaa_climate.R"))
source(here("R", "ingest_financial.R"))

# ── Pipeline configuration ─────────────────────────────────────────────────────

# Set overwrite = TRUE to force a full re-download of all data sources
OVERWRITE <- FALSE

# FEMA: two-digit state FIPS code, or NULL for nationwide (very large)
FEMA_STATE_FIPS <- "06"   # California

# NASA FIRMS: bounding box for contiguous US
FIRMS_BBOX      <- c(-125, 24, -66, 50)
FIRMS_DATE_FROM <- format(Sys.Date() - 365)
FIRMS_DATE_TO   <- format(Sys.Date() - 1)

# Financial: date range for price history
FIN_DATE_FROM   <- format(Sys.Date() - 5 * 365)
FIN_DATE_TO     <- format(Sys.Date() - 1)

# ── Run pipeline ───────────────────────────────────────────────────────────────

log_msg("INFO", "========================================")
log_msg("INFO", "Climate Risk Portfolio Analyzer Pipeline")
log_msg("INFO", "========================================")

  # ── Step 1: FEMA Flood Hazard Zones ───────────────────────────────────────────
  log_msg("INFO", "")
  log_msg("INFO", "=== Step 1/4: FEMA Flood Hazard Zones ===")
  log_msg("WARN", "FEMA NFHL API endpoint currently unavailable (404). Skipping flood data ingestion.")
  log_msg("INFO", "Flood risk scores will default to 0 in the analysis.")
  # tryCatch(
  #   ingest_fema_flood(state_fips = FEMA_STATE_FIPS, overwrite = OVERWRITE),
  #   error = function(e) log_msg("ERROR", paste("FEMA ingestion failed:", e$message))
  # )

# Step 2: NASA FIRMS Wildfire Detections
log_msg("INFO", "--- Step 2/4: NASA FIRMS Wildfire Data ---")
tryCatch(
  ingest_nasa_firms(
    bbox      = FIRMS_BBOX,
    date_from = FIRMS_DATE_FROM,
    date_to   = FIRMS_DATE_TO,
    overwrite = OVERWRITE
  ),
  error = function(e) log_msg("ERROR", paste("NASA FIRMS ingestion failed:", e$message))
)

# Step 3: NOAA Climate Data
log_msg("INFO", "--- Step 3/4: NOAA Climate Data ---")
tryCatch(
  ingest_noaa_climate(overwrite = OVERWRITE),
  error = function(e) log_msg("ERROR", paste("NOAA ingestion failed:", e$message))
)

# Step 4: Financial Data (Yahoo Finance + FRED)
log_msg("INFO", "--- Step 4/4: Financial Data (Yahoo Finance + FRED) ---")
tryCatch(
  ingest_financial(overwrite = OVERWRITE),
  error = function(e) log_msg("ERROR", paste("Financial ingestion failed:", e$message))
)

log_msg("INFO", "========================================")
log_msg("INFO", "Pipeline complete.")
log_msg("INFO", "========================================")
