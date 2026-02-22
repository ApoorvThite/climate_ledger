# R/score_portfolio.R
# Master portfolio risk scoring runner.
#
# Orchestrates the full scoring pipeline:
#   1. Load + geocode portfolio assets
#   2. Score flood risk (FEMA NFHL overlay)
#   3. Score wildfire risk (NASA FIRMS proximity + frequency)
#   4. Score heat stress (NOAA CDO stations / global anomaly)
#   5. Compute weighted composite score
#   6. Write outputs: GeoPackage + CSV
#
# Usage:
#   Rscript R/score_portfolio.R
#
# Or interactively:
#   source(here::here("R", "score_portfolio.R"))
#   results <- run_risk_scoring()
#
# Weights and input paths are configurable via the parameters of
# run_risk_scoring(). See function documentation below.

suppressPackageStartupMessages({
  library(here)
  library(sf)
  library(dplyr)
  library(readr)
})

source(here("R", "utils.R"))
source(here("R", "geocode_portfolio.R"))
source(here("R", "score_flood_risk.R"))
source(here("R", "score_wildfire_risk.R"))
source(here("R", "score_heat_stress.R"))
source(here("R", "score_composite.R"))

OUTPUT_SCORED_GPKG <- processed_dir("portfolio_risk_scored.gpkg")
OUTPUT_SCORED_CSV  <- processed_dir("portfolio_risk_scores.csv")
OUTPUT_LAYER       <- "risk_scores"

# ── Main pipeline function ─────────────────────────────────────────────────────

#' Run the full climate risk scoring pipeline for a portfolio
#'
#' @param portfolio_csv    Path to portfolio input CSV.
#'                         Required columns: company, ticker.
#'                         Optional: address, lat, lon.
#'                         Default: data/portfolio_sample.csv
#' @param flood_weight     Weight for flood risk (0–1, default 0.40)
#' @param wildfire_weight  Weight for wildfire risk (0–1, default 0.35)
#' @param heat_weight      Weight for heat stress (0–1, default 0.25)
#'                         The three weights must sum to 1.0.
#' @param flood_gpkg       Path to FEMA flood GeoPackage (NULL = auto-detect)
#' @param firms_gpkg       Path to NASA FIRMS GeoPackage (NULL = auto-detect)
#' @param stations_gpkg    Path to NOAA CDO stations GeoPackage (NULL = auto-detect)
#' @param anomaly_csv      Path to NOAA global anomaly CSV (NULL = auto-detect)
#' @param buffer_m         Buffer radius (metres) for flood zone intersection
#' @param fire_radius_m    Radius (metres) for wildfire frequency count
#' @param geocode_overwrite Force re-geocoding of portfolio addresses
#' @param overwrite        Overwrite existing scored output files
#' @return A tibble with the full risk score table, invisibly
run_risk_scoring <- function(
    portfolio_csv    = here("data", "portfolio_sample.csv"),
    flood_weight     = 0.40,
    wildfire_weight  = 0.35,
    heat_weight      = 0.25,
    flood_gpkg       = processed_dir("fema_flood.gpkg"),
    firms_gpkg       = processed_dir("nasa_firms_wildfire.gpkg"),
    stations_gpkg    = processed_dir("noaa_climate_stations.gpkg"),
    anomaly_csv      = processed_dir("noaa_global_temp_anomaly.csv"),
    buffer_m         = 500,
    fire_radius_m    = 50000,
    geocode_overwrite = FALSE,
    overwrite        = FALSE) {

  # Validate weights up front
  weight_sum <- flood_weight + wildfire_weight + heat_weight
  if (abs(weight_sum - 1.0) > 1e-9) {
    stop(sprintf(
      "flood_weight + wildfire_weight + heat_weight must equal 1.0 (got %.4f)",
      weight_sum
    ))
  }

  if (file.exists(OUTPUT_SCORED_CSV) && !overwrite) {
    log_msg("INFO", paste("Scored output already exists:", OUTPUT_SCORED_CSV))
    log_msg("INFO", "Pass overwrite = TRUE to re-score. Loading existing results.")
    return(invisible(readr::read_csv(OUTPUT_SCORED_CSV, show_col_types = FALSE)))
  }

  log_msg("INFO", "================================================")
  log_msg("INFO", "Climate Risk Portfolio Scoring Pipeline")
  log_msg("INFO", "================================================")
  log_msg("INFO", sprintf("Weights — Flood: %.0f%% | Wildfire: %.0f%% | Heat: %.0f%%",
                          flood_weight * 100, wildfire_weight * 100, heat_weight * 100))

  # ── Step 1: Load and geocode portfolio ──────────────────────────────────────
  log_msg("INFO", "--- Step 1/5: Load & Geocode Portfolio ---")
  assets_sf <- load_and_geocode_portfolio(
    portfolio_csv = portfolio_csv,
    overwrite     = geocode_overwrite
  )

  if (is.null(assets_sf) || nrow(assets_sf) == 0) {
    stop("No portfolio assets could be loaded or geocoded. Check input CSV.")
  }
  log_msg("INFO", sprintf("Portfolio: %d assets loaded.", nrow(assets_sf)))

  # ── Step 2: Flood risk scoring ───────────────────────────────────────────────
  log_msg("INFO", "--- Step 2/5: Flood Risk Scoring (FEMA NFHL) ---")
  assets_sf <- tryCatch(
    score_flood_risk(
      assets_sf   = assets_sf,
      flood_gpkg  = flood_gpkg,
      buffer_m    = buffer_m
    ),
    error = function(e) {
      log_msg("ERROR", paste("Flood scoring failed:", e$message))
      log_msg("WARN", "Defaulting all flood scores to 0.")
      assets_sf$flood_zone  <- NA_character_
      assets_sf$flood_score <- 0
      assets_sf
    }
  )

  # ── Step 3: Wildfire risk scoring ────────────────────────────────────────────
  log_msg("INFO", "--- Step 3/5: Wildfire Risk Scoring (NASA FIRMS) ---")
  assets_sf <- tryCatch(
    score_wildfire_risk(
      assets_sf          = assets_sf,
      firms_gpkg         = firms_gpkg,
      frequency_radius_m = fire_radius_m
    ),
    error = function(e) {
      log_msg("ERROR", paste("Wildfire scoring failed:", e$message))
      log_msg("WARN", "Defaulting all wildfire scores to 0.")
      assets_sf$nearest_fire_km          <- NA_real_
      assets_sf$fire_count_radius        <- 0L
      assets_sf$wildfire_proximity_score <- 0
      assets_sf$wildfire_frequency_score <- 0
      assets_sf$wildfire_score           <- 0
      assets_sf
    }
  )

  # ── Step 4: Heat stress scoring ──────────────────────────────────────────────
  log_msg("INFO", "--- Step 4/5: Heat Stress Scoring (NOAA) ---")
  assets_sf <- tryCatch(
    score_heat_stress(
      assets_sf     = assets_sf,
      stations_gpkg = stations_gpkg,
      anomaly_csv   = anomaly_csv
    ),
    error = function(e) {
      log_msg("ERROR", paste("Heat scoring failed:", e$message))
      log_msg("WARN", "Defaulting all heat scores to 0.")
      assets_sf$heat_station_id         <- NA_character_
      assets_sf$heat_anomaly_c          <- NA_real_
      assets_sf$heat_trend_c_per_decade <- NA_real_
      assets_sf$heat_score              <- 0
      assets_sf
    }
  )

  # ── Step 5: Composite score ──────────────────────────────────────────────────
  log_msg("INFO", "--- Step 5/5: Composite Risk Score ---")
  assets_sf <- compute_composite_score(
    scored_sf       = assets_sf,
    flood_weight    = flood_weight,
    wildfire_weight = wildfire_weight,
    heat_weight     = heat_weight
  )

  # ── Write outputs ────────────────────────────────────────────────────────────
  write_gpkg(assets_sf, OUTPUT_SCORED_GPKG, OUTPUT_LAYER)

  risk_table <- extract_risk_table(assets_sf)
  ensure_dir(processed_dir())
  readr::write_csv(risk_table, OUTPUT_SCORED_CSV)

  log_msg("INFO", "================================================")
  log_msg("INFO", "Scoring complete.")
  log_msg("INFO", sprintf("  GeoPackage : %s", OUTPUT_SCORED_GPKG))
  log_msg("INFO", sprintf("  CSV        : %s", OUTPUT_SCORED_CSV))
  log_msg("INFO", "================================================")

  # Print summary table to console
  cat("\n--- Portfolio Risk Score Summary ---\n")
  print(
    risk_table |>
      dplyr::select(company, ticker, flood_score, wildfire_score,
                    heat_score, composite_score, risk_tier),
    n = Inf
  )

  invisible(risk_table)
}

# ── Run when executed directly ─────────────────────────────────────────────────

if (!interactive()) {
  # Parse optional command-line args: Rscript score_portfolio.R flood=0.5 wildfire=0.3 heat=0.2
  args <- commandArgs(trailingOnly = TRUE)

  flood_w    <- 0.40
  wildfire_w <- 0.35
  heat_w     <- 0.25

  for (arg in args) {
    parts <- strsplit(arg, "=")[[1]]
    if (length(parts) == 2) {
      key <- trimws(parts[1]); val <- as.numeric(trimws(parts[2]))
      if (key == "flood")    flood_w    <- val
      if (key == "wildfire") wildfire_w <- val
      if (key == "heat")     heat_w     <- val
    }
  }

  run_risk_scoring(
    flood_weight    = flood_w,
    wildfire_weight = wildfire_w,
    heat_weight     = heat_w
  )
}
