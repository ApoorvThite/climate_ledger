# app/global.R
# Loaded once when the Shiny app starts. Sources all scoring modules,
# defines shared constants, and provides the app-level scoring wrapper
# that the server calls reactively.

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(leaflet)
  library(plotly)
  library(DT)
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(janitor)
  library(sf)
  library(here)
  library(scales)
  library(forcats)
  library(stringr)
})

# Load .env if present
env_path <- here::here(".env")
if (file.exists(env_path)) readRenviron(env_path)

# Source all analysis modules
source(here::here("R", "utils.R"))
source(here::here("R", "geocode_portfolio.R"))
source(here::here("R", "score_flood_risk.R"))
source(here::here("R", "score_wildfire_risk.R"))
source(here::here("R", "score_heat_stress.R"))
source(here::here("R", "score_composite.R"))
source(here::here("R", "financial_exposure.R"))
source(here::here("R", "scenario_modeling.R"))

# ── Constants ──────────────────────────────────────────────────────────────────

APP_TITLE   <- "Climate Risk Portfolio Analyzer"
DEMO_CSV    <- here::here("data", "portfolio_sample.csv")

SCENARIO_LEVELS <- c("Baseline", "2°C", "4°C")

TIER_COLOURS <- c(
  "Low"      = "#2ecc71",
  "Moderate" = "#f1c40f",
  "High"     = "#e67e22",
  "Critical" = "#e74c3c"
)

SCORE_PALETTE <- colorNumeric(
  palette = c("#2ecc71", "#f1c40f", "#e67e22", "#e74c3c"),
  domain  = c(0, 100)
)

DIMENSION_LABELS <- c(
  flood_score    = "Flood",
  wildfire_score = "Wildfire",
  heat_score     = "Heat Stress"
)

# ── App-level scoring wrapper ──────────────────────────────────────────────────

#' Score a portfolio dataframe (already loaded, not a file path).
#' Accepts a plain data.frame/tibble with columns: company, ticker,
#' and either (lat, lon) or address.
#' Returns a tibble with all risk scores + scenario columns.
score_portfolio_df <- function(df,
                               flood_weight    = 0.40,
                               wildfire_weight = 0.35,
                               heat_weight     = 0.25) {

  # Write to a temp CSV so the existing pipeline can consume it
  tmp_csv <- tempfile(fileext = ".csv")
  readr::write_csv(df, tmp_csv)

  # Geocode
  assets_sf <- load_and_geocode_portfolio(
    portfolio_csv = tmp_csv,
    overwrite     = TRUE
  )

  if (is.null(assets_sf) || nrow(assets_sf) == 0) {
    stop("No assets could be geocoded from the uploaded portfolio.")
  }

  # Score each dimension
  assets_sf <- tryCatch(
    score_flood_risk(assets_sf),
    error = function(e) {
      assets_sf$flood_zone  <- "N/A"; assets_sf$flood_score <- 0; assets_sf
    }
  )
  assets_sf <- tryCatch(
    score_wildfire_risk(assets_sf),
    error = function(e) {
      assets_sf$nearest_fire_km <- NA_real_; assets_sf$fire_count_radius <- 0L
      assets_sf$wildfire_proximity_score <- 0; assets_sf$wildfire_frequency_score <- 0
      assets_sf$wildfire_score <- 0; assets_sf
    }
  )
  assets_sf <- tryCatch(
    score_heat_stress(assets_sf),
    error = function(e) {
      assets_sf$heat_station_id <- NA_character_; assets_sf$heat_anomaly_c <- NA_real_
      assets_sf$heat_trend_c_per_decade <- NA_real_; assets_sf$heat_score <- 0; assets_sf
    }
  )

  assets_sf <- compute_composite_score(assets_sf, flood_weight, wildfire_weight, heat_weight)

  risk_table <- extract_risk_table(assets_sf)

  # Apply scenarios
  scenarios <- build_scenario_table(
    risk_table      = risk_table,
    flood_weight    = flood_weight,
    wildfire_weight = wildfire_weight,
    heat_weight     = heat_weight,
    overwrite       = TRUE
  )

  # Attach lat/lon back for mapping
  coords <- sf::st_drop_geometry(assets_sf) |>
    dplyr::select(ticker, lat, lon)

  result <- scenarios$wide |>
    dplyr::left_join(coords, by = "ticker")

  list(
    wide      = result,
    long      = scenarios$long,
    assets_sf = assets_sf
  )
}

#' Pick the composite score column for a given scenario label
scenario_score_col <- function(scenario) {
  switch(scenario,
    "Baseline" = "composite_score",
    "2°C"      = "composite_score_2c",
    "4°C"      = "composite_score_4c",
    "composite_score"
  )
}

#' Pick the risk tier column for a given scenario label
scenario_tier_col <- function(scenario) {
  switch(scenario,
    "Baseline" = "risk_tier",
    "2°C"      = "risk_tier_2c",
    "4°C"      = "risk_tier_4c",
    "risk_tier"
  )
}
