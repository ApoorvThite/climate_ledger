# R/score_heat_stress.R
# Scores heat stress risk for portfolio assets using NOAA climate data.
#
# Two data sources are used (whichever is available):
#
#   1. NOAA CDO station observations (data/processed/noaa_climate_stations.gpkg)
#      Spatially nearest station's TMAX trend is used for each asset.
#      Score is based on:
#        a) Recent anomaly magnitude vs. historical baseline
#        b) Trend slope (°C/decade) — accelerating warming = higher score
#
#   2. NOAA Global Temperature Anomaly CSV (fallback)
#      (data/processed/noaa_global_temp_anomaly.csv)
#      Uses the global anomaly trend as a uniform baseline score when
#      station data is unavailable for a given location.
#
# Scoring formula:
#   anomaly_score = min(100, max(0, anomaly_c * 20))
#     → +5°C anomaly → 100; 0°C → 0; negative anomalies → 0 floor
#   trend_score   = min(100, max(0, slope_c_per_decade * 25))
#     → +4°C/decade → 100
#   heat_score    = 0.6 * anomaly_score + 0.4 * trend_score

suppressPackageStartupMessages({
  library(here)
  library(sf)
  library(dplyr)
  library(purrr)
  library(readr)
  library(tidyr)
  library(lubridate)
})

source(here("R", "utils.R"))

# ── Scoring helpers ────────────────────────────────────────────────────────────

#' Convert a temperature anomaly (°C) to a 0–100 score
#' @param anomaly_c  Numeric anomaly in degrees Celsius
anomaly_to_score <- function(anomaly_c) {
  pmin(100, pmax(0, anomaly_c * 20))
}

#' Convert a warming trend (°C/decade) to a 0–100 score
#' @param slope_c_per_decade  Numeric slope in °C per decade
trend_to_score <- function(slope_c_per_decade) {
  pmin(100, pmax(0, slope_c_per_decade * 25))
}

#' Estimate linear trend slope via OLS
#' @param x  Numeric predictor (e.g. year or decimal year)
#' @param y  Numeric response (e.g. temperature anomaly)
#' @return Slope coefficient, or NA if fewer than 3 observations
lm_slope <- function(x, y) {
  if (sum(!is.na(y)) < 3) return(NA_real_)
  coef(lm(y ~ x, na.action = na.omit))[2]
}

# ── Source 1: CDO station-based scoring ───────────────────────────────────────

#' Score heat stress from NOAA CDO station observations
#'
#' @param assets_sf     sf POINT object with portfolio assets (WGS84)
#' @param stations_gpkg Path to NOAA CDO GeoPackage
#' @param stations_layer Layer name
#' @param baseline_years Number of years to use as baseline period
#' @return Tibble with columns: ticker, company, heat_station_id,
#'         heat_anomaly_c, heat_trend_c_per_decade, heat_score
score_heat_from_stations <- function(assets_sf,
                                     stations_gpkg  = processed_dir("noaa_climate_stations.gpkg"),
                                     stations_layer = "heat_observations",
                                     baseline_years = 30) {

  if (!file.exists(stations_gpkg)) {
    log_msg("WARN", paste("CDO stations GeoPackage not found:", stations_gpkg))
    return(NULL)
  }

  log_msg("INFO", "Loading NOAA CDO station observations...")
  obs <- sf::st_read(stations_gpkg, layer = stations_layer, quiet = TRUE)

  # Need TMAX (or TAVG) datatype column
  datatype_col <- intersect(c("datatype", "data_type"), tolower(names(obs)))
  value_col    <- intersect(c("value", "val"), tolower(names(obs)))
  station_col  <- intersect(c("station", "station_id"), tolower(names(obs)))
  date_col     <- intersect(c("date"), tolower(names(obs)))

  if (length(datatype_col) == 0 || length(value_col) == 0) {
    log_msg("WARN", "CDO observations missing required columns (datatype, value).")
    return(NULL)
  }

  obs_df <- sf::st_drop_geometry(obs) |>
    dplyr::rename(
      datatype   = !!datatype_col[1],
      value      = !!value_col[1],
      station_id = !!station_col[1],
      date       = !!date_col[1]
    ) |>
    dplyr::filter(datatype %in% c("TMAX", "TAVG")) |>
    dplyr::mutate(
      date  = as.Date(date),
      year  = lubridate::year(date),
      value = as.numeric(value) / 10  # GHCND stores in tenths of °C
    )

  if (nrow(obs_df) == 0) {
    log_msg("WARN", "No TMAX/TAVG observations found in CDO data.")
    return(NULL)
  }

  # Compute per-station: recent mean anomaly and trend slope
  baseline_cutoff <- max(obs_df$year, na.rm = TRUE) - baseline_years

  station_stats <- obs_df |>
    dplyr::group_by(station_id) |>
    dplyr::summarise(
      baseline_mean      = mean(value[year <= baseline_cutoff], na.rm = TRUE),
      recent_mean        = mean(value[year >  baseline_cutoff], na.rm = TRUE),
      trend_c_per_decade = lm_slope(year, value) * 10,
      n_obs              = dplyr::n(),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      anomaly_c = recent_mean - baseline_mean
    ) |>
    dplyr::filter(!is.na(anomaly_c), n_obs >= 12)

  if (nrow(station_stats) == 0) {
    log_msg("WARN", "Insufficient CDO station data to compute anomalies.")
    return(NULL)
  }

  # Reconstruct station geometries (unique station locations)
  station_pts <- obs |>
    dplyr::rename(station_id = !!station_col[1]) |>
    dplyr::group_by(station_id) |>
    dplyr::slice(1) |>
    dplyr::ungroup() |>
    dplyr::select(station_id) |>
    dplyr::inner_join(station_stats, by = "station_id")

  # Reproject for distance calculation
  albers_crs    <- 5070
  assets_albers  <- sf::st_transform(assets_sf, albers_crs)
  stations_albers <- sf::st_transform(station_pts, albers_crs)

  # Nearest station per asset
  nearest_idx <- sf::st_nearest_feature(assets_albers, stations_albers)

  nearest_stats <- station_stats[nearest_idx, ]

  tibble(
    ticker                  = assets_sf$ticker,
    company                 = assets_sf$company,
    heat_station_id         = nearest_stats$station_id,
    heat_anomaly_c          = round(nearest_stats$anomaly_c, 3),
    heat_trend_c_per_decade = round(nearest_stats$trend_c_per_decade, 3)
  ) |>
    dplyr::mutate(
      heat_score = round(
        0.6 * anomaly_to_score(heat_anomaly_c) +
        0.4 * trend_to_score(heat_trend_c_per_decade),
        1
      )
    )
}

# ── Source 2: Global anomaly fallback ─────────────────────────────────────────

#' Score heat stress from the NOAA global temperature anomaly time series
#'
#' @param assets_sf      sf POINT object with portfolio assets
#' @param anomaly_csv    Path to global anomaly CSV
#' @param recent_years   Number of recent years to average for anomaly
#' @return Tibble with ticker, company, heat_anomaly_c,
#'         heat_trend_c_per_decade, heat_score (same for all assets)
score_heat_from_global <- function(assets_sf,
                                   anomaly_csv  = processed_dir("noaa_global_temp_anomaly.csv"),
                                   recent_years = 10) {

  if (!file.exists(anomaly_csv)) {
    log_msg("WARN", paste("Global anomaly CSV not found:", anomaly_csv,
                          "\nRun ingest_noaa_climate() first."))
    return(tibble(
      ticker                  = assets_sf$ticker,
      company                 = assets_sf$company,
      heat_station_id         = NA_character_,
      heat_anomaly_c          = NA_real_,
      heat_trend_c_per_decade = NA_real_,
      heat_score              = 0
    ))
  }

  log_msg("INFO", "Using NOAA global temperature anomaly as heat stress baseline...")
  anomaly_df <- readr::read_csv(anomaly_csv, show_col_types = FALSE)

  max_year    <- max(anomaly_df$year, na.rm = TRUE)
  recent_data <- dplyr::filter(anomaly_df, year >= max_year - recent_years)

  recent_anomaly   <- mean(recent_data$anomaly_c, na.rm = TRUE)
  trend_per_decade <- lm_slope(anomaly_df$year, anomaly_df$anomaly_c) * 10

  heat_score <- round(
    0.6 * anomaly_to_score(recent_anomaly) +
    0.4 * trend_to_score(trend_per_decade),
    1
  )

  log_msg("INFO", sprintf(
    "Global anomaly: %.3f°C | Trend: %.3f°C/decade | Heat score: %.1f",
    recent_anomaly, trend_per_decade, heat_score
  ))

  tibble(
    ticker                  = assets_sf$ticker,
    company                 = assets_sf$company,
    heat_station_id         = "GLOBAL",
    heat_anomaly_c          = round(recent_anomaly, 3),
    heat_trend_c_per_decade = round(trend_per_decade, 3),
    heat_score              = heat_score
  )
}

# ── Main scoring function ──────────────────────────────────────────────────────

#' Score heat stress risk for a set of asset locations
#'
#' Tries CDO station data first; falls back to global anomaly if unavailable.
#'
#' @param assets_sf      sf POINT object (WGS84) with portfolio assets
#' @param stations_gpkg  Path to NOAA CDO GeoPackage (NULL to skip)
#' @param anomaly_csv    Path to global anomaly CSV (fallback)
#' @return The input sf object with added columns:
#'   heat_station_id, heat_anomaly_c, heat_trend_c_per_decade, heat_score (0–100)
score_heat_stress <- function(assets_sf,
                              stations_gpkg = processed_dir("noaa_climate_stations.gpkg"),
                              anomaly_csv   = processed_dir("noaa_global_temp_anomaly.csv")) {

  stopifnot(inherits(assets_sf, "sf"))

  # Try station-based scoring first
  scores <- NULL
  if (!is.null(stations_gpkg) && file.exists(stations_gpkg)) {
    scores <- tryCatch(
      score_heat_from_stations(assets_sf, stations_gpkg),
      error = function(e) {
        log_msg("WARN", paste("Station-based heat scoring failed:", e$message))
        NULL
      }
    )
  }

  # Fall back to global anomaly
  if (is.null(scores)) {
    log_msg("INFO", "Falling back to global temperature anomaly for heat scoring.")
    scores <- score_heat_from_global(assets_sf, anomaly_csv)
  }

  # Join scores back onto assets_sf
  result <- assets_sf |>
    dplyr::left_join(scores, by = c("ticker", "company")) |>
    dplyr::mutate(
      heat_score = dplyr::coalesce(heat_score, 0)
    )

  log_msg("INFO", sprintf(
    "Heat stress scoring complete. Score range: %.0f – %.0f (mean: %.1f)",
    min(result$heat_score, na.rm = TRUE),
    max(result$heat_score, na.rm = TRUE),
    mean(result$heat_score, na.rm = TRUE)
  ))

  result
}
