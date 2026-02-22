# R/score_composite.R
# Combines flood, wildfire, and heat stress scores into a weighted
# Composite Physical Risk Score per portfolio asset.
#
# Default weights (must sum to 1.0):
#   flood_weight    = 0.40
#   wildfire_weight = 0.35
#   heat_weight     = 0.25
#
# Weights are fully configurable. The function validates they sum to 1.
#
# Output columns (in addition to all input columns):
#   flood_score, wildfire_score, heat_score  — individual 0–100 scores
#   composite_score                          — weighted 0–100 score
#   risk_tier                                — "Low" / "Moderate" / "High" / "Critical"

suppressPackageStartupMessages({
  library(here)
  library(dplyr)
  library(readr)
  library(sf)
})

source(here("R", "utils.R"))

# ── Risk tier thresholds ───────────────────────────────────────────────────────

RISK_TIERS <- list(
  list(label = "Critical", min = 75),
  list(label = "High",     min = 50),
  list(label = "Moderate", min = 25),
  list(label = "Low",      min = 0)
)

#' Assign a risk tier label based on composite score
#' @param score  Numeric composite score 0–100
#' @return Character label: "Low", "Moderate", "High", or "Critical"
assign_risk_tier <- function(score) {
  dplyr::case_when(
    score >= 75 ~ "Critical",
    score >= 50 ~ "High",
    score >= 25 ~ "Moderate",
    TRUE        ~ "Low"
  )
}

# ── Main composite scoring function ───────────────────────────────────────────

#' Compute weighted composite physical risk score for portfolio assets
#'
#' @param scored_sf       An sf object that already has flood_score,
#'                        wildfire_score, and heat_score columns (produced by
#'                        the three individual scoring functions).
#' @param flood_weight    Weight for flood risk component (default 0.40)
#' @param wildfire_weight Weight for wildfire risk component (default 0.35)
#' @param heat_weight     Weight for heat stress component (default 0.25)
#' @return The input sf object with added columns:
#'   composite_score (numeric 0–100), risk_tier (character)
compute_composite_score <- function(scored_sf,
                                    flood_weight    = 0.40,
                                    wildfire_weight = 0.35,
                                    heat_weight     = 0.25) {

  stopifnot(inherits(scored_sf, "sf"))

  # Validate weights
  weight_sum <- flood_weight + wildfire_weight + heat_weight
  if (abs(weight_sum - 1.0) > 1e-9) {
    stop(sprintf(
      "Weights must sum to 1.0. Got: %.4f (flood=%.2f, wildfire=%.2f, heat=%.2f)",
      weight_sum, flood_weight, wildfire_weight, heat_weight
    ))
  }

  # Validate required score columns
  required <- c("flood_score", "wildfire_score", "heat_score")
  missing  <- setdiff(required, names(scored_sf))
  if (length(missing) > 0) {
    stop("Missing required score columns: ", paste(missing, collapse = ", "),
         "\nRun score_flood_risk(), score_wildfire_risk(), and score_heat_stress() first.")
  }

  log_msg("INFO", sprintf(
    "Computing composite score (flood=%.0f%%, wildfire=%.0f%%, heat=%.0f%%)...",
    flood_weight * 100, wildfire_weight * 100, heat_weight * 100
  ))

  result <- scored_sf |>
    dplyr::mutate(
      composite_score = round(
        flood_weight    * flood_score +
        wildfire_weight * wildfire_score +
        heat_weight     * heat_score,
        1
      ),
      risk_tier = assign_risk_tier(composite_score)
    )

  log_msg("INFO", sprintf(
    "Composite scoring complete. Range: %.0f – %.0f | Mean: %.1f",
    min(result$composite_score), max(result$composite_score),
    mean(result$composite_score)
  ))

  # Log tier distribution
  tier_counts <- table(result$risk_tier)
  for (tier in names(tier_counts)) {
    log_msg("INFO", sprintf("  %s: %d asset(s)", tier, tier_counts[[tier]]))
  }

  result
}

# ── Output formatter ───────────────────────────────────────────────────────────

#' Extract the clean output dataframe from a fully scored sf object
#'
#' Returns a plain tibble (no geometry) with the canonical output columns.
#'
#' @param scored_sf  Fully scored sf object from compute_composite_score()
#' @return A tibble with columns:
#'   company, ticker, lat, lon,
#'   flood_zone, flood_score,
#'   nearest_fire_km, fire_count_radius, wildfire_score,
#'   heat_station_id, heat_anomaly_c, heat_trend_c_per_decade, heat_score,
#'   composite_score, risk_tier
extract_risk_table <- function(scored_sf) {
  stopifnot(inherits(scored_sf, "sf"))

  base_cols <- c("company", "ticker", "lat", "lon",
                 "flood_zone", "flood_score",
                 "nearest_fire_km", "fire_count_radius",
                 "wildfire_proximity_score", "wildfire_frequency_score", "wildfire_score",
                 "heat_station_id", "heat_anomaly_c", "heat_trend_c_per_decade", "heat_score",
                 "composite_score", "risk_tier")

  present_cols <- intersect(base_cols, names(scored_sf))

  sf::st_drop_geometry(scored_sf) |>
    dplyr::select(dplyr::all_of(present_cols)) |>
    dplyr::arrange(dplyr::desc(composite_score))
}
