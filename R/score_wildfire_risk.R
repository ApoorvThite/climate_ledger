# R/score_wildfire_risk.R
# Scores wildfire risk for portfolio assets using NASA FIRMS fire detections.
#
# Scoring methodology (two components, equally weighted by default):
#
#   1. Proximity Score (0–100):
#      Minimum distance from asset to any historical fire detection.
#      Scored on an inverse-distance decay curve:
#        ≤ 5 km   → 100
#        10 km    → 85
#        25 km    → 60
#        50 km    → 35
#        100 km   → 15
#        > 200 km → 0
#
#   2. Frequency Score (0–100):
#      Count of fire detections within a configurable radius (default 50 km)
#      over the historical record. Normalized to 0–100 using the 95th percentile
#      of counts across all assets as the ceiling (score = 100).
#
#   Wildfire Score = proximity_weight * proximity_score
#                  + frequency_weight * frequency_score
#   (weights default to 0.4 / 0.6)

suppressPackageStartupMessages({
  library(here)
  library(sf)
  library(dplyr)
  library(purrr)
  library(units)
})

source(here("R", "utils.R"))

# ── Distance-to-score lookup (piecewise linear interpolation) ─────────────────

#' Convert minimum fire distance (km) to a 0–100 proximity score
#' Uses piecewise linear interpolation between defined breakpoints.
#' @param dist_km  Numeric distance in kilometres
#' @return Numeric score 0–100
proximity_score_from_dist <- function(dist_km) {
  # Breakpoints: (distance_km, score)
  breaks_km    <- c(0,   5,   10,  25,  50,  100, 200,  Inf)
  breaks_score <- c(100, 100, 85,  60,  35,  15,  0,    0)

  purrr::map_dbl(dist_km, function(d) {
    if (is.na(d) || is.infinite(d)) return(0)
    # Find interval
    idx <- findInterval(d, breaks_km, rightmost.closed = TRUE)
    idx <- pmax(1L, pmin(idx, length(breaks_km) - 1L))
    # Linear interpolation within interval
    x0 <- breaks_km[idx];    x1 <- breaks_km[idx + 1]
    y0 <- breaks_score[idx]; y1 <- breaks_score[idx + 1]
    if (is.infinite(x1)) return(y0)
    y0 + (y1 - y0) * (d - x0) / (x1 - x0)
  })
}

# ── Main scoring function ──────────────────────────────────────────────────────

#' Score wildfire risk for a set of asset locations
#'
#' @param assets_sf          An sf POINT object (WGS84) with portfolio assets.
#' @param firms_gpkg         Path to the NASA FIRMS GeoPackage.
#'                           If NULL or missing, all scores default to 0.
#' @param firms_layer        Layer name inside the GeoPackage.
#' @param frequency_radius_m Radius in metres for fire frequency count (default 50 km).
#' @param proximity_weight   Weight for proximity component (0–1).
#' @param frequency_weight   Weight for frequency component (0–1).
#'                           proximity_weight + frequency_weight should equal 1.
#' @return The input sf object with added columns:
#'   nearest_fire_km (numeric), fire_count_radius (integer),
#'   wildfire_proximity_score, wildfire_frequency_score, wildfire_score (0–100)
score_wildfire_risk <- function(assets_sf,
                                firms_gpkg         = processed_dir("nasa_firms_wildfire.gpkg"),
                                firms_layer        = "fire_detections",
                                frequency_radius_m = 50000,
                                proximity_weight   = 0.4,
                                frequency_weight   = 0.6) {

  stopifnot(inherits(assets_sf, "sf"))
  stopifnot(abs(proximity_weight + frequency_weight - 1) < 1e-9)

  if (is.null(firms_gpkg) || !file.exists(firms_gpkg)) {
    log_msg("WARN", paste(
      "NASA FIRMS GeoPackage not found:", firms_gpkg,
      "\nRun ingest_nasa_firms() first. Defaulting all wildfire scores to 0."
    ))
    assets_sf$nearest_fire_km           <- NA_real_
    assets_sf$fire_count_radius         <- 0L
    assets_sf$wildfire_proximity_score  <- 0
    assets_sf$wildfire_frequency_score  <- 0
    assets_sf$wildfire_score            <- 0
    return(assets_sf)
  }

  log_msg("INFO", paste("Loading NASA FIRMS fire detections from:", firms_gpkg))
  fires <- sf::st_read(firms_gpkg, layer = firms_layer, quiet = TRUE)

  log_msg("INFO", sprintf("Loaded %d fire detection points.", nrow(fires)))

  # ── CRS alignment (metric — US Albers Equal Area) ────────────────────────────
  albers_crs    <- 5070
  assets_albers <- sf::st_transform(assets_sf, albers_crs)
  fires_albers  <- sf::st_transform(fires, albers_crs)

  n_assets <- nrow(assets_albers)

  # ── Component 1: Nearest fire distance ───────────────────────────────────────
  log_msg("INFO", sprintf("Computing nearest fire distance for %d assets...", n_assets))

  # st_nearest_feature returns index of nearest fire for each asset
  nearest_idx <- sf::st_nearest_feature(assets_albers, fires_albers)
  nearest_pts <- fires_albers[nearest_idx, ]

  dist_m  <- as.numeric(sf::st_distance(assets_albers, nearest_pts, by_element = TRUE))
  dist_km <- dist_m / 1000

  proximity_scores <- proximity_score_from_dist(dist_km)

  # ── Component 2: Fire frequency within radius ─────────────────────────────────
  log_msg("INFO", sprintf(
    "Counting fire detections within %.0f km radius for each asset...",
    frequency_radius_m / 1000
  ))

  asset_buffers <- sf::st_buffer(assets_albers, dist = frequency_radius_m)

  # Count fires intersecting each buffer
  fire_counts <- lengths(sf::st_intersects(asset_buffers, fires_albers))

  # Normalize: 0–100 using 95th percentile as ceiling
  p95 <- quantile(fire_counts, 0.95, na.rm = TRUE)
  if (p95 == 0) {
    frequency_scores <- rep(0, n_assets)
  } else {
    frequency_scores <- pmin(fire_counts / p95, 1) * 100
  }

  # ── Composite wildfire score ──────────────────────────────────────────────────
  wildfire_scores <- proximity_weight * proximity_scores +
                     frequency_weight * frequency_scores

  # ── Attach results to assets_sf ──────────────────────────────────────────────
  result <- assets_sf
  result$nearest_fire_km          <- round(dist_km, 2)
  result$fire_count_radius        <- as.integer(fire_counts)
  result$wildfire_proximity_score <- round(proximity_scores, 1)
  result$wildfire_frequency_score <- round(frequency_scores, 1)
  result$wildfire_score           <- round(wildfire_scores, 1)

  log_msg("INFO", sprintf(
    "Wildfire scoring complete. Score range: %.0f – %.0f (mean: %.1f)",
    min(result$wildfire_score), max(result$wildfire_score),
    mean(result$wildfire_score)
  ))

  result
}
