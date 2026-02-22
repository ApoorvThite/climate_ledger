# R/score_flood_risk.R
# Scores flood risk for portfolio assets by overlaying with FEMA NFHL flood zones.
#
# Scoring logic:
#   Each FEMA flood zone type is assigned a base risk score (0–100).
#   Zone hierarchy (highest to lowest risk):
#     VE / V   — Coastal high-hazard (wave action)          → 100
#     AE / AO / AH / A1-A30 — 100-yr floodplain (detailed) → 85
#     A        — 100-yr floodplain (approximate)            → 70
#     AR       — Area with reduced flood risk (levee)       → 55
#     AE (0.2%)/ X500 — 500-yr floodplain                  → 35
#     X / B    — Minimal flood hazard                       → 10
#     D        — Undetermined                               → 20
#     (no overlap / outside NFHL coverage)                  → 0
#
# If an asset falls in multiple zones (e.g. near a boundary), the maximum
# score across overlapping zones is used.

suppressPackageStartupMessages({
  library(here)
  library(sf)
  library(dplyr)
  library(purrr)
})

source(here("R", "utils.R"))

# ── Zone score lookup ──────────────────────────────────────────────────────────

FEMA_ZONE_SCORES <- c(
  "VE"   = 100, "V"    = 100,
  "AE"   = 85,  "AO"   = 85,  "AH"   = 85,
  "A"    = 70,
  "AR"   = 55,
  "A99"  = 40,
  "X500" = 35,  "B"    = 35,
  "X"    = 10,  "C"    = 10,
  "D"    = 20
)

# Regex patterns for zone families (applied in order if exact match fails)
FEMA_ZONE_PATTERNS <- list(
  list(pattern = "^V",   score = 100),
  list(pattern = "^AE",  score = 85),
  list(pattern = "^AO",  score = 85),
  list(pattern = "^AH",  score = 85),
  list(pattern = "^A[0-9]", score = 85),  # A1–A30
  list(pattern = "^A",   score = 70),
  list(pattern = "^AR",  score = 55),
  list(pattern = "^X",   score = 10),
  list(pattern = "^B",   score = 35),
  list(pattern = "^C",   score = 10),
  list(pattern = "^D",   score = 20)
)

# ── Helper: resolve zone code to score ────────────────────────────────────────

#' Map a FEMA flood zone code to a 0–100 risk score
#' @param zone_code  Character string, e.g. "AE", "VE", "X"
#' @return Numeric score 0–100
zone_to_score <- function(zone_code) {
  if (is.na(zone_code) || nchar(trimws(zone_code)) == 0) return(0)
  zone_upper <- toupper(trimws(zone_code))

  # Exact match first
  if (zone_upper %in% names(FEMA_ZONE_SCORES)) {
    return(FEMA_ZONE_SCORES[[zone_upper]])
  }

  # Pattern match
  for (p in FEMA_ZONE_PATTERNS) {
    if (grepl(p$pattern, zone_upper)) return(p$score)
  }

  0  # Unknown zone → no score
}

# ── Main scoring function ──────────────────────────────────────────────────────

#' Score flood risk for a set of asset locations
#'
#' @param assets_sf   An sf POINT object (WGS84) with portfolio assets.
#'                    Must have columns: company, ticker, lat, lon.
#' @param flood_gpkg  Path to the FEMA flood zone GeoPackage.
#'                    If NULL or file doesn't exist, all scores default to 0
#'                    with a warning.
#' @param flood_layer Layer name inside the GeoPackage (default: "flood_hazard_zones")
#' @param buffer_m    Buffer radius in metres around each asset point for zone
#'                    intersection (default 500 m — accounts for HQ footprint).
#' @return The input sf object with added columns:
#'   flood_zone (character), flood_score (numeric 0–100)
score_flood_risk <- function(assets_sf,
                             flood_gpkg  = processed_dir("fema_flood.gpkg"),
                             flood_layer = "flood_hazard_zones",
                             buffer_m    = 500) {

  # ── Validate inputs ──────────────────────────────────────────────────────────
  stopifnot(inherits(assets_sf, "sf"))

  if (is.null(flood_gpkg) || !file.exists(flood_gpkg)) {
    log_msg("WARN", paste(
      "FEMA flood GeoPackage not found:", flood_gpkg,
      "\nRun ingest_fema_flood() first. Defaulting all flood scores to 0."
    ))
    assets_sf$flood_zone  <- NA_character_
    assets_sf$flood_score <- 0
    return(assets_sf)
  }

  log_msg("INFO", paste("Loading FEMA flood zones from:", flood_gpkg))
  flood_zones <- sf::st_read(flood_gpkg, layer = flood_layer, quiet = TRUE)

  # ── CRS alignment ────────────────────────────────────────────────────────────
  # Reproject to a metric CRS for buffering (US Albers Equal Area)
  albers_crs <- 5070

  assets_albers <- sf::st_transform(assets_sf, albers_crs)
  flood_albers  <- sf::st_transform(flood_zones, albers_crs)

  # ── Identify zone column ─────────────────────────────────────────────────────
  # NFHL uses "fld_zone" or "zone" depending on query method
  zone_col <- intersect(c("fld_zone", "zone", "flood_zone", "floodzone"),
                        tolower(names(flood_albers)))
  if (length(zone_col) == 0) {
    log_msg("WARN", paste(
      "Could not identify flood zone column in GeoPackage.",
      "Available columns:", paste(names(flood_albers), collapse = ", "),
      "\nDefaulting all flood scores to 0."
    ))
    assets_sf$flood_zone  <- NA_character_
    assets_sf$flood_score <- 0
    return(assets_sf)
  }
  zone_col <- zone_col[1]
  log_msg("INFO", sprintf("Using zone column: '%s'", zone_col))

  # ── Buffer assets and intersect with flood zones ─────────────────────────────
  log_msg("INFO", sprintf("Buffering %d assets by %dm and intersecting flood zones...",
                          nrow(assets_albers), buffer_m))

  asset_buffers <- sf::st_buffer(assets_albers, dist = buffer_m)

  # Spatial join: each buffer may match multiple flood zone polygons
  joined <- sf::st_join(asset_buffers, flood_albers[, zone_col],
                        join = sf::st_intersects, left = TRUE)

  # ── Aggregate: take the maximum score per asset ──────────────────────────────
  joined_df <- sf::st_drop_geometry(joined)
  names(joined_df)[names(joined_df) == zone_col] <- "fema_zone_raw"

  # Preserve original row identity via row index
  joined_df$.row_id <- as.integer(rownames(joined_df))

  # Score each matched zone
  joined_df$zone_score <- purrr::map_dbl(joined_df$fema_zone_raw, zone_to_score)

  # For each asset (identified by ticker + company), keep max score zone
  best_zones <- joined_df |>
    dplyr::group_by(ticker, company) |>
    dplyr::slice_max(zone_score, n = 1, with_ties = FALSE) |>
    dplyr::ungroup() |>
    dplyr::select(ticker, company, flood_zone = fema_zone_raw, flood_score = zone_score)

  # ── Merge scores back onto original assets_sf ────────────────────────────────
  result <- assets_sf |>
    dplyr::left_join(best_zones, by = c("ticker", "company")) |>
    dplyr::mutate(
      flood_zone  = dplyr::coalesce(flood_zone, "Outside NFHL"),
      flood_score = dplyr::coalesce(flood_score, 0)
    )

  log_msg("INFO", sprintf(
    "Flood scoring complete. Score range: %.0f – %.0f (mean: %.1f)",
    min(result$flood_score), max(result$flood_score), mean(result$flood_score)
  ))

  result
}
