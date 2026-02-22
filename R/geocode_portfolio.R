# R/geocode_portfolio.R
# Loads the portfolio CSV and geocodes any rows that lack lat/lon coordinates.
#
# Input CSV columns (see data/portfolio_sample.csv):
#   company  — company name string
#   ticker   — stock ticker symbol
#   address  — street address string (used when lat/lon are missing)
#   lat      — decimal latitude  (optional, skips geocoding if present)
#   lon      — decimal longitude (optional, skips geocoding if present)
#
# Uses tidygeocoder with the "arcgis" geocoder (no API key required).
# Falls back to "osm" (Nominatim) if arcgis returns no result.
#
# Output: an sf POINT object in WGS84 (EPSG:4326) saved to
#   data/processed/portfolio_geocoded.gpkg

suppressPackageStartupMessages({
  library(here)
  library(readr)
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(janitor)
  library(tidygeocoder)
  library(sf)
})

source(here("R", "utils.R"))

OUTPUT_GPKG  <- processed_dir("portfolio_geocoded.gpkg")
OUTPUT_LAYER <- "portfolio_assets"

# ── Geocoding helpers ──────────────────────────────────────────────────────────

#' Geocode a single address string, trying arcgis then osm as fallback
#' @param address  Full address string
#' @return Named numeric vector c(lat = ..., lon = ...) or c(NA, NA) on failure
geocode_single <- function(address) {
  result <- tryCatch({
    tibble(addr = address) |>
      tidygeocoder::geocode(
        address = addr,
        method  = "arcgis",
        quiet   = TRUE
      )
  }, error = function(e) {
    log_msg("WARN", paste("arcgis geocoder error for:", address, "|", e$message))
    NULL
  })

  if (!is.null(result) && !is.na(result$lat)) {
    lon_val <- if ("long" %in% names(result)) result$long else if ("lon" %in% names(result)) result$lon else NA_real_
    if (!is.na(lon_val)) {
      return(c(lat = result$lat, lon = lon_val))
    }
  }

  # Fallback: OSM / Nominatim
  log_msg("INFO", paste("  arcgis miss, trying osm for:", address))
  result_osm <- tryCatch({
    tibble(addr = address) |>
      tidygeocoder::geocode(
        address = addr,
        method  = "osm",
        quiet   = TRUE
      )
  }, error = function(e) {
    log_msg("WARN", paste("osm geocoder error for:", address, "|", e$message))
    NULL
  })

  if (!is.null(result_osm) && !is.na(result_osm$lat)) {
    lon_val <- if ("long" %in% names(result_osm)) result_osm$long else if ("lon" %in% names(result_osm)) result_osm$lon else NA_real_
    if (!is.na(lon_val)) {
      return(c(lat = result_osm$lat, lon = lon_val))
    }
  }

  log_msg("WARN", paste("  Geocoding failed for:", address))
  c(lat = NA_real_, lon = NA_real_)
}

# ── Main function ──────────────────────────────────────────────────────────────

#' Load and geocode the portfolio CSV
#'
#' @param portfolio_csv  Path to input CSV (default: data/portfolio_sample.csv)
#' @param overwrite      Re-geocode even if output GeoPackage already exists
#' @return An sf POINT data frame in WGS84
load_and_geocode_portfolio <- function(
    portfolio_csv = here("data", "portfolio_sample.csv"),
    overwrite     = FALSE) {

  if (file.exists(OUTPUT_GPKG) && !overwrite) {
    log_msg("INFO", paste("Geocoded portfolio GeoPackage already exists:", OUTPUT_GPKG))
    return(invisible(sf::st_read(OUTPUT_GPKG, layer = OUTPUT_LAYER, quiet = TRUE)))
  }

  log_msg("INFO", paste("Loading portfolio from:", portfolio_csv))

  portfolio <- readr::read_csv(portfolio_csv, show_col_types = FALSE) |>
    janitor::clean_names()

  required_cols <- c("company", "ticker")
  missing <- setdiff(required_cols, names(portfolio))
  if (length(missing) > 0) {
    stop("Portfolio CSV missing required columns: ", paste(missing, collapse = ", "))
  }

  # Ensure lat/lon columns exist even if absent from CSV
  if (!"lat" %in% names(portfolio)) portfolio$lat <- NA_real_
  if (!"lon" %in% names(portfolio)) portfolio$lon <- NA_real_
  if (!"address" %in% names(portfolio)) portfolio$address <- NA_character_

  # Identify rows needing geocoding
  needs_geocoding <- is.na(portfolio$lat) | is.na(portfolio$lon)
  n_to_geocode    <- sum(needs_geocoding)

  if (n_to_geocode > 0) {
    log_msg("INFO", sprintf("Geocoding %d asset location(s)...", n_to_geocode))

    rows_to_geocode <- which(needs_geocoding)

    coords <- purrr::map(rows_to_geocode, function(i) {
      addr <- portfolio$address[i]
      if (is.na(addr) || nchar(trimws(addr)) == 0) {
        log_msg("WARN", sprintf("  Row %d (%s): no address provided, skipping.",
                                i, portfolio$company[i]))
        return(c(lat = NA_real_, lon = NA_real_))
      }
      log_msg("INFO", sprintf("  [%d/%d] %s: %s",
                              which(rows_to_geocode == i), n_to_geocode,
                              portfolio$company[i], addr))
      result <- geocode_single(addr)
      Sys.sleep(0.3)  # polite delay
      result
    })

    portfolio$lat[rows_to_geocode] <- purrr::map_dbl(coords, "lat")
    portfolio$lon[rows_to_geocode] <- purrr::map_dbl(coords, "lon")
  } else {
    log_msg("INFO", "All portfolio rows already have coordinates, skipping geocoding.")
  }

  # Drop rows where geocoding failed
  n_failed <- sum(is.na(portfolio$lat) | is.na(portfolio$lon))
  if (n_failed > 0) {
    log_msg("WARN", sprintf("%d row(s) could not be geocoded and will be excluded.", n_failed))
    portfolio <- dplyr::filter(portfolio, !is.na(lat), !is.na(lon))
  }

  log_msg("INFO", sprintf("%d portfolio assets ready for risk scoring.", nrow(portfolio)))

  # Convert to sf
  portfolio_sf <- sf::st_as_sf(
    portfolio,
    coords = c("lon", "lat"),
    crs    = 4326,
    remove = FALSE
  )

  write_gpkg(portfolio_sf, OUTPUT_GPKG, OUTPUT_LAYER)

  invisible(portfolio_sf)
}
