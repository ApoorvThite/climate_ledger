# R/ingest_fema_flood.R
# Ingests FEMA National Flood Hazard Layer (NFHL) data.
#
# Source: FEMA Flood Map Service Center ArcGIS REST API
# Docs:   https://hazards.fema.gov/femaportal/wps/portal/FHAPUBWPS/
# API:    https://hazards.fema.gov/gis/nfhl/rest/services/public/NFHL/MapServer
#
# The NFHL is served as an ArcGIS Feature Service. This script queries the
# Flood Hazard Zones layer (layer 28) via the REST API and saves results as
# a GeoPackage. For large areas, a state FIPS code can be supplied to filter.

suppressPackageStartupMessages({
  library(here)
  library(httr2)
  library(sf)
  library(dplyr)
  library(janitor)
  library(readr)
})

source(here("R", "utils.R"))

# ── Constants ──────────────────────────────────────────────────────────────────

NFHL_BASE_URL  <- "https://hazards.fema.gov/gis/nfhl/rest/services/public/NFHL/MapServer"
FLOOD_ZONE_LYR <- 28   # Flood Hazard Zones layer index
OUTPUT_GPKG    <- processed_dir("fema_flood.gpkg")
OUTPUT_LAYER   <- "flood_hazard_zones"

# Maximum features per page (ArcGIS REST default max is 1000)
PAGE_SIZE <- 1000

# ── Helper: query one page of features ────────────────────────────────────────

#' Query a single page of features from the NFHL ArcGIS REST endpoint
#' @param where     SQL WHERE clause string
#' @param offset    Record offset for pagination
#' @param out_sr    Output spatial reference EPSG code (default 4326 = WGS84)
query_nfhl_page <- function(where = "1=1", offset = 0, out_sr = 4326) {
  url <- sprintf("%s/%d/query", NFHL_BASE_URL, FLOOD_ZONE_LYR)

  resp <- request(url) |>
    req_url_query(
      where          = where,
      outFields      = "*",
      returnGeometry = "true",
      f              = "geojson",
      resultOffset   = offset,
      resultRecordCount = PAGE_SIZE,
      outSR          = out_sr
    ) |>
    req_retry(max_tries = 3) |>
    req_perform()

  if (resp_status(resp) != 200) {
    log_msg("ERROR", paste("NFHL API returned status:", resp_status(resp)))
    return(NULL)
  }

  body <- resp_body_string(resp)

  tryCatch(
    sf::st_read(body, quiet = TRUE),
    error = function(e) {
      log_msg("ERROR", paste("Failed to parse GeoJSON page at offset", offset, ":", e$message))
      NULL
    }
  )
}

# ── Main ingestion function ────────────────────────────────────────────────────

#' Ingest FEMA NFHL Flood Hazard Zones for a given state or nationwide
#'
#' @param state_fips  Two-digit state FIPS code string (e.g. "06" for CA).
#'                    Pass NULL to attempt a nationwide pull (very large).
#' @param overwrite   Re-download even if output GeoPackage already exists.
#' @return Invisibly returns the path to the output GeoPackage.
ingest_fema_flood <- function(state_fips = NULL, overwrite = FALSE) {

  if (file.exists(OUTPUT_GPKG) && !overwrite) {
    log_msg("INFO", paste("FEMA flood GeoPackage already exists:", OUTPUT_GPKG))
    return(invisible(OUTPUT_GPKG))
  }

  where_clause <- if (!is.null(state_fips)) {
    sprintf("STATE_CD = '%s'", state_fips)
  } else {
    "1=1"
  }

  log_msg("INFO", paste("Starting FEMA NFHL flood zone ingestion. WHERE:", where_clause))

  all_pages <- list()
  offset    <- 0
  page_num  <- 1

  repeat {
    log_msg("INFO", sprintf("  Fetching page %d (offset %d)...", page_num, offset))
    page <- query_nfhl_page(where = where_clause, offset = offset)

    if (is.null(page) || nrow(page) == 0) break

    all_pages[[page_num]] <- page
    offset   <- offset + nrow(page)
    page_num <- page_num + 1

    # If fewer rows than PAGE_SIZE were returned, we've reached the last page
    if (nrow(page) < PAGE_SIZE) break
  }

  if (length(all_pages) == 0) {
    log_msg("WARN", "No flood zone features retrieved. Check state FIPS or API availability.")
    return(invisible(NULL))
  }

  combined <- dplyr::bind_rows(all_pages) |>
    janitor::clean_names()

  log_msg("INFO", sprintf("Retrieved %d flood zone features.", nrow(combined)))

  write_gpkg(combined, OUTPUT_GPKG, OUTPUT_LAYER)

  log_msg("INFO", "FEMA flood ingestion complete.")
  invisible(OUTPUT_GPKG)
}

# ── Run when executed directly ─────────────────────────────────────────────────

if (sys.nframe() == 0) {
  # Default: pull California (FIPS 06) as a manageable starting dataset.
  # Change state_fips to NULL for a full national pull (may take many minutes).
  ingest_fema_flood(state_fips = "06", overwrite = FALSE)
}
