# R/ingest_nasa_firms.R
# Ingests NASA FIRMS (Fire Information for Resource Management System) wildfire data.
#
# Source: NASA FIRMS Archive Download API
# Docs:   https://firms.modaps.eosdis.nasa.gov/api/
# Data:   MODIS Collection 6.1 and VIIRS S-NPP 375m active fire detections
#
# Requires a free NASA FIRMS MAP_KEY. Register at:
#   https://firms.modaps.eosdis.nasa.gov/api/map_key/
#
# The MAP_KEY should be stored in a .env file at the project root:
#   FIRMS_MAP_KEY=your_key_here
# Load it with `readRenviron(here(".env"))` before running.

suppressPackageStartupMessages({
  library(here)
  library(httr2)
  library(readr)
  library(dplyr)
  library(janitor)
  library(sf)
  library(lubridate)
})

source(here("R", "utils.R"))

# ── Constants ──────────────────────────────────────────────────────────────────

FIRMS_BASE_URL <- "https://firms.modaps.eosdis.nasa.gov/api/area/csv"

# Supported sources: MODIS_NRT, MODIS_SP, VIIRS_SNPP_NRT, VIIRS_SNPP_SP,
#                    VIIRS_NOAA20_NRT, VIIRS_NOAA20_SP
DEFAULT_SOURCE  <- "VIIRS_SNPP_SP"   # VIIRS S-NPP standard processing (historical)
OUTPUT_GPKG     <- processed_dir("nasa_firms_wildfire.gpkg")
OUTPUT_LAYER    <- "fire_detections"

# ── Helper: fetch one date-range chunk ────────────────────────────────────────

#' Download FIRMS CSV for a bounding box and date range
#'
#' @param map_key   NASA FIRMS API key
#' @param bbox      Numeric vector c(xmin, ymin, xmax, ymax) in WGS84 degrees
#' @param date_from Start date as "YYYY-MM-DD" string
#' @param date_to   End date as "YYYY-MM-DD" string (max 10 days per request)
#' @param source    FIRMS data source identifier string
#' @return A tibble of fire detections, or NULL on failure
fetch_firms_chunk <- function(map_key, bbox, date_from, date_to,
                              source = DEFAULT_SOURCE) {
  bbox_str <- paste(bbox, collapse = ",")
  url <- sprintf("%s/%s/%s/%s/%s/%s",
                 FIRMS_BASE_URL, map_key, source, bbox_str,
                 date_from, date_to)

  resp <- request(url) |>
    req_retry(max_tries = 3) |>
    req_error(is_error = \(r) FALSE) |>
    req_perform()

  if (resp_status(resp) != 200) {
    log_msg("WARN", sprintf("FIRMS API error %d for %s to %s",
                            resp_status(resp), date_from, date_to))
    return(NULL)
  }

  body <- resp_body_string(resp)

  # API returns "Not available" or similar text when no data exists
  if (!grepl("^latitude", body, ignore.case = TRUE)) {
    log_msg("INFO", sprintf("  No fire data for %s to %s", date_from, date_to))
    return(NULL)
  }

  tryCatch(
    readr::read_csv(I(body), show_col_types = FALSE) |> janitor::clean_names(),
    error = function(e) {
      log_msg("ERROR", paste("CSV parse error:", e$message))
      NULL
    }
  )
}

# ── Helper: split date range into <=10-day chunks ─────────────────────────────

#' Split a date range into chunks of at most `chunk_days` days
#' @return A list of named lists with `from` and `to` date strings
split_date_range <- function(date_from, date_to, chunk_days = 10) {
  starts <- seq(as.Date(date_from), as.Date(date_to), by = chunk_days)
  ends   <- pmin(starts + chunk_days - 1, as.Date(date_to))
  Map(function(s, e) list(from = format(s), to = format(e)), starts, ends)
}

# ── Main ingestion function ────────────────────────────────────────────────────

#' Ingest NASA FIRMS wildfire detections for a bounding box and date range
#'
#' @param map_key    NASA FIRMS API key (reads FIRMS_MAP_KEY env var if NULL)
#' @param bbox       c(xmin, ymin, xmax, ymax) in WGS84. Default: contiguous US.
#' @param date_from  Start date string "YYYY-MM-DD"
#' @param date_to    End date string "YYYY-MM-DD"
#' @param source     FIRMS data source (default: VIIRS_SNPP_SP)
#' @param overwrite  Re-download even if output GeoPackage already exists
#' @return Invisibly returns path to output GeoPackage
ingest_nasa_firms <- function(map_key   = NULL,
                              bbox      = c(-125, 24, -66, 50),
                              date_from = format(Sys.Date() - 365),
                              date_to   = format(Sys.Date() - 1),
                              source    = DEFAULT_SOURCE,
                              overwrite = FALSE) {

  if (file.exists(OUTPUT_GPKG) && !overwrite) {
    log_msg("INFO", paste("FIRMS GeoPackage already exists:", OUTPUT_GPKG))
    return(invisible(OUTPUT_GPKG))
  }

  # Resolve API key
  if (is.null(map_key)) {
    map_key <- Sys.getenv("FIRMS_MAP_KEY")
    if (nchar(map_key) == 0) {
      stop("NASA FIRMS MAP_KEY not found. Set FIRMS_MAP_KEY in your .env file.\n",
           "Register at: https://firms.modaps.eosdis.nasa.gov/api/map_key/")
    }
  }

  log_msg("INFO", sprintf("Starting NASA FIRMS ingestion: %s to %s | source: %s",
                          date_from, date_to, source))

  chunks  <- split_date_range(date_from, date_to, chunk_days = 10)
  results <- vector("list", length(chunks))

  for (i in seq_along(chunks)) {
    chunk <- chunks[[i]]
    log_msg("INFO", sprintf("  Chunk %d/%d: %s to %s",
                            i, length(chunks), chunk$from, chunk$to))
    results[[i]] <- fetch_firms_chunk(map_key, bbox, chunk$from, chunk$to, source)
  }

  combined <- dplyr::bind_rows(Filter(Negate(is.null), results))

  if (nrow(combined) == 0) {
    log_msg("WARN", "No fire detections retrieved for the specified parameters.")
    return(invisible(NULL))
  }

  log_msg("INFO", sprintf("Total fire detections retrieved: %d", nrow(combined)))

  # Convert to sf spatial object (WGS84)
  fires_sf <- sf::st_as_sf(combined,
                            coords = c("longitude", "latitude"),
                            crs    = 4326,
                            remove = FALSE)

  write_gpkg(fires_sf, OUTPUT_GPKG, OUTPUT_LAYER)

  log_msg("INFO", "NASA FIRMS wildfire ingestion complete.")
  invisible(OUTPUT_GPKG)
}

# ── Run when executed directly ─────────────────────────────────────────────────

if (sys.nframe() == 0) {
  readRenviron(here(".env"))
  ingest_nasa_firms(
    bbox      = c(-125, 24, -66, 50),   # Contiguous US
    date_from = format(Sys.Date() - 365),
    date_to   = format(Sys.Date() - 1),
    overwrite = FALSE
  )
}
