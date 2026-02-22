# R/ingest_noaa_climate.R
# Ingests NOAA heat index and temperature anomaly datasets.
#
# Two data products are pulled:
#
# 1. NOAA Global Surface Temperature (NOAAGlobalTemp) anomalies
#    Source: https://www.ncei.noaa.gov/products/land-based-station/noaa-global-temp
#    Format: NetCDF / CSV grid data, monthly global temperature anomalies
#
# 2. NOAA Climate Data Online (CDO) API — daily heat index / temperature
#    Source: https://www.ncdc.noaa.gov/cdo-web/webservices/v2
#    Requires a free CDO token. Request at:
#      https://www.ncdc.noaa.gov/cdo-web/token
#    Store as CDO_TOKEN in your .env file.
#
# Both datasets are saved as CSVs in data/processed/ and the station
# observations are also written to a GeoPackage for spatial analysis.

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

# NOAAGlobalTemp v5 monthly anomaly CSV (land + ocean combined, global grid)
NOAA_GLOBAL_TEMP_URL <- paste0(
  "https://www.ncei.noaa.gov/data/noaa-global-surface-temperature/v5.1/access/",
  "timeseries/aravg.mon.land_ocean.90S.90N.v5.1.0.202412.asc"
)

CDO_BASE_URL    <- "https://www.ncdc.noaa.gov/cdo-web/api/v2"
OUTPUT_ANOMALY  <- processed_dir("noaa_global_temp_anomaly.csv")
OUTPUT_GPKG     <- processed_dir("noaa_climate_stations.gpkg")
OUTPUT_LAYER    <- "heat_observations"
OUTPUT_STATIONS <- processed_dir("noaa_station_observations.csv")

# ── 1. Global Temperature Anomaly ─────────────────────────────────────────────

#' Download and parse the NOAAGlobalTemp monthly anomaly time series
#'
#' @param overwrite Re-download even if output CSV already exists
#' @return A tibble with columns: year, month, anomaly_c, anomaly_5yr_smooth
ingest_global_temp_anomaly <- function(overwrite = FALSE) {

  raw_path <- raw_dir("noaa_global_temp_anomaly.asc")

  download_if_missing(NOAA_GLOBAL_TEMP_URL, raw_path, overwrite = overwrite)

  log_msg("INFO", "Parsing NOAAGlobalTemp anomaly file...")

  lines <- readLines(raw_path)

  # File format: year  month  anomaly  [additional smoothed columns]
  # Lines starting with non-numeric characters are headers/comments
  data_lines <- lines[grepl("^\\s*\\d{4}", lines)]

  anomaly_df <- readr::read_table(
    I(data_lines),
    col_names = c("year", "month", "anomaly_c", "anomaly_5yr_smooth",
                  "anomaly_10yr_smooth", "anomaly_20yr_smooth"),
    col_types = "iidddd",
    show_col_types = FALSE
  ) |>
    dplyr::mutate(
      date = lubridate::make_date(year, month, 1L)
    ) |>
    dplyr::select(date, year, month, anomaly_c, anomaly_5yr_smooth,
                  anomaly_10yr_smooth, anomaly_20yr_smooth) |>
    janitor::clean_names()

  ensure_dir(processed_dir())
  readr::write_csv(anomaly_df, OUTPUT_ANOMALY)
  log_msg("INFO", sprintf("Saved %d monthly anomaly records to %s",
                          nrow(anomaly_df), OUTPUT_ANOMALY))

  invisible(anomaly_df)
}

# ── 2. CDO Station Observations (Heat Index / TMAX) ───────────────────────────

#' Fetch one page of CDO API results
#' @param endpoint  CDO API endpoint path (e.g. "data", "stations")
#' @param token     CDO API token string
#' @param params    Named list of query parameters
#' @return Parsed list from JSON response, or NULL on failure
cdo_get <- function(endpoint, token, params = list()) {
  resp <- request(paste0(CDO_BASE_URL, "/", endpoint)) |>
    req_headers("token" = token) |>
    req_url_query(!!!params) |>
    req_retry(max_tries = 3) |>
    req_error(is_error = \(r) FALSE) |>
    req_perform()

  if (resp_status(resp) != 200) {
    log_msg("WARN", sprintf("CDO API error %d on /%s", resp_status(resp), endpoint))
    return(NULL)
  }

  resp_body_json(resp, simplifyVector = TRUE)
}

#' Paginate through all CDO results for a given endpoint + params
#' @return Combined tibble of all result rows
cdo_paginate <- function(endpoint, token, params = list(), limit = 1000) {
  params$limit  <- limit
  params$offset <- 1L

  all_results <- list()
  page        <- 1L

  repeat {
    log_msg("INFO", sprintf("  CDO /%s page %d (offset %d)...",
                            endpoint, page, params$offset))
    body <- cdo_get(endpoint, token, params)

    if (is.null(body) || is.null(body$results) || length(body$results) == 0) break

    all_results[[page]] <- as_tibble(body$results)

    total_count <- body$metadata$resultset$count %||% 0
    fetched     <- params$offset + nrow(body$results) - 1L

    if (fetched >= total_count || nrow(body$results) < limit) break

    params$offset <- params$offset + limit
    page          <- page + 1L
  }

  dplyr::bind_rows(all_results)
}

# Null-coalescing operator (base R >= 4.4 has it, polyfill for older versions)
`%||%` <- function(x, y) if (!is.null(x) && length(x) > 0) x else y

#' Ingest NOAA CDO daily TMAX and heat-index-related data for US stations
#'
#' @param cdo_token  CDO API token (reads CDO_TOKEN env var if NULL)
#' @param date_from  Start date "YYYY-MM-DD"
#' @param date_to    End date "YYYY-MM-DD"
#' @param dataset_id CDO dataset (default: GHCND — Global Historical Climatology)
#' @param datatypes  Character vector of CDO data type IDs to fetch
#' @param bbox       c(south, north, west, east) for station filtering
#' @param overwrite  Re-download even if output files already exist
#' @return Invisibly returns path to output GeoPackage
ingest_noaa_cdo <- function(cdo_token   = NULL,
                             date_from   = format(Sys.Date() - 365),
                             date_to     = format(Sys.Date() - 1),
                             dataset_id  = "GHCND",
                             datatypes   = c("TMAX", "TMIN", "TAVG"),
                             bbox        = c(24, 50, -125, -66),
                             overwrite   = FALSE) {

  if (file.exists(OUTPUT_GPKG) && !overwrite) {
    log_msg("INFO", paste("NOAA CDO GeoPackage already exists:", OUTPUT_GPKG))
    return(invisible(OUTPUT_GPKG))
  }

  if (is.null(cdo_token)) {
    cdo_token <- Sys.getenv("CDO_TOKEN")
    if (nchar(cdo_token) == 0) {
      stop("NOAA CDO token not found. Set CDO_TOKEN in your .env file.\n",
           "Request a token at: https://www.ncdc.noaa.gov/cdo-web/token")
    }
  }

  log_msg("INFO", sprintf("Fetching NOAA CDO stations (%s, %s to %s)...",
                          dataset_id, date_from, date_to))

  # Fetch stations within bounding box
  station_params <- list(
    datasetid  = dataset_id,
    datatypeid = paste(datatypes, collapse = ","),
    startdate  = date_from,
    enddate    = date_to,
    extent     = paste(bbox, collapse = ",")
  )

  stations <- cdo_paginate("stations", cdo_token, station_params)

  if (nrow(stations) == 0) {
    log_msg("WARN", "No CDO stations found for the given parameters.")
    return(invisible(NULL))
  }

  log_msg("INFO", sprintf("Found %d stations. Fetching observations...", nrow(stations)))

  # Fetch observations — split into monthly chunks to stay within API limits
  month_starts <- seq(as.Date(date_from), as.Date(date_to), by = "month")
  month_ends   <- pmin(
    lubridate::ceiling_date(month_starts, "month") - 1,
    as.Date(date_to)
  )

  obs_list <- vector("list", length(month_starts))

  for (i in seq_along(month_starts)) {
    log_msg("INFO", sprintf("  Observations: %s to %s",
                            month_starts[i], month_ends[i]))
    obs_params <- list(
      datasetid  = dataset_id,
      datatypeid = paste(datatypes, collapse = ","),
      startdate  = format(month_starts[i]),
      enddate    = format(month_ends[i]),
      extent     = paste(bbox, collapse = ","),
      units      = "metric"
    )
    obs_list[[i]] <- cdo_paginate("data", cdo_token, obs_params)
  }

  observations <- dplyr::bind_rows(obs_list) |> janitor::clean_names()

  log_msg("INFO", sprintf("Total observations: %d", nrow(observations)))

  # Save flat CSV
  readr::write_csv(observations, OUTPUT_STATIONS)

  # Join station coordinates and write spatial GeoPackage
  stations_clean <- stations |>
    janitor::clean_names() |>
    dplyr::rename(station_id = id, station_name = name)

  obs_spatial <- observations |>
    dplyr::left_join(
      dplyr::select(stations_clean, station_id, latitude, longitude),
      by = c("station" = "station_id")
    ) |>
    dplyr::filter(!is.na(latitude), !is.na(longitude)) |>
    sf::st_as_sf(coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)

  write_gpkg(obs_spatial, OUTPUT_GPKG, OUTPUT_LAYER)

  log_msg("INFO", "NOAA CDO ingestion complete.")
  invisible(OUTPUT_GPKG)
}

# ── Main entry point ───────────────────────────────────────────────────────────

#' Run both NOAA ingestion pipelines
#'
#' @param overwrite  Re-download all data
ingest_noaa_climate <- function(overwrite = FALSE) {
  ingest_global_temp_anomaly(overwrite = overwrite)
  ingest_noaa_cdo(overwrite = overwrite)
  invisible(TRUE)
}

# ── Run when executed directly ─────────────────────────────────────────────────

if (sys.nframe() == 0) {
  readRenviron(here(".env"))
  ingest_noaa_climate(overwrite = FALSE)
}
