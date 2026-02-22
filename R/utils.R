# R/utils.R
# Shared utility functions for the Climate Risk Portfolio Analyzer

library(here)
library(fs)

# ── Directory helpers ──────────────────────────────────────────────────────────

#' Ensure a directory exists, creating it recursively if needed
ensure_dir <- function(path) {
  if (!dir_exists(path)) {
    dir_create(path, recurse = TRUE)
    message("Created directory: ", path)
  }
  invisible(path)
}

raw_dir       <- function(...) here("data", "raw", ...)
processed_dir <- function(...) here("data", "processed", ...)

# ── Logging ────────────────────────────────────────────────────────────────────

log_msg <- function(level = c("INFO", "WARN", "ERROR"), msg) {
  level <- match.arg(level)
  ts    <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  cat(sprintf("[%s] [%s] %s\n", ts, level, msg))
}

# ── HTTP helpers ───────────────────────────────────────────────────────────────

#' Perform a GET request with retry logic using httr2
#' @param url  Full URL string
#' @param ...  Additional httr2 request modifiers passed to req_perform
#' @param max_tries  Number of retry attempts (default 3)
#' @return httr2 response object
safe_get <- function(url, ..., max_tries = 3) {
  library(httr2)
  request(url) |>
    req_retry(max_tries = max_tries) |>
    req_error(is_error = \(resp) FALSE) |>
    req_perform(...)
}

# ── File helpers ───────────────────────────────────────────────────────────────

#' Download a file only if it doesn't already exist locally
#' @param url        Remote URL
#' @param dest_path  Local destination path
#' @param overwrite  Force re-download even if file exists
download_if_missing <- function(url, dest_path, overwrite = FALSE) {
  if (file_exists(dest_path) && !overwrite) {
    log_msg("INFO", paste("File already exists, skipping download:", dest_path))
    return(invisible(dest_path))
  }
  ensure_dir(path_dir(dest_path))
  log_msg("INFO", paste("Downloading:", url))
  download.file(url, destfile = dest_path, mode = "wb", quiet = FALSE)
  log_msg("INFO", paste("Saved to:", dest_path))
  invisible(dest_path)
}

#' Write an sf object to a GeoPackage layer
#' @param sf_obj    An sf data frame
#' @param gpkg_path Path to the .gpkg file
#' @param layer     Layer name inside the GeoPackage
write_gpkg <- function(sf_obj, gpkg_path, layer) {
  library(sf)
  ensure_dir(path_dir(gpkg_path))
  sf::st_write(sf_obj, dsn = gpkg_path, layer = layer,
               driver = "GPKG", append = FALSE, quiet = TRUE)
  log_msg("INFO", sprintf("Written layer '%s' to %s", layer, gpkg_path))
  invisible(gpkg_path)
}
