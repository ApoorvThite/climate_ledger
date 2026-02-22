# R/ingest_financial.R
# Ingests financial data for portfolio assets from Yahoo Finance and FRED.
#
# Two data sources:
#
# 1. Yahoo Finance — daily OHLCV price history for equity tickers
#    Accessed via the `quantmod` package (no API key required).
#    Tickers are configurable; defaults to a sample of climate-exposed sectors.
#
# 2. FRED (Federal Reserve Economic Data) — macro indicators
#    Source: https://fred.stlouisfed.org/
#    Requires a free FRED API key. Register at:
#      https://fred.stlouisfed.org/docs/api/api_key.html
#    Store as FRED_API_KEY in your .env file.
#
# Output: CSV files per ticker in data/processed/financial/
#         A combined wide-format panel CSV for portfolio analysis.

suppressPackageStartupMessages({
  library(here)
  library(httr2)
  library(readr)
  library(dplyr)
  library(tidyr)
  library(janitor)
  library(lubridate)
})

source(here("R", "utils.R"))

# ── Constants ──────────────────────────────────────────────────────────────────

YAHOO_BASE_URL <- "https://query1.finance.yahoo.com/v8/finance/chart"
FRED_BASE_URL  <- "https://api.stlouisfed.org/fred/series/observations"

OUTPUT_FIN_DIR <- processed_dir("financial")
OUTPUT_PANEL   <- processed_dir("financial", "portfolio_panel.csv")
OUTPUT_MACRO   <- processed_dir("financial", "fred_macro.csv")

# Default tickers: mix of fossil fuel, utilities, insurance, and clean energy
DEFAULT_TICKERS <- c(
  "XOM",   # ExxonMobil — oil & gas
  "CVX",   # Chevron — oil & gas
  "NEE",   # NextEra Energy — renewables/utilities
  "AEP",   # American Electric Power — utilities
  "ALL",   # Allstate — property & casualty insurance
  "CB",    # Chubb — global P&C insurance
  "ENPH",  # Enphase Energy — solar
  "RUN",   # Sunrun — residential solar
  "SPY"    # S&P 500 ETF — market benchmark
)

# FRED series: macro indicators relevant to climate risk
DEFAULT_FRED_SERIES <- c(
  "CPIAUCSL",   # CPI — inflation
  "FEDFUNDS",   # Federal funds rate
  "DCOILWTICO", # WTI crude oil price
  "HOUST",      # Housing starts (climate-exposed real estate proxy)
  "UNRATE"      # Unemployment rate
)

# ── 1. Yahoo Finance ───────────────────────────────────────────────────────────

#' Fetch daily OHLCV data for a single ticker from Yahoo Finance
#'
#' @param ticker     Stock ticker symbol (e.g. "XOM")
#' @param date_from  Start date "YYYY-MM-DD"
#' @param date_to    End date "YYYY-MM-DD"
#' @return A tibble with columns: date, open, high, low, close, adj_close, volume
fetch_yahoo_ticker <- function(ticker, date_from, date_to) {
  period1 <- as.integer(as.POSIXct(as.Date(date_from), tz = "UTC"))
  period2 <- as.integer(as.POSIXct(as.Date(date_to),   tz = "UTC"))

  url <- sprintf("%s/%s", YAHOO_BASE_URL, ticker)

  resp <- request(url) |>
    req_url_query(
      period1  = period1,
      period2  = period2,
      interval = "1d",
      events   = "history"
    ) |>
    req_headers(
      "User-Agent" = "Mozilla/5.0 (compatible; ClimateRiskAnalyzer/1.0)"
    ) |>
    req_retry(max_tries = 3, backoff = \(i) 2^i) |>
    req_error(is_error = \(r) FALSE) |>
    req_perform()

  if (resp_status(resp) != 200) {
    log_msg("WARN", sprintf("Yahoo Finance error %d for ticker %s",
                            resp_status(resp), ticker))
    return(NULL)
  }

  body <- tryCatch(
    resp_body_json(resp, simplifyVector = FALSE),
    error = function(e) {
      log_msg("ERROR", paste("JSON parse error for", ticker, ":", e$message))
      NULL
    }
  )

  if (is.null(body)) return(NULL)

  result <- body$chart$result[[1]]
  if (is.null(result)) {
    log_msg("WARN", sprintf("No data returned for ticker: %s", ticker))
    return(NULL)
  }

  timestamps <- unlist(result$timestamp)
  quotes     <- result$indicators$quote[[1]]
  adjclose   <- result$indicators$adjclose[[1]]$adjclose

  tibble(
    ticker    = ticker,
    date      = as.Date(as.POSIXct(timestamps, tz = "UTC")),
    open      = unlist(quotes$open),
    high      = unlist(quotes$high),
    low       = unlist(quotes$low),
    close     = unlist(quotes$close),
    adj_close = unlist(adjclose),
    volume    = unlist(quotes$volume)
  ) |>
    dplyr::filter(!is.na(close))
}

#' Ingest Yahoo Finance price history for a set of tickers
#'
#' @param tickers    Character vector of ticker symbols
#' @param date_from  Start date "YYYY-MM-DD"
#' @param date_to    End date "YYYY-MM-DD"
#' @param overwrite  Re-download even if output files already exist
#' @return Invisibly returns the combined panel tibble
ingest_yahoo_finance <- function(tickers   = DEFAULT_TICKERS,
                                 date_from = format(Sys.Date() - 5 * 365),
                                 date_to   = format(Sys.Date() - 1),
                                 overwrite = FALSE) {

  ensure_dir(OUTPUT_FIN_DIR)

  if (file.exists(OUTPUT_PANEL) && !overwrite) {
    log_msg("INFO", paste("Portfolio panel CSV already exists:", OUTPUT_PANEL))
    return(invisible(readr::read_csv(OUTPUT_PANEL, show_col_types = FALSE)))
  }

  log_msg("INFO", sprintf("Fetching Yahoo Finance data for %d tickers (%s to %s)...",
                          length(tickers), date_from, date_to))

  all_data <- lapply(tickers, function(tkr) {
    log_msg("INFO", sprintf("  Fetching: %s", tkr))
    df <- fetch_yahoo_ticker(tkr, date_from, date_to)
    if (!is.null(df)) {
      ticker_file <- file.path(OUTPUT_FIN_DIR, paste0(tkr, ".csv"))
      readr::write_csv(df, ticker_file)
    }
    Sys.sleep(0.5)  # polite delay between requests
    df
  })

  panel <- dplyr::bind_rows(Filter(Negate(is.null), all_data)) |>
    janitor::clean_names()

  readr::write_csv(panel, OUTPUT_PANEL)
  log_msg("INFO", sprintf("Portfolio panel saved: %d rows, %d tickers",
                          nrow(panel), length(unique(panel$ticker))))

  invisible(panel)
}

# ── 2. FRED API ────────────────────────────────────────────────────────────────

#' Fetch a single FRED series as a tibble
#'
#' @param series_id  FRED series identifier string (e.g. "CPIAUCSL")
#' @param api_key    FRED API key string
#' @param date_from  Start date "YYYY-MM-DD"
#' @param date_to    End date "YYYY-MM-DD"
#' @return A tibble with columns: date, series_id, value
fetch_fred_series <- function(series_id, api_key, date_from, date_to) {
  resp <- request(FRED_BASE_URL) |>
    req_url_query(
      series_id         = series_id,
      api_key           = api_key,
      file_type         = "json",
      observation_start = date_from,
      observation_end   = date_to
    ) |>
    req_retry(max_tries = 3) |>
    req_error(is_error = \(r) FALSE) |>
    req_perform()

  if (resp_status(resp) != 200) {
    log_msg("WARN", sprintf("FRED API error %d for series %s",
                            resp_status(resp), series_id))
    return(NULL)
  }

  body <- resp_body_json(resp, simplifyVector = TRUE)

  if (is.null(body$observations) || length(body$observations) == 0) {
    log_msg("WARN", sprintf("No FRED observations for series: %s", series_id))
    return(NULL)
  }

  as_tibble(body$observations) |>
    dplyr::transmute(
      date      = as.Date(date),
      series_id = series_id,
      value     = suppressWarnings(as.numeric(value))
    ) |>
    dplyr::filter(!is.na(value))
}

#' Ingest FRED macro indicator series
#'
#' @param api_key     FRED API key (reads FRED_API_KEY env var if NULL)
#' @param series_ids  Character vector of FRED series IDs
#' @param date_from   Start date "YYYY-MM-DD"
#' @param date_to     End date "YYYY-MM-DD"
#' @param overwrite   Re-download even if output CSV already exists
#' @return Invisibly returns the combined long-format tibble
ingest_fred <- function(api_key    = NULL,
                        series_ids = DEFAULT_FRED_SERIES,
                        date_from  = format(Sys.Date() - 5 * 365),
                        date_to    = format(Sys.Date() - 1),
                        overwrite  = FALSE) {

  if (file.exists(OUTPUT_MACRO) && !overwrite) {
    log_msg("INFO", paste("FRED macro CSV already exists:", OUTPUT_MACRO))
    return(invisible(readr::read_csv(OUTPUT_MACRO, show_col_types = FALSE)))
  }

  if (is.null(api_key)) {
    api_key <- Sys.getenv("FRED_API_KEY")
    if (nchar(api_key) == 0) {
      stop("FRED API key not found. Set FRED_API_KEY in your .env file.\n",
           "Register at: https://fred.stlouisfed.org/docs/api/api_key.html")
    }
  }

  log_msg("INFO", sprintf("Fetching %d FRED series (%s to %s)...",
                          length(series_ids), date_from, date_to))

  all_series <- lapply(series_ids, function(sid) {
    log_msg("INFO", sprintf("  Fetching FRED series: %s", sid))
    fetch_fred_series(sid, api_key, date_from, date_to)
  })

  macro_long <- dplyr::bind_rows(Filter(Negate(is.null), all_series)) |>
    janitor::clean_names()

  ensure_dir(OUTPUT_FIN_DIR)
  readr::write_csv(macro_long, OUTPUT_MACRO)
  log_msg("INFO", sprintf("FRED macro data saved: %d observations across %d series",
                          nrow(macro_long), length(unique(macro_long$series_id))))

  invisible(macro_long)
}

# ── Main entry point ───────────────────────────────────────────────────────────

#' Run both financial ingestion pipelines
#'
#' @param overwrite  Re-download all data
ingest_financial <- function(overwrite = FALSE) {
  ingest_yahoo_finance(overwrite = overwrite)
  ingest_fred(overwrite = overwrite)
  invisible(TRUE)
}

# ── Run when executed directly ─────────────────────────────────────────────────

if (sys.nframe() == 0) {
  readRenviron(here(".env"))
  ingest_financial(overwrite = FALSE)
}
