# R/financial_exposure.R
# Pulls market cap, revenue, and key financial metrics for portfolio tickers,
# then computes Financial Exposure Weights (% of portfolio by market value).
#
# Data sources:
#   1. tidyquant::tq_get() with "key.stats" — Yahoo Finance fundamentals
#      (market cap, revenue, total assets, beta, P/E)
#   2. FRED API (via httr2) — macro context: 10-yr Treasury, CPI
#      (reads FRED_API_KEY from .env)
#
# Financial Exposure Weight:
#   weight_i = market_cap_i / sum(market_cap_all)
#
# Climate-Adjusted Risk Score:
#   climate_adjusted_score_i = composite_score_i * financial_weight_i * N
#   where N = number of assets (re-scales so mean weight = 1.0)
#   This preserves the 0–100 range at the portfolio level while reflecting
#   concentration risk: a high-risk, large-cap asset scores higher than
#   a high-risk, small-cap one.

suppressPackageStartupMessages({
  library(here)
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(janitor)
  library(lubridate)
  library(tidyquant)
})

source(here("R", "utils.R"))

OUTPUT_FINANCIALS <- processed_dir("financial", "fundamentals.csv")
OUTPUT_EXPOSURE   <- processed_dir("financial", "exposure_weights.csv")

# ── 1. Fetch fundamentals via tidyquant ───────────────────────────────────────

#' Fetch key financial statistics for a single ticker using tidyquant
#'
#' @param ticker  Stock ticker symbol
#' @return A one-row tibble with market_cap, revenue, total_assets, beta, pe_ratio
#'         or a row of NAs on failure
fetch_fundamentals_single <- function(ticker) {
  tryCatch({
    stats <- tidyquant::tq_get(ticker, get = "key.stats")

    if (is.null(stats) || nrow(stats) == 0) {
      log_msg("WARN", sprintf("No key.stats returned for %s", ticker))
      return(tibble(
        ticker       = ticker,
        market_cap   = NA_real_,
        revenue      = NA_real_,
        total_assets = NA_real_,
        beta         = NA_real_,
        pe_ratio     = NA_real_,
        currency     = NA_character_
      ))
    }

    # tidyquant key.stats returns a wide tibble; column names vary by version
    # Normalise to snake_case and extract what we need
    s <- janitor::clean_names(stats)

    # Helper: extract first non-NA value matching any of the candidate names
    pick <- function(df, candidates) {
      col <- intersect(candidates, names(df))
      if (length(col) == 0) return(NA_real_)
      val <- df[[col[1]]]
      if (length(val) == 0 || all(is.na(val))) return(NA_real_)
      as.numeric(val[1])
    }

    tibble(
      ticker       = ticker,
      market_cap   = pick(s, c("market_cap", "marketcap", "market_capitalization")),
      revenue      = pick(s, c("total_revenue", "revenue", "totalrevenue")),
      total_assets = pick(s, c("total_assets", "totalassets")),
      beta         = pick(s, c("beta", "beta_3y_monthly")),
      pe_ratio     = pick(s, c("trailing_pe", "pe_ratio", "trailingpe")),
      currency     = if ("currency" %in% names(s)) as.character(s$currency[1]) else "USD"
    )
  }, error = function(e) {
    log_msg("WARN", sprintf("fundamentals fetch failed for %s: %s", ticker, e$message))
    tibble(
      ticker       = ticker,
      market_cap   = NA_real_,
      revenue      = NA_real_,
      total_assets = NA_real_,
      beta         = NA_real_,
      pe_ratio     = NA_real_,
      currency     = NA_character_
    )
  })
}

#' Fetch fundamentals for all tickers in the portfolio
#'
#' @param tickers   Character vector of ticker symbols
#' @param overwrite Re-fetch even if output CSV already exists
#' @return A tibble with one row per ticker
fetch_portfolio_fundamentals <- function(tickers, overwrite = FALSE) {
  ensure_dir(processed_dir("financial"))

  if (file.exists(OUTPUT_FINANCIALS) && !overwrite) {
    log_msg("INFO", paste("Fundamentals CSV already exists:", OUTPUT_FINANCIALS))
    return(invisible(readr::read_csv(OUTPUT_FINANCIALS, show_col_types = FALSE)))
  }

  log_msg("INFO", sprintf("Fetching fundamentals for %d tickers...", length(tickers)))

  results <- purrr::map(tickers, function(tkr) {
    log_msg("INFO", sprintf("  %s", tkr))
    df <- fetch_fundamentals_single(tkr)
    Sys.sleep(0.4)
    df
  })

  fundamentals <- dplyr::bind_rows(results)

  readr::write_csv(fundamentals, OUTPUT_FINANCIALS)
  log_msg("INFO", sprintf("Fundamentals saved to: %s", OUTPUT_FINANCIALS))

  invisible(fundamentals)
}

# ── 2. Compute Financial Exposure Weights ─────────────────────────────────────

#' Compute portfolio financial exposure weights from market cap data
#'
#' For tickers where market cap is unavailable, falls back to equal weighting
#' among the missing group (so all weights still sum to 1).
#'
#' @param fundamentals  Tibble from fetch_portfolio_fundamentals()
#' @return The fundamentals tibble with added columns:
#'   financial_weight (0–1, sums to 1 across portfolio),
#'   financial_weight_pct (0–100)
compute_financial_weights <- function(fundamentals) {
  n <- nrow(fundamentals)

  has_cap  <- !is.na(fundamentals$market_cap) & fundamentals$market_cap > 0
  n_has    <- sum(has_cap)
  n_miss   <- n - n_has

  total_cap <- sum(fundamentals$market_cap[has_cap], na.rm = TRUE)

  weights <- numeric(n)

  if (n_has > 0 && total_cap > 0) {
    # Known market caps: proportional weight
    weights[has_cap]  <- fundamentals$market_cap[has_cap] / total_cap

    # Unknown: split remaining weight equally
    if (n_miss > 0) {
      # Rescale known weights to leave room for unknowns
      # Strategy: treat unknowns as equal to the median known weight
      median_cap <- median(fundamentals$market_cap[has_cap])
      adj_total  <- total_cap + n_miss * median_cap
      weights[has_cap]  <- fundamentals$market_cap[has_cap] / adj_total
      weights[!has_cap] <- median_cap / adj_total
    }
  } else {
    # No market cap data at all — equal weights
    log_msg("WARN", "No market cap data available. Using equal financial weights.")
    weights <- rep(1 / n, n)
  }

  # Normalise to exactly 1.0
  weights <- weights / sum(weights)

  fundamentals |>
    dplyr::mutate(
      financial_weight     = round(weights, 6),
      financial_weight_pct = round(weights * 100, 3)
    )
}

# ── 3. Climate-Adjusted Risk Score ────────────────────────────────────────────

#' Merge financial weights into a scored risk table and compute
#' the Climate-Adjusted Risk Score.
#'
#' Climate-Adjusted Risk Score formula:
#'   adjusted_score = composite_score * financial_weight * N
#'
#' Multiplying by N (number of assets) re-centres the scale so that an asset
#' with exactly average weight gets adjusted_score == composite_score.
#' High-concentration assets are amplified; small positions are discounted.
#' The result is capped at 100.
#'
#' @param risk_table   Tibble from extract_risk_table() — must have
#'                     ticker, composite_score columns
#' @param weights_df   Tibble from compute_financial_weights() — must have
#'                     ticker, financial_weight, market_cap, revenue columns
#' @return risk_table with added columns:
#'   market_cap, revenue, total_assets, beta, financial_weight,
#'   financial_weight_pct, climate_adjusted_score, adjusted_risk_tier
compute_climate_adjusted_scores <- function(risk_table, weights_df) {
  n <- nrow(risk_table)

  result <- risk_table |>
    dplyr::left_join(
      dplyr::select(weights_df, ticker, market_cap, revenue, total_assets,
                    beta, pe_ratio, financial_weight, financial_weight_pct),
      by = "ticker"
    ) |>
    dplyr::mutate(
      financial_weight     = dplyr::coalesce(financial_weight, 1 / n),
      financial_weight_pct = dplyr::coalesce(financial_weight_pct, 100 / n),
      climate_adjusted_score = round(
        pmin(composite_score * financial_weight * n, 100), 1
      ),
      adjusted_risk_tier = dplyr::case_when(
        climate_adjusted_score >= 75 ~ "Critical",
        climate_adjusted_score >= 50 ~ "High",
        climate_adjusted_score >= 25 ~ "Moderate",
        TRUE                         ~ "Low"
      )
    ) |>
    dplyr::arrange(dplyr::desc(climate_adjusted_score))

  log_msg("INFO", sprintf(
    "Climate-adjusted scores: range %.1f – %.1f | mean %.1f",
    min(result$climate_adjusted_score),
    max(result$climate_adjusted_score),
    mean(result$climate_adjusted_score)
  ))

  result
}

# ── Main entry point ───────────────────────────────────────────────────────────

#' Full financial exposure pipeline: fetch fundamentals, compute weights,
#' and merge climate-adjusted scores onto a risk table.
#'
#' @param risk_table  Tibble from extract_risk_table()
#' @param overwrite   Re-fetch fundamentals even if cached
#' @return Enriched risk table with financial columns and adjusted scores
enrich_with_financial_exposure <- function(risk_table, overwrite = FALSE) {
  tickers <- unique(risk_table$ticker)

  fundamentals <- fetch_portfolio_fundamentals(tickers, overwrite = overwrite)
  weights_df   <- compute_financial_weights(fundamentals)

  readr::write_csv(weights_df, OUTPUT_EXPOSURE)
  log_msg("INFO", sprintf("Exposure weights saved to: %s", OUTPUT_EXPOSURE))

  compute_climate_adjusted_scores(risk_table, weights_df)
}
