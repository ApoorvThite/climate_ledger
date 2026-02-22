# R/run_full_analysis.R
# Master runner: physical risk scoring + financial exposure + IPCC scenario modeling.
#
# This script orchestrates the complete analysis pipeline:
#   1. Score physical climate risks (flood, wildfire, heat)
#   2. Enrich with financial exposure weights (market cap via tidyquant)
#   3. Compute climate-adjusted risk scores
#   4. Build IPCC AR6 scenario comparison (Baseline / 2°C / 4°C)
#   5. Render all ggplot2 visualizations to reports/
#
# Usage:
#   Rscript R/run_full_analysis.R
#   Rscript R/run_full_analysis.R flood=0.5 wildfire=0.3 heat=0.2
#
# Or interactively:
#   source(here::here("R", "run_full_analysis.R"))
#   results <- run_full_analysis()
#
# Prerequisites:
#   - Run setup.R once to install packages
#   - Copy .env.example to .env and fill in API keys
#   - Optionally run R/run_pipeline.R first to ingest climate data
#     (scoring degrades gracefully if data files are absent)

suppressPackageStartupMessages({
  library(here)
  library(dplyr)
  library(readr)
})

# Load environment variables
env_path <- here(".env")
if (file.exists(env_path)) readRenviron(env_path)

source(here("R", "utils.R"))
source(here("R", "geocode_portfolio.R"))
source(here("R", "score_flood_risk.R"))
source(here("R", "score_wildfire_risk.R"))
source(here("R", "score_heat_stress.R"))
source(here("R", "score_composite.R"))
source(here("R", "score_portfolio.R"))
source(here("R", "financial_exposure.R"))
source(here("R", "scenario_modeling.R"))
source(here("R", "visualize_scenarios.R"))

OUTPUT_FINAL_CSV  <- processed_dir("portfolio_full_analysis.csv")
OUTPUT_FINAL_GPKG <- processed_dir("portfolio_full_analysis.gpkg")

# ── Main analysis function ─────────────────────────────────────────────────────

#' Run the complete climate risk + financial exposure + scenario analysis
#'
#' @param portfolio_csv    Path to portfolio input CSV
#' @param flood_weight     Physical risk composite weight for flood (default 0.40)
#' @param wildfire_weight  Physical risk composite weight for wildfire (default 0.35)
#' @param heat_weight      Physical risk composite weight for heat (default 0.25)
#' @param overwrite        Re-run all steps even if outputs exist
#' @return A named list with elements:
#'   $risk_table     — physical risk scores (tibble)
#'   $enriched       — risk + financial exposure (tibble)
#'   $scenario_wide  — wide scenario comparison table (tibble)
#'   $scenario_long  — long scenario table for plotting (tibble)
#'   $charts         — named list of ggplot objects
run_full_analysis <- function(
    portfolio_csv   = here("data", "portfolio_sample.csv"),
    flood_weight    = 0.40,
    wildfire_weight = 0.35,
    heat_weight     = 0.25,
    overwrite       = FALSE) {

  # Validate weights
  weight_sum <- flood_weight + wildfire_weight + heat_weight
  if (abs(weight_sum - 1.0) > 1e-9) {
    stop(sprintf(
      "flood_weight + wildfire_weight + heat_weight must equal 1.0 (got %.4f)",
      weight_sum
    ))
  }

  log_msg("INFO", "╔══════════════════════════════════════════════════╗")
  log_msg("INFO", "║  Climate Risk Portfolio — Full Analysis Pipeline  ║")
  log_msg("INFO", "╚══════════════════════════════════════════════════╝")
  log_msg("INFO", sprintf("Weights — Flood: %.0f%% | Wildfire: %.0f%% | Heat: %.0f%%",
                          flood_weight * 100, wildfire_weight * 100, heat_weight * 100))

  # ── Phase 1: Physical Risk Scoring ──────────────────────────────────────────
  log_msg("INFO", "")
  log_msg("INFO", "── Phase 1: Physical Risk Scoring ──────────────────")

  risk_table <- run_risk_scoring(
    portfolio_csv   = portfolio_csv,
    flood_weight    = flood_weight,
    wildfire_weight = wildfire_weight,
    heat_weight     = heat_weight,
    overwrite       = overwrite
  )

  # ── Phase 2: Financial Exposure ──────────────────────────────────────────────
  log_msg("INFO", "")
  log_msg("INFO", "── Phase 2: Financial Exposure Weights ─────────────")

  enriched <- tryCatch(
    enrich_with_financial_exposure(risk_table, overwrite = overwrite),
    error = function(e) {
      log_msg("ERROR", paste("Financial exposure enrichment failed:", e$message))
      log_msg("WARN", "Continuing with equal financial weights.")
      n <- nrow(risk_table)
      risk_table |>
        dplyr::mutate(
          market_cap             = NA_real_,
          revenue                = NA_real_,
          total_assets           = NA_real_,
          beta                   = NA_real_,
          pe_ratio               = NA_real_,
          financial_weight       = 1 / n,
          financial_weight_pct   = 100 / n,
          climate_adjusted_score = composite_score,
          adjusted_risk_tier     = risk_tier
        )
    }
  )

  # ── Phase 3: IPCC Scenario Modeling ─────────────────────────────────────────
  log_msg("INFO", "")
  log_msg("INFO", "── Phase 3: IPCC AR6 Scenario Modeling ─────────────")

  scenarios <- build_scenario_table(
    risk_table      = enriched,
    flood_weight    = flood_weight,
    wildfire_weight = wildfire_weight,
    heat_weight     = heat_weight,
    overwrite       = overwrite
  )

  # ── Phase 4: Visualizations ──────────────────────────────────────────────────
  log_msg("INFO", "")
  log_msg("INFO", "── Phase 4: Generating Visualizations ──────────────")

  charts <- tryCatch(
    render_all_charts(
      scenario_long     = scenarios$long,
      scenario_wide     = scenarios$wide,
      baseline_scenario = "4c"
    ),
    error = function(e) {
      log_msg("ERROR", paste("Visualization failed:", e$message))
      list()
    }
  )

  # ── Write final combined output ──────────────────────────────────────────────
  log_msg("INFO", "")
  log_msg("INFO", "── Writing Final Outputs ────────────────────────────")

  final_table <- scenarios$wide |>
    dplyr::select(
      company, ticker,
      dplyr::any_of(c("lat", "lon", "address")),
      dplyr::any_of(c("market_cap", "revenue", "total_assets", "beta",
                      "financial_weight", "financial_weight_pct")),
      flood_zone, flood_score,
      dplyr::any_of(c("nearest_fire_km", "fire_count_radius")),
      wildfire_score,
      dplyr::any_of(c("heat_anomaly_c", "heat_trend_c_per_decade")),
      heat_score,
      composite_score, risk_tier,
      climate_adjusted_score, adjusted_risk_tier,
      composite_score_2c, risk_tier_2c,
      composite_score_4c, risk_tier_4c,
      dplyr::any_of(c("climate_adjusted_score_2c", "climate_adjusted_score_4c"))
    ) |>
    dplyr::arrange(dplyr::desc(composite_score_4c))

  ensure_dir(processed_dir())
  readr::write_csv(final_table, OUTPUT_FINAL_CSV)
  log_msg("INFO", sprintf("Final analysis table: %s", OUTPUT_FINAL_CSV))

  # Write spatial output if geocoded sf is available
  tryCatch({
    geocoded_sf <- sf::st_read(
      processed_dir("portfolio_geocoded.gpkg"),
      layer = "portfolio_assets",
      quiet = TRUE
    )
    final_sf <- geocoded_sf |>
      dplyr::left_join(
        dplyr::select(final_table, -dplyr::any_of(c("lat", "lon", "address"))),
        by = c("ticker", "company")
      )
    write_gpkg(final_sf, OUTPUT_FINAL_GPKG, "full_analysis")
    log_msg("INFO", sprintf("Final spatial GeoPackage: %s", OUTPUT_FINAL_GPKG))
  }, error = function(e) {
    log_msg("WARN", paste("Could not write spatial output:", e$message))
  })

  # ── Final summary ────────────────────────────────────────────────────────────
  log_msg("INFO", "")
  log_msg("INFO", "╔══════════════════════════════════════════════════╗")
  log_msg("INFO", "║                Analysis Complete                  ║")
  log_msg("INFO", "╚══════════════════════════════════════════════════╝")
  log_msg("INFO", sprintf("  Assets analysed  : %d", nrow(final_table)))
  log_msg("INFO", sprintf("  Scenarios modeled: Baseline, 2°C (SSP2-4.5), 4°C (SSP5-8.5)"))
  log_msg("INFO", sprintf("  Charts saved to  : %s/", here("reports")))
  log_msg("INFO", sprintf("  Final CSV        : %s", OUTPUT_FINAL_CSV))

  cat("\n─── Final Portfolio Risk Table (sorted by 4°C score) ───\n")
  print(
    dplyr::select(final_table, company, ticker,
                  composite_score, climate_adjusted_score,
                  composite_score_2c, composite_score_4c,
                  risk_tier_4c),
    n = Inf
  )

  invisible(list(
    risk_table    = risk_table,
    enriched      = enriched,
    scenario_wide = scenarios$wide,
    scenario_long = scenarios$long,
    charts        = charts
  ))
}

# ── CLI entry point ────────────────────────────────────────────────────────────

if (!interactive()) {
  args <- commandArgs(trailingOnly = TRUE)

  flood_w    <- 0.40
  wildfire_w <- 0.35
  heat_w     <- 0.25

  for (arg in args) {
    parts <- strsplit(arg, "=")[[1]]
    if (length(parts) == 2) {
      key <- trimws(parts[1]); val <- as.numeric(trimws(parts[2]))
      if (key == "flood")    flood_w    <- val
      if (key == "wildfire") wildfire_w <- val
      if (key == "heat")     heat_w     <- val
    }
  }

  run_full_analysis(
    flood_weight    = flood_w,
    wildfire_weight = wildfire_w,
    heat_weight     = heat_w
  )
}
