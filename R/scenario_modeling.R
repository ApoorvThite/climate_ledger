# R/scenario_modeling.R
# IPCC AR6 climate scenario modeling for portfolio risk scores.
#
# Applies warming-scenario multipliers to each physical risk dimension
# (flood, wildfire, heat) based on IPCC AR6 Working Group I and II
# regional projections for the contiguous United States.
#
# ── Scenario definitions ──────────────────────────────────────────────────────
#
# BASELINE  — current observed conditions (scores as-is from scoring engine)
#
# 2°C scenario (SSP1-2.6 / SSP2-4.5 near-term)
#   Approximate end-of-century global mean warming ~1.5–2°C above pre-industrial.
#   Multipliers derived from IPCC AR6 WGI Chapter 11 (extremes) and
#   WGII Chapter 14 (North America) summary tables.
#
# 4°C scenario (SSP5-8.5)
#   Approximate end-of-century global mean warming ~3.3–5.7°C (central ~4°C).
#   Multipliers derived from same AR6 sources; represent high-end projections.
#
# ── Multiplier rationale and citations ───────────────────────────────────────
#
# FLOOD multipliers
#   2°C: 1.4  — AR6 WGI Box 11.1: "very likely" increase in heavy precipitation
#               frequency by ~40% at 2°C global warming vs. pre-industrial
#               (Fischer & Knutti 2016; AR6 WGI Table 11.1).
#   4°C: 2.0  — AR6 WGI SPM B.3: extreme precipitation events ~2× more frequent
#               at 4°C; compounded by sea-level rise for coastal assets
#               (AR6 WGI Figure SPM.6; Zscheischler et al. 2020).
#
# WILDFIRE multipliers
#   2°C: 1.5  — AR6 WGII Chapter 14.5.1: fire weather season length increases
#               ~20–50% across western North America at 2°C; burned area
#               projections from Abatzoglou & Williams (2016) scaled to AR6.
#   4°C: 2.8  — AR6 WGII Chapter 14.5.1 high-end: burned area in western US
#               projected to increase 2–4× under RCP8.5 / SSP5-8.5;
#               central estimate 2.8× (Westerling 2016; AR6 WGII Table 14.3).
#
# HEAT multipliers
#   2°C: 1.6  — AR6 WGI Chapter 11.3: frequency of hot extremes (>99th pctile)
#               increases ~4–5× at 2°C; heat index days above 40°C increase
#               ~60% in southern US (AR6 WGI Figure 11.6; Russo et al. 2017).
#   4°C: 3.2  — AR6 WGI Chapter 11.3 high-end: hot extreme frequency increases
#               ~9–10× at 4°C; lethal heat stress days increase dramatically
#               in Gulf Coast and Southwest (AR6 WGI SPM B.3; Coffel et al. 2018).
#
# All multipliers are applied as score × multiplier, then capped at 100.
# Composite scenario scores are recomputed from the scaled component scores
# using the same user-specified weights.
#
# References:
#   IPCC AR6 WGI (2021): https://www.ipcc.ch/report/ar6/wg1/
#   IPCC AR6 WGII (2022): https://www.ipcc.ch/report/ar6/wg2/
#   AR6 WGI SPM: doi:10.1017/9781009157896.001
#   AR6 WGII Chapter 14: doi:10.1017/9781009325844.016

suppressPackageStartupMessages({
  library(here)
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
})

source(here("R", "utils.R"))

OUTPUT_SCENARIO_CSV  <- processed_dir("scenario_comparison.csv")
OUTPUT_SCENARIO_LONG <- processed_dir("scenario_comparison_long.csv")

# ── IPCC AR6 multiplier table ─────────────────────────────────────────────────

IPCC_MULTIPLIERS <- tibble::tribble(
  ~scenario,   ~risk_dimension, ~multiplier, ~ar6_source,
  "2C",        "flood",         1.4,         "AR6 WGI Box 11.1; Table 11.1 — ~40% increase in heavy precip frequency at 2°C",
  "2C",        "wildfire",      1.5,         "AR6 WGII Ch.14.5.1 — 20–50% increase in fire weather season length at 2°C",
  "2C",        "heat",          1.6,         "AR6 WGI Ch.11.3; Fig.11.6 — ~4–5× hot extreme frequency; ~60% more heat index days",
  "4C",        "flood",         2.0,         "AR6 WGI SPM B.3; Fig.SPM.6 — ~2× extreme precip frequency at 4°C",
  "4C",        "wildfire",      2.8,         "AR6 WGII Table 14.3 — 2–4× burned area under SSP5-8.5; central estimate 2.8×",
  "4C",        "heat",          3.2,         "AR6 WGI SPM B.3; Ch.11.3 — ~9–10× hot extreme frequency; lethal heat stress days"
)

#' Retrieve the multiplier for a given scenario and risk dimension
#' @param scenario        "2C" or "4C"
#' @param risk_dimension  "flood", "wildfire", or "heat"
#' @return Numeric multiplier
get_multiplier <- function(scenario, risk_dimension) {
  val <- IPCC_MULTIPLIERS |>
    dplyr::filter(.data$scenario == !!scenario,
                  .data$risk_dimension == !!risk_dimension) |>
    dplyr::pull(multiplier)
  if (length(val) == 0) stop(sprintf("No multiplier for scenario=%s, dim=%s", scenario, risk_dimension))
  val
}

# ── Core scenario application ─────────────────────────────────────────────────

#' Apply IPCC scenario multipliers to a single scenario
#'
#' @param risk_table       Tibble with flood_score, wildfire_score, heat_score,
#'                         composite_score, and optionally climate_adjusted_score
#' @param scenario         "2C" or "4C"
#' @param flood_weight     Weight used in composite score
#' @param wildfire_weight  Weight used in composite score
#' @param heat_weight      Weight used in composite score
#' @return Tibble with scenario-scaled columns appended
apply_scenario <- function(risk_table, scenario,
                           flood_weight    = 0.40,
                           wildfire_weight = 0.35,
                           heat_weight     = 0.25) {

  fm <- get_multiplier(scenario, "flood")
  wm <- get_multiplier(scenario, "wildfire")
  hm <- get_multiplier(scenario, "heat")

  pfx <- tolower(scenario)  # "2c" or "4c"

  risk_table |>
    dplyr::mutate(
      !!paste0("flood_score_",    pfx) := round(pmin(flood_score    * fm, 100), 1),
      !!paste0("wildfire_score_", pfx) := round(pmin(wildfire_score * wm, 100), 1),
      !!paste0("heat_score_",     pfx) := round(pmin(heat_score     * hm, 100), 1),
      !!paste0("composite_score_", pfx) := round(
        pmin(
          flood_weight    * pmin(flood_score    * fm, 100) +
          wildfire_weight * pmin(wildfire_score * wm, 100) +
          heat_weight     * pmin(heat_score     * hm, 100),
          100
        ), 1
      ),
      !!paste0("risk_tier_", pfx) := dplyr::case_when(
        .data[[paste0("composite_score_", pfx)]] >= 75 ~ "Critical",
        .data[[paste0("composite_score_", pfx)]] >= 50 ~ "High",
        .data[[paste0("composite_score_", pfx)]] >= 25 ~ "Moderate",
        TRUE                                           ~ "Low"
      )
    )
}

# ── Climate-adjusted scenario scores ─────────────────────────────────────────

#' Apply financial weight adjustment to scenario composite scores
#'
#' @param scenario_table  Wide tibble from build_scenario_table()
#' @return Same tibble with climate_adjusted_score_{2c,4c} columns added
apply_financial_weight_to_scenarios <- function(scenario_table) {
  n <- nrow(scenario_table)

  if (!"financial_weight" %in% names(scenario_table)) {
    log_msg("WARN", "financial_weight column not found; skipping adjusted scenario scores.")
    return(scenario_table)
  }

  scenario_table |>
    dplyr::mutate(
      climate_adjusted_score_2c = round(
        pmin(composite_score_2c * financial_weight * n, 100), 1
      ),
      climate_adjusted_score_4c = round(
        pmin(composite_score_4c * financial_weight * n, 100), 1
      )
    )
}

# ── Main scenario table builder ───────────────────────────────────────────────

#' Build the full scenario comparison table
#'
#' Produces a wide-format table with baseline, 2°C, and 4°C scores for every
#' asset, plus a long-format version suitable for ggplot2.
#'
#' @param risk_table       Tibble from extract_risk_table() or
#'                         enrich_with_financial_exposure()
#' @param flood_weight     Composite weight for flood (default 0.40)
#' @param wildfire_weight  Composite weight for wildfire (default 0.35)
#' @param heat_weight      Composite weight for heat (default 0.25)
#' @param overwrite        Overwrite existing output CSVs
#' @return A named list:
#'   $wide  — one row per asset, all scenario columns side-by-side
#'   $long  — tidy long format for plotting (scenario × asset × metric)
build_scenario_table <- function(risk_table,
                                 flood_weight    = 0.40,
                                 wildfire_weight = 0.35,
                                 heat_weight     = 0.25,
                                 overwrite       = FALSE) {

  if (file.exists(OUTPUT_SCENARIO_CSV) && !overwrite) {
    log_msg("INFO", "Scenario CSVs already exist. Pass overwrite=TRUE to rebuild.")
    wide <- readr::read_csv(OUTPUT_SCENARIO_CSV,  show_col_types = FALSE)
    long <- readr::read_csv(OUTPUT_SCENARIO_LONG, show_col_types = FALSE)
    return(invisible(list(wide = wide, long = long)))
  }

  log_msg("INFO", "Building IPCC scenario comparison table...")

  # Apply both scenarios
  wide <- risk_table |>
    apply_scenario("2C", flood_weight, wildfire_weight, heat_weight) |>
    apply_scenario("4C", flood_weight, wildfire_weight, heat_weight) |>
    apply_financial_weight_to_scenarios()

  # ── Long format for plotting ─────────────────────────────────────────────────
  # Pivot composite scores across scenarios into tidy rows
  id_cols <- c("company", "ticker")
  if ("financial_weight_pct" %in% names(wide)) id_cols <- c(id_cols, "financial_weight_pct")

  long <- wide |>
    dplyr::select(
      dplyr::all_of(id_cols),
      composite_score,
      composite_score_2c,
      composite_score_4c,
      flood_score, flood_score_2c, flood_score_4c,
      wildfire_score, wildfire_score_2c, wildfire_score_4c,
      heat_score, heat_score_2c, heat_score_4c
    ) |>
    tidyr::pivot_longer(
      cols      = -dplyr::all_of(id_cols),
      names_to  = c("risk_dimension", "scenario"),
      names_pattern = "^(composite|flood|wildfire|heat)_score_?(.*)?$",
      values_to = "score"
    ) |>
    dplyr::mutate(
      scenario = dplyr::case_when(
        scenario == ""   ~ "Baseline",
        scenario == "2c" ~ "2°C",
        scenario == "4c" ~ "4°C",
        TRUE             ~ scenario
      ),
      scenario = factor(scenario, levels = c("Baseline", "2°C", "4°C"))
    )

  # Save outputs
  ensure_dir(processed_dir())
  readr::write_csv(wide, OUTPUT_SCENARIO_CSV)
  readr::write_csv(long, OUTPUT_SCENARIO_LONG)

  log_msg("INFO", sprintf("Scenario table saved: %d assets × 3 scenarios", nrow(wide)))
  log_msg("INFO", sprintf("  Wide : %s", OUTPUT_SCENARIO_CSV))
  log_msg("INFO", sprintf("  Long : %s", OUTPUT_SCENARIO_LONG))

  # Print summary
  summary_tbl <- wide |>
    dplyr::select(company, ticker,
                  composite_score, composite_score_2c, composite_score_4c) |>
    dplyr::arrange(dplyr::desc(composite_score_4c))

  cat("\n--- Scenario Comparison Summary (sorted by 4°C score) ---\n")
  print(summary_tbl, n = Inf)

  invisible(list(wide = wide, long = long))
}

#' Return the IPCC multiplier reference table for inspection / reporting
get_ipcc_multipliers <- function() IPCC_MULTIPLIERS
