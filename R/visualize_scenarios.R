# R/visualize_scenarios.R
# ggplot2 visualizations for climate scenario risk analysis.
#
# Produces four chart types:
#   1. scenario_divergence_chart()  — ribbon + line chart showing composite
#      score divergence across Baseline / 2°C / 4°C per asset
#   2. risk_dimension_heatmap()     — heatmap of all three risk dimensions
#      across scenarios for every asset
#   3. financial_exposure_bubble()  — bubble chart: composite score vs.
#      financial weight, sized by market cap, colored by risk tier
#   4. scenario_bar_comparison()    — grouped bar chart comparing all three
#      scenarios side-by-side per asset
#
# All charts are saved to reports/ as PNG files (300 dpi).

suppressPackageStartupMessages({
  library(here)
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  library(scales)
  library(ggrepel)
  library(readr)
})

source(here("R", "utils.R"))

REPORTS_DIR <- here("reports")

# ── Shared theme ───────────────────────────────────────────────────────────────

theme_climate <- function(base_size = 12) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.title       = ggplot2::element_text(face = "bold", size = base_size + 2),
      plot.subtitle    = ggplot2::element_text(colour = "grey40", size = base_size - 1),
      plot.caption     = ggplot2::element_text(colour = "grey55", size = base_size - 3,
                                               hjust = 0),
      axis.title       = ggplot2::element_text(size = base_size - 1),
      legend.position  = "bottom",
      panel.grid.minor = ggplot2::element_blank(),
      strip.text       = ggplot2::element_text(face = "bold")
    )
}

# Scenario colour palette
SCENARIO_COLOURS <- c(
  "Baseline" = "#2166AC",
  "2°C"      = "#F4A582",
  "4°C"      = "#D6604D"
)

TIER_COLOURS <- c(
  "Low"      = "#4DAC26",
  "Moderate" = "#F1B300",
  "High"     = "#E66101",
  "Critical" = "#B2182B"
)

# ── 1. Scenario Divergence Chart ──────────────────────────────────────────────

#' Ribbon + line chart showing composite score divergence per asset
#'
#' Each asset gets a connected line across Baseline → 2°C → 4°C.
#' A shaded ribbon spans from Baseline to 4°C to highlight divergence.
#'
#' @param scenario_long  Long-format tibble from build_scenario_table()$long
#' @param save           Save PNG to reports/ (default TRUE)
#' @param filename       Output filename (without path)
#' @return ggplot object invisibly
scenario_divergence_chart <- function(
    scenario_long,
    save     = TRUE,
    filename = "scenario_divergence.png") {

  plot_data <- scenario_long |>
    dplyr::filter(risk_dimension == "composite") |>
    dplyr::group_by(ticker) |>
    dplyr::mutate(
      max_4c_score = max(score[scenario == "4°C"], na.rm = TRUE)
    ) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      company_label = stringr::str_wrap(company, width = 15),
      ticker        = forcats::fct_reorder(ticker, max_4c_score, .desc = TRUE)
    )

  # Ribbon data: min = baseline, max = 4°C score per asset
  ribbon_data <- plot_data |>
    dplyr::filter(scenario %in% c("Baseline", "4°C")) |>
    dplyr::select(ticker, company, scenario, score) |>
    tidyr::pivot_wider(names_from = scenario, values_from = score) |>
    dplyr::rename(score_base = Baseline, score_4c = `4°C`) |>
    dplyr::mutate(x_start = "Baseline", x_end = "4°C")

  p <- ggplot2::ggplot(plot_data,
         ggplot2::aes(x = scenario, y = score, group = ticker,
                      colour = scenario)) +
    # Ribbon showing divergence range per asset
    ggplot2::geom_ribbon(
      data = plot_data |>
        dplyr::group_by(scenario) |>
        dplyr::summarise(ymin = min(score), ymax = max(score), .groups = "drop"),
      ggplot2::aes(x = scenario, ymin = ymin, ymax = ymax, group = 1),
      fill = "#D6604D", alpha = 0.10, inherit.aes = FALSE
    ) +
    # Lines per asset
    ggplot2::geom_line(linewidth = 0.7, alpha = 0.75) +
    ggplot2::geom_point(size = 2.5, alpha = 0.9) +
    # Label endpoints (4°C)
    ggrepel::geom_text_repel(
      data = dplyr::filter(plot_data, scenario == "4°C"),
      ggplot2::aes(label = ticker),
      size          = 3,
      nudge_x       = 0.25,
      direction     = "y",
      segment.size  = 0.3,
      segment.alpha = 0.5,
      show.legend   = FALSE
    ) +
    ggplot2::scale_colour_manual(values = SCENARIO_COLOURS, name = "Scenario") +
    ggplot2::scale_y_continuous(
      limits = c(0, 100),
      breaks = seq(0, 100, 25),
      labels = scales::label_number(suffix = "")
    ) +
    ggplot2::labs(
      title    = "Climate Risk Score Divergence by Warming Scenario",
      subtitle = "Composite physical risk score (0–100) per portfolio asset",
      x        = "Warming Scenario",
      y        = "Composite Risk Score",
      caption  = paste0(
        "Multipliers sourced from IPCC AR6 WGI (2021) and WGII (2022).\n",
        "Baseline = current observed conditions. 2°C ≈ SSP1-2.6/SSP2-4.5. ",
        "4°C ≈ SSP5-8.5."
      )
    ) +
    theme_climate()

  if (save) {
    ensure_dir(REPORTS_DIR)
    out_path <- file.path(REPORTS_DIR, filename)
    ggplot2::ggsave(out_path, plot = p, width = 10, height = 7, dpi = 300)
    log_msg("INFO", paste("Saved:", out_path))
  }

  invisible(p)
}

# ── 2. Risk Dimension Heatmap ─────────────────────────────────────────────────

#' Heatmap of flood / wildfire / heat scores across all scenarios per asset
#'
#' @param scenario_long  Long-format tibble from build_scenario_table()$long
#' @param save           Save PNG to reports/
#' @param filename       Output filename
#' @return ggplot object invisibly
risk_dimension_heatmap <- function(
    scenario_long,
    save     = TRUE,
    filename = "risk_dimension_heatmap.png") {

  plot_data <- scenario_long |>
    dplyr::filter(risk_dimension != "composite") |>
    dplyr::mutate(
      risk_dimension = factor(
        risk_dimension,
        levels = c("flood", "wildfire", "heat"),
        labels = c("Flood", "Wildfire", "Heat Stress")
      ),
      ticker = forcats::fct_reorder(ticker, score, .fun = max, .desc = TRUE)
    )

  p <- ggplot2::ggplot(plot_data,
         ggplot2::aes(x = scenario, y = ticker, fill = score)) +
    ggplot2::geom_tile(colour = "white", linewidth = 0.5) +
    ggplot2::geom_text(
      ggplot2::aes(label = round(score, 0)),
      size = 3, colour = "white", fontface = "bold"
    ) +
    ggplot2::facet_wrap(~risk_dimension, ncol = 3) +
    ggplot2::scale_fill_gradientn(
      colours = c("#4DAC26", "#F1B300", "#E66101", "#B2182B"),
      limits  = c(0, 100),
      name    = "Risk Score",
      guide   = ggplot2::guide_colourbar(barwidth = 10, barheight = 0.5)
    ) +
    ggplot2::labs(
      title    = "Physical Risk Scores by Dimension and Warming Scenario",
      subtitle = "Each cell shows the 0–100 risk score for that asset × dimension × scenario",
      x        = "Warming Scenario",
      y        = NULL,
      caption  = "IPCC AR6 WGI (2021) / WGII (2022) multipliers applied to baseline scores."
    ) +
    theme_climate() +
    ggplot2::theme(
      axis.text.x  = ggplot2::element_text(angle = 0),
      panel.spacing = ggplot2::unit(1, "lines")
    )

  if (save) {
    ensure_dir(REPORTS_DIR)
    out_path <- file.path(REPORTS_DIR, filename)
    ggplot2::ggsave(out_path, plot = p, width = 13, height = 7, dpi = 300)
    log_msg("INFO", paste("Saved:", out_path))
  }

  invisible(p)
}

# ── 3. Financial Exposure Bubble Chart ────────────────────────────────────────

#' Bubble chart: composite risk score vs. financial weight, sized by market cap
#'
#' @param risk_table_wide  Wide scenario table from build_scenario_table()$wide
#'                         Must have financial_weight, market_cap, composite_score,
#'                         climate_adjusted_score columns.
#' @param scenario         Which composite score to plot: "baseline", "2c", "4c"
#' @param save             Save PNG to reports/
#' @param filename         Output filename
#' @return ggplot object invisibly
financial_exposure_bubble <- function(
    risk_table_wide,
    scenario = "baseline",
    save     = TRUE,
    filename = "financial_exposure_bubble.png") {

  score_col <- switch(scenario,
    "baseline" = "composite_score",
    "2c"       = "composite_score_2c",
    "4c"       = "composite_score_4c",
    stop("scenario must be 'baseline', '2c', or '4c'")
  )

  scenario_label <- switch(scenario,
    "baseline" = "Baseline",
    "2c"       = "2°C Warming",
    "4c"       = "4°C Warming"
  )

  if (!score_col %in% names(risk_table_wide)) {
    stop(sprintf("Column '%s' not found. Run build_scenario_table() first.", score_col))
  }

  # Determine risk tier for the chosen scenario
  tier_col <- switch(scenario,
    "baseline" = "risk_tier",
    "2c"       = "risk_tier_2c",
    "4c"       = "risk_tier_4c"
  )

  plot_data <- risk_table_wide |>
    dplyr::mutate(
      plot_score = .data[[score_col]],
      plot_tier  = if (tier_col %in% names(risk_table_wide))
                     .data[[tier_col]]
                   else
                     dplyr::case_when(
                       plot_score >= 75 ~ "Critical",
                       plot_score >= 50 ~ "High",
                       plot_score >= 25 ~ "Moderate",
                       TRUE             ~ "Low"
                     ),
      plot_tier  = factor(plot_tier, levels = c("Low", "Moderate", "High", "Critical")),
      # Market cap in billions for bubble size; use equal size if missing
      cap_bn     = dplyr::coalesce(market_cap / 1e9, 10),
      weight_pct = dplyr::coalesce(financial_weight_pct, 100 / dplyr::n())
    )

  p <- ggplot2::ggplot(plot_data,
         ggplot2::aes(x = weight_pct, y = plot_score,
                      size = cap_bn, colour = plot_tier,
                      label = ticker)) +
    ggplot2::geom_point(alpha = 0.75) +
    ggrepel::geom_text_repel(
      size = 3.5, fontface = "bold",
      box.padding   = 0.4,
      point.padding = 0.3,
      show.legend   = FALSE
    ) +
    ggplot2::scale_size_continuous(
      name   = "Market Cap (B USD)",
      range  = c(4, 20),
      labels = scales::label_number(suffix = "B")
    ) +
    ggplot2::scale_colour_manual(
      values = TIER_COLOURS,
      name   = "Risk Tier",
      drop   = FALSE
    ) +
    ggplot2::scale_x_continuous(
      labels = scales::label_percent(scale = 1, suffix = "%"),
      name   = "Portfolio Financial Weight (%)"
    ) +
    ggplot2::scale_y_continuous(
      limits = c(0, 100),
      breaks = seq(0, 100, 25),
      name   = paste("Composite Risk Score —", scenario_label)
    ) +
    ggplot2::geom_hline(yintercept = c(25, 50, 75),
                        linetype = "dashed", colour = "grey70", linewidth = 0.4) +
    ggplot2::labs(
      title    = paste("Financial Exposure vs. Climate Risk —", scenario_label),
      subtitle = "Bubble size = market capitalisation. X-axis = % of portfolio by market value.",
      caption  = "Market cap data via Yahoo Finance (tidyquant). Risk scores from FEMA/NASA/NOAA."
    ) +
    theme_climate() +
    ggplot2::guides(
      size   = ggplot2::guide_legend(override.aes = list(alpha = 0.6)),
      colour = ggplot2::guide_legend(override.aes = list(size = 5))
    )

  if (save) {
    ensure_dir(REPORTS_DIR)
    out_path <- file.path(REPORTS_DIR, filename)
    ggplot2::ggsave(out_path, plot = p, width = 11, height = 8, dpi = 300)
    log_msg("INFO", paste("Saved:", out_path))
  }

  invisible(p)
}

# ── 4. Scenario Bar Comparison ────────────────────────────────────────────────

#' Grouped bar chart comparing Baseline / 2°C / 4°C composite scores per asset
#'
#' @param scenario_long  Long-format tibble from build_scenario_table()$long
#' @param save           Save PNG to reports/
#' @param filename       Output filename
#' @return ggplot object invisibly
scenario_bar_comparison <- function(
    scenario_long,
    save     = TRUE,
    filename = "scenario_bar_comparison.png") {

  plot_data <- scenario_long |>
    dplyr::filter(risk_dimension == "composite") |>
    dplyr::mutate(
      ticker = forcats::fct_reorder(ticker, score[scenario == "4°C"],
                                    .fun = max, .desc = TRUE)
    )

  p <- ggplot2::ggplot(plot_data,
         ggplot2::aes(x = ticker, y = score, fill = scenario)) +
    ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.75),
                      width = 0.7, alpha = 0.9) +
    ggplot2::geom_hline(yintercept = c(25, 50, 75),
                        linetype = "dashed", colour = "grey60", linewidth = 0.35) +
    ggplot2::annotate("text", x = 0.4, y = 26,  label = "Moderate", size = 2.8,
                      colour = "grey50", hjust = 0) +
    ggplot2::annotate("text", x = 0.4, y = 51,  label = "High",     size = 2.8,
                      colour = "grey50", hjust = 0) +
    ggplot2::annotate("text", x = 0.4, y = 76,  label = "Critical", size = 2.8,
                      colour = "grey50", hjust = 0) +
    ggplot2::scale_fill_manual(values = SCENARIO_COLOURS, name = "Scenario") +
    ggplot2::scale_y_continuous(
      limits = c(0, 105),
      breaks = seq(0, 100, 25),
      expand = ggplot2::expansion(mult = c(0, 0.02))
    ) +
    ggplot2::labs(
      title    = "Portfolio Climate Risk: Scenario Comparison",
      subtitle = "Composite physical risk score (0–100) under three warming scenarios",
      x        = NULL,
      y        = "Composite Risk Score",
      caption  = paste0(
        "2°C multipliers: flood ×1.4, wildfire ×1.5, heat ×1.6  |  ",
        "4°C multipliers: flood ×2.0, wildfire ×2.8, heat ×3.2\n",
        "Source: IPCC AR6 WGI (2021) / WGII (2022)"
      )
    ) +
    ggplot2::coord_flip() +
    theme_climate() +
    ggplot2::theme(
      axis.text.y = ggplot2::element_text(face = "bold", size = 10)
    )

  if (save) {
    ensure_dir(REPORTS_DIR)
    out_path <- file.path(REPORTS_DIR, filename)
    ggplot2::ggsave(out_path, plot = p, width = 11, height = 8, dpi = 300)
    log_msg("INFO", paste("Saved:", out_path))
  }

  invisible(p)
}

# ── Convenience: render all charts ────────────────────────────────────────────

#' Render all four scenario visualizations
#'
#' @param scenario_long      Long-format tibble from build_scenario_table()$long
#' @param scenario_wide      Wide-format tibble from build_scenario_table()$wide
#' @param baseline_scenario  Which scenario to use for the bubble chart
#' @return Named list of ggplot objects invisibly
render_all_charts <- function(scenario_long, scenario_wide,
                              baseline_scenario = "4c") {
  log_msg("INFO", "Rendering all scenario charts...")

  charts <- list(
    divergence = scenario_divergence_chart(scenario_long),
    heatmap    = risk_dimension_heatmap(scenario_long),
    bubble     = financial_exposure_bubble(scenario_wide, scenario = baseline_scenario),
    bars       = scenario_bar_comparison(scenario_long)
  )

  log_msg("INFO", sprintf("All charts saved to: %s/", REPORTS_DIR))
  invisible(charts)
}
