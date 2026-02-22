# app/server.R

server <- function(input, output, session) {

  # ── Reactive state ───────────────────────────────────────────────────────────

  rv <- shiny::reactiveValues(
    portfolio_df  = NULL,   # raw uploaded/demo dataframe
    results       = NULL,   # list(wide, long, assets_sf) from score_portfolio_df()
    selected_ticker = NULL  # clicked marker on map
  )

  # ── Load portfolio on startup (demo) ─────────────────────────────────────────

  shiny::observe({
    rv$portfolio_df <- readr::read_csv(DEMO_CSV, show_col_types = FALSE)
  })

  # ── Switch between demo and upload ───────────────────────────────────────────

  shiny::observeEvent(input$data_source, {
    if (input$data_source == "demo") {
      rv$portfolio_df <- readr::read_csv(DEMO_CSV, show_col_types = FALSE)
    }
  })

  shiny::observeEvent(input$portfolio_file, {
    req(input$portfolio_file)
    tryCatch({
      df <- readr::read_csv(input$portfolio_file$datapath, show_col_types = FALSE) |>
        janitor::clean_names()
      rv$portfolio_df <- df
    }, error = function(e) {
      shiny::showNotification(
        paste("CSV parse error:", e$message),
        type = "error", duration = 8
      )
    })
  })

  # ── Weight validation display ─────────────────────────────────────────────────

  weight_sum <- shiny::reactive({
    input$w_flood + input$w_wildfire + input$w_heat
  })

  output$weight_sum_display <- shiny::renderUI({
    s <- weight_sum()
    cls <- if (s == 100) "weight-sum-ok" else "weight-sum-warn"
    msg <- if (s == 100) "\u2713 Weights sum to 100%" else
           sprintf("\u26a0 Weights sum to %d%% (must be 100%%)", s)
    tags$p(class = cls, msg)
  })

  weights_valid <- shiny::reactive({ weight_sum() == 100 })

  # ── Portfolio preview table ───────────────────────────────────────────────────

  output$portfolio_preview_tbl <- DT::renderDT({
    req(rv$portfolio_df)
    DT::datatable(
      rv$portfolio_df,
      options = list(
        pageLength = 8, scrollX = TRUE,
        dom = "tip",
        columnDefs = list(list(className = "dt-center", targets = "_all"))
      ),
      rownames  = FALSE,
      class     = "compact stripe hover"
    )
  })

  # ── IPCC reference table ──────────────────────────────────────────────────────

  output$ipcc_ref_tbl <- DT::renderDT({
    tbl <- get_ipcc_multipliers() |>
      dplyr::select(
        Scenario       = scenario,
        Dimension      = risk_dimension,
        Multiplier     = multiplier,
        `AR6 Reference` = ar6_source
      ) |>
      dplyr::mutate(
        Scenario  = dplyr::recode(Scenario, "2C" = "2\u00b0C", "4C" = "4\u00b0C"),
        Dimension = stringr::str_to_title(Dimension)
      )

    DT::datatable(
      tbl,
      options  = list(pageLength = 6, dom = "t", scrollX = TRUE),
      rownames = FALSE,
      class    = "compact stripe"
    )
  })

  # ── Run analysis ──────────────────────────────────────────────────────────────

  shiny::observeEvent(input$run_btn, {
    req(rv$portfolio_df)

    if (!weights_valid()) {
      shiny::showNotification(
        "Weights must sum to 100% before running.",
        type = "warning", duration = 5
      )
      return()
    }

    shiny::showNotification(
      "Running analysis\u2026 this may take a minute.",
      id = "running_notif", duration = NULL, type = "message"
    )

    tryCatch({
      results <- score_portfolio_df(
        df              = rv$portfolio_df,
        flood_weight    = input$w_flood    / 100,
        wildfire_weight = input$w_wildfire / 100,
        heat_weight     = input$w_heat     / 100
      )
      rv$results <- results
      shiny::removeNotification("running_notif")
      shiny::showNotification(
        paste0("\u2713 Analysis complete \u2014 ", nrow(results$wide), " assets scored."),
        type = "message", duration = 5
      )
      # Auto-navigate to map
      bslib::nav_select("main_nav", "page_map")
    }, error = function(e) {
      shiny::removeNotification("running_notif")
      shiny::showNotification(
        paste("Analysis failed:", e$message),
        type = "error", duration = 10
      )
    })
  })

  # ── scores_ready flag (used by conditionalPanel in UI) ───────────────────────

  output$scores_ready <- shiny::reactive({ !is.null(rv$results) })
  shiny::outputOptions(output, "scores_ready", suspendWhenHidden = FALSE)

  # ── KPI cards ─────────────────────────────────────────────────────────────────

  active_scores <- shiny::reactive({
    req(rv$results)
    col <- scenario_score_col(input$scenario)
    rv$results$wide |>
      dplyr::mutate(.score = dplyr::coalesce(.data[[col]], composite_score))
  })

  kpi_card_html <- function(value, label, colour = "#1a6b4a") {
    tags$div(
      class = "kpi-card",
      tags$div(class = "kpi-value", style = paste0("color:", colour), value),
      tags$div(class = "kpi-label", label)
    )
  }

  output$kpi_assets <- shiny::renderUI({
    req(rv$results)
    kpi_card_html(nrow(rv$results$wide), "Assets Scored", "#2c3e50")
  })

  output$kpi_mean_score <- shiny::renderUI({
    df <- active_scores()
    kpi_card_html(
      sprintf("%.1f", mean(df$.score, na.rm = TRUE)),
      "Mean Risk Score", "#e67e22"
    )
  })

  output$kpi_critical <- shiny::renderUI({
    df <- active_scores()
    tier_col <- scenario_tier_col(input$scenario)
    n_crit <- if (tier_col %in% names(df)) {
      sum(df[[tier_col]] == "Critical", na.rm = TRUE)
    } else {
      sum(df$.score >= 75, na.rm = TRUE)
    }
    kpi_card_html(n_crit, "Critical Assets", "#e74c3c")
  })

  output$kpi_max_score <- shiny::renderUI({
    df <- active_scores()
    kpi_card_html(
      sprintf("%.1f", max(df$.score, na.rm = TRUE)),
      "Highest Score", "#e74c3c"
    )
  })

  # ════════════════════════════════════════════════════════════════════════════
  # PAGE 2 — Risk Map
  # ════════════════════════════════════════════════════════════════════════════

  map_data <- shiny::reactive({
    req(rv$results)
    df <- rv$results$wide

    score_col <- switch(input$map_score_col,
      "composite"     = scenario_score_col(input$scenario),
      "flood_score"   = "flood_score",
      "wildfire_score"= "wildfire_score",
      "heat_score"    = "heat_score"
    )

    if (!all(c("lat", "lon") %in% names(df))) {
      if (!is.null(rv$results$assets_sf)) {
        coords <- sf::st_drop_geometry(rv$results$assets_sf)
        coords <- dplyr::mutate(
          coords,
          lon = dplyr::coalesce(
            if ("lon" %in% names(coords)) coords$lon else rep(NA_real_, nrow(coords)),
            if ("long" %in% names(coords)) coords$long else rep(NA_real_, nrow(coords)),
            if ("longitude" %in% names(coords)) coords$longitude else rep(NA_real_, nrow(coords))
          ),
          lat = dplyr::coalesce(
            if ("lat" %in% names(coords)) coords$lat else rep(NA_real_, nrow(coords)),
            if ("latitude" %in% names(coords)) coords$latitude else rep(NA_real_, nrow(coords))
          )
        ) |>
          dplyr::select(ticker, lat, lon)
        df <- dplyr::left_join(df, coords, by = "ticker")
      }
    }

    if (!all(c("lat", "lon") %in% names(df))) {
      return(tibble::tibble())
    }
    
    df |>
      dplyr::filter(!is.na(lat), !is.na(lon)) |>
      dplyr::mutate(
        .map_score = dplyr::coalesce(.data[[score_col]], 0),
        .colour    = SCORE_PALETTE(.map_score),
        .tier      = dplyr::case_when(
          .map_score >= 75 ~ "Critical",
          .map_score >= 50 ~ "High",
          .map_score >= 25 ~ "Moderate",
          TRUE             ~ "Low"
        ),
        .popup = paste0(
          "<div style='font-family:Inter,sans-serif;min-width:220px'>",
          "<h5 style='margin:0 0 6px;color:#1a6b4a'>", company, " (", ticker, ")</h5>",
          "<hr style='margin:4px 0'>",
          "<table style='width:100%;font-size:13px'>",
          "<tr><td><b>Composite</b></td><td align='right'>",
            sprintf("%.1f", dplyr::coalesce(composite_score, 0L)), "</td></tr>",
          "<tr><td><b>Flood</b></td><td align='right'>",
            sprintf("%.1f", dplyr::coalesce(flood_score, 0L)), "</td></tr>",
          "<tr><td><b>Wildfire</b></td><td align='right'>",
            sprintf("%.1f", dplyr::coalesce(wildfire_score, 0L)), "</td></tr>",
          "<tr><td><b>Heat Stress</b></td><td align='right'>",
            sprintf("%.1f", dplyr::coalesce(heat_score, 0L)), "</td></tr>",
          "<tr><td><b>Flood Zone</b></td><td align='right'>",
            dplyr::coalesce(flood_zone, "N/A"), "</td></tr>",
          "</table>",
          "<div style='margin-top:8px;text-align:center'>",
          "<span style='background:", TIER_COLOURS[.tier], ";color:",
            ifelse(.tier == "Moderate", "#212529", "#fff"),
            ";padding:3px 12px;border-radius:20px;font-weight:700;font-size:12px'>",
            .tier, "</span></div></div>"
        )
      )
  })

  output$risk_map <- leaflet::renderLeaflet({
    leaflet::leaflet() |>
      leaflet::addProviderTiles(
        leaflet::providers$CartoDB.Positron,
        options = leaflet::providerTileOptions(minZoom = 2)
      ) |>
      leaflet::setView(lng = -96, lat = 38, zoom = 4)
  })

  shiny::observe({
    df <- shiny::req(map_data())

    proxy <- leaflet::leafletProxy("risk_map", data = df)
    proxy |> leaflet::clearMarkers() |> leaflet::clearMarkerClusters()

    if (nrow(df) == 0) return()

    if (input$map_clusters) {
      proxy |>
        leaflet::addCircleMarkers(
          lng         = ~lon, lat = ~lat,
          radius      = 10,
          fillColor   = ~.colour,
          fillOpacity = 0.9,
          color       = "#fff",
          weight      = 2,
          popup       = ~.popup,
          label       = ~paste0(ticker, ": ", round(.map_score, 1)),
          clusterOptions = leaflet::markerClusterOptions()
        )
    } else {
      proxy |>
        leaflet::addCircleMarkers(
          lng         = ~lon, lat = ~lat,
          radius      = ~scales::rescale(.map_score, to = c(8, 18)),
          fillColor   = ~.colour,
          fillOpacity = 0.85,
          color       = "#fff",
          weight      = 2,
          popup       = ~.popup,
          label       = ~paste0(ticker, ": ", round(.map_score, 1)),
          layerId     = ~ticker
        )
    }

    # Add score legend
    proxy |>
      leaflet::addLegend(
        position = "bottomright",
        pal      = SCORE_PALETTE,
        values   = c(0, 100),
        title    = "Risk Score",
        opacity  = 0.85
      )
  })

  # Capture marker click for sidebar detail
  shiny::observeEvent(input$risk_map_marker_click, {
    rv$selected_ticker <- input$risk_map_marker_click$id
  })

  output$map_selected_asset <- shiny::renderUI({
    tkr <- rv$selected_ticker
    if (is.null(tkr) || is.null(rv$results)) {
      return(tags$p(class = "text-muted", "Click a marker to see details."))
    }
    row <- rv$results$wide |> dplyr::filter(ticker == tkr)
    if (nrow(row) == 0) return(NULL)

    score_col <- scenario_score_col(input$scenario)
    score_val <- dplyr::coalesce(row[[score_col]][1], row$composite_score[1])
    tier_col  <- scenario_tier_col(input$scenario)
    tier_val  <- if (tier_col %in% names(row)) row[[tier_col]][1] else row$risk_tier[1]
    tier_cls  <- paste0("score-badge badge-", tolower(tier_val))

    tags$div(
      tags$h6(tags$b(row$company[1]), tags$small(paste0(" (", tkr, ")"))),
      tags$p(
        tags$span(class = tier_cls, tier_val),
        tags$span(style = "margin-left:8px;font-size:1.1rem;font-weight:700",
                  sprintf("%.1f / 100", score_val))
      ),
      tags$table(
        class = "table table-sm table-borderless",
        style = "font-size:12px",
        tags$tbody(
          tags$tr(tags$td("Flood"),    tags$td(tags$b(sprintf("%.1f", dplyr::coalesce(row$flood_score[1],    0))))),
          tags$tr(tags$td("Wildfire"), tags$td(tags$b(sprintf("%.1f", dplyr::coalesce(row$wildfire_score[1], 0))))),
          tags$tr(tags$td("Heat"),     tags$td(tags$b(sprintf("%.1f", dplyr::coalesce(row$heat_score[1],     0))))),
          tags$tr(tags$td("Zone"),     tags$td(tags$b(dplyr::coalesce(row$flood_zone[1], "N/A")))),
          if ("nearest_fire_km" %in% names(row))
            tags$tr(tags$td("Nearest fire"), tags$td(tags$b(sprintf("%.0f km", dplyr::coalesce(row$nearest_fire_km[1], 0)))))
        )
      )
    )
  })

  # ════════════════════════════════════════════════════════════════════════════
  # PAGE 3 — Risk Dashboard
  # ════════════════════════════════════════════════════════════════════════════

  # ── Ranked bar chart ─────────────────────────────────────────────────────────

  output$ranked_bar_chart <- plotly::renderPlotly({
    req(rv$results)
    score_col <- scenario_score_col(input$scenario)
    tier_col  <- scenario_tier_col(input$scenario)

    df <- rv$results$wide |>
      dplyr::mutate(
        .score = dplyr::coalesce(.data[[score_col]], composite_score),
        .tier  = if (tier_col %in% names(rv$results$wide))
                   .data[[tier_col]]
                 else
                   dplyr::case_when(
                     .score >= 75 ~ "Critical", .score >= 50 ~ "High",
                     .score >= 25 ~ "Moderate", TRUE ~ "Low"
                   ),
        ticker = forcats::fct_reorder(ticker, .score)
      )

    colours <- TIER_COLOURS[df$.tier]

    plotly::plot_ly(
      df,
      x           = ~.score,
      y           = ~ticker,
      type        = "bar",
      orientation = "h",
      marker      = list(color = colours, line = list(color = "white", width = 0.5)),
      text        = ~sprintf("%.1f", .score),
      textposition = "outside",
      hovertemplate = paste0(
        "<b>%{y}</b><br>Score: %{x:.1f}<br>",
        "Flood: ", df$flood_score, "<br>",
        "Wildfire: ", df$wildfire_score, "<br>",
        "Heat: ", df$heat_score,
        "<extra></extra>"
      )
    ) |>
      plotly::layout(
        title  = list(text = paste("Risk Ranking —", input$scenario, "Scenario"),
                      font = list(size = 14)),
        xaxis  = list(title = "Composite Risk Score", range = c(0, 110),
                      gridcolor = "#f0f0f0"),
        yaxis  = list(title = "", tickfont = list(size = 11)),
        margin = list(l = 10, r = 60, t = 40, b = 40),
        plot_bgcolor  = "white",
        paper_bgcolor = "white",
        shapes = list(
          list(type = "line", x0 = 25,  x1 = 25,  y0 = -0.5, y1 = nrow(df) - 0.5,
               line = list(color = "#f1c40f", dash = "dot", width = 1.5)),
          list(type = "line", x0 = 50,  x1 = 50,  y0 = -0.5, y1 = nrow(df) - 0.5,
               line = list(color = "#e67e22", dash = "dot", width = 1.5)),
          list(type = "line", x0 = 75,  x1 = 75,  y0 = -0.5, y1 = nrow(df) - 0.5,
               line = list(color = "#e74c3c", dash = "dot", width = 1.5))
        )
      ) |>
      plotly::config(displayModeBar = FALSE)
  })

  # ── Dimension heatmap ────────────────────────────────────────────────────────

  output$dimension_heatmap <- plotly::renderPlotly({
    req(rv$results)
    df <- rv$results$wide |>
      dplyr::select(ticker, flood_score, wildfire_score, heat_score) |>
      dplyr::arrange(dplyr::desc(flood_score + wildfire_score + heat_score))

    z_mat <- as.matrix(dplyr::select(df, -ticker))
    rownames(z_mat) <- df$ticker

    plotly::plot_ly(
      x         = c("Flood", "Wildfire", "Heat Stress"),
      y         = df$ticker,
      z         = z_mat,
      type      = "heatmap",
      colorscale = list(
        list(0,   "#2ecc71"),
        list(0.25, "#f1c40f"),
        list(0.5,  "#e67e22"),
        list(1,   "#e74c3c")
      ),
      zmin      = 0,
      zmax      = 100,
      text      = round(z_mat, 1),
      texttemplate = "%{text}",
      hovertemplate = "<b>%{y}</b> — %{x}<br>Score: %{z:.1f}<extra></extra>",
      colorbar  = list(title = "Score", len = 0.8)
    ) |>
      plotly::layout(
        title  = list(text = "Risk by Dimension", font = list(size = 14)),
        xaxis  = list(title = "", side = "top"),
        yaxis  = list(title = "", tickfont = list(size = 11)),
        margin = list(l = 10, r = 10, t = 60, b = 10),
        plot_bgcolor  = "white",
        paper_bgcolor = "white"
      ) |>
      plotly::config(displayModeBar = FALSE)
  })

  # ── Scenario comparison chart ─────────────────────────────────────────────────

  output$scenario_comparison_chart <- plotly::renderPlotly({
    req(rv$results)

    df_long <- rv$results$long |>
      dplyr::filter(risk_dimension == "composite") |>
      dplyr::mutate(
        ticker   = forcats::fct_reorder(ticker, score[scenario == "4°C"],
                                        .fun = max, .desc = TRUE),
        scenario = factor(scenario, levels = SCENARIO_LEVELS)
      )

    colours <- c("Baseline" = "#2166AC", "2°C" = "#F4A582", "4°C" = "#D6604D")

    plotly::plot_ly(df_long, x = ~scenario, y = ~score, color = ~scenario,
                    colors = colours, type = "scatter", mode = "lines+markers",
                    split = ~ticker,
                    line   = list(width = 2),
                    marker = list(size = 8),
                    text   = ~paste0(ticker, "<br>", scenario, ": ", round(score, 1)),
                    hovertemplate = "%{text}<extra></extra>") |>
      plotly::layout(
        title  = list(text = "Composite Score by Warming Scenario",
                      font = list(size = 14)),
        xaxis  = list(title = "Scenario", categoryorder = "array",
                      categoryarray = SCENARIO_LEVELS),
        yaxis  = list(title = "Composite Risk Score", range = c(0, 105),
                      gridcolor = "#f0f0f0"),
        legend = list(title = list(text = "Ticker"), orientation = "v"),
        margin = list(l = 10, r = 10, t = 40, b = 40),
        plot_bgcolor  = "white",
        paper_bgcolor = "white"
      ) |>
      plotly::config(displayModeBar = FALSE)
  })

  # ── Full scores table ─────────────────────────────────────────────────────────

  output$scores_table <- DT::renderDT({
    req(rv$results)

    display_cols <- c("company", "ticker",
                      "flood_score", "wildfire_score", "heat_score",
                      "composite_score", "risk_tier",
                      "composite_score_2c", "composite_score_4c")
    present <- intersect(display_cols, names(rv$results$wide))

    tbl <- rv$results$wide |>
      dplyr::select(dplyr::all_of(present)) |>
      dplyr::arrange(dplyr::desc(composite_score)) |>
      dplyr::rename_with(~ stringr::str_replace_all(., "_", " ") |>
                           stringr::str_to_title())

    DT::datatable(
      tbl,
      options = list(
        pageLength = 10, scrollX = TRUE,
        dom = "tip",
        columnDefs = list(list(className = "dt-center", targets = 2:ncol(tbl)))
      ),
      rownames = FALSE,
      class    = "compact stripe hover"
    ) |>
      DT::formatRound(columns = which(sapply(tbl, is.numeric)), digits = 1) |>
      DT::formatStyle(
        "Risk Tier",
        backgroundColor = DT::styleEqual(
          c("Low", "Moderate", "High", "Critical"),
          c("#d4edda", "#fff3cd", "#fde8d0", "#f8d7da")
        ),
        fontWeight = "bold"
      )
  })

  # ════════════════════════════════════════════════════════════════════════════
  # PAGE 4 — Report Export
  # ════════════════════════════════════════════════════════════════════════════

  output$report_preview <- shiny::renderUI({
    if (is.null(rv$results)) {
      return(
        bslib::card(
          bslib::card_body(
            class = "text-center text-muted py-5",
            bsicons::bs_icon("exclamation-circle", size = "2em"),
            tags$p("Run the analysis first (Page 1) to enable report generation.")
          )
        )
      )
    }

    score_col <- scenario_score_col(input$scenario)
    tier_col  <- scenario_tier_col(input$scenario)
    df        <- rv$results$wide

    n_assets   <- nrow(df)
    mean_score <- mean(dplyr::coalesce(df[[score_col]], df$composite_score), na.rm = TRUE)
    n_critical <- sum(dplyr::coalesce(df[[score_col]], df$composite_score) >= 75, na.rm = TRUE)
    top_asset  <- df$company[which.max(dplyr::coalesce(df[[score_col]], df$composite_score))]

    tags$div(
      tags$h4(input$report_title, style = "color:#1a6b4a;font-weight:700"),
      if (nchar(input$report_author) > 0)
        tags$p(tags$em(input$report_author), class = "text-muted"),
      tags$p(tags$small(format(Sys.Date(), "%B %d, %Y"), class = "text-muted")),
      tags$hr(),
      tags$h5("Executive Summary"),
      tags$p(sprintf(
        "This report presents the climate physical risk assessment for a portfolio of %d assets
         under the %s warming scenario. The mean composite risk score is %.1f/100.
         %d asset(s) are classified as Critical risk. The highest-risk asset is %s.",
        n_assets, input$scenario, mean_score, n_critical, top_asset
      )),
      tags$h5("Scenario Multipliers Applied"),
      tags$table(
        class = "table table-sm table-bordered",
        style = "font-size:13px",
        tags$thead(tags$tr(
          tags$th("Dimension"), tags$th("2°C"), tags$th("4°C"), tags$th("AR6 Source")
        )),
        tags$tbody(
          tags$tr(tags$td("Flood"),    tags$td("×1.4"), tags$td("×2.0"),
                  tags$td("WGI Box 11.1 / SPM B.3")),
          tags$tr(tags$td("Wildfire"), tags$td("×1.5"), tags$td("×2.8"),
                  tags$td("WGII Ch.14.5.1 / Table 14.3")),
          tags$tr(tags$td("Heat"),     tags$td("×1.6"), tags$td("×3.2"),
                  tags$td("WGI Ch.11.3 / SPM B.3"))
        )
      ),
      tags$p(
        class = "text-muted",
        style = "font-size:12px",
        "Full PDF report includes all charts, data tables, and methodology notes."
      )
    )
  })

  # ── CSV download ──────────────────────────────────────────────────────────────

  output$download_csv <- shiny::downloadHandler(
    filename = function() {
      paste0("climate_risk_scores_", format(Sys.Date(), "%Y%m%d"), ".csv")
    },
    content = function(file) {
      req(rv$results)
      readr::write_csv(rv$results$wide, file)
    }
  )

  # ── PDF report download ───────────────────────────────────────────────────────

  output$download_report <- shiny::downloadHandler(
    filename = function() {
      paste0("climate_risk_report_", format(Sys.Date(), "%Y%m%d"), ".pdf")
    },
    content = function(file) {
      req(rv$results)

      shiny::showNotification(
        "Rendering PDF report\u2026",
        id = "pdf_notif", duration = NULL, type = "message"
      )

      # Write scores to a temp CSV for the Quarto template to read
      tmp_scores <- tempfile(fileext = ".csv")
      readr::write_csv(rv$results$wide, tmp_scores)

      tmp_long <- tempfile(fileext = ".csv")
      readr::write_csv(rv$results$long, tmp_long)

      params <- list(
        report_title    = input$report_title,
        report_author   = input$report_author,
        scores_csv      = tmp_scores,
        long_csv        = tmp_long,
        scenario        = input$scenario,
        flood_weight    = input$w_flood,
        wildfire_weight = input$w_wildfire,
        heat_weight     = input$w_heat,
        sections        = input$report_sections
      )

      qmd_template <- here::here("app", "report_template.qmd")

      tryCatch({
        out_pdf <- quarto::quarto_render(
          input         = qmd_template,
          output_format = "pdf",
          execute_params = params,
          quiet          = TRUE
        )
        # quarto_render writes next to the .qmd; move to download location
        rendered_path <- sub("\\.qmd$", ".pdf", qmd_template)
        if (file.exists(rendered_path)) {
          file.copy(rendered_path, file, overwrite = TRUE)
          file.remove(rendered_path)
        }
        shiny::removeNotification("pdf_notif")
      }, error = function(e) {
        shiny::removeNotification("pdf_notif")
        shiny::showNotification(
          paste("PDF render failed:", e$message,
                "\nTip: ensure Quarto and a LaTeX engine (tinytex) are installed."),
          type = "error", duration = 12
        )
        # Fallback: write a plain CSV instead
        readr::write_csv(rv$results$wide, file)
      })
    }
  )
}
