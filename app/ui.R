# app/ui.R
# Shiny UI — bslib Bootstrap 5, professional dark-accented theme

ui <- bslib::page_navbar(
  title = tags$span(
    tags$img(src = "logo.svg", height = "28px", style = "margin-right:8px;"),
    APP_TITLE
  ),
  theme = bslib::bs_theme(
    version    = 5,
    bootswatch = "flatly",
    primary    = "#1a6b4a",
    secondary  = "#2c3e50",
    bg         = "#f8f9fa",
    fg         = "#212529",
    base_font  = bslib::font_google("Inter"),
    code_font  = bslib::font_google("JetBrains Mono")
  ),
  fillable   = FALSE,
  id         = "main_nav",
  lang       = "en",

  # ── Custom CSS ───────────────────────────────────────────────────────────────
  header = tags$head(
    tags$style(HTML("
      .navbar-brand img { filter: brightness(0) invert(1); }
      .card { border: none; box-shadow: 0 2px 8px rgba(0,0,0,.08); border-radius: 10px; }
      .card-header { font-weight: 600; font-size: .9rem; letter-spacing: .03em;
                     text-transform: uppercase; background: #f1f3f5; border-bottom: 1px solid #dee2e6; }
      .score-badge { display:inline-block; padding:3px 10px; border-radius:20px;
                     font-weight:700; font-size:.85rem; color:#fff; }
      .badge-low      { background:#2ecc71; }
      .badge-moderate { background:#f1c40f; color:#212529; }
      .badge-high     { background:#e67e22; }
      .badge-critical { background:#e74c3c; }
      .kpi-card { text-align:center; padding: 1rem .5rem; }
      .kpi-value { font-size:2rem; font-weight:800; line-height:1.1; }
      .kpi-label { font-size:.78rem; color:#6c757d; text-transform:uppercase; letter-spacing:.05em; }
      .weight-sum-ok   { color: #2ecc71; font-weight:600; }
      .weight-sum-warn { color: #e74c3c; font-weight:600; }
      .sidebar-panel { background:#fff; border-radius:10px;
                       box-shadow:0 2px 8px rgba(0,0,0,.08); padding:1rem; }
      .leaflet-container { border-radius: 10px; }
      #run_btn { width:100%; font-weight:600; }
      .shiny-notification { border-radius: 8px; }
    "))
  ),

  # ════════════════════════════════════════════════════════════════════════════
  # PAGE 1 — Portfolio Input
  # ════════════════════════════════════════════════════════════════════════════
  bslib::nav_panel(
    title = tagList(bsicons::bs_icon("upload"), " Portfolio Input"),
    value = "page_input",

    bslib::layout_sidebar(
      fillable = FALSE,

      # ── Sidebar ─────────────────────────────────────────────────────────────
      sidebar = bslib::sidebar(
        width = 320,
        open  = TRUE,

        # Data source
        bslib::card(
          bslib::card_header(tagList(bsicons::bs_icon("database"), " Data Source")),
          bslib::card_body(
            shiny::radioButtons(
              "data_source", label = NULL,
              choices  = c("Use demo portfolio" = "demo",
                           "Upload my own CSV"  = "upload"),
              selected = "demo"
            ),
            shiny::conditionalPanel(
              condition = "input.data_source == 'upload'",
              shiny::fileInput(
                "portfolio_file", "Upload Portfolio CSV",
                accept      = ".csv",
                placeholder = "company, ticker, address / lat, lon"
              )
            )
          )
        ),

        # Risk weights
        bslib::card(
          bslib::card_header(tagList(bsicons::bs_icon("sliders"), " Risk Weights")),
          bslib::card_body(
            shiny::sliderInput("w_flood",    "Flood Risk",    0, 100, 40, step = 5, post = "%"),
            shiny::sliderInput("w_wildfire", "Wildfire Risk", 0, 100, 35, step = 5, post = "%"),
            shiny::sliderInput("w_heat",     "Heat Stress",   0, 100, 25, step = 5, post = "%"),
            shiny::uiOutput("weight_sum_display")
          )
        ),

        # Scenario selector
        bslib::card(
          bslib::card_header(tagList(bsicons::bs_icon("thermometer-half"), " Warming Scenario")),
          bslib::card_body(
            shiny::selectInput(
              "scenario", label = NULL,
              choices  = SCENARIO_LEVELS,
              selected = "Baseline"
            ),
            shiny::helpText(
              "Scenario multipliers from IPCC AR6 WGI/WGII (2021/2022)."
            )
          )
        ),

        shiny::actionButton(
          "run_btn", "Run Analysis",
          icon  = shiny::icon("play-circle"),
          class = "btn-primary mt-2"
        )
      ),

      # ── Main panel ──────────────────────────────────────────────────────────
      bslib::layout_columns(
        col_widths = 12,

        # Preview table
        bslib::card(
          bslib::card_header(tagList(bsicons::bs_icon("table"), " Portfolio Preview")),
          bslib::card_body(
            DT::DTOutput("portfolio_preview_tbl", height = "320px")
          )
        ),

        # KPI row — shown after scoring
        shiny::conditionalPanel(
          condition = "output.scores_ready",
          bslib::layout_columns(
            col_widths = c(3, 3, 3, 3),
            bslib::card(class = "kpi-card",
              bslib::card_body(
                shiny::uiOutput("kpi_assets")
              )
            ),
            bslib::card(class = "kpi-card",
              bslib::card_body(
                shiny::uiOutput("kpi_mean_score")
              )
            ),
            bslib::card(class = "kpi-card",
              bslib::card_body(
                shiny::uiOutput("kpi_critical")
              )
            ),
            bslib::card(class = "kpi-card",
              bslib::card_body(
                shiny::uiOutput("kpi_max_score")
              )
            )
          )
        ),

        # IPCC multiplier reference
        bslib::card(
          bslib::card_header(tagList(bsicons::bs_icon("info-circle"), " IPCC AR6 Scenario Multipliers")),
          bslib::card_body(
            DT::DTOutput("ipcc_ref_tbl", height = "200px")
          )
        )
      )
    )
  ),

  # ════════════════════════════════════════════════════════════════════════════
  # PAGE 2 — Risk Map
  # ════════════════════════════════════════════════════════════════════════════
  bslib::nav_panel(
    title = tagList(bsicons::bs_icon("map"), " Risk Map"),
    value = "page_map",

    bslib::layout_sidebar(
      fillable = TRUE,
      height   = "calc(100vh - 70px)",

      sidebar = bslib::sidebar(
        width = 260,
        open  = TRUE,

        bslib::card(
          bslib::card_header("Map Controls"),
          bslib::card_body(
            shiny::selectInput(
              "map_score_col", "Colour markers by",
              choices = c(
                "Composite Score"  = "composite",
                "Flood Score"      = "flood_score",
                "Wildfire Score"   = "wildfire_score",
                "Heat Stress Score"= "heat_score"
              )
            ),
            shiny::checkboxInput("map_clusters", "Cluster markers", value = FALSE),
            shiny::hr(),
            shiny::h6("Risk Tier Legend", class = "text-muted"),
            tags$div(
              tags$span(class = "score-badge badge-low",      "Low"),      tags$br(),
              tags$span(class = "score-badge badge-moderate", "Moderate"), tags$br(),
              tags$span(class = "score-badge badge-high",     "High"),     tags$br(),
              tags$span(class = "score-badge badge-critical", "Critical")
            )
          )
        ),

        bslib::card(
          bslib::card_header("Selected Asset"),
          bslib::card_body(
            shiny::uiOutput("map_selected_asset")
          )
        )
      ),

      bslib::card(
        full_screen = TRUE,
        bslib::card_body(
          padding = 0,
          leaflet::leafletOutput("risk_map", height = "100%", width = "100%")
        )
      )
    )
  ),

  # ════════════════════════════════════════════════════════════════════════════
  # PAGE 3 — Risk Dashboard
  # ════════════════════════════════════════════════════════════════════════════
  bslib::nav_panel(
    title = tagList(bsicons::bs_icon("bar-chart-line"), " Risk Dashboard"),
    value = "page_dashboard",

    bslib::layout_columns(
      col_widths = c(7, 5),
      row_heights = c(1, 1),

      # Ranked bar chart
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(tagList(bsicons::bs_icon("bar-chart"), " Asset Risk Ranking")),
        bslib::card_body(
          plotly::plotlyOutput("ranked_bar_chart", height = "380px")
        )
      ),

      # Heatmap table
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(tagList(bsicons::bs_icon("grid-3x3"), " Risk Dimension Heatmap")),
        bslib::card_body(
          plotly::plotlyOutput("dimension_heatmap", height = "380px")
        )
      ),

      # Scenario comparison chart — full width
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(tagList(bsicons::bs_icon("graph-up-arrow"), " Scenario Comparison: Baseline vs 2°C vs 4°C")),
        bslib::card_body(
          plotly::plotlyOutput("scenario_comparison_chart", height = "380px")
        )
      ),

      # Scores data table
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(tagList(bsicons::bs_icon("table"), " Full Scores Table")),
        bslib::card_body(
          DT::DTOutput("scores_table", height = "380px")
        )
      )
    )
  ),

  # ════════════════════════════════════════════════════════════════════════════
  # PAGE 4 — Report Export
  # ════════════════════════════════════════════════════════════════════════════
  bslib::nav_panel(
    title = tagList(bsicons::bs_icon("file-earmark-pdf"), " Report Export"),
    value = "page_report",

    bslib::layout_columns(
      col_widths = c(4, 8),

      # Controls
      bslib::card(
        bslib::card_header(tagList(bsicons::bs_icon("gear"), " Report Options")),
        bslib::card_body(
          shiny::textInput(
            "report_title", "Report Title",
            value = "Climate Risk Portfolio Analysis"
          ),
          shiny::textInput(
            "report_author", "Author / Organisation",
            value = ""
          ),
          shiny::checkboxGroupInput(
            "report_sections", "Include Sections",
            choices = c(
              "Executive Summary"        = "exec_summary",
              "Portfolio Overview"       = "portfolio_overview",
              "Risk Score Details"       = "risk_details",
              "Scenario Analysis"        = "scenarios",
              "IPCC Methodology Notes"   = "methodology"
            ),
            selected = c("exec_summary", "portfolio_overview",
                         "risk_details", "scenarios", "methodology")
          ),
          shiny::hr(),
          shiny::downloadButton(
            "download_report", "Download PDF Report",
            class = "btn-primary w-100",
            icon  = shiny::icon("file-pdf")
          ),
          shiny::br(), shiny::br(),
          shiny::downloadButton(
            "download_csv", "Download Scores CSV",
            class = "btn-outline-secondary w-100",
            icon  = shiny::icon("file-csv")
          )
        )
      ),

      # Preview
      bslib::card(
        bslib::card_header(tagList(bsicons::bs_icon("eye"), " Report Preview")),
        bslib::card_body(
          shiny::uiOutput("report_preview")
        )
      )
    )
  ),

  # ── Footer nav items ─────────────────────────────────────────────────────────
  bslib::nav_spacer(),
  bslib::nav_item(
    tags$a(
      href   = "https://www.ipcc.ch/report/ar6/wg1/",
      target = "_blank",
      class  = "nav-link text-muted",
      tagList(bsicons::bs_icon("box-arrow-up-right"), " IPCC AR6")
    )
  )
)
