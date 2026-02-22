# Climate Risk Portfolio Analyzer

An end-to-end climate risk analytics platform that scores portfolio assets against
physical climate hazards (flood, wildfire, heat stress), applies IPCC AR6 warming
scenarios, and publishes results in a professional Shiny dashboard and PDF report.

**Motivation:** give investors, analysts, and risk teams a transparent, defensible
framework for understanding climate exposure using authoritative public datasets.

![Dashboard Screenshot](docs/screenshots/dashboard.png)

> Add a screenshot at `docs/screenshots/dashboard.png` once you run the app locally.

## Project Structure

```
climate_ledger/
├── R/
│   ├── utils.R                  # Shared helpers (logging, HTTP, file I/O)
│   ├── ingest_fema_flood.R      # FEMA National Flood Hazard Layer
│   ├── ingest_nasa_firms.R      # NASA FIRMS wildfire detections
│   ├── ingest_noaa_climate.R    # NOAA temperature anomalies + CDO stations
│   ├── ingest_financial.R       # Yahoo Finance prices + FRED macro data
│   ├── run_pipeline.R           # Master ingestion pipeline runner
│   ├── geocode_portfolio.R      # Load portfolio CSV + geocode addresses
│   ├── score_flood_risk.R       # FEMA zone overlay → flood score 0–100
│   ├── score_wildfire_risk.R    # FIRMS proximity + frequency → wildfire score 0–100
│   ├── score_heat_stress.R      # NOAA anomaly + trend → heat score 0–100
│   ├── score_composite.R        # Weighted composite score + risk tier
│   ├── score_portfolio.R        # Master scoring runner (CLI + interactive)
│   ├── financial_exposure.R     # Market cap via tidyquant → financial weights + adjusted scores
│   ├── scenario_modeling.R      # IPCC AR6 2°C / 4°C multipliers → scenario comparison table
│   ├── visualize_scenarios.R    # ggplot2 charts: divergence, heatmap, bubble, bar
│   └── run_full_analysis.R      # Master end-to-end runner (scoring + finance + scenarios)
├── data/
│   ├── portfolio_sample.csv     # Sample portfolio input (12 climate-exposed companies)
│   ├── raw/                     # Downloaded source files (gitignored)
│   └── processed/               # Cleaned outputs: .gpkg, .csv (gitignored)
├── app/
│   ├── app.R                    # Shiny entry point (shiny::runApp("app"))
│   ├── global.R                 # Shared state, package loads, scoring wrapper
│   ├── ui.R                     # bslib Bootstrap 5 UI — 4 nav pages
│   ├── server.R                 # Reactive server logic
│   └── report_template.qmd     # Quarto PDF report template
├── reports/                     # Chart PNGs and generated PDFs
├── setup.R                      # One-time renv + package installation
├── .env.example                 # API key template — copy to .env
├── .env                         # Your API keys (gitignored, never commit)
└── renv.lock                    # Reproducible package snapshot
```

## Quick Start

### 1. Clone and open the project

```r
# Open climate_ledger.Rproj in RStudio, then:
source("setup.R")   # installs renv + all packages, writes renv.lock
```

### 2. Configure API keys

```bash
cp .env.example .env
# Edit .env and fill in your keys (see table below)
```

### 3. Run the full ingestion pipeline

```r
source(here::here("R", "run_pipeline.R"))
# or from the terminal:
# Rscript R/run_pipeline.R
```

### 4. Launch the Shiny dashboard

```r
shiny::runApp("app", launch.browser = TRUE)
# or from the terminal:
# Rscript -e "shiny::runApp('app', launch.browser=TRUE)"
```

The dashboard has four pages:
- **Portfolio Input** — upload CSV or use demo, set weights + scenario, run analysis
- **Risk Map** — interactive Leaflet map, colour-coded markers, click for full breakdown
- **Risk Dashboard** — ranked bar chart, dimension heatmap, scenario comparison (Plotly)
- **Report Export** — download Quarto-generated PDF or raw scores CSV

### 5. Generate a PDF report

```r
quarto::quarto_render(
  "app/report_template.qmd",
  execute_params = list(
    scores_csv = "data/processed/portfolio_risk_scores.csv",
    long_csv   = "data/processed/scenario_comparison_long.csv",
    scenario   = "Baseline",
    report_author = "Your Name"
  )
)
```

### 6. Run the full analysis (scoring + financial exposure + scenarios + charts)

```r
source(here::here("R", "run_full_analysis.R"))
results <- run_full_analysis()

# Custom weights (must sum to 1.0):
results <- run_full_analysis(flood_weight = 0.5, wildfire_weight = 0.3, heat_weight = 0.2)

# From the terminal:
# Rscript R/run_full_analysis.R flood=0.5 wildfire=0.3 heat=0.2
```

Or run just the physical scoring step:
```r
source(here::here("R", "score_portfolio.R"))
results <- run_risk_scoring()
```

Outputs written to `data/processed/` and `reports/`:
- `portfolio_risk_scores.csv` — physical risk scores per asset
- `portfolio_full_analysis.csv` — complete table: physical + financial + all scenarios
- `portfolio_full_analysis.gpkg` — spatial GeoPackage
- `reports/scenario_divergence.png` — line/ribbon chart per asset across scenarios
- `reports/risk_dimension_heatmap.png` — flood/wildfire/heat × scenario heatmap
- `reports/financial_exposure_bubble.png` — risk vs. portfolio weight bubble chart
- `reports/scenario_bar_comparison.png` — grouped bar chart, all scenarios

## Data Sources

| Source | Script | Output | API Key Required |
|---|---|---|---|
| FEMA National Flood Hazard Layer | `ingest_fema_flood.R` | `data/processed/fema_flood.gpkg` | No |
| NASA FIRMS Wildfire Detections | `ingest_nasa_firms.R` | `data/processed/nasa_firms_wildfire.gpkg` | Yes — `FIRMS_MAP_KEY` |
| NOAA Global Temp Anomaly | `ingest_noaa_climate.R` | `data/processed/noaa_global_temp_anomaly.csv` | No |
| NOAA CDO Station Observations | `ingest_noaa_climate.R` | `data/processed/noaa_climate_stations.gpkg` | Yes — `CDO_TOKEN` |
| Yahoo Finance (equity prices) | `ingest_financial.R` | `data/processed/financial/portfolio_panel.csv` | No |
| FRED (macro indicators) | `ingest_financial.R` | `data/processed/financial/fred_macro.csv` | Yes — `FRED_API_KEY` |

## API Key Registration

| Key | Registration URL |
|---|---|
| `FIRMS_MAP_KEY` | https://firms.modaps.eosdis.nasa.gov/api/map_key/ |
| `CDO_TOKEN` | https://www.ncdc.noaa.gov/cdo-web/token |
| `FRED_API_KEY` | https://fred.stlouisfed.org/docs/api/api_key.html |

All three are **free** with no usage fees.

## Packages

| Package | Purpose |
|---|---|
| `sf` | Spatial vector data (read/write GeoPackages, CRS handling) |
| `terra` | Raster spatial data |
| `httr2` | HTTP requests with retry logic |
| `readr` | Fast CSV reading/writing |
| `dplyr` / `tidyr` / `purrr` | Data manipulation and functional programming |
| `stringr` / `forcats` | String handling and factor ordering |
| `janitor` | Column name cleaning |
| `here` | Reproducible project-relative paths |
| `fs` | File system operations |
| `lubridate` | Date arithmetic |
| `tidygeocoder` | Address geocoding (arcgis + osm fallback) |
| `tidyquant` | Market cap and financial fundamentals via Yahoo Finance |
| `ggplot2` | Scenario visualization charts |
| `scales` / `ggrepel` | Chart formatting and non-overlapping labels |
| `renv` | Reproducible package environment |

## Scenario Modeling

IPCC AR6 multipliers applied to each physical risk dimension:

| Risk Dimension | 2°C Multiplier | 4°C Multiplier | AR6 Source |
|---|---|---|---|
| Flood | ×1.4 | ×2.0 | WGI Box 11.1 / SPM B.3 — heavy precip frequency |
| Wildfire | ×1.5 | ×2.8 | WGII Ch.14.5.1 / Table 14.3 — fire weather + burned area |
| Heat Stress | ×1.6 | ×3.2 | WGI Ch.11.3 / SPM B.3 — hot extreme frequency |

Scores are capped at 100 after multiplier application. Composite scenario scores are recomputed from scaled components using the same user-specified weights.

## Financial Exposure

Market capitalisation is pulled via `tidyquant::tq_get(ticker, get = "key.stats")`.

**Financial Exposure Weight** = `market_cap_i / sum(market_cap_all)`

**Climate-Adjusted Risk Score** = `composite_score × financial_weight × N`

Multiplying by N (number of assets) re-centres the scale so an average-weight asset gets `adjusted = composite`. High-concentration assets are amplified; small positions are discounted. Result is capped at 100.

## Restoring the Environment

On a new machine or after cloning:

```r
install.packages("renv")
renv::restore()   # installs exact package versions from renv.lock
```

## Processed Spatial Data

All spatial outputs are stored as **GeoPackages** (`.gpkg`) in `data/processed/`.
GeoPackages are a single-file, open-standard format that supports multiple layers,
large datasets, and all CRS definitions — preferred over Shapefiles.

Read them back with:

```r
library(sf)
floods <- sf::st_read("data/processed/fema_flood.gpkg", layer = "flood_hazard_zones")
fires  <- sf::st_read("data/processed/nasa_firms_wildfire.gpkg", layer = "fire_detections")
```

## Methodology

See **[methodology.md](methodology.md)** for full scoring formulas, data handling,
and IPCC AR6 scenario assumptions.

## Deploy to shinyapps.io

Install rsconnect and authenticate:

```r
rsconnect::setAccountInfo(
  name   = "<your-account>",
  token  = "<your-token>",
  secret = "<your-secret>"
)
```

Deploy the app:

```r
rsconnect::deployApp(
  appDir = "app",
  appName = "climate-risk-portfolio"
)
```

If you want me to deploy it for you, share your **shinyapps.io** account name,
token, and secret (I won’t commit them anywhere).
