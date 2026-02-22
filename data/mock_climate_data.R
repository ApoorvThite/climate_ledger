# Generate realistic mock climate data for the detailed portfolio
# This creates synthetic but plausible flood zones, wildfire detections, and temperature anomalies

library(sf)
library(dplyr)
library(readr)
library(here)
library(purrr)
library(tidygeocoder)

source(here("R", "utils.R"))

# Read the detailed portfolio
portfolio <- readr::read_csv(here("data", "portfolio_detailed.csv"), show_col_types = FALSE)

# Geocode it first
portfolio_geo <- portfolio %>%
  tidygeocoder::geocode(address, method = "arcgis", verbose = TRUE) %>%
  filter(!is.na(lat), !is.na(long)) %>%
  rename(lon = long)

cat(sprintf("Geocoded %d / %d assets\n", nrow(portfolio_geo), nrow(portfolio)))

# ── 1. MOCK FLOOD ZONES ────────────────────────────────────────────────────────

# Create realistic flood zone assignments based on geography
flood_zones <- portfolio_geo %>%
  mutate(
    flood_zone = case_when(
      # Coastal/hurricane states - high risk
      grepl("FL|LA|TX|NC|SC|GA|NJ|NY", address) ~ sample(c("AE", "AE", "VE", "X", "A"), 1, prob = c(0.3, 0.3, 0.2, 0.15, 0.05)),
      # California coastal
      grepl("CA", address) & grepl("San Francisco|San Diego|Los Angeles", address) ~ sample(c("AE", "X", "A"), 1, prob = c(0.4, 0.4, 0.2)),
      # Inland low risk
      grepl("IL|OH|MI|IN|MN|WI|AZ|NV", address) ~ sample(c("X", "C", "B"), 1, prob = c(0.7, 0.2, 0.1)),
      # Default moderate
      TRUE ~ sample(c("X", "AE", "A"), 1, prob = c(0.6, 0.25, 0.15))
    )
  ) %>%
  select(company, ticker, lat, lon, flood_zone)

# Create spatial flood zone layer
flood_sf <- flood_zones %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4326) %>%
  st_buffer(dist = 0.01) %>%  # ~1km buffer
  mutate(
    FLD_ZONE = flood_zone,
    ZONE_SUBTY = case_when(
      flood_zone == "VE" ~ "COASTAL FLOOD WITH VELOCITY HAZARD",
      flood_zone == "AE" ~ "1% ANNUAL CHANCE FLOOD",
      flood_zone == "A" ~ "1% ANNUAL CHANCE FLOOD (NO BFE)",
      flood_zone == "X" ~ "0.2% ANNUAL CHANCE FLOOD",
      TRUE ~ "MINIMAL FLOOD HAZARD"
    )
  )

ensure_dir(processed_dir())
st_write(flood_sf, processed_dir("fema_flood.gpkg"), 
         layer = "flood_hazard_zones", delete_dsn = TRUE, quiet = TRUE)
cat("✓ Created mock FEMA flood zones\n")

# ── 2. MOCK WILDFIRE DETECTIONS ────────────────────────────────────────────────

# Generate fire detections near high-risk locations (CA, TX, Western states)
set.seed(42)
fire_locations <- portfolio_geo %>%
  filter(grepl("CA|TX|AZ|NV|OR|WA|CO|NM", address)) %>%
  select(lat, lon)

# Create multiple fire detections around each location
fires <- map_dfr(1:nrow(fire_locations), function(i) {
  n_fires <- sample(5:50, 1)  # Random number of fires per location
  tibble(
    latitude = fire_locations$lat[i] + rnorm(n_fires, 0, 0.5),  # Within ~50km
    longitude = fire_locations$lon[i] + rnorm(n_fires, 0, 0.5),
    brightness = runif(n_fires, 300, 400),
    confidence = sample(c("nominal", "high"), n_fires, replace = TRUE, prob = c(0.3, 0.7)),
    acq_date = sample(seq(Sys.Date() - 365, Sys.Date() - 1, by = "day"), n_fires, replace = TRUE),
    frp = runif(n_fires, 1, 100)
  )
})

fires_sf <- fires %>%
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326) %>%
  mutate(
    ACQ_DATE = as.character(acq_date),
    BRIGHTNESS = brightness,
    CONFIDENCE = confidence,
    FRP = frp
  ) %>%
  select(ACQ_DATE, BRIGHTNESS, CONFIDENCE, FRP, geometry)

st_write(fires_sf, processed_dir("nasa_firms_wildfire.gpkg"),
         layer = "fire_detections", delete_dsn = TRUE, quiet = TRUE)
cat(sprintf("✓ Created %d mock wildfire detections\n", nrow(fires)))

# ── 3. MOCK NOAA TEMPERATURE DATA ──────────────────────────────────────────────

# Global temperature anomaly time series (realistic trend)
years <- 1880:2024
anomaly_df <- tibble(
  year = years,
  month = rep(1:12, length.out = length(years)),
  date = as.Date(paste(year, month, "01", sep = "-")),
  # Realistic warming trend: ~1.2°C since 1880
  anomaly_c = 0.6 * sin(2 * pi * (year - 1880) / 60) + 
              0.015 * (year - 1880) + 
              rnorm(length(years), 0, 0.15),
  anomaly_5yr_smooth = NA_real_,
  anomaly_10yr_smooth = NA_real_,
  anomaly_20yr_smooth = NA_real_
) %>%
  arrange(date)

# Add smoothed values
anomaly_df <- anomaly_df %>%
  mutate(
    anomaly_5yr_smooth = zoo::rollmean(anomaly_c, k = 60, fill = NA, align = "center"),
    anomaly_10yr_smooth = zoo::rollmean(anomaly_c, k = 120, fill = NA, align = "center"),
    anomaly_20yr_smooth = zoo::rollmean(anomaly_c, k = 240, fill = NA, align = "center")
  )

write_csv(anomaly_df, processed_dir("noaa_global_temp_anomaly.csv"))
cat("✓ Created mock global temperature anomaly data\n")

# Station-level temperature observations
stations <- portfolio_geo %>%
  mutate(
    station_id = paste0("GHCND:US", row_number(), sprintf("%06d", sample(100000:999999, n()))),
    # Assign realistic anomalies based on geography
    heat_anomaly_c = case_when(
      grepl("AZ|NV|TX|FL", address) ~ runif(n(), 1.5, 3.0),  # Hot states
      grepl("CA", address) ~ runif(n(), 1.2, 2.5),
      grepl("NY|NJ|CT|MA", address) ~ runif(n(), 0.8, 1.8),
      TRUE ~ runif(n(), 0.5, 1.5)
    ),
    # Warming trends (°C per decade)
    heat_trend_c_per_decade = case_when(
      grepl("AZ|NV|TX|FL|CA", address) ~ runif(n(), 0.3, 0.6),
      TRUE ~ runif(n(), 0.2, 0.4)
    ),
    name = paste(company, "Station"),
    elevation = runif(n(), 0, 500),
    datacoverage = runif(n(), 0.85, 1.0)
  ) %>%
  select(station_id = station_id, name, latitude = lat, longitude = lon,
         elevation, datacoverage, heat_anomaly_c, heat_trend_c_per_decade)

stations_sf <- stations %>%
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326)

st_write(stations_sf, processed_dir("noaa_climate_stations.gpkg"),
         layer = "heat_observations", delete_dsn = TRUE, quiet = TRUE)
cat(sprintf("✓ Created %d mock NOAA weather stations\n", nrow(stations)))

# ── 4. SAVE GEOCODED PORTFOLIO ─────────────────────────────────────────────────

write_csv(portfolio_geo, here("data", "portfolio_detailed_geocoded.csv"))
cat("✓ Saved geocoded portfolio\n")

cat("\n════════════════════════════════════════════════════════════\n")
cat("Mock climate data generation complete!\n")
cat("Run: Rscript R/run_full_analysis.R --portfolio=data/portfolio_detailed.csv\n")
cat("════════════════════════════════════════════════════════════\n")
