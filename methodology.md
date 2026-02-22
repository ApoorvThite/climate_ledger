# Climate Risk Portfolio Analyzer — Methodology

This document explains how the Climate Risk Portfolio Analyzer computes climate risk scores for each asset and how scenarios are modeled. The goal is transparency and reproducibility for technical reviewers.

## 1. Overview

Each asset is scored on three **physical risk dimensions** (Flood, Wildfire, Heat Stress) on a 0–100 scale. A **weighted composite score** is computed, then **IPCC AR6 scenario multipliers** are applied to simulate warming pathways (2°C and 4°C). Optional financial exposure weighting adjusts scores by market capitalization.

**Pipeline flow:**
1. Geocode asset locations (address → lat/lon).
2. Score flood risk using FEMA NFHL zones.
3. Score wildfire risk using NASA FIRMS detections.
4. Score heat stress using NOAA station data (fallback to global anomaly).
5. Combine scores into a composite risk score.
6. Apply scenario multipliers (Baseline → 2°C → 4°C).
7. Apply optional financial exposure weighting.

---

## 2. Physical Risk Dimension Scores (0–100)

### Flood Risk (FEMA NFHL)
**Source:** FEMA National Flood Hazard Layer (NFHL) ArcGIS REST
- https://hazards.fema.gov/gis/nfhl/rest/services/public/NFHL/MapServer

**Method:**
- Buffer each asset by 500m.
- Intersect with FEMA flood zones.
- Assign zone-based scores (higher risk zones → higher score).

**Zone-to-score mapping (example):**
- VE: 100
- AE: 85
- A: 70
- X (0.2% annual chance): 10
- C/B: 5
- No intersect: 0

---

### Wildfire Risk (NASA FIRMS)
**Source:** NASA FIRMS VIIRS S-NPP detections
- https://firms.modaps.eosdis.nasa.gov/

**Method:**
Two components combined:
1. **Proximity Score (40%)**
   - Inverse-distance decay to nearest fire detection.
   - ≤5 km → 100
   - ≥200 km → 0
2. **Frequency Score (60%)**
   - Count of fire detections within 50 km radius.
   - Scaled relative to the 95th percentile.

**Final wildfire score:**
```
Wildfire Score = 0.4 * Proximity Score + 0.6 * Frequency Score
```

---

### Heat Stress Risk (NOAA)
**Sources:**
- NOAA CDO station observations: https://www.ncdc.noaa.gov/cdo-web/webservices/v2
- NOAA GlobalTemp anomalies (fallback)

**Method:**
1. If station observations are available:
   - Compute temperature anomaly (°C) and trend (°C/decade).
   - Convert to scores using linear scaling.
2. If station data is missing, fallback to global anomaly.

**Score formula:**
```
Heat Score = 0.6 * anomaly_score + 0.4 * trend_score
anomaly_score = min(100, anomaly_°C * 20)
trend_score   = min(100, trend_°C/decade * 25)
```

---

## 3. Composite Score

Weights are user-configurable but must sum to 1.0.

Default weights:
- Flood: 0.40
- Wildfire: 0.35
- Heat Stress: 0.25

**Formula:**
```
Composite Score =
  (Flood * w_flood) + (Wildfire * w_wildfire) + (Heat * w_heat)
```

**Risk tiers:**
- Low: <25
- Moderate: 25–49
- High: 50–74
- Critical: ≥75

---

## 4. IPCC AR6 Scenario Modeling

Each dimension score is multiplied by IPCC AR6-based factors, then capped at 100. The composite is recomputed using the same weights.

**Multipliers:**
- Flood: ×1.4 (2°C), ×2.0 (4°C)
- Wildfire: ×1.5 (2°C), ×2.8 (4°C)
- Heat Stress: ×1.6 (2°C), ×3.2 (4°C)

**Sources:**
- IPCC AR6 WGI (2021): *Climate Change 2021: The Physical Science Basis* — doi:10.1017/9781009157896
- IPCC AR6 WGII (2022): *Impacts, Adaptation and Vulnerability* — doi:10.1017/9781009325844

---

## 5. Financial Exposure Weighting (Optional)

**Source:** Yahoo Finance fundamentals via `tidyquant`.

**Financial weight:**
```
weight_i = market_cap_i / sum(market_cap_all)
```

**Climate-adjusted score:**
```
adjusted_score = composite_score * weight_i * N_assets
```
This re-centers the scale so an average-weight asset remains near its composite score. Scores are capped at 100.

---

## 6. Output Artifacts

- `data/processed/portfolio_risk_scores.csv`
- `data/processed/portfolio_full_analysis.csv`
- `data/processed/portfolio_risk_scored.gpkg`
- `reports/` PNG charts + Quarto PDFs

---

## 7. Reproducibility

All code is managed via **renv**. Restore the exact environment using:

```r
renv::restore()
```

API keys are stored in `.env` and **must not be committed**.
