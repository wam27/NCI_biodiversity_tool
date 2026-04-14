# NCI Threat Analysis Guide
## Inside vs. Outside Protection Effectiveness Assessment

**NCI Biodiversity Assessment — Companion to Report No. 03**  
**April 2026 — Wilderson Medina PhD**

---

## Overview

This guide describes a four-step workflow to assess whether NCI conservation areas are effectively reducing vegetation disturbance, fire, and deforestation compared to surrounding unprotected landscapes. The analysis links satellite-derived threat data to confirmed biodiversity records from Report No. 02.

The workflow uses three threat data sources: **OPERA DIST-ALERT** (near-real-time vegetation disturbance at 30 m), **NASA FIRMS** (active fire detections), and **Hansen Global Forest Change** (historical tree cover loss since 2001). Processing happens in **Google Earth Engine** (cloud-based raster analysis) and **R** (statistical analysis and visualization).

---

## Directory Structure

```
Data/Threat_Analysis/
├── priority_areas.csv            ← Step 1 output
├── priority_areas.gpkg           ← Step 1 output (spatial)
├── priority_areas.geojson        ← Step 1 output (for GEE)
├── Spatial/                      ← Step 2 outputs
│   ├── threat_inside_polygons.geojson
│   ├── threat_buffer_05km.geojson
│   ├── threat_buffer_10km.geojson
│   ├── threat_buffer_25km.geojson
│   └── spatial_summary.csv
├── GEE_exports/                  ← Step 3 outputs (from Google Drive)
│   ├── NCI_DIST_inside.csv
│   ├── NCI_DIST_buffer10km.csv
│   ├── NCI_FIRMS_inside.csv
│   ├── NCI_FIRMS_buffer10km.csv
│   ├── NCI_Hansen_inside.csv
│   └── NCI_Hansen_buffer10km.csv
├── Results/                      ← Step 4 outputs
│   ├── protection_effectiveness.csv
│   └── summary_by_tier.csv
└── Figures/                      ← Step 4 figures
    ├── fig1_inside_vs_outside.png
    ├── fig2_effectiveness_vs_importance.png
    └── fig3_historical_loss_trends.png
```

---

## Step 1: Prioritize Conservation Units

**Script:** `01_threat_prioritization.R`

**Purpose:** Not all 184 NCI areas should be analyzed simultaneously. This step ranks areas based on confirmed biodiversity importance using occurrence data as the primary source.

**Prioritization logic:** A composite score weighing confirmed threatened species (35%), confirmed endemics (25%), proportion of threatened species (20%), and area vulnerability — smaller areas score higher because proportional habitat loss is more severe (20%).

**Why occurrence data first:** Occurrence records represent species actually observed in the field, providing stronger evidence than range-based estimates. Range data is used only for metrics unavailable from occurrences, specifically range rarity (weighted endemism), which requires knowing each species' global range size.

**What to configure:**
- Line 20: `PA_SHAPEFILE` — path to your NCI conservation unit shapefile
- Line 21-22: `PA_OCC_XLSX` and `PA_RANGE_XLSX` — paths to your Excel data files
- Line 30: `MIN_AREA_HA` — minimum area threshold (default 100 ha). Areas below this produce too few 30 m pixels for meaningful disturbance statistics
- Line 33-34: `N_TIER1` and `N_TIER2` — how many areas per tier

**Output:** `priority_areas.csv` with tier assignments, and `priority_areas.geojson` for GEE upload.

---

## Step 2: Spatial Preparation

**Script:** `02_spatial_preparation.R`

**Purpose:** Create "donut" buffer zones around each priority conservation area — the ring of land surrounding each PA that serves as the unprotected comparison area.

**Critical design decisions:**

1. **Buffer distances:** 5 km, 10 km, and 25 km. The standard in the literature is 10 km. We compute all three so you can test sensitivity — if the result holds across buffer sizes, it is more robust.

2. **Removing protected areas from buffers:** If a buffer zone overlaps another NCI area or a WDPA-registered protected area, that overlap is removed. This ensures the comparison is truly protected vs. unprotected land, not protected vs. protected.

3. **Equal-area projection:** Buffers are computed in an Albers Equal Area projection to ensure accurate distance calculations. Results are exported in WGS84 (EPSG:4326) for GEE compatibility.

**What to configure:**
- Lines 15-17: Input file paths
- Line 24: `BUFFER_DISTANCES` — buffer sizes in meters
- Line 27: `EA_CRS` — the equal-area projection. The default is centered on NCI's operating region.

**Output:** GeoJSON files for GEE upload (inside polygons + buffer donuts at each distance).

---

## Step 3: GEE Disturbance Extraction

**Script:** `03_gee_disturbance_extraction.js`

**Purpose:** Extract satellite-derived threat data for each inside polygon and buffer zone. This runs in the Google Earth Engine Code Editor (code.earthengine.google.com).

**How to use:**

1. Go to the GEE Code Editor in your browser
2. Upload the GeoJSON files from Step 2 as GEE Assets (Assets tab, New, Upload shapefile/GeoJSON)
3. Update the asset paths on lines 17-18 of the script with your GEE username
4. Paste the script into the Code Editor
5. Click Run — this queues export tasks
6. Go to the Tasks tab and click Run for each export task
7. Results will appear in your Google Drive as CSV files
8. Download them to `Data/Threat_Analysis/GEE_exports/`

**What the script extracts:**

Section A — DIST-ALERT: Confirmed vegetation disturbance pixels (value >= 2) from the OPERA DIST-ALERT product. Also extracts the maximum vegetation anomaly, which indicates disturbance severity.

Section B — FIRMS: Active fire detection counts from VIIRS and MODIS thermal sensors. Processed at 1 km resolution.

Section C — Hansen: Historical tree cover loss (2001-2023) from the University of Maryland. Provides annual loss for 2020-2023 and baseline tree cover from 2000.

Section D — Visualization: Optional map display for visual verification.

**Processing time:** Expect 5-30 minutes per export task depending on the number and size of your conservation areas.

---

## Step 4: Protection Effectiveness Analysis

**Script:** `04_threat_analysis.R`

**Purpose:** Compute protection effectiveness metrics and link them to confirmed biodiversity data from Report No. 02.

**Key metrics computed:**

- **Disturbance rate** = disturbed pixels / total pixels (proportion of area affected)
- **Protection ratio** = 1 - (inside rate / buffer rate). Values near 1.0 indicate strong protection; 0.0 means no detectable effect; negative values mean disturbance is worse inside
- **Avoided disturbance** = (buffer rate - inside rate) × PA area. The hectares of habitat that would have been disturbed without protection
- **Biodiversity risk** = threatened species × disturbance rate. Identifies where actual biodiversity loss may be occurring

**Statistical test:** A paired Wilcoxon signed-rank test (non-parametric) evaluates whether disturbance rates are systematically lower inside conservation areas than in their paired buffer zones. This is appropriate because the data are paired (each PA has its own buffer) and rates may not be normally distributed.

**What to configure:**
- Lines 14-17: Input file paths for GEE exports and biodiversity data

**Figures produced:**

1. Inside vs. outside disturbance bar chart, ordered by threatened species count
2. Scatter plot of protection effectiveness vs. conservation importance
3. Historical tree cover loss trends (inside vs. outside) over 2020-2023

---

## Interpreting Results

**Protection ratio interpretation:**
- **0.7 to 1.0:** Strong protection — disturbance is 70-100% lower inside than outside
- **0.3 to 0.7:** Moderate protection — meaningful but incomplete deterrence
- **0.0 to 0.3:** Weak protection — some effect, but threats penetrate the PA
- **Negative:** Concerning — more disturbance inside than outside (investigate: mining? fire management? boundary issues?)

**Caveats to communicate to donors:**
- This is a Level 1 analysis (descriptive comparison). It does not control for confounding factors like terrain or remoteness. Areas in steep mountains would show low disturbance regardless of protection. Level 2 matching analysis (planned) will address this
- DIST-ALERT detects any vegetation loss, not specifically deforestation. Agricultural activity, fire, natural disturbance, and seasonal changes can all trigger alerts
- Very small areas (< 500 ha) may have unstable rate estimates due to low pixel counts

---

## Integration with the Dashboard

After completing Step 4, the output CSVs can be added to your Shiny dashboard as a new tab (`mod_threats.R`). The architecture would follow the same pattern as `mod_iucn.R`: a Leaflet choropleth map colored by protection ratio, with a bar chart panel showing the most and least effectively protected areas. The sidebar toggle between Ranges and Occurrences data sources would also apply to the threat metrics.

---

## Future Enhancements

1. **Level 2 matching analysis:** Control for elevation, slope, road distance, and population density using propensity score or Mahalanobis matching to estimate the causal effect of protection
2. **Quarterly monitoring:** Automate GEE extraction using `rgee` in a scheduled R script to produce quarterly threat reports
3. **Paramo and dry forest modules:** Custom NDVI/NDMI time-series analysis for non-forest ecosystems using BFAST
4. **Species-level threat exposure:** Overlay disturbance pixels with individual species' Area of Habitat maps to estimate which specific threatened species are affected
