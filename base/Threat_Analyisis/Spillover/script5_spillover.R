# ============================================================================
# NCI THREAT ANALYSIS — SCRIPT 5: SPILLOVER ANALYSIS
# ============================================================================
# Tests whether NCI protection affects forest loss rates in the surrounding
# unprotected landscape:
#
#   Positive spillover: loss DECREASES closer to NCI boundaries
#   Leakage:           loss INCREASES closer to NCI boundaries
#   No effect:         loss rates are flat across distance bands
#
# Method (Andam et al. 2008):
#   1. Compute distance from each unprotected sample point to the nearest
#      NCI boundary
#   2. Bin distances into five rings (0-2, 2-5, 5-10, 10-20, >20 km)
#   3. Plot loss rate per ring — the curve shape reveals spillover or leakage
#   4. Formal logistic regression: loss ~ distance + covariates
#      Controls for terrain so the distance effect is not confounded
#   5. (Optional) Per-large-area analysis for NCI areas >= 100 km2
#
# Output for Step 3 (matching):
#   If spillover or leakage is detected, the matching control zone should
#   exclude unprotected points within the affected distance band.
#
# Author:   Wilderson Medina PhD / NCI Biodiversity Assessment
# Date:     May 2026
# ============================================================================

library(tidyverse)
library(sf)
library(broom)

sf::sf_use_s2(FALSE)

# ─────────────────────────────────────────────────────────────────────────────
# 1. CONFIGURATION
# ─────────────────────────────────────────────────────────────────────────────

GEE_CSV    <- "Output/Threat_Analysis/Sampling/GEE_NCI_threat/aoi_threat_extraction_v2.csv"
NCI_SHP    <- "Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp"
WDPA_SHP   <- "Data/Protected_Areas/WDPA/WDPA_MCEPB.shp"
AOI_SHP    <- "Data/Protected_Areas/Programas/Supermosaicos/PA_AOI_threat.shp"
#SAMPLE_CSV <- "Output/Threat_Analysis/Sampling/sample_points.csv"

OUTPUT_DIR <- "Output/Threat_Analysis/Spillover"
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

# Equal-area projection (distances in metres)
EA_CRS <- "+proj=aea +lat_1=-5 +lat_2=2 +lat_0=-1.5 +lon_0=-78 +datum=WGS84"

# Distance bins (metres)
BIN_BREAKS <- c(0, 2000, 5000, 10000, 20000, Inf)
BIN_LABELS <- c("0–2 km", "2–5 km", "5–10 km", "10–20 km", "> 20 km")

# Minimum NCI area size for per-area analysis (km2)
MIN_AREA_KM2 <- 100

# Colors
COL_NCI   <- "#2d8a4e"
COL_UNPROT <- "#c8a96e"
COL_NEAR   <- "#c0392b"   # near-boundary highlight
COL_FAR    <- "#2d8a4e"   # far-from-boundary highlight

# ─────────────────────────────────────────────────────────────────────────────
# 2. LOAD DATA
# ─────────────────────────────────────────────────────────────────────────────

cat("Loading data...\n")

# GEE extraction results (outcomes + covariates)
gee <- read_csv(GEE_CSV, show_col_types = FALSE) |>
  filter(zone == "Unprotected") |>
  mutate(
    loss_any    = as.integer(loss_any),
    loss_recent = as.integer(loss_recent),
    log_dist_roads  = log1p(dist_roads),
    log_population  = log1p(population),
    ecoregion       = factor(ecoregion)
  )

cat(sprintf("  Unprotected points loaded: %d\n", nrow(gee)))

# Sample point coordinates (WGS84)
# The GEE CSV already contains longitude and latitude — no join needed
unprot_pts <- gee |>
  filter(!is.na(longitude), !is.na(latitude))


unprot_sf <- st_as_sf(unprot_pts, coords = c("longitude", "latitude"),
                      crs = 4326) |>
  st_transform(EA_CRS)

cat(sprintf("  Unprotected points with coordinates: %d\n", nrow(unprot_sf)))

# NCI shapefile (build dissolved boundary)
cat("\nLoading NCI areas...\n")
normalize_names <- function(x) {
  stringi::stri_trans_general(x, "Latin-ASCII") |> trimws()
}

nci_full <- st_read(NCI_SHP, quiet = TRUE) |>
  janitor::clean_names() |>
  st_zm(drop = TRUE) |>
  st_make_valid() |>
  st_transform(EA_CRS) |>
  mutate(
    ca_id      = seq_len(n()),
    nombre_1   = normalize_names(nombre_1),
    area_km2   = as.numeric(st_area(geometry)) / 1e6
  )

# AOI for clipping
aoi <- st_read(AOI_SHP, quiet = TRUE) |>
  st_zm(drop = TRUE) |>
  st_make_valid() |>
  st_transform(EA_CRS) |>
  st_union() |>
  st_make_valid() |>
  st_sf(geometry = _)

# NCI areas intersecting AOI
nci_aoi <- suppressWarnings(st_intersection(nci_full, aoi)) |>
  st_make_valid() |>
  filter(!st_is_empty(geometry)) |>
  mutate(area_km2_clip = as.numeric(st_area(geometry)) / 1e6)

# Dissolved NCI union (single polygon)
nci_union <- st_union(nci_aoi) |> st_make_valid()

cat(sprintf("  NCI areas inside AOI: %d\n", nrow(nci_aoi)))

# ─────────────────────────────────────────────────────────────────────────────
# 3. COMPUTE DISTANCE TO NEAREST NCI BOUNDARY
# ─────────────────────────────────────────────────────────────────────────────

cat("\nComputing distance from unprotected points to nearest NCI boundary...\n")
cat("  (This may take 1-2 minutes for 5,000 points)\n")

# st_distance between points and polygon returns distance to nearest edge
# (returns 0 for points inside the polygon — should not occur here)
dist_m <- as.numeric(st_distance(unprot_sf, st_sf(geometry = nci_union,
                                                    crs = EA_CRS)))
dist_km <- dist_m / 1000

unprot_sf$dist_to_nci_m  <- dist_m
unprot_sf$dist_to_nci_km <- dist_km

cat(sprintf("  Distance range: %.1f m to %.1f km\n",
            min(dist_m), max(dist_km)))
cat(sprintf("  Median distance to NCI boundary: %.2f km\n",
            median(dist_km)))
cat(sprintf("  Points within 2 km of NCI:  %d (%.1f%%)\n",
            sum(dist_km <= 2),  mean(dist_km <= 2)  * 100))
cat(sprintf("  Points within 5 km of NCI:  %d (%.1f%%)\n",
            sum(dist_km <= 5),  mean(dist_km <= 5)  * 100))
cat(sprintf("  Points within 10 km of NCI: %d (%.1f%%)\n",
            sum(dist_km <= 10), mean(dist_km <= 10) * 100))

# Assign distance bins
unprot_sf <- unprot_sf |>
  mutate(
    dist_bin = cut(dist_to_nci_km,
                   breaks = BIN_BREAKS / 1000,
                   labels = BIN_LABELS,
                   right  = FALSE,
                   include.lowest = TRUE),
    dist_bin = factor(dist_bin, levels = BIN_LABELS)
  )

# ─────────────────────────────────────────────────────────────────────────────
# 4. NETWORK-LEVEL BINNED ANALYSIS
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  NETWORK-LEVEL SPILLOVER ANALYSIS\n")
cat("================================================================\n\n")

binned <- unprot_sf |>
  st_drop_geometry() |>
  group_by(dist_bin) |>
  summarise(
    n_points        = n(),
    n_loss_recent   = sum(loss_recent == 1, na.rm = TRUE),
    n_loss_any      = sum(loss_any    == 1, na.rm = TRUE),
    pct_loss_recent = round(n_loss_recent / n_points * 100, 3),
    pct_loss_any    = round(n_loss_any    / n_points * 100, 3),
    mean_dist_km    = round(mean(dist_to_nci_km), 2),
    .groups = "drop"
  )

cat("Loss rates by distance band from NCI boundary:\n")
cat("────────────────────────────────────────────────\n")
binned |>
  select(dist_bin, n_points, pct_loss_recent, pct_loss_any, mean_dist_km) |>
  rename(
    `Distance band`         = dist_bin,
    `N points`              = n_points,
    `% loss 2020-2024`      = pct_loss_recent,
    `% loss 2001-2024`      = pct_loss_any,
    `Mean dist (km)`        = mean_dist_km
  ) |>
  as.data.frame() |>
  print(row.names = FALSE)

# ─────────────────────────────────────────────────────────────────────────────
# 5. PRELIMINARY SPILLOVER INTERPRETATION
# ─────────────────────────────────────────────────────────────────────────────

# Compare near boundary (0-2 km) vs far (>20 km)
near_rate  <- binned$pct_loss_recent[binned$dist_bin == "0–2 km"]
far_rate   <- binned$pct_loss_recent[binned$dist_bin == "> 20 km"]
ratio      <- near_rate / far_rate

cat(sprintf("\nPreliminary interpretation (before covariate adjustment):\n"))
cat(sprintf("  Near-boundary loss rate (0-2 km):  %.3f%%\n", near_rate))
cat(sprintf("  Far-field loss rate (>20 km):      %.3f%%\n", far_rate))
cat(sprintf("  Near/far ratio:                    %.2f\n", ratio))

if (ratio < 0.8) {
  cat("\n  → Signal: POSITIVE SPILLOVER\n")
  cat("    Loss is lower near NCI boundaries than in distant unprotected land.\n")
  cat("    Protection appears to radiate outward beyond the NCI polygon boundary.\n")
} else if (ratio > 1.2) {
  cat("\n  → Signal: LEAKAGE\n")
  cat("    Loss is higher near NCI boundaries — deforestation is being\n")
  cat("    displaced to immediately outside NCI borders.\n")
  cat("    Recommendation: exclude first 2 km from matching control zone.\n")
} else {
  cat("\n  → Signal: NO STRONG SPILLOVER OR LEAKAGE\n")
  cat("    Loss rates are similar across distance bands.\n")
  cat("    The full unprotected zone can be used as matching control.\n")
}

# ─────────────────────────────────────────────────────────────────────────────
# 6. FORMAL LOGISTIC REGRESSION (covariate-adjusted)
# ─────────────────────────────────────────────────────────────────────────────

cat("\n\nFormal logistic regression (distance effect after covariate control):\n")
cat("────────────────────────────────────────────────────────────────────\n")

mod_data <- unprot_sf |>
  st_drop_geometry() |>
  filter(!is.na(loss_recent),
         !is.na(dist_to_nci_km),
         !is.na(treecover2000),
         !is.na(elevation),
         !is.na(slope),
         !is.na(log_dist_roads),
         !is.na(log_population),
         !is.na(precipitation))

# Standardize continuous covariates for numerical stability
mod_data <- mod_data |>
  mutate(
    dist_km_s     = scale(dist_to_nci_km)[, 1],
    treecover_s   = scale(treecover2000)[, 1],
    elevation_s   = scale(elevation)[, 1],
    slope_s       = scale(slope)[, 1],
    dist_roads_s  = scale(log_dist_roads)[, 1],
    population_s  = scale(log_population)[, 1],
    precip_s      = scale(precipitation)[, 1]
  )

# Model 1: recent loss (2020-2024)
mod_recent <- glm(
  loss_recent ~ dist_km_s + treecover_s + elevation_s + slope_s +
    dist_roads_s + population_s + precip_s + ecoregion,
  data   = mod_data,
  family = binomial()
)

# Model 2: historical loss (2001-2024)
mod_histor <- glm(
  loss_any ~ dist_km_s + treecover_s + elevation_s + slope_s +
    dist_roads_s + population_s + precip_s + ecoregion,
  data   = mod_data,
  family = binomial()
)

# Extract distance coefficient with CI
extract_dist <- function(mod, label) {
  coef_row  <- coef(summary(mod))["dist_km_s", ]
  ci        <- confint.default(mod)["dist_km_s", ]
  tibble(
    period    = label,
    estimate  = round(coef_row["Estimate"], 4),
    se        = round(coef_row["Std. Error"], 4),
    odds_ratio = round(exp(coef_row["Estimate"]), 4),
    or_low    = round(exp(ci[1]), 4),
    or_high   = round(exp(ci[2]), 4),
    p_value   = round(coef_row["Pr(>|z|)"], 4)
  )
}

reg_results <- bind_rows(
  extract_dist(mod_recent, "2020-2024 (recent)"),
  extract_dist(mod_histor, "2001-2024 (historical)")
)

cat("\nDistance effect on loss probability (1 SD increase in distance to NCI):\n")
cat("  Odds ratio > 1 → farther = more loss → POSITIVE SPILLOVER (near NCI is safer)\n")
cat("  Odds ratio < 1 → farther = less loss → LEAKAGE (near NCI is more dangerous)\n\n")
print(as.data.frame(reg_results), row.names = FALSE)

# ─────────────────────────────────────────────────────────────────────────────
# 7. CONTROL ZONE TRIMMING RECOMMENDATION
# ─────────────────────────────────────────────────────────────────────────────

cat("\n\nRecommendation for matching control zone (Step 3):\n")
cat("──────────────────────────────────────────────────\n")

dist_coef_recent <- coef(mod_recent)["dist_km_s"]
dist_p_recent    <- coef(summary(mod_recent))["dist_km_s", "Pr(>|z|)"]

if (dist_p_recent < 0.05) {
  if (dist_coef_recent > 0) {
    cat("  Positive spillover confirmed (p < 0.05). Points near NCI boundary\n")
    cat("  have lower loss — they are already 'protected' by proximity.\n")
    cat("  Recommendation: EXCLUDE unprotected points within 2 km of NCI\n")
    cat("  from the matching control zone to avoid underestimating NCI's effect.\n")
    trim_km <- 2
  } else {
    cat("  Leakage confirmed (p < 0.05). Points near NCI boundary have\n")
    cat("  HIGHER loss — deforestation is being displaced outward.\n")
    cat("  Recommendation: EXCLUDE unprotected points within 2 km of NCI\n")
    cat("  from the matching control zone to avoid overestimating NCI's effect.\n")
    trim_km <- 2
  }
} else {
  cat("  No significant distance effect (p >= 0.05). Loss rates do not\n")
  cat("  vary significantly with distance from NCI boundary.\n")
  cat("  Recommendation: USE full unprotected zone as matching control.\n")
  cat("  No trimming required.\n")
  trim_km <- 0
}

n_trimmed <- sum(unprot_sf$dist_to_nci_km <= trim_km)
n_retained <- nrow(unprot_sf) - n_trimmed
cat(sprintf("\n  If trimming %d km: %d points excluded, %d retained (%.1f%%).\n",
            trim_km, n_trimmed, n_retained, n_retained / nrow(unprot_sf) * 100))

# ─────────────────────────────────────────────────────────────────────────────
# 8. FIGURES — NETWORK LEVEL
# ─────────────────────────────────────────────────────────────────────────────

cat("\nGenerating figures...\n")

# ── Figure 1: Binned loss rates by distance band ──────────────────────────

fig1_dat <- binned |>
  select(dist_bin, pct_loss_recent, pct_loss_any) |>
  pivot_longer(cols = starts_with("pct"),
               names_to = "period", values_to = "pct_loss") |>
  mutate(
    period = recode(period,
                    pct_loss_recent = "Recent: 2020–2024",
                    pct_loss_any    = "Historical: 2001–2024"),
    period = factor(period, levels = c("Recent: 2020–2024",
                                       "Historical: 2001–2024"))
  )

# Add NCI line as reference
nci_ref <- read_csv(GEE_CSV, show_col_types = FALSE) |>
  filter(zone == "NCI") |>
  summarise(
    pct_recent = mean(as.integer(loss_recent) == 1, na.rm = TRUE) * 100,
    pct_any    = mean(as.integer(loss_any)    == 1, na.rm = TRUE) * 100
  )

fig1 <- ggplot(fig1_dat, aes(x = dist_bin, y = pct_loss,
                              color = period, group = period)) +
  geom_line(linewidth = 1.2, alpha = 0.9) +
  geom_point(size = 3.5, alpha = 0.9) +
  # NCI reference lines
  geom_hline(yintercept = nci_ref$pct_recent,
             linetype = "dashed", color = COL_NCI,
             linewidth = 0.7, alpha = 0.7) +
  geom_hline(yintercept = nci_ref$pct_any,
             linetype = "dotted", color = COL_NCI,
             linewidth = 0.7, alpha = 0.7) +
  annotate("text", x = 4.8, y = nci_ref$pct_recent + 0.05,
           label = "NCI (2020-2024)", size = 2.8,
           color = COL_NCI, hjust = 1, fontface = "italic") +
  annotate("text", x = 4.8, y = nci_ref$pct_any + 0.1,
           label = "NCI (2001-2024)", size = 2.8,
           color = COL_NCI, hjust = 1, fontface = "italic") +
  scale_color_manual(values = c("Recent: 2020–2024"    = COL_NEAR,
                                "Historical: 2001–2024" = "#555555"),
                     name = NULL) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title    = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 10, color = "grey40"),
    plot.caption  = element_text(size = 8, color = "grey50",
                                 hjust = 0, margin = margin(t = 8)),
    panel.grid.minor = element_blank(),
    legend.position  = "top",
    axis.title.x     = element_blank()
  ) +
  labs(
    title    = "Forest Loss Rate by Distance from NCI Boundary",
    subtitle = "Unprotected points only | NCI reference values shown as dashed/dotted lines",
    y        = "% area with loss",
    caption  = paste0(
      "Binned loss rates at ", nrow(unprot_sf), " unprotected sample points.\n",
      "No covariate adjustment — see regression results for adjusted estimates.\n",
      "A rising curve indicates positive spillover; a falling curve indicates leakage."
    )
  )

ggsave(file.path(OUTPUT_DIR, "sp_fig1_binned_loss.png"),
       fig1, width = 9, height = 5, dpi = 150, bg = "white")
cat(sprintf("  ✓ sp_fig1_binned_loss.png\n"))

# ── Figure 2: Continuous loss rate vs distance (loess) ───────────────────

loess_dat <- unprot_sf |>
  st_drop_geometry() |>
  filter(!is.na(loss_recent), dist_to_nci_km <= 30) |>
  mutate(dist_bin_1km = floor(dist_to_nci_km))   # 1 km bins for smooth plot

loess_binned <- loess_dat |>
  group_by(dist_bin_1km) |>
  summarise(
    n            = n(),
    pct_recent   = mean(loss_recent == 1) * 100,
    pct_any      = mean(loss_any    == 1) * 100,
    .groups = "drop"
  ) |>
  filter(n >= 10)   # drop sparse bins

fig2 <- ggplot(loess_binned, aes(x = dist_bin_1km)) +
  geom_point(aes(y = pct_recent, size = n),
             color = COL_NEAR, alpha = 0.6) +
  geom_smooth(aes(y = pct_recent), method = "loess", span = 0.4,
              color = COL_NEAR, linewidth = 1.2,
              se = TRUE, fill = COL_NEAR, alpha = 0.15) +
  geom_hline(yintercept = nci_ref$pct_recent,
             linetype = "dashed", color = COL_NCI,
             linewidth = 0.7, alpha = 0.8) +
  annotate("text", x = 28, y = nci_ref$pct_recent + 0.07,
           label = "NCI loss rate (2020-2024)",
           size = 3, color = COL_NCI, hjust = 1,
           fontface = "italic") +
  scale_size_continuous(name = "Points in bin",
                        range = c(1.5, 5)) +
  scale_x_continuous(breaks = seq(0, 30, by = 5)) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title    = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 10, color = "grey40"),
    plot.caption  = element_text(size = 8, color = "grey50",
                                 hjust = 0, margin = margin(t = 8)),
    panel.grid.minor = element_blank(),
    legend.position  = "right"
  ) +
  labs(
    title    = "Recent Forest Loss vs Distance from NCI Boundary (Loess)",
    subtitle = "2020–2024 | 1 km bins with loess smoother | shading = 95% CI",
    x        = "Distance from NCI boundary (km)",
    y        = "% area with loss 2020–2024",
    caption  = paste0(
      "Points limited to unprotected zone within 30 km of NCI boundary.\n",
      "Bins with fewer than 10 points excluded.\n",
      "Ribbon shows 95% confidence interval of loess smooth."
    )
  )

ggsave(file.path(OUTPUT_DIR, "sp_fig2_loess_curve.png"),
       fig2, width = 9, height = 5, dpi = 150, bg = "white")
cat(sprintf("  ✓ sp_fig2_loess_curve.png\n"))

# ── Figure 3: Regression coefficient plot ────────────────────────────────

fig3_dat <- reg_results |>
  mutate(
    period = factor(period, levels = rev(unique(period))),
    significant = p_value < 0.05,
    direction   = case_when(
      odds_ratio > 1 ~ "Positive spillover",
      odds_ratio < 1 ~ "Leakage",
      TRUE           ~ "No effect"
    )
  )

fig3 <- ggplot(fig3_dat, aes(x = odds_ratio, y = period, color = direction)) +
  geom_vline(xintercept = 1, linetype = "dashed",
             color = "grey50", linewidth = 0.8) +
  geom_errorbarh(aes(xmin = or_low, xmax = or_high),
                 height = 0.15, linewidth = 1.0) +
  geom_point(aes(shape = significant),
             size = 4) +
  scale_color_manual(
    values = c("Positive spillover" = COL_NCI,
               "Leakage"           = COL_NEAR,
               "No effect"         = "grey50"),
    name = "Direction"
  ) +
  scale_shape_manual(
    values = c("TRUE" = 16, "FALSE" = 1),
    labels = c("TRUE" = "p < 0.05", "FALSE" = "p >= 0.05"),
    name = "Significance"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title    = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 10, color = "grey40"),
    plot.caption  = element_text(size = 8, color = "grey50",
                                 hjust = 0, margin = margin(t = 8)),
    panel.grid.minor = element_blank(),
    axis.title.y = element_blank()
  ) +
  labs(
    title    = "Spillover Analysis — Adjusted Effect of Distance from NCI",
    subtitle = "Odds ratio for 1 SD increase in distance | 95% CI | adjusted for terrain covariates",
    x        = "Odds ratio (distance effect on loss probability)",
    caption  = paste0(
      "OR > 1: farther from NCI = more loss = positive spillover (protection extends outward).\n",
      "OR < 1: farther from NCI = less loss = leakage (deforestation displaced to boundary).\n",
      "Filled circles = significant (p < 0.05); open circles = not significant.\n",
      "Covariates: elevation, slope, log distance to roads, log population, precipitation, ecoregion."
    )
  )

ggsave(file.path(OUTPUT_DIR, "sp_fig3_regression_coef.png"),
       fig3, width = 8, height = 4, dpi = 150, bg = "white")
cat(sprintf("  ✓ sp_fig3_regression_coef.png\n"))

# ─────────────────────────────────────────────────────────────────────────────
# 9. OPTIONAL — PER-AREA ANALYSIS (areas >= 100 km2)
# ─────────────────────────────────────────────────────────────────────────────

cat("\n\n================================================================\n")
cat("  OPTIONAL: PER-AREA SPILLOVER ANALYSIS\n")
cat("  (Areas >= 100 km2 only)\n")
cat("================================================================\n\n")

# Select large NCI areas
large_nci <- nci_aoi |>
  filter(area_km2_clip >= MIN_AREA_KM2) |>
  arrange(desc(area_km2_clip))

cat(sprintf("  NCI areas >= %d km2: %d\n", MIN_AREA_KM2, nrow(large_nci)))

per_area_results <- list()

for (i in seq_len(nrow(large_nci))) {

  area_name  <- large_nci$nombre_1[i]
  area_geom  <- st_geometry(large_nci[i, ])
  area_km2   <- large_nci$area_km2_clip[i]

  # Buffer of 20 km around this area
  area_buffer <- st_buffer(area_geom, dist = 20000)

  # Unprotected points within 20 km of this area
  pts_near <- unprot_sf[st_intersects(unprot_sf, area_buffer, sparse = FALSE)[, 1], ]

  if (nrow(pts_near) < 30) next   # skip if too few points

  # Distance from those points to this specific area boundary
  pts_near$dist_this_area_km <- as.numeric(
    st_distance(pts_near, st_sf(geometry = area_geom, crs = EA_CRS))
  ) / 1000

  # Bin and compute rates
  pts_near_binned <- pts_near |>
    st_drop_geometry() |>
    mutate(bin = cut(dist_this_area_km,
                     breaks = BIN_BREAKS / 1000,
                     labels = BIN_LABELS,
                     right  = FALSE, include.lowest = TRUE)) |>
    group_by(bin) |>
    summarise(
      n = n(),
      pct_recent = mean(loss_recent == 1, na.rm = TRUE) * 100,
      pct_any    = mean(loss_any    == 1, na.rm = TRUE) * 100,
      .groups = "drop"
    ) |>
    filter(!is.na(bin))

  # Near/far signal: compare 0-2 km vs >10 km
  near_val <- pts_near_binned$pct_recent[pts_near_binned$bin == "0–2 km"]
  far_val  <- pts_near_binned$pct_recent[pts_near_binned$bin %in%
                                           c("10–20 km", "> 20 km")]
  far_mean <- if (length(far_val) > 0) mean(far_val, na.rm = TRUE) else NA_real_
  near_val_clean <- if (length(near_val) == 0) NA_real_ else near_val[1]

  signal <- case_when(
    is.na(near_val_clean) | is.na(far_mean) ~ "Insufficient data",
    near_val_clean < far_mean * 0.8          ~ "Positive spillover",
    near_val_clean > far_mean * 1.2          ~ "Leakage",
    TRUE                                     ~ "No clear effect"
  )

  per_area_results[[area_name]] <- tibble(
    nombre_1     = area_name,
    area_km2     = round(area_km2, 1),
    n_pts_buffer = nrow(pts_near),
    pct_near_2km = round(near_val_clean, 3),
    pct_far      = round(far_mean, 3),
    signal       = signal
  )

  cat(sprintf("  %-40s | %4.0f km2 | %d pts | Signal: %s\n",
              str_trunc(area_name, 40), area_km2,
              nrow(pts_near), signal))
}

per_area_df <- bind_rows(per_area_results)

cat("\nPer-area summary:\n")
print(as.data.frame(per_area_df), row.names = FALSE)

# ── Figure 4 (optional): Per-area spillover signals ──────────────────────

if (nrow(per_area_df) > 0) {

  fig4 <- per_area_df |>
    filter(signal != "Insufficient data") |>
    mutate(
      label = str_trunc(nombre_1, 30),
      signal = factor(signal,
                      levels = c("Positive spillover",
                                 "No clear effect",
                                 "Leakage"))
    ) |>
    ggplot(aes(x = pct_far, y = pct_near_2km,
               color = signal, size = area_km2)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed",
                color = "grey60", linewidth = 0.8) +
    geom_point(alpha = 0.85) +
    geom_text(aes(label = label), vjust = -0.7, size = 2.5,
              show.legend = FALSE, check_overlap = TRUE) +
    annotate("text", x = Inf, y = -Inf,
             label = "Below line = positive spillover\n(less loss near NCI)",
             hjust = 1.05, vjust = -0.3, size = 3,
             color = "grey40", fontface = "italic") +
    scale_color_manual(
      values = c("Positive spillover" = COL_NCI,
                 "No clear effect"    = "grey50",
                 "Leakage"           = COL_NEAR),
      name = "Signal"
    ) +
    scale_size_continuous(name = "Area (km2)", range = c(3, 10)) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title    = element_text(face = "bold", size = 13),
      plot.subtitle = element_text(size = 10, color = "grey40"),
      plot.caption  = element_text(size = 8, color = "grey50",
                                   hjust = 0, margin = margin(t = 8)),
      panel.grid.minor = element_blank()
    ) +
    labs(
      title    = "Per-Area Spillover Signals — NCI Areas >= 100 km2",
      subtitle = "Each point = one NCI area | x = far-field loss rate | y = near-boundary loss rate",
      x        = "Loss rate > 10 km from boundary (%)",
      y        = "Loss rate 0–2 km from boundary (%)",
      caption  = paste0(
        "Points below the diagonal line indicate positive spillover\n",
        "(lower loss near NCI boundary than in distant unprotected land).\n",
        "Points above indicate potential leakage.\n",
        "Unadjusted rates — not controlling for terrain covariates."
      )
    )

  ggsave(file.path(OUTPUT_DIR, "sp_fig4_per_area_signals.png"),
         fig4, width = 9, height = 6, dpi = 150, bg = "white")
  cat(sprintf("\n  ✓ sp_fig4_per_area_signals.png\n"))
}

# ─────────────────────────────────────────────────────────────────────────────
# 10. SAVE CSV OUTPUTS
# ─────────────────────────────────────────────────────────────────────────────

cat("\nSaving CSV outputs...\n")

write_csv(binned,
          file.path(OUTPUT_DIR, "spillover_binned.csv"))
cat(sprintf("  ✓ spillover_binned.csv\n"))

write_csv(reg_results,
          file.path(OUTPUT_DIR, "spillover_regression.csv"))
cat(sprintf("  ✓ spillover_regression.csv\n"))

if (nrow(per_area_df) > 0) {
  write_csv(per_area_df,
            file.path(OUTPUT_DIR, "spillover_per_area.csv"))
  cat(sprintf("  ✓ spillover_per_area.csv\n"))
}

# Save distance-attributed points for use in Step 3 (matching)
unprot_sf |>
  st_drop_geometry() |>
  select(pt_id, dist_to_nci_km, dist_bin) |>
  write_csv(file.path(OUTPUT_DIR, "unprot_distances.csv"))
cat(sprintf("  ✓ unprot_distances.csv — distances for Step 3 trimming\n"))

# ─────────────────────────────────────────────────────────────────────────────
# 11. SUMMARY
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  SCRIPT 5 COMPLETE — SPILLOVER ANALYSIS\n")
cat("================================================================\n\n")

cat(sprintf("  Unprotected points analysed:  %d\n", nrow(unprot_sf)))
cat(sprintf("  Distance range:               0 to %.1f km\n",
            max(unprot_sf$dist_to_nci_km)))
cat(sprintf("  Median distance to NCI:       %.2f km\n",
            median(unprot_sf$dist_to_nci_km)))

cat("\nRegression results (distance effect):\n")
print(as.data.frame(reg_results |>
                      select(period, odds_ratio, or_low, or_high, p_value)),
      row.names = FALSE)

cat(sprintf("\nControl zone trimming recommendation: %d km\n", trim_km))
cat(sprintf("  Points retained if trimmed:         %d / %d\n",
            n_retained, nrow(unprot_sf)))

cat("\nNEXT: Confirm trimming decision, then proceed to Step 3 (matching).\n")








# ============================================================================
# SCRIPT 5 — SECTION 9 PATCH
# Per-area spillover analysis WITH covariate adjustment
# ============================================================================
# Run AFTER the main Script 5 body so all objects are in memory:
#   unprot_sf, nci_aoi, BIN_BREAKS, BIN_LABELS, MIN_AREA_KM2,
#   OUTPUT_DIR, COL_NCI, COL_NEAR
# ============================================================================

library(tidyverse)
library(sf)

cat("\n\n================================================================\n")
cat("  SECTION 9 PATCH: PER-AREA ANALYSIS WITH COVARIATE ADJUSTMENT\n")
cat("================================================================\n\n")

# ─────────────────────────────────────────────────────────────────────────────
# HELPER: fit adjusted regression for one area's buffer points
# ─────────────────────────────────────────────────────────────────────────────

fit_per_area_model <- function(pts, outcome_var = "loss_recent") {
  
  # Candidate covariates
  cov_candidates <- c("elevation", "slope", "log_dist_roads",
                      "log_population", "precipitation")
  
  # Keep only covariates with sufficient variance (SD > 0.05 after scaling)
  cov_keep <- cov_candidates[sapply(cov_candidates, function(v) {
    if (!v %in% names(pts)) return(FALSE)
    x <- pts[[v]]
    x <- x[!is.na(x)]
    if (length(x) < 5) return(FALSE)
    sd(x, na.rm = TRUE) > 0.05 * abs(mean(x, na.rm = TRUE) + 1e-6)
  })]
  
  # Need at least distance variable + 2 outcome events
  n_events <- sum(pts[[outcome_var]] == 1, na.rm = TRUE)
  n_total  <- sum(!is.na(pts[[outcome_var]]))
  
  if (n_total < 30 || n_events < 3) {
    return(list(status = "insufficient_data",
                or = NA, or_low = NA, or_high = NA, p = NA,
                n = n_total, n_events = n_events,
                covariates_used = character(0)))
  }
  
  # Standardize everything
  pts_scaled <- pts
  for (v in cov_keep) {
    pts_scaled[[paste0(v, "_s")]] <- scale(pts[[v]])[, 1]
  }
  pts_scaled$dist_km_s <- scale(pts$dist_this_area_km)[, 1]
  
  # Build formula with available scaled covariates
  cov_terms <- paste0(cov_keep, "_s")
  formula_str <- paste(outcome_var, "~ dist_km_s +",
                       paste(cov_terms, collapse = " + "))
  formula_use <- as.formula(formula_str)
  
  # Fit model — catch errors and convergence warnings
  mod <- tryCatch(
    withCallingHandlers(
      glm(formula_use, data = pts_scaled, family = binomial()),
      warning = function(w) {
        if (grepl("fitted probabilities|algorithm did not converge", w$message)) {
          invokeRestart("muffleWarning")
        }
      }
    ),
    error = function(e) NULL
  )
  
  if (is.null(mod)) {
    return(list(status = "model_failed",
                or = NA, or_low = NA, or_high = NA, p = NA,
                n = n_total, n_events = n_events,
                covariates_used = cov_keep))
  }
  
  # Check convergence
  converged <- mod$converged
  status <- if (converged) "ok" else "convergence_warning"
  
  # Extract distance coefficient
  coef_tbl <- tryCatch(coef(summary(mod)), error = function(e) NULL)
  if (is.null(coef_tbl) || !"dist_km_s" %in% rownames(coef_tbl)) {
    return(list(status = "extraction_failed",
                or = NA, or_low = NA, or_high = NA, p = NA,
                n = n_total, n_events = n_events,
                covariates_used = cov_keep))
  }
  
  ci <- tryCatch(confint.default(mod)["dist_km_s", ], error = function(e) c(NA, NA))
  
  list(
    status         = status,
    or             = exp(coef_tbl["dist_km_s", "Estimate"]),
    or_low         = exp(ci[1]),
    or_high        = exp(ci[2]),
    p              = coef_tbl["dist_km_s", "Pr(>|z|)"],
    n              = n_total,
    n_events       = n_events,
    covariates_used = cov_keep
  )
}

# ─────────────────────────────────────────────────────────────────────────────
# RUN PER-AREA ADJUSTED ANALYSIS
# ─────────────────────────────────────────────────────────────────────────────

large_nci <- nci_aoi |>
  filter(area_km2_clip >= MIN_AREA_KM2) |>
  arrange(desc(area_km2_clip))

cat(sprintf("Running adjusted regression for %d NCI areas >= %d km2...\n\n",
            nrow(large_nci), MIN_AREA_KM2))

per_area_adj <- list()

for (i in seq_len(nrow(large_nci))) {
  
  area_name <- large_nci$nombre_1[i]
  area_geom <- st_geometry(large_nci[i, ])
  area_km2  <- large_nci$area_km2_clip[i]
  
  # Buffer and get nearby unprotected points
  area_buffer <- st_buffer(area_geom, dist = 20000)
  pts_near <- unprot_sf[
    st_intersects(unprot_sf, area_buffer, sparse = FALSE)[, 1], ]
  
  if (nrow(pts_near) < 30) {
    cat(sprintf("  %-40s | SKIPPED (only %d buffer points)\n",
                str_trunc(area_name, 40), nrow(pts_near)))
    next
  }
  
  # Distance to THIS specific area
  pts_near$dist_this_area_km <- as.numeric(
    st_distance(pts_near,
                st_sf(geometry = area_geom, crs = EA_CRS))
  ) / 1000
  
  # Add log transforms
  pts_near <- pts_near |>
    st_drop_geometry() |>
    mutate(
      log_dist_roads  = log1p(dist_roads),
      log_population  = log1p(population)
    )
  
  # Raw near/far for comparison
  near_raw <- pts_near |>
    filter(dist_this_area_km < 2) |>
    summarise(pct = mean(loss_recent == 1, na.rm = TRUE) * 100) |>
    pull(pct)
  
  far_raw <- pts_near |>
    filter(dist_this_area_km > 10) |>
    summarise(pct = mean(loss_recent == 1, na.rm = TRUE) * 100) |>
    pull(pct)
  
  # Adjusted regression
  adj <- fit_per_area_model(pts_near, outcome_var = "loss_recent")
  
  # Classify adjusted signal
  adj_signal <- case_when(
    adj$status == "insufficient_data" ~ "Insufficient data",
    adj$status %in% c("model_failed", "extraction_failed") ~ "Model failed",
    is.na(adj$or)                      ~ "Insufficient data",
    adj$p >= 0.05                      ~ "No significant effect",
    adj$or > 1                         ~ "Positive spillover",
    adj$or < 1                         ~ "Leakage",
    TRUE                               ~ "No significant effect"
  )
  
  # Raw signal (for comparison)
  raw_ratio  <- if (!is.na(near_raw) && !is.na(far_raw) && far_raw > 0)
    near_raw / far_raw else NA_real_
  raw_signal <- case_when(
    is.na(raw_ratio)    ~ "Insufficient data",
    raw_ratio < 0.8     ~ "Positive spillover",
    raw_ratio > 1.2     ~ "Leakage",
    TRUE                ~ "No clear effect"
  )
  
  per_area_adj[[area_name]] <- tibble(
    nombre_1        = area_name,
    area_km2        = round(area_km2, 1),
    n_buffer_pts    = nrow(pts_near),
    pct_near_raw    = round(near_raw, 3),
    pct_far_raw     = round(far_raw,  3),
    raw_signal      = raw_signal,
    adj_or          = round(adj$or,     3),
    adj_or_low      = round(adj$or_low, 3),
    adj_or_high     = round(adj$or_high,3),
    adj_p           = round(adj$p,      4),
    adj_signal      = adj_signal,
    model_status    = adj$status,
    n_covariates    = length(adj$covariates_used)
  )
  
  # Console summary
  cat(sprintf("  %-38s | %4.0f km2 | raw: %-18s | adj: %s (OR=%.2f, p=%.3f)\n",
              str_trunc(area_name, 38),
              area_km2,
              raw_signal,
              adj_signal,
              ifelse(is.na(adj$or), 0, adj$or),
              ifelse(is.na(adj$p),  1, adj$p)))
}

per_area_adj_df <- bind_rows(per_area_adj)

# ─────────────────────────────────────────────────────────────────────────────
# SUMMARY TABLE — RAW VS ADJUSTED SIGNAL COMPARISON
# ─────────────────────────────────────────────────────────────────────────────

cat("\n\nRaw vs adjusted signal comparison:\n")
cat("─────────────────────────────────────────────────────────────────\n")
per_area_adj_df |>
  select(nombre_1, area_km2, n_buffer_pts,
         raw_signal, adj_signal, adj_or, adj_p) |>
  as.data.frame() |>
  print(row.names = FALSE)

# Count changes in signal after adjustment
changed <- per_area_adj_df |>
  filter(!adj_signal %in% c("Insufficient data", "Model failed")) |>
  mutate(
    raw_clean = case_when(
      raw_signal == "Positive spillover" ~ "spillover",
      raw_signal == "Leakage"            ~ "leakage",
      TRUE                               ~ "none"
    ),
    adj_clean = case_when(
      adj_signal == "Positive spillover" ~ "spillover",
      adj_signal == "Leakage"            ~ "leakage",
      TRUE                               ~ "none"
    ),
    changed = raw_clean != adj_clean
  )

n_changed   <- sum(changed$changed)
n_evaluated <- nrow(changed)

cat(sprintf("\nSignal changed after covariate adjustment: %d of %d areas (%.0f%%)\n",
            n_changed, n_evaluated, n_changed / n_evaluated * 100))

cat("\nAdjusted signal summary:\n")
print(table(per_area_adj_df$adj_signal))

# ─────────────────────────────────────────────────────────────────────────────
# FIGURE: ADJUSTED COEFFICIENT PLOT (forest plot, one row per area)
# ─────────────────────────────────────────────────────────────────────────────

fig_adj <- per_area_adj_df |>
  filter(!adj_signal %in% c("Insufficient data", "Model failed"),
         !is.na(adj_or)) |>
  mutate(
    label      = str_trunc(nombre_1, 32),
    adj_signal = factor(adj_signal,
                        levels = c("Positive spillover",
                                   "No significant effect",
                                   "Leakage")),
    significant = adj_p < 0.05
  ) |>
  arrange(adj_or)

fig_adj_plot <- ggplot(fig_adj,
                       aes(x = adj_or,
                           y = reorder(label, adj_or),
                           color = adj_signal)) +
  geom_vline(xintercept = 1, linetype = "dashed",
             color = "grey50", linewidth = 0.7) +
  geom_errorbarh(aes(xmin = adj_or_low, xmax = adj_or_high),
                 height = 0.3, linewidth = 0.8) +
  geom_point(aes(shape = significant), size = 3) +
  scale_color_manual(
    values = c("Positive spillover"    = COL_NCI,
               "No significant effect" = "grey60",
               "Leakage"              = COL_NEAR),
    name = "Adjusted signal"
  ) +
  scale_shape_manual(
    values = c("TRUE" = 16, "FALSE" = 1),
    labels = c("TRUE" = "p < 0.05", "FALSE" = "p \u2265 0.05"),
    name = "Significance"
  ) +
  scale_x_log10() +
  theme_minimal(base_size = 10) +
  theme(
    plot.title    = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 9, color = "grey40"),
    plot.caption  = element_text(size = 8, color = "grey50",
                                 hjust = 0, margin = margin(t = 8)),
    panel.grid.minor  = element_blank(),
    axis.title.y      = element_blank(),
    legend.position   = "bottom",
    legend.box        = "vertical"
  ) +
  labs(
    title    = "Per-Area Spillover — Adjusted Odds Ratios (Distance Effect)",
    subtitle = "Covariate-adjusted logistic regression per NCI area | log scale | 95% CI",
    x        = "Odds ratio for distance from NCI (log scale)",
    caption  = paste0(
      "OR > 1: farther from boundary = more loss = positive spillover.\n",
      "OR < 1: farther = less loss = leakage.\n",
      "Filled circles = significant (p < 0.05); open = not significant.\n",
      "Covariates adjusted per area: elevation, slope, log(dist roads), ",
      "log(population), precipitation (only those with sufficient variance retained)."
    )
  )

ggsave(file.path(OUTPUT_DIR, "sp_fig5_per_area_adjusted.png"),
       fig_adj_plot, width = 9, height = 8, dpi = 150, bg = "white")
cat(sprintf("\n✓ sp_fig5_per_area_adjusted.png\n"))

# ─────────────────────────────────────────────────────────────────────────────
# FIGURE: RAW vs ADJUSTED COMPARISON (side by side signal classification)
# ─────────────────────────────────────────────────────────────────────────────

compare_dat <- per_area_adj_df |>
  filter(!adj_signal %in% c("Insufficient data", "Model failed"),
         !is.na(adj_or)) |>
  mutate(
    label      = str_trunc(nombre_1, 30),
    raw_signal = factor(raw_signal,
                        levels = c("Positive spillover",
                                   "No clear effect",
                                   "Leakage")),
    adj_signal = factor(adj_signal,
                        levels = c("Positive spillover",
                                   "No significant effect",
                                   "Leakage"))
  )

# Pivot for faceted bar
compare_long <- compare_dat |>
  select(label, area_km2, raw_signal, adj_signal) |>
  pivot_longer(cols = c(raw_signal, adj_signal),
               names_to  = "method",
               values_to = "signal") |>
  mutate(
    method = recode(method,
                    raw_signal = "Unadjusted",
                    adj_signal = "Covariate-adjusted"),
    method = factor(method, levels = c("Unadjusted",
                                       "Covariate-adjusted"))
  )

fig_compare <- ggplot(compare_long,
                      aes(x = method, fill = signal)) +
  geom_bar(position = "fill", width = 0.6, alpha = 0.9) +
  scale_fill_manual(
    values = c("Positive spillover"    = COL_NCI,
               "No clear effect"       = "grey70",
               "No significant effect" = "grey70",
               "Leakage"              = COL_NEAR),
    name = "Signal"
  ) +
  scale_y_continuous(labels = scales::percent) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title    = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 10, color = "grey40"),
    plot.caption  = element_text(size = 8, color = "grey50",
                                 hjust = 0, margin = margin(t = 8)),
    panel.grid.major.x = element_blank(),
    axis.title.x       = element_blank(),
    legend.position    = "right"
  ) +
  labs(
    title    = "Per-Area Spillover Signals — Raw vs Covariate-Adjusted",
    subtitle = sprintf("%d NCI areas \u2265 100 km\u00b2 within AOI",
                       nrow(compare_dat)),
    y        = "Proportion of areas",
    caption  = paste0(
      "Unadjusted: near/far rate comparison (0-2 km vs >10 km, \u00b120% threshold).\n",
      "Covariate-adjusted: logistic regression controlling for terrain per area.\n",
      "Grey = no spillover or leakage signal."
    )
  )

ggsave(file.path(OUTPUT_DIR, "sp_fig6_raw_vs_adjusted.png"),
       fig_compare, width = 7, height = 5, dpi = 150, bg = "white")
cat(sprintf("✓ sp_fig6_raw_vs_adjusted.png\n"))

# ─────────────────────────────────────────────────────────────────────────────
# SAVE UPDATED CSV
# ─────────────────────────────────────────────────────────────────────────────

write_csv(per_area_adj_df,
          file.path(OUTPUT_DIR, "spillover_per_area_adjusted.csv"))
cat(sprintf("✓ spillover_per_area_adjusted.csv\n"))

# ─────────────────────────────────────────────────────────────────────────────
# FINAL SUMMARY
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  PER-AREA ADJUSTED ANALYSIS COMPLETE\n")
cat("================================================================\n\n")

cat("Files created:\n")
cat(sprintf("  %s\n", file.path(OUTPUT_DIR, "sp_fig5_per_area_adjusted.png")))
cat(sprintf("  %s\n", file.path(OUTPUT_DIR, "sp_fig6_raw_vs_adjusted.png")))
cat(sprintf("  %s\n", file.path(OUTPUT_DIR, "spillover_per_area_adjusted.csv")))

cat("\nKey question: how many areas changed signal after adjustment?\n")
cat(sprintf("  %d of %d areas (%.0f%%) changed classification\n",
            n_changed, n_evaluated,
            n_changed / n_evaluated * 100))
cat("\nThis tells you how much of the per-area raw signal was terrain confounding.\n")
cat("If many areas changed: raw signals were mostly confounded.\n")
cat("If few changed: per-area signals are more robust.\n")

