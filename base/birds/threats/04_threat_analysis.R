# ============================================================================
# NCI THREAT ANALYSIS — STEP 4: PROTECTION EFFECTIVENESS ANALYSIS
# ============================================================================
# Purpose:  Compute protection effectiveness metrics by comparing disturbance
#           rates inside NCI conservation areas vs. unprotected buffer zones.
#           Links results to biodiversity data from Report No. 02.
#
# Inputs:   GEE exports (from Step 3):
#             NCI_DIST_inside.csv, NCI_DIST_buffer10km.csv
#             NCI_FIRMS_inside.csv, NCI_FIRMS_buffer10km.csv
#             NCI_Hansen_inside.csv, NCI_Hansen_buffer10km.csv
#           priority_areas.csv (from Step 1)
#           NCI_species_pa_occ.xlsx (biodiversity data)
#
# Outputs:  protection_effectiveness.csv  — main results table
#           threat_biodiversity_summary.csv — linked threat + species data
#           Figures in Figures/ subdirectory
#
# Author:   Wilderson Medina PhD / NCI Biodiversity Assessment
# Date:     April 2026
# ============================================================================

library(tidyverse)
library(readxl)

# ─────────────────────────────────────────────────────────────────────────────
# 1. CONFIGURATION
# ─────────────────────────────────────────────────────────────────────────────

# Input paths — ADJUST to where your GEE exports are saved
GEE_DIR        <- "Data/Threat_Analysis/GEE_exports"
PRIORITY_CSV   <- "Data/Threat_Analysis/priority_areas.csv"
PA_OCC_XLSX    <- "Data/NCI_species_pa_occ.xlsx"
SPATIAL_SUMMARY <- "Data/Threat_Analysis/Spatial/spatial_summary.csv"

# Output paths
OUTPUT_DIR <- "Data/Threat_Analysis/Results"
FIGURE_DIR <- "Data/Threat_Analysis/Figures"
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(FIGURE_DIR, recursive = TRUE, showWarnings = FALSE)

# Pixel area in hectares (30m × 30m = 900 m² = 0.09 ha)
PIXEL_HA <- 0.09
PIXEL_KM2 <- 0.0009


# ─────────────────────────────────────────────────────────────────────────────
# 2. LOAD GEE EXPORTS
# ─────────────────────────────────────────────────────────────────────────────

cat("Loading GEE exports...\n")

# DIST-ALERT data
dist_inside  <- read_csv(file.path(GEE_DIR, "NCI_DIST_inside.csv"),
                          show_col_types = FALSE)
dist_buffer  <- read_csv(file.path(GEE_DIR, "NCI_DIST_buffer10km.csv"),
                          show_col_types = FALSE)

# FIRMS fire data
fire_inside  <- read_csv(file.path(GEE_DIR, "NCI_FIRMS_inside.csv"),
                          show_col_types = FALSE)
fire_buffer  <- read_csv(file.path(GEE_DIR, "NCI_FIRMS_buffer10km.csv"),
                          show_col_types = FALSE)

# Hansen historical data
hansen_inside <- read_csv(file.path(GEE_DIR, "NCI_Hansen_inside.csv"),
                           show_col_types = FALSE)
hansen_buffer <- read_csv(file.path(GEE_DIR, "NCI_Hansen_buffer10km.csv"),
                           show_col_types = FALSE)

cat("  ✓ All GEE exports loaded\n")

# ─────────────────────────────────────────────────────────────────────────────
# 3. COMPUTE DISTURBANCE RATES
# ─────────────────────────────────────────────────────────────────────────────
# The key metric: what proportion of each area experienced disturbance?
# ever_disturbed_sum  = number of pixels that were disturbed
# ever_disturbed_count = total number of pixels in the polygon

cat("\nComputing disturbance rates...\n")

# DIST-ALERT rates
dist_rates <- dist_inside |>
  select(poly_id, pais, tier,
         dist_pixels_inside  = ever_disturbed_sum,
         total_pixels_inside = ever_disturbed_count,
         mean_anomaly_inside = max_veg_anomaly_mean) |>
  left_join(
    dist_buffer |>
      select(poly_id,
             dist_pixels_buffer  = ever_disturbed_sum,
             total_pixels_buffer = ever_disturbed_count,
             mean_anomaly_buffer = max_veg_anomaly_mean),
    by = "poly_id"
  ) |>
  mutate(
    # Disturbance rates (proportion of area disturbed)
    dist_rate_inside  = dist_pixels_inside / total_pixels_inside,
    dist_rate_buffer  = dist_pixels_buffer / total_pixels_buffer,

    # Disturbance area in hectares
    dist_ha_inside  = dist_pixels_inside * PIXEL_HA,
    dist_ha_buffer  = dist_pixels_buffer * PIXEL_HA,

    # Protection ratio: how much LESS disturbance inside vs outside
    # 1.0 = perfect protection (zero disturbance inside, some outside)
    # 0.0 = no effect (same rate inside and outside)
    # Negative = worse inside than outside
    protection_ratio = ifelse(
      dist_rate_buffer > 0,
      1 - (dist_rate_inside / dist_rate_buffer),
      NA_real_
    ),

    # Avoided disturbance in hectares
    # = (buffer rate - inside rate) × inside area in hectares
    inside_area_ha = total_pixels_inside * PIXEL_HA,
    avoided_dist_ha = (dist_rate_buffer - dist_rate_inside) * inside_area_ha
  )

# FIRMS fire rates
fire_rates <- fire_inside |>
  select(poly_id,
         fire_sum_inside  = fire_count_sum,
         fire_pixels_inside = fire_count_count) |>
  left_join(
    fire_buffer |>
      select(poly_id,
             fire_sum_buffer  = fire_count_sum,
             fire_pixels_buffer = fire_count_count),
    by = "poly_id"
  ) |>
  mutate(
    fire_density_inside  = fire_sum_inside / (fire_pixels_inside * 0.01),  # per km²
    fire_density_buffer  = fire_sum_buffer / (fire_pixels_buffer * 0.01),
    fire_protection_ratio = ifelse(
      fire_density_buffer > 0,
      1 - (fire_density_inside / fire_density_buffer),
      NA_real_
    )
  )

# Hansen historical rates
hansen_rates <- hansen_inside |>
  select(poly_id,
         treecover_mean_inside = treecover2000_mean,
         total_loss_inside = loss_sum,
         loss_pixels_inside = loss_count,
         loss_2020_inside = loss_2020_sum,
         loss_2021_inside = loss_2021_sum,
         loss_2022_inside = loss_2022_sum,
         loss_2023_inside = loss_2023_sum) |>
  left_join(
    hansen_buffer |>
      select(poly_id,
             treecover_mean_buffer = treecover2000_mean,
             total_loss_buffer = loss_sum,
             loss_pixels_buffer = loss_count,
             loss_2020_buffer = loss_2020_sum,
             loss_2021_buffer = loss_2021_sum,
             loss_2022_buffer = loss_2022_sum,
             loss_2023_buffer = loss_2023_sum),
    by = "poly_id"
  ) |>
  mutate(
    # Historical loss rate (2001-2023)
    loss_rate_inside = total_loss_inside / loss_pixels_inside,
    loss_rate_buffer = total_loss_buffer / loss_pixels_buffer,

    # Recent annual loss rate (2020-2023 average)
    recent_loss_inside = (loss_2020_inside + loss_2021_inside +
                           loss_2022_inside + loss_2023_inside) / 4,
    recent_loss_buffer = (loss_2020_buffer + loss_2021_buffer +
                           loss_2022_buffer + loss_2023_buffer) / 4,

    historical_protection_ratio = ifelse(
      loss_rate_buffer > 0,
      1 - (loss_rate_inside / loss_rate_buffer),
      NA_real_
    )
  )

# ─────────────────────────────────────────────────────────────────────────────
# 4. COMBINE ALL THREAT DATA
# ─────────────────────────────────────────────────────────────────────────────

cat("Combining threat metrics...\n")

threat_combined <- dist_rates |>
  select(poly_id, pais, tier,
         dist_rate_inside, dist_rate_buffer, protection_ratio,
         dist_ha_inside, avoided_dist_ha, mean_anomaly_inside) |>
  left_join(
    fire_rates |> select(poly_id, fire_density_inside, fire_density_buffer,
                         fire_protection_ratio),
    by = "poly_id"
  ) |>
  left_join(
    hansen_rates |> select(poly_id, treecover_mean_inside,
                           loss_rate_inside, loss_rate_buffer,
                           historical_protection_ratio),
    by = "poly_id"
  )

# ─────────────────────────────────────────────────────────────────────────────
# 5. LINK TO BIODIVERSITY DATA
# ─────────────────────────────────────────────────────────────────────────────

cat("Linking to biodiversity data...\n")

# Load occurrence data
pa_occ <- read_excel(PA_OCC_XLSX) |>
  filter(layer == "pa") |>
  mutate(poly_id = trimws(poly_id))

# Load priority scores
priority <- read_csv(PRIORITY_CSV, show_col_types = FALSE)

# Build final table
threat_biodiversity <- threat_combined |>
  left_join(
    pa_occ |> select(poly_id, n_species_occ = n_species,
                     n_threatened_occ = n_threatened,
                     n_endemic_occ = n_endemic),
    by = "poly_id"
  ) |>
  left_join(
    priority |> select(poly_id, composite_score, area_km2),
    by = "poly_id"
  ) |>
  mutate(
    # Biodiversity at Risk index:
    # combines confirmed threatened species with actual disturbance rate
    biodiversity_risk = n_threatened_occ * dist_rate_inside,

    # Protection effectiveness weighted by conservation importance
    weighted_effectiveness = protection_ratio * composite_score
  ) |>
  arrange(desc(biodiversity_risk))

# ─────────────────────────────────────────────────────────────────────────────
# 6. STATISTICAL TESTS
# ─────────────────────────────────────────────────────────────────────────────

cat("\n")
cat("═══════════════════════════════════════════════════════════════════\n")
cat("  STATISTICAL RESULTS\n")
cat("═══════════════════════════════════════════════════════════════════\n\n")

# Test: Is disturbance significantly lower inside than outside?
cat("DIST-ALERT: Is disturbance lower inside conservation areas?\n")
cat("─────────────────────────────────────────────────────────────\n")

wt <- wilcox.test(
  threat_biodiversity$dist_rate_inside,
  threat_biodiversity$dist_rate_buffer,
  paired = TRUE,
  alternative = "less"
)

cat(sprintf("  Paired Wilcoxon signed-rank test (one-sided)\n"))
cat(sprintf("  V = %.1f, p-value = %.4f\n", wt$statistic, wt$p.value))
cat(sprintf("  Mean inside:  %.4f (%.2f%%)\n",
            mean(threat_biodiversity$dist_rate_inside, na.rm = TRUE),
            mean(threat_biodiversity$dist_rate_inside, na.rm = TRUE) * 100))
cat(sprintf("  Mean buffer:  %.4f (%.2f%%)\n",
            mean(threat_biodiversity$dist_rate_buffer, na.rm = TRUE),
            mean(threat_biodiversity$dist_rate_buffer, na.rm = TRUE) * 100))
cat(sprintf("  Mean protection ratio: %.2f\n",
            mean(threat_biodiversity$protection_ratio, na.rm = TRUE)))
cat(sprintf("  Total avoided disturbance: %.0f ha\n\n",
            sum(threat_biodiversity$avoided_dist_ha, na.rm = TRUE)))

# Fire test
if (any(!is.na(threat_biodiversity$fire_protection_ratio))) {
  cat("FIRMS: Is fire activity lower inside?\n")
  cat("─────────────────────────────────────\n")
  wt_fire <- wilcox.test(
    threat_biodiversity$fire_density_inside,
    threat_biodiversity$fire_density_buffer,
    paired = TRUE,
    alternative = "less"
  )
  cat(sprintf("  p-value = %.4f\n", wt_fire$p.value))
  cat(sprintf("  Mean fire protection ratio: %.2f\n\n",
              mean(threat_biodiversity$fire_protection_ratio, na.rm = TRUE)))
}

# ─────────────────────────────────────────────────────────────────────────────
# 7. VISUALIZATIONS
# ─────────────────────────────────────────────────────────────────────────────

cat("Generating figures...\n")

# Figure 1: Inside vs. Outside disturbance rates, ordered by threatened species
fig1_data <- threat_biodiversity |>
  filter(!is.na(dist_rate_inside), !is.na(dist_rate_buffer)) |>
  arrange(desc(n_threatened_occ)) |>
  slice_head(n = 20) |>
  pivot_longer(cols = c(dist_rate_inside, dist_rate_buffer),
               names_to = "zone", values_to = "rate") |>
  mutate(
    zone = recode(zone,
                  "dist_rate_inside" = "Inside PA",
                  "dist_rate_buffer" = "Buffer (unprotected)"),
    label = paste0(poly_id, " (", n_threatened_occ, " thr.)")
  )

p1 <- ggplot(fig1_data, aes(x = reorder(label, n_threatened_occ),
                             y = rate * 100, fill = zone)) +
  geom_col(position = "dodge", width = 0.7) +
  coord_flip() +
  scale_fill_manual(values = c("Inside PA" = "#2E86AB",
                                "Buffer (unprotected)" = "#E74C3C")) +
  labs(
    title = "Vegetation Disturbance: Inside vs. Outside NCI Conservation Areas",
    subtitle = "Areas ordered by confirmed threatened bird species (DIST-ALERT, 2024-2025)",
    x = NULL,
    y = "Disturbance rate (%)",
    fill = NULL,
    caption = "Source: OPERA DIST-ALERT V1, eBird occurrence records"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top",
        plot.title = element_text(face = "bold"))

ggsave(file.path(FIGURE_DIR, "fig1_inside_vs_outside.png"),
       p1, width = 12, height = 8, dpi = 300)
cat("  ✓ Figure 1 saved\n")

# Figure 2: Protection ratio vs. conservation importance
p2 <- ggplot(threat_biodiversity |> filter(!is.na(protection_ratio)),
             aes(x = composite_score, y = protection_ratio)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(aes(size = n_threatened_occ, color = pais), alpha = 0.7) +
  geom_text(aes(label = ifelse(protection_ratio > 0.5 | protection_ratio < -0.2,
                                poly_id, "")),
            size = 2.5, hjust = -0.1, vjust = -0.5) +
  scale_color_brewer(palette = "Set2") +
  scale_size_continuous(range = c(2, 10), name = "Confirmed\nthreatened spp") +
  labs(
    title = "Protection Effectiveness vs. Conservation Importance",
    subtitle = "Positive ratio = less disturbance inside; bubble size = threatened species",
    x = "Conservation importance (composite score)",
    y = "Protection ratio (1 = full protection, 0 = no effect)",
    color = "Country",
    caption = "Source: OPERA DIST-ALERT, NCI Biodiversity Assessment Report No. 02"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "right",
        plot.title = element_text(face = "bold"))

ggsave(file.path(FIGURE_DIR, "fig2_effectiveness_vs_importance.png"),
       p2, width = 11, height = 7, dpi = 300)
cat("  ✓ Figure 2 saved\n")

# Figure 3: Historical tree cover loss trends (inside vs. outside)
fig3_data <- hansen_rates |>
  select(poly_id,
         `2020 (inside)` = loss_2020_inside, `2020 (buffer)` = loss_2020_buffer,
         `2021 (inside)` = loss_2021_inside, `2021 (buffer)` = loss_2021_buffer,
         `2022 (inside)` = loss_2022_inside, `2022 (buffer)` = loss_2022_buffer,
         `2023 (inside)` = loss_2023_inside, `2023 (buffer)` = loss_2023_buffer) |>
  pivot_longer(-poly_id, names_to = "year_zone", values_to = "loss_pixels") |>
  separate(year_zone, into = c("year", "zone"), sep = " \\(") |>
  mutate(
    zone = str_remove(zone, "\\)"),
    year = as.integer(year),
    loss_ha = loss_pixels * PIXEL_HA
  ) |>
  group_by(year, zone) |>
  summarise(total_loss_ha = sum(loss_ha, na.rm = TRUE), .groups = "drop")

p3 <- ggplot(fig3_data, aes(x = year, y = total_loss_ha, color = zone, group = zone)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  scale_color_manual(values = c("inside" = "#2E86AB", "buffer" = "#E74C3C")) +
  labs(
    title = "Annual Tree Cover Loss: NCI Areas vs. Surrounding Unprotected Land",
    subtitle = "Hansen Global Forest Change (2020-2023), priority conservation areas",
    x = "Year", y = "Tree cover loss (hectares)",
    color = "Zone",
    caption = "Source: Hansen/UMD/Google/USGS/NASA"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top",
        plot.title = element_text(face = "bold"))

ggsave(file.path(FIGURE_DIR, "fig3_historical_loss_trends.png"),
       p3, width = 10, height = 6, dpi = 300)
cat("  ✓ Figure 3 saved\n")

# ─────────────────────────────────────────────────────────────────────────────
# 8. EXPORT RESULTS
# ─────────────────────────────────────────────────────────────────────────────

cat("\nExporting results...\n")

# Main results table
write_csv(
  threat_biodiversity |>
    select(poly_id, pais, tier, area_km2,
           n_species_occ, n_threatened_occ, n_endemic_occ, composite_score,
           dist_rate_inside, dist_rate_buffer, protection_ratio,
           dist_ha_inside, avoided_dist_ha,
           fire_density_inside, fire_density_buffer, fire_protection_ratio,
           treecover_mean_inside, loss_rate_inside, loss_rate_buffer,
           historical_protection_ratio,
           biodiversity_risk, weighted_effectiveness),
  file.path(OUTPUT_DIR, "protection_effectiveness.csv")
)
cat("  ✓ protection_effectiveness.csv saved\n")

# Summary for reporting
summary_stats <- threat_biodiversity |>
  group_by(tier) |>
  summarise(
    n_areas = n(),
    mean_protection_ratio = mean(protection_ratio, na.rm = TRUE),
    median_protection_ratio = median(protection_ratio, na.rm = TRUE),
    total_avoided_ha = sum(avoided_dist_ha, na.rm = TRUE),
    total_threatened_spp = sum(n_threatened_occ, na.rm = TRUE),
    mean_dist_rate_inside = mean(dist_rate_inside, na.rm = TRUE),
    mean_dist_rate_buffer = mean(dist_rate_buffer, na.rm = TRUE),
    .groups = "drop"
  )

write_csv(summary_stats, file.path(OUTPUT_DIR, "summary_by_tier.csv"))

# ─────────────────────────────────────────────────────────────────────────────
# 9. NARRATIVE SUMMARY
# ─────────────────────────────────────────────────────────────────────────────

cat("\n")
cat("═══════════════════════════════════════════════════════════════════\n")
cat("  NARRATIVE SUMMARY — for Report No. 03\n")
cat("═══════════════════════════════════════════════════════════════════\n\n")

n_effective <- sum(threat_biodiversity$protection_ratio > 0, na.rm = TRUE)
n_total     <- sum(!is.na(threat_biodiversity$protection_ratio))
total_avoided <- sum(threat_biodiversity$avoided_dist_ha, na.rm = TRUE)
mean_pr <- mean(threat_biodiversity$protection_ratio, na.rm = TRUE)

cat(sprintf(
  "Across %d priority conservation areas analyzed, %d (%.0f%%) showed lower\n",
  n_total, n_effective, n_effective/n_total*100
))
cat(sprintf(
  "vegetation disturbance rates inside than in surrounding unprotected areas\n"
))
cat(sprintf(
  "(mean protection ratio: %.2f). NCI conservation management avoided an\n",
  mean_pr
))
cat(sprintf(
  "estimated %.0f hectares of vegetation disturbance during the analysis\n",
  total_avoided
))
cat("period, protecting habitat for confirmed threatened and endemic bird\n")
cat("species documented through field observations.\n\n")

# Top performing areas
cat("Strongest protection effectiveness (by protection ratio):\n")
threat_biodiversity |>
  filter(!is.na(protection_ratio)) |>
  arrange(desc(protection_ratio)) |>
  slice_head(n = 5) |>
  select(poly_id, pais, protection_ratio, n_threatened_occ, avoided_dist_ha) |>
  print()

cat("\nHighest biodiversity at risk (threatened spp × disturbance rate):\n")
threat_biodiversity |>
  filter(!is.na(biodiversity_risk)) |>
  arrange(desc(biodiversity_risk)) |>
  slice_head(n = 5) |>
  select(poly_id, pais, biodiversity_risk, n_threatened_occ, dist_rate_inside) |>
  print()

cat("\n\nAll outputs saved to:", OUTPUT_DIR, "\n")
cat("Figures saved to:", FIGURE_DIR, "\n")
cat("Done.\n")
