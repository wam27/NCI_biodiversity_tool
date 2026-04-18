# ============================================================================
# NCI THREAT ANALYSIS — STEP 4: PROTECTION EFFECTIVENESS ANALYSIS
# ============================================================================
# Computes protection effectiveness by comparing tree cover loss (Hansen)
# and fire activity (FIRMS) inside NCI conservation areas vs. unprotected
# buffer zones. Links results to confirmed biodiversity data.
#
# Inputs:   GEE exports (from Step 3):
#             NCI_Hansen_inside.csv, NCI_Hansen_buffer10km.csv
#             NCI_FIRMS_inside.csv, NCI_FIRMS_buffer10km.csv
#           priority_areas.csv (from Step 1)
#           NCI_species_pa_occ.xlsx (biodiversity data)
#
# Outputs:  protection_effectiveness.csv
#           summary_by_tier.csv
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

GEE_DIR      <- "Data/Threat_Analysis/GEE_exports"
PRIORITY_CSV <- "Data/Threat_Analysis/priority_areas.csv"
PA_OCC_XLSX  <- "NCI_species_pa_occ.xlsx"

OUTPUT_DIR <- "Data/Threat_Analysis/Results"
FIGURE_DIR <- "Data/Threat_Analysis/Figures"
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(FIGURE_DIR, recursive = TRUE, showWarnings = FALSE)

# Pixel area: Hansen is 30 m × 30 m = 900 m²
PIXEL_HA  <- 0.09
PIXEL_KM2 <- 0.0009


# ─────────────────────────────────────────────────────────────────────────────
# 2. LOAD GEE EXPORTS
# ─────────────────────────────────────────────────────────────────────────────

cat("Loading GEE exports...\n")

hansen_inside <- read_csv(file.path(GEE_DIR, "NCI_Hansen_inside.csv"),
                          show_col_types = FALSE)
hansen_buffer <- read_csv(file.path(GEE_DIR, "NCI_Hansen_buffer10km.csv"),
                          show_col_types = FALSE)

fire_inside <- read_csv(file.path(GEE_DIR, "NCI_FIRMS_inside.csv"),
                        show_col_types = FALSE)
fire_buffer <- read_csv(file.path(GEE_DIR, "NCI_FIRMS_buffer10km.csv"),
                        show_col_types = FALSE)

cat("  ✓ All GEE exports loaded\n")


# ─────────────────────────────────────────────────────────────────────────────
# 3. COMPUTE TREE COVER LOSS RATES (HANSEN)
# ─────────────────────────────────────────────────────────────────────────────
# loss_sum   = number of 30m pixels that lost tree cover
# loss_count = total number of 30m pixels in the polygon
# Each pixel = 0.09 ha

cat("\nComputing tree cover loss rates...\n")

hansen_rates <- hansen_inside |>
  select(poly_id, pais, tier,
         tc_mean_inside     = treecover2000_mean,
         total_loss_inside  = loss_sum,
         total_pixels_inside = loss_count,
         l2020_in = loss_2020_sum,
         l2021_in = loss_2021_sum,
         l2022_in = loss_2022_sum,
         l2023_in = loss_2023_sum,
         l2024_in = loss_2024_sum,
         l_recent_in  = loss_2020_2024_sum,
         l_early_in   = loss_2001_2010_sum,
         l_mid_in     = loss_2011_2019_sum) |>
  left_join(
    hansen_buffer |>
      select(poly_id,
             tc_mean_buffer      = treecover2000_mean,
             total_loss_buffer   = loss_sum,
             total_pixels_buffer = loss_count,
             l2020_buf = loss_2020_sum,
             l2021_buf = loss_2021_sum,
             l2022_buf = loss_2022_sum,
             l2023_buf = loss_2023_sum,
             l2024_buf = loss_2024_sum,
             l_recent_buf = loss_2020_2024_sum,
             l_early_buf  = loss_2001_2010_sum,
             l_mid_buf    = loss_2011_2019_sum),
    by = "poly_id"
  ) |>
  mutate(
    # ── Total loss rates (2001-2024) ──
    loss_rate_inside  = total_loss_inside / total_pixels_inside,
    loss_rate_buffer  = total_loss_buffer / total_pixels_buffer,

    # ── Recent loss rates (2020-2024) ──
    recent_loss_rate_inside = l_recent_in / total_pixels_inside,
    recent_loss_rate_buffer = l_recent_buf / total_pixels_buffer,

    # ── Protection ratio (recent period) ──
    # 1.0 = perfect protection; 0 = no effect; negative = worse inside
    protection_ratio = ifelse(
      recent_loss_rate_buffer > 0,
      1 - (recent_loss_rate_inside / recent_loss_rate_buffer),
      NA_real_
    ),

    # ── Area calculations ──
    inside_area_ha     = total_pixels_inside * PIXEL_HA,
    recent_loss_ha_in  = l_recent_in * PIXEL_HA,
    recent_loss_ha_buf = l_recent_buf * PIXEL_HA,

    # ── Avoided tree cover loss (hectares) ──
    # How many hectares would have been lost inside the PA
    # if it had the same loss rate as the unprotected buffer
    avoided_loss_ha = (recent_loss_rate_buffer - recent_loss_rate_inside) * inside_area_ha,

    # ── Annual loss for each recent year (hectares inside) ──
    loss_2020_ha = l2020_in * PIXEL_HA,
    loss_2021_ha = l2021_in * PIXEL_HA,
    loss_2022_ha = l2022_in * PIXEL_HA,
    loss_2023_ha = l2023_in * PIXEL_HA,
    loss_2024_ha = l2024_in * PIXEL_HA,

    # ── Trend: is loss accelerating or decelerating? ──
    # Compare recent annual average to historical annual average
    avg_annual_early = (l_early_in * PIXEL_HA) / 10,   # 2001-2010, 10 years
    avg_annual_mid   = (l_mid_in * PIXEL_HA) / 9,      # 2011-2019, 9 years
    avg_annual_recent = (l_recent_in * PIXEL_HA) / 5    # 2020-2024, 5 years
  )


# ─────────────────────────────────────────────────────────────────────────────
# 4. COMPUTE FIRE RATES (FIRMS)
# ─────────────────────────────────────────────────────────────────────────────

cat("Computing fire rates...\n")

fire_rates <- fire_inside |>
  select(poly_id,
         fire_recent_inside = fire_count_recent_sum,
         fire_pixels_inside = fire_count_recent_count,
         fire_hist_inside   = fire_count_hist_sum) |>
  left_join(
    fire_buffer |>
      select(poly_id,
             fire_recent_buffer = fire_count_recent_sum,
             fire_pixels_buffer = fire_count_recent_count,
             fire_hist_buffer   = fire_count_hist_sum),
    by = "poly_id"
  ) |>
  mutate(
    # Fire density: detections per km² (FIRMS pixels are ~500m in our extraction)
    fire_density_inside = fire_recent_inside / (fire_pixels_inside * 0.25),
    fire_density_buffer = fire_recent_buffer / (fire_pixels_buffer * 0.25),

    fire_protection_ratio = ifelse(
      fire_density_buffer > 0,
      1 - (fire_density_inside / fire_density_buffer),
      NA_real_
    )
  )


# ─────────────────────────────────────────────────────────────────────────────
# 5. LINK TO BIODIVERSITY DATA
# ─────────────────────────────────────────────────────────────────────────────

cat("Linking to biodiversity data...\n")

pa_occ <- read_excel(PA_OCC_XLSX) |>
  filter(layer == "pa") |>
  mutate(poly_id = trimws(poly_id))

priority <- read_csv(PRIORITY_CSV, show_col_types = FALSE)

# Combine everything
results <- hansen_rates |>
  left_join(
    fire_rates |> select(poly_id, fire_density_inside, fire_density_buffer,
                         fire_protection_ratio),
    by = "poly_id"
  ) |>
  left_join(
    pa_occ |> select(poly_id,
                     n_species_occ    = n_species,
                     n_threatened_occ = n_threatened,
                     n_endemic_occ    = n_endemic),
    by = "poly_id"
  ) |>
  left_join(
    priority |> select(poly_id, composite_score, area_sqkm),
    by = "poly_id"
  ) |>
  mutate(
    # Biodiversity at risk: threatened species × recent loss rate
    biodiversity_risk = n_threatened_occ * recent_loss_rate_inside
  ) |>
  arrange(desc(biodiversity_risk))


# ─────────────────────────────────────────────────────────────────────────────
# 6. STATISTICAL TESTS
# ─────────────────────────────────────────────────────────────────────────────

cat("\n")
cat("═══════════════════════════════════════════════════════════════════\n")
cat("  STATISTICAL RESULTS\n")
cat("═══════════════════════════════════════════════════════════════════\n\n")

# Test: Is tree cover loss significantly lower inside than outside?
cat("HANSEN: Is tree cover loss lower inside conservation areas?\n")
cat("  Period: 2020-2024 (recent)\n")
cat("─────────────────────────────────────────────────────────────────\n")

wt <- wilcox.test(
  results$recent_loss_rate_inside,
  results$recent_loss_rate_buffer,
  paired = TRUE,
  alternative = "less"
)

cat(sprintf("  Paired Wilcoxon signed-rank test (one-sided)\n"))
cat(sprintf("  V = %.1f, p-value = %s\n", wt$statistic,
            ifelse(wt$p.value < 0.001, "< 0.001", sprintf("%.4f", wt$p.value))))
cat(sprintf("  Mean loss rate inside:  %.4f (%.2f%%)\n",
            mean(results$recent_loss_rate_inside, na.rm = TRUE),
            mean(results$recent_loss_rate_inside, na.rm = TRUE) * 100))
cat(sprintf("  Mean loss rate buffer:  %.4f (%.2f%%)\n",
            mean(results$recent_loss_rate_buffer, na.rm = TRUE),
            mean(results$recent_loss_rate_buffer, na.rm = TRUE) * 100))
cat(sprintf("  Mean protection ratio:  %.2f\n",
            mean(results$protection_ratio, na.rm = TRUE)))
cat(sprintf("  Total avoided loss:     %.0f ha\n\n",
            sum(results$avoided_loss_ha, na.rm = TRUE)))

# Fire test
cat("FIRMS: Is fire activity lower inside?\n")
cat("  Period: 2023-2025 (recent)\n")
cat("─────────────────────────────────────────────────────────────────\n")

wt_fire <- wilcox.test(
  results$fire_density_inside,
  results$fire_density_buffer,
  paired = TRUE,
  alternative = "less"
)

cat(sprintf("  p-value = %s\n",
            ifelse(wt_fire$p.value < 0.001, "< 0.001",
                   sprintf("%.4f", wt_fire$p.value))))
cat(sprintf("  Mean fire protection ratio: %.2f\n\n",
            mean(results$fire_protection_ratio, na.rm = TRUE)))


# ─────────────────────────────────────────────────────────────────────────────
# 7. FIGURES
# ─────────────────────────────────────────────────────────────────────────────

cat("Generating figures...\n")

# ── Figure 1: Inside vs. outside loss rates ──────────────────────────────────
fig1_data <- results |>
  filter(!is.na(recent_loss_rate_inside), !is.na(recent_loss_rate_buffer)) |>
  arrange(desc(n_threatened_occ)) |>
  slice_head(n = 20) |>
  select(poly_id, n_threatened_occ, recent_loss_rate_inside, recent_loss_rate_buffer) |>
  pivot_longer(cols = c(recent_loss_rate_inside, recent_loss_rate_buffer),
               names_to = "zone", values_to = "rate") |>
  mutate(
    zone = recode(zone,
                  "recent_loss_rate_inside" = "Inside PA",
                  "recent_loss_rate_buffer" = "Buffer (unprotected)"),
    label = paste0(poly_id, " (", n_threatened_occ, " thr.)")
  )

p1 <- ggplot(fig1_data, aes(x = reorder(label, n_threatened_occ),
                             y = rate * 100, fill = zone)) +
  geom_col(position = "dodge", width = 0.7) +
  coord_flip() +
  scale_fill_manual(values = c("Inside PA" = "#2E86AB",
                                "Buffer (unprotected)" = "#E74C3C")) +
  labs(
    title = "Tree Cover Loss: Inside vs. Outside NCI Conservation Areas",
    subtitle = "Hansen v1.12, 2020-2024. Areas ordered by confirmed threatened species.",
    x = NULL,
    y = "Tree cover loss rate (%)",
    fill = NULL,
    caption = "Source: Hansen/UMD Global Forest Change 2024 v1.12, eBird occurrence records"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top",
        plot.title = element_text(face = "bold"))

ggsave(file.path(FIGURE_DIR, "fig1_inside_vs_outside_loss.png"),
       p1, width = 12, height = 8, dpi = 300)
cat("  ✓ Figure 1 saved\n")

# ── Figure 2: Protection ratio vs. conservation importance ───────────────────
p2 <- ggplot(results |> filter(!is.na(protection_ratio)),
             aes(x = composite_score, y = protection_ratio)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(aes(size = n_threatened_occ, color = pais), alpha = 0.7) +
  geom_text(aes(label = ifelse(
    protection_ratio > 0.5 | protection_ratio < -0.2,
    poly_id, "")),
    size = 2.5, hjust = -0.1, vjust = -0.5) +
  scale_color_brewer(palette = "Set2") +
  scale_size_continuous(range = c(2, 10), name = "Confirmed\nthreatened spp") +
  labs(
    title = "Protection Effectiveness vs. Conservation Importance",
    subtitle = "Positive ratio = less tree loss inside than outside (2020-2024)",
    x = "Conservation importance (composite score)",
    y = "Protection ratio (1 = full protection, 0 = no effect)",
    color = "Country",
    caption = "Source: Hansen v1.12, NCI Biodiversity Assessment Report No. 02"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "right",
        plot.title = element_text(face = "bold"))

ggsave(file.path(FIGURE_DIR, "fig2_effectiveness_vs_importance.png"),
       p2, width = 11, height = 7, dpi = 300)
cat("  ✓ Figure 2 saved\n")

# ── Figure 3: Loss trend over three periods ──────────────────────────────────
fig3_data <- results |>
  select(poly_id,
         `2001-2010 (inside)` = avg_annual_early,
         `2011-2019 (inside)` = avg_annual_mid,
         `2020-2024 (inside)` = avg_annual_recent) |>
  pivot_longer(-poly_id, names_to = "period", values_to = "avg_annual_loss_ha") |>
  group_by(period) |>
  summarise(total_avg_annual = sum(avg_annual_loss_ha, na.rm = TRUE),
            .groups = "drop") |>
  mutate(period = factor(period, levels = c(
    "2001-2010 (inside)", "2011-2019 (inside)", "2020-2024 (inside)")))

p3 <- ggplot(fig3_data, aes(x = period, y = total_avg_annual, fill = period)) +
  geom_col(width = 0.6) +
  scale_fill_manual(values = c("#2E86AB", "#E8963E", "#E74C3C")) +
  labs(
    title = "Tree Cover Loss Trend in NCI Priority Areas",
    subtitle = "Average annual loss (hectares) across three periods",
    x = NULL,
    y = "Average annual tree cover loss (ha)",
    caption = "Source: Hansen/UMD Global Forest Change 2024 v1.12"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none",
        plot.title = element_text(face = "bold"))

ggsave(file.path(FIGURE_DIR, "fig3_loss_trend.png"),
       p3, width = 9, height = 6, dpi = 300)
cat("  ✓ Figure 3 saved\n")

# ── Figure 4: Annual loss inside vs buffer (2020-2024) ───────────────────────
fig4_data <- results |>
  select(poly_id,
         `2020_in` = l2020_in, `2020_buf` = l2020_buf,
         `2021_in` = l2021_in, `2021_buf` = l2021_buf,
         `2022_in` = l2022_in, `2022_buf` = l2022_buf,
         `2023_in` = l2023_in, `2023_buf` = l2023_buf,
         `2024_in` = l2024_in, `2024_buf` = l2024_buf) |>
  pivot_longer(-poly_id, names_to = "year_zone", values_to = "loss_pixels") |>
  separate(year_zone, into = c("year", "zone"), sep = "_") |>
  mutate(
    zone = recode(zone, "in" = "Inside PA", "buf" = "Buffer"),
    year = as.integer(year),
    loss_ha = loss_pixels * PIXEL_HA
  ) |>
  group_by(year, zone) |>
  summarise(total_ha = sum(loss_ha, na.rm = TRUE), .groups = "drop")

p4 <- ggplot(fig4_data, aes(x = year, y = total_ha, color = zone, group = zone)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  scale_color_manual(values = c("Inside PA" = "#2E86AB", "Buffer" = "#E74C3C")) +
  labs(
    title = "Annual Tree Cover Loss: Inside vs. Outside NCI Areas",
    subtitle = "Hansen v1.12 (2020-2024), all priority conservation areas combined",
    x = "Year", y = "Tree cover loss (hectares)",
    color = "Zone",
    caption = "Source: Hansen/UMD Global Forest Change 2024 v1.12"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top",
        plot.title = element_text(face = "bold"))

ggsave(file.path(FIGURE_DIR, "fig4_annual_inside_vs_buffer.png"),
       p4, width = 10, height = 6, dpi = 300)
cat("  ✓ Figure 4 saved\n")


# ─────────────────────────────────────────────────────────────────────────────
# 8. EXPORT RESULTS
# ─────────────────────────────────────────────────────────────────────────────

cat("\nExporting results...\n")

write_csv(
  results |>
    select(poly_id, pais, tier, area_sqkm,
           n_species_occ, n_threatened_occ, n_endemic_occ, composite_score,
           tc_mean_inside, tc_mean_buffer,
           recent_loss_rate_inside, recent_loss_rate_buffer, protection_ratio,
           recent_loss_ha_in, avoided_loss_ha,
           loss_2020_ha, loss_2021_ha, loss_2022_ha, loss_2023_ha, loss_2024_ha,
           avg_annual_early, avg_annual_mid, avg_annual_recent,
           fire_density_inside, fire_density_buffer, fire_protection_ratio,
           biodiversity_risk),
  file.path(OUTPUT_DIR, "protection_effectiveness.csv")
)
cat("  ✓ protection_effectiveness.csv\n")

# Summary by tier
summary_stats <- results |>
  group_by(tier) |>
  summarise(
    n_areas                 = n(),
    mean_protection_ratio   = round(mean(protection_ratio, na.rm = TRUE), 3),
    median_protection_ratio = round(median(protection_ratio, na.rm = TRUE), 3),
    total_avoided_ha        = round(sum(avoided_loss_ha, na.rm = TRUE), 1),
    total_threatened_spp    = sum(n_threatened_occ, na.rm = TRUE),
    mean_loss_rate_inside   = round(mean(recent_loss_rate_inside, na.rm = TRUE), 5),
    mean_loss_rate_buffer   = round(mean(recent_loss_rate_buffer, na.rm = TRUE), 5),
    .groups = "drop"
  )

write_csv(summary_stats, file.path(OUTPUT_DIR, "summary_by_tier.csv"))
cat("  ✓ summary_by_tier.csv\n")


# ─────────────────────────────────────────────────────────────────────────────
# 9. NARRATIVE SUMMARY
# ─────────────────────────────────────────────────────────────────────────────

cat("\n")
cat("═══════════════════════════════════════════════════════════════════\n")
cat("  NARRATIVE SUMMARY — for Report No. 03\n")
cat("═══════════════════════════════════════════════════════════════════\n\n")

n_effective  <- sum(results$protection_ratio > 0, na.rm = TRUE)
n_total      <- sum(!is.na(results$protection_ratio))
total_avoided <- sum(results$avoided_loss_ha, na.rm = TRUE)
mean_pr      <- mean(results$protection_ratio, na.rm = TRUE)

cat(sprintf(
  "Across %d priority conservation areas, %d (%.0f%%) experienced lower\n",
  n_total, n_effective, n_effective / n_total * 100
))
cat(sprintf(
  "tree cover loss than surrounding unprotected areas during 2020-2024\n"
))
cat(sprintf(
  "(mean protection ratio: %.2f). NCI conservation management avoided an\n",
  mean_pr
))
cat(sprintf(
  "estimated %.0f hectares of tree cover loss, protecting habitat for\n",
  total_avoided
))
cat("confirmed threatened and endemic bird species.\n\n")

cat("Top performing areas (strongest protection):\n")
results |>
  filter(!is.na(protection_ratio)) |>
  arrange(desc(protection_ratio)) |>
  slice_head(n = 5) |>
  select(poly_id, pais, protection_ratio, n_threatened_occ, avoided_loss_ha) |>
  print()

cat("\nHighest biodiversity at risk:\n")
results |>
  filter(!is.na(biodiversity_risk), biodiversity_risk > 0) |>
  arrange(desc(biodiversity_risk)) |>
  slice_head(n = 5) |>
  select(poly_id, pais, biodiversity_risk, n_threatened_occ,
         recent_loss_rate_inside) |>
  print()

cat("\n\nAll outputs saved to:", OUTPUT_DIR, "\n")
cat("Figures saved to:", FIGURE_DIR, "\n")

