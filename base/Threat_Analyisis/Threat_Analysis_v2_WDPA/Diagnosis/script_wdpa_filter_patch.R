# ============================================================================
# NCI THREAT ANALYSIS v2 — WDPA FILTERING PATCH
# ============================================================================
# Applies the WDPA quality filter discovered in the overlap diagnostic:
#   1. Reclassifies 179 WDPA points (94 international + 85 community)
#   2. Keeps only 2,821 WDPA-Strict (Cat Ib/II/IV national parks)
#   3. Re-runs the three-zone diagnosis (B1) with filtered WDPA
#   4. Adds Siete Iglesias to the governance buffer comparison
#   5. Updates the zone map
#
# WHAT DOES NOT CHANGE:
#   - NCI vs Unprotected matching (Phase C) — unaffected
#   - DiD analysis — unaffected
#   - Nacional vs Subnacional matching (Phase D1) — unaffected
#   - Governance regression (Phase D3) — unaffected
#
# Author:   Wilderson Medina PhD / NCI Biodiversity Assessment
# Date:     June 2026
# ============================================================================

library(tidyverse)
library(sf)
library(janitor)
library(stringi)
library(ggrepel)
library(patchwork)

sf::sf_use_s2(FALSE)

NCI_SHP  <- "Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp"
WDPA_SHP <- "Data/Protected_Areas/WDPA/WDPA_MCEPB.shp"
AOI_SHP  <- "Data/Protected_Areas/Programas/Supermosaicos/PA_AOI_threat.shp"
EA_CRS   <- "+proj=aea +lat_1=-5 +lat_2=2 +lat_0=-1.5 +lon_0=-78 +datum=WGS84"

OUTPUT_B <- "Output/Threat_Analysis_v2/Diagnosis"
OUTPUT_D <- "Output/Threat_Analysis_v2/Governance"
dir.create(OUTPUT_B, recursive = TRUE, showWarnings = FALSE)
dir.create(OUTPUT_D, recursive = TRUE, showWarnings = FALSE)

COL_NCI    <- "#2d8a4e"
COL_WDPA   <- "#4a7dc4"
COL_UNPROT <- "#c8a96e"
COL_AOI    <- "#333333"

ZONE_COLORS <- c("NCI" = COL_NCI, "WDPA" = COL_WDPA, "Unprotected" = COL_UNPROT)
ZONE_ORDER  <- c("NCI", "WDPA", "Unprotected")


# ═══════════════════════════════════════════════════════════════════════════
#  PART 1: RECLASSIFY WDPA POINTS
# ═══════════════════════════════════════════════════════════════════════════

cat("================================================================\n")
cat("  PART 1: WDPA QUALITY FILTER\n")
cat("================================================================\n\n")

# Load spatial layers (WDPA without clean_names to preserve uppercase)
aoi <- st_read(AOI_SHP, quiet = TRUE) |>
  st_zm(drop = TRUE) |> st_make_valid() |>
  st_transform(EA_CRS) |>
  st_union() |> st_make_valid() |> st_sf(geometry = _)

wdpa_raw <- st_read(WDPA_SHP, quiet = TRUE) |>
  st_zm(drop = TRUE) |> st_make_valid() |>
  st_transform(EA_CRS)

wdpa_aoi <- suppressWarnings(st_intersection(wdpa_raw, aoi)) |>
  st_make_valid() |> filter(!st_is_empty(geometry)) |>
  mutate(area_km2_clip = as.numeric(st_area(geometry)) / 1e6)

# Classify WDPA polygons
wdpa_classified <- wdpa_aoi |>
  mutate(
    wdpa_type = case_when(
      DESIG_TYPE == "National" & IUCN_CAT %in% c("Ia","Ib","II","III","IV") ~ "Strict",
      DESIG_TYPE == "International" ~ "International_dup",
      TRUE ~ "Community"
    )
  )

cat("WDPA classification:\n")
wdpa_classified |>
  st_drop_geometry() |>
  group_by(wdpa_type) |>
  summarise(n = n(), area_km2 = round(sum(area_km2_clip), 1), .groups = "drop") |>
  as.data.frame() |> print(row.names = FALSE)

# Keep only Strict national parks
wdpa_strict <- wdpa_classified |> filter(wdpa_type == "Strict")

cat(sprintf("\nKeeping %d Strict national areas (%.0f km\u00b2)\n",
            nrow(wdpa_strict), sum(wdpa_strict$area_km2_clip)))

# Load sample data
dat <- read_csv("Output/Threat_Analysis_v2/Sampling/dat_v2_complete.csv",
                show_col_types = FALSE)

# Identify which WDPA points fall inside Strict areas
wdpa_pts <- dat |>
  filter(zone_broad == "WDPA", !is.na(longitude), !is.na(latitude)) |>
  st_as_sf(coords = c("longitude","latitude"), crs = 4326) |>
  st_transform(EA_CRS)

inside_strict <- st_intersects(wdpa_pts, wdpa_strict, sparse = FALSE)
wdpa_pts$in_strict <- apply(inside_strict, 1, any)

n_keep    <- sum(wdpa_pts$in_strict)
n_exclude <- sum(!wdpa_pts$in_strict)
cat(sprintf("\nWDPA points in Strict: %d (keep)\n", n_keep))
cat(sprintf("WDPA points in Community/International: %d (exclude)\n", n_exclude))

# Get IDs to exclude
exclude_ids <- wdpa_pts$pt_id[!wdpa_pts$in_strict]

# Reclassify in main dataset
dat_filtered <- dat |>
  mutate(zone_broad = if_else(pt_id %in% exclude_ids, "Excluded", zone_broad))

cat("\nFiltered dataset:\n")
dat_filtered |> count(zone_broad) |> as.data.frame() |> print(row.names = FALSE)

# Save
write_csv(dat_filtered,
          "Output/Threat_Analysis_v2/Sampling/dat_v2_filtered.csv")
cat("\n\u2713 dat_v2_filtered.csv saved\n")


# ═══════════════════════════════════════════════════════════════════════════
#  PART 2: RE-RUN B1 DIAGNOSIS WITH FILTERED DATA
# ═══════════════════════════════════════════════════════════════════════════

cat("\n\n================================================================\n")
cat("  PART 2: THREE-ZONE DIAGNOSIS (FILTERED WDPA)\n")
cat("================================================================\n\n")

# Prepare analysis data (exclude the reclassified points)
dat_f <- dat_filtered |>
  filter(zone_broad != "Excluded") |>
  mutate(
    zone_broad      = factor(zone_broad, levels = ZONE_ORDER),
    loss_any        = as.integer(loss_any),
    loss_recent     = as.integer(loss_recent),
    fire_any_recent = as.integer(fire_count_recent > 0),
    forested_2000   = as.integer(treecover2000 > 25),
    log_dist_roads  = log1p(dist_roads),
    log_population  = log1p(population),
    ecoregion       = factor(ecoregion)
  )

cat(sprintf("Analysis sample: %d points (%d NCI, %d WDPA-Strict, %d Unprotected)\n",
            nrow(dat_f),
            sum(dat_f$zone_broad == "NCI"),
            sum(dat_f$zone_broad == "WDPA"),
            sum(dat_f$zone_broad == "Unprotected")))

# ── Zone summary ─────────────────────────────────────────────────────────
zone_summary <- dat_f |>
  group_by(zone_broad) |>
  summarise(
    n_points          = n(),
    loss_hist_pct     = round(mean(loss_any) * 100, 2),
    loss_recent_pct   = round(mean(loss_recent) * 100, 2),
    gain_any_pct      = round(mean(gain_any_2020) * 100, 2),
    recovery_pct      = round(mean(recovery_2020) * 100, 2),
    stable_forest_pct = round(mean(stable_forest_2020) * 100, 2),
    deforest_norecover = round(mean(deforest_no_recovery) * 100, 2),
    treecover_mean    = round(mean(treecover2000), 1),
    fire_hist_mean    = round(mean(fire_count_all), 3),
    fire_recent_mean  = round(mean(fire_count_recent), 3),
    .groups = "drop"
  )

cat("\nZone summary (filtered WDPA):\n")
print(as.data.frame(zone_summary))
write_csv(zone_summary, file.path(OUTPUT_B, "zone_summary_filtered.csv"))

# ── Recovery efficiency ──────────────────────────────────────────────────
recovery_eff <- dat_f |>
  filter(loss_any == 1) |>
  group_by(zone_broad) |>
  summarise(
    n_lost             = n(),
    recovery_rate_pct  = round(mean(recovery_2020) * 100, 2),
    permanence_rate_pct = round(mean(deforest_no_recovery) * 100, 2),
    .groups = "drop"
  )

cat("\nRecovery efficiency (filtered):\n")
print(as.data.frame(recovery_eff))
write_csv(recovery_eff, file.path(OUTPUT_B, "recovery_efficiency_filtered.csv"))

# ── Forest retention ─────────────────────────────────────────────────────
forest_retention <- dat_f |>
  filter(forested_2000 == 1) |>
  group_by(zone_broad) |>
  summarise(
    n_forested_2000  = n(),
    retained_pct     = round((sum(stable_forest_2020) + sum(recovery_2020)) /
                               n() * 100, 2),
    lost_permanent_pct = round(sum(deforest_no_recovery) / n() * 100, 2),
    .groups = "drop"
  )

cat("\nForest retention (filtered):\n")
print(as.data.frame(forest_retention))
write_csv(forest_retention, file.path(OUTPUT_B, "forest_retention_filtered.csv"))

# ── Covariate profiles ───────────────────────────────────────────────────
cov_profile <- dat_f |>
  group_by(zone_broad) |>
  summarise(
    elevation_mean     = round(mean(elevation), 0),
    slope_mean         = round(mean(slope), 1),
    dist_roads_mean    = round(mean(dist_roads), 0),
    population_mean    = round(mean(population), 4),
    precipitation_mean = round(mean(precipitation), 0),
    treecover_mean     = round(mean(treecover2000), 1),
    .groups = "drop"
  )

cat("\nCovariate profiles (filtered WDPA):\n")
print(as.data.frame(cov_profile))
write_csv(cov_profile, file.path(OUTPUT_B, "covariate_profiles_filtered.csv"))

# ── Regression-adjusted comparison ───────────────────────────────────────
cat("\n\nRegression-adjusted comparisons (vs Unprotected):\n")

reg_dat <- dat_f |>
  filter(!is.na(elevation), !is.na(slope), !is.na(log_dist_roads),
         !is.na(log_population), !is.na(precipitation)) |>
  mutate(
    zone_broad   = relevel(zone_broad, ref = "Unprotected"),
    elevation_s  = scale(elevation)[,1],
    slope_s      = scale(slope)[,1],
    dist_roads_s = scale(log_dist_roads)[,1],
    pop_s        = scale(log_population)[,1],
    treecover_s  = scale(treecover2000)[,1],
    precip_s     = scale(precipitation)[,1]
  )

run_adjusted <- function(data, outcome_var, label) {
  f <- as.formula(paste(outcome_var,
                        "~ zone_broad + elevation_s + slope_s + dist_roads_s +",
                        "pop_s + treecover_s + precip_s + ecoregion"))
  mod <- glm(f, data = data, family = binomial())
  coefs <- coef(summary(mod))
  ci    <- confint.default(mod)
  results <- tibble(
    outcome = label,
    zone    = c("NCI", "WDPA"),
    or      = round(exp(coefs[c("zone_broadNCI","zone_broadWDPA"), "Estimate"]), 3),
    or_low  = round(exp(ci[c("zone_broadNCI","zone_broadWDPA"), 1]), 3),
    or_high = round(exp(ci[c("zone_broadNCI","zone_broadWDPA"), 2]), 3),
    p_value = round(coefs[c("zone_broadNCI","zone_broadWDPA"), "Pr(>|z|)"], 4)
  )
  return(results)
}

adj_all <- bind_rows(
  run_adjusted(reg_dat, "loss_any",           "Historical loss (2001-2025)"),
  run_adjusted(reg_dat, "loss_recent",        "Recent loss (2020-2025)"),
  run_adjusted(reg_dat, "gain_any_2020",      "Any gain (2000-2020)"),
  run_adjusted(reg_dat, "recovery_2020",      "Recovery after disturbance"),
  run_adjusted(reg_dat, "stable_forest_2020", "Stable forest (2000-2020)"),
  run_adjusted(reg_dat |> mutate(fire_any_recent = as.integer(fire_count_recent > 0)),
               "fire_any_recent", "Fire presence (2020-2025)")
)

cat("\nTerrain-adjusted ORs (vs Unprotected):\n")
print(as.data.frame(adj_all))
write_csv(adj_all, file.path(OUTPUT_B, "adjusted_comparisons_filtered.csv"))

# ── Updated figures ──────────────────────────────────────────────────────
cat("\nGenerating updated figures...\n")

# Fig 1: Loss bars
fig1_dat <- zone_summary |>
  select(zone_broad, loss_hist_pct, loss_recent_pct) |>
  pivot_longer(cols = starts_with("loss"), names_to = "period", values_to = "rate") |>
  mutate(period = recode(period,
                         loss_hist_pct = "Historical (2001\u20132025)",
                         loss_recent_pct = "Recent (2020\u20132025)"),
         period = factor(period, levels = c("Recent (2020\u20132025)",
                                            "Historical (2001\u20132025)")))

fig1 <- ggplot(fig1_dat, aes(x = zone_broad, y = rate, fill = zone_broad)) +
  geom_col(width = 0.6, alpha = 0.9) +
  geom_text(aes(label = sprintf("%.2f%%", rate)), vjust = -0.4, size = 3.5, fontface = "bold") +
  facet_wrap(~period) +
  scale_fill_manual(values = ZONE_COLORS, guide = "none") +
  scale_y_continuous(labels = function(x) paste0(x, "%"), expand = expansion(mult = c(0, 0.2))) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 13),
        plot.subtitle = element_text(size = 10, color = "grey40"),
        plot.caption = element_text(size = 8, color = "grey50", hjust = 0, margin = margin(t = 8)),
        panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
        axis.title.x = element_blank()) +
  labs(title = "Forest Cover Loss \u2014 NCI vs WDPA (Strict) vs Unprotected",
       subtitle = "WDPA restricted to nationally designated Cat Ib/II/IV areas",
       y = "% area with loss",
       caption = sprintf("NCI: n=%d | WDPA-Strict: n=%d | Unprotected: n=%d",
                         sum(dat_f$zone_broad == "NCI"),
                         sum(dat_f$zone_broad == "WDPA"),
                         sum(dat_f$zone_broad == "Unprotected")))

ggsave(file.path(OUTPUT_B, "fig1_loss_three_zone_filtered.png"),
       fig1, width = 9, height = 5, dpi = 150, bg = "white")
cat("  \u2713 fig1_loss_three_zone_filtered.png\n")

# Fig 3: Forest fate
fig3_dat <- dat_f |>
  filter(forested_2000 == 1) |>
  group_by(zone_broad) |>
  summarise(n = n(),
            Stable = sum(stable_forest_2020) / n * 100,
            Recovered = sum(recovery_2020) / n * 100,
            `Lost (permanent)` = sum(deforest_no_recovery) / n * 100,
            Other = 100 - Stable - Recovered - `Lost (permanent)`,
            .groups = "drop") |>
  pivot_longer(cols = c(Stable, Recovered, `Lost (permanent)`, Other),
               names_to = "fate", values_to = "pct") |>
  mutate(fate = factor(fate, levels = c("Stable","Recovered","Other","Lost (permanent)")))

fig3 <- ggplot(fig3_dat, aes(x = zone_broad, y = pct, fill = fate)) +
  geom_col(width = 0.6, alpha = 0.9) +
  geom_text(aes(label = ifelse(pct > 2, sprintf("%.1f%%", pct), "")),
            position = position_stack(vjust = 0.5), size = 3, fontface = "bold", color = "white") +
  scale_fill_manual(values = c("Stable" = "#1d5c36", "Recovered" = "#27ae60",
                               "Other" = "grey70", "Lost (permanent)" = "#8b0000"),
                    name = "Forest fate 2000\u20132020") +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 13),
        plot.subtitle = element_text(size = 10, color = "grey40"),
        panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
        axis.title.x = element_blank(), legend.position = "right") +
  labs(title = "Forest Fate 2000\u20132020 \u2014 Baseline Forested Points",
       subtitle = "WDPA restricted to Cat Ib/II/IV state-managed national parks",
       y = "% of baseline forested area")

ggsave(file.path(OUTPUT_B, "fig3_forest_fate_filtered.png"),
       fig3, width = 8, height = 6, dpi = 150, bg = "white")
cat("  \u2713 fig3_forest_fate_filtered.png\n")

# Fig 5: Adjusted OR forest plot
fig5_dat <- adj_all |>
  mutate(outcome = factor(outcome, levels = rev(unique(outcome))),
         significant = p_value < 0.05)

fig5 <- ggplot(fig5_dat, aes(x = or, y = outcome, color = zone, shape = significant)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "grey50", linewidth = 0.7) +
  geom_errorbar(aes(xmin = or_low, xmax = or_high), width = 0.2, linewidth = 0.9,
                position = position_dodge(width = 0.5), orientation = "y") +
  geom_point(size = 3.5, position = position_dodge(width = 0.5)) +
  scale_color_manual(values = c("NCI" = COL_NCI, "WDPA" = COL_WDPA), name = NULL) +
  scale_shape_manual(values = c("TRUE" = 16, "FALSE" = 1),
                     labels = c("TRUE" = "p < 0.05", "FALSE" = "p \u2265 0.05"),
                     name = "Significance") +
  scale_x_log10() +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold", size = 13),
        plot.subtitle = element_text(size = 10, color = "grey40"),
        plot.caption = element_text(size = 8, color = "grey50", hjust = 0, margin = margin(t = 8)),
        panel.grid.minor = element_blank(), axis.title.y = element_blank(),
        legend.position = "bottom", legend.box = "vertical") +
  labs(title = "Terrain-Adjusted Effect \u2014 NCI and WDPA-Strict vs Unprotected",
       subtitle = "WDPA = state-managed national parks (Cat Ib/II/IV) only",
       x = "Odds ratio vs Unprotected (log scale)",
       caption = "7 covariates. WDPA filtered to strict national designations.")

ggsave(file.path(OUTPUT_B, "fig5_adjusted_forest_plot_filtered.png"),
       fig5, width = 9, height = 7, dpi = 150, bg = "white")
cat("  \u2713 fig5_adjusted_forest_plot_filtered.png\n")


# ═══════════════════════════════════════════════════════════════════════════
#  PART 3: SIETE IGLESIAS BUFFER COMPARISON
# ═══════════════════════════════════════════════════════════════════════════

cat("\n\n================================================================\n")
cat("  PART 3: SIETE IGLESIAS BUFFER COMPARISON\n")
cat("================================================================\n\n")

# Load NCI shapefile for buffer operations
nci_full <- st_read(NCI_SHP, quiet = TRUE) |>
  clean_names() |> st_zm(drop = TRUE) |> st_make_valid() |>
  st_transform(EA_CRS) |>
  mutate(nombre_1 = stri_trans_general(nombre_1, "Latin-ASCII") |> trimws(),
         gov_simple = case_when(
           str_detect(tipo_gover, regex("comunidad",   ignore_case = TRUE)) ~ "Comunidad",
           str_detect(tipo_gover, regex("organizaci",  ignore_case = TRUE)) ~ "ONG",
           str_detect(tipo_gover, regex("subnacional", ignore_case = TRUE)) ~ "Subnacional",
           str_detect(tipo_gover, regex("nacional",    ignore_case = TRUE)) ~ "Nacional",
           TRUE ~ NA_character_
         ))

# Siete Iglesias polygon (WDPA community area)
siete_poly <- wdpa_classified |>
  filter(NAME == "Siete Iglesias") |>
  st_transform(EA_CRS)

cat(sprintf("Siete Iglesias: %.0f km\u00b2, IUCN Cat %s, DESIG: %s\n",
            siete_poly$area_km2_clip, siete_poly$IUCN_CAT, siete_poly$DESIG))

# Siete Iglesias sample points (from the excluded WDPA-Community points)
si_pts <- dat |>
  filter(pt_id %in% wdpa_pts$pt_id[!wdpa_pts$in_strict]) |>
  filter(!is.na(longitude), !is.na(latitude)) |>
  st_as_sf(coords = c("longitude","latitude"), crs = 4326) |>
  st_transform(EA_CRS) |>
  st_filter(siete_poly, .predicate = st_intersects)

cat(sprintf("Siete Iglesias sample points: %d\n", nrow(si_pts)))

# Buffer: find NCI neighbours within 10 km
BUFFER_KM <- 10
si_buffer <- st_buffer(st_geometry(siete_poly), dist = BUFFER_KM * 1000)

# NCI points as sf for neighbour search
nci_pts_sf <- dat |>
  filter(zone_broad == "NCI", !is.na(longitude), !is.na(latitude)) |>
  st_as_sf(coords = c("longitude","latitude"), crs = 4326) |>
  st_transform(EA_CRS)

nearby_nci <- nci_pts_sf[st_intersects(nci_pts_sf, si_buffer, sparse = FALSE)[,1], ]

cat(sprintf("NCI neighbours within %d km: %d\n\n", BUFFER_KM, nrow(nearby_nci)))

if (nrow(si_pts) >= 5 && nrow(nearby_nci) >= 10) {

  si_rates <- si_pts |> st_drop_geometry() |>
    summarise(n = n(),
              loss_hist = round(mean(loss_any) * 100, 2),
              loss_rec  = round(mean(loss_recent) * 100, 2),
              gain      = round(mean(gain_any_2020) * 100, 2),
              stable    = round(mean(stable_forest_2020) * 100, 2),
              fire      = round(mean(as.integer(fire_count_recent > 0)) * 100, 2),
              elev      = round(mean(elevation)),
              slp       = round(mean(slope), 1))

  neigh_rates <- nearby_nci |> st_drop_geometry() |>
    summarise(n = n(),
              loss_hist = round(mean(loss_any) * 100, 2),
              loss_rec  = round(mean(loss_recent) * 100, 2),
              gain      = round(mean(gain_any_2020) * 100, 2),
              stable    = round(mean(stable_forest_2020) * 100, 2),
              fire      = round(mean(as.integer(fire_count_recent > 0)) * 100, 2),
              elev      = round(mean(elevation)),
              slp       = round(mean(slope), 1))

  neigh_gov <- nearby_nci |> st_drop_geometry() |>
    count(gov_type, name = "n_neigh")

  cat("Siete Iglesias (WDPA-Community, Cat VI):\n")
  cat(sprintf("  Focal:  n=%d, loss=%.1f%%, stable=%.1f%%, elev=%dm, slope=%.1f\u00b0\n",
              si_rates$n, si_rates$loss_hist, si_rates$stable,
              si_rates$elev, si_rates$slp))
  cat(sprintf("  Neighb: n=%d, loss=%.1f%%, stable=%.1f%%, elev=%dm, slope=%.1f\u00b0\n",
              neigh_rates$n, neigh_rates$loss_hist, neigh_rates$stable,
              neigh_rates$elev, neigh_rates$slp))
  cat(sprintf("  Neighbour composition: %s\n",
              paste(paste0(neigh_gov$gov_type, ":", neigh_gov$n_neigh), collapse = " | ")))

  si_comparison <- tibble(
    area_name      = "Siete Iglesias",
    governance     = "WDPA-Community (Cat VI)",
    focal_n        = si_rates$n,
    neighbor_n     = neigh_rates$n,
    neighbor_govs  = paste(paste0(neigh_gov$gov_type, ":", neigh_gov$n_neigh), collapse = " | "),
    focal_loss_hist = si_rates$loss_hist,  neigh_loss_hist = neigh_rates$loss_hist,
    focal_loss_rec  = si_rates$loss_rec,   neigh_loss_rec  = neigh_rates$loss_rec,
    focal_gain      = si_rates$gain,       neigh_gain      = neigh_rates$gain,
    focal_stable    = si_rates$stable,     neigh_stable    = neigh_rates$stable,
    focal_fire      = si_rates$fire,       neigh_fire      = neigh_rates$fire,
    focal_elev      = si_rates$elev,       neigh_elev      = neigh_rates$elev,
    focal_slope     = si_rates$slp,        neigh_slope     = neigh_rates$slp
  )

  # Append to existing buffer comparison if it exists
  buf_file <- file.path(OUTPUT_D, "buffer_comparison.csv")
  if (file.exists(buf_file)) {
    existing_buf <- read_csv(buf_file, show_col_types = FALSE)
    # Remove Siete Iglesias if already present
    existing_buf <- existing_buf |> filter(area_name != "Siete Iglesias")
    updated_buf  <- bind_rows(existing_buf, si_comparison)
  } else {
    updated_buf <- si_comparison
  }

  write_csv(updated_buf, buf_file)
  cat("\n\u2713 buffer_comparison.csv updated with Siete Iglesias\n")

} else {
  cat("Insufficient points for Siete Iglesias buffer comparison.\n")
}


# ═══════════════════════════════════════════════════════════════════════════
#  PART 4: UPDATED ZONE MAP (Strict WDPA only)
# ═══════════════════════════════════════════════════════════════════════════

cat("\n\n================================================================\n")
cat("  PART 4: UPDATED ZONE MAP\n")
cat("================================================================\n\n")

# Rebuild spatial layers with filtered WDPA
nci_aoi <- suppressWarnings(st_intersection(nci_full, aoi)) |>
  st_make_valid() |> filter(!st_is_empty(geometry)) |>
  mutate(area_km2_clipped = as.numeric(st_area(geometry)) / 1e6)

nci_union <- st_union(nci_aoi) |> st_make_valid()

# WDPA zone = Strict only, minus NCI overlap
wdpa_strict_union <- st_union(wdpa_strict) |> st_make_valid()
wdpa_zone <- tryCatch(
  st_difference(wdpa_strict_union, nci_union) |> st_make_valid(),
  error = function(e) wdpa_strict_union
)
wdpa_zone_sf <- st_sf(zone = "WDPA", geometry = st_geometry(wdpa_zone)) |>
  st_set_crs(st_crs(aoi))

# Unprotected = AOI - NCI - all WDPA (including community, for land accounting)
all_wdpa_union <- st_union(wdpa_aoi) |> st_make_valid()
all_protected <- st_union(nci_union, all_wdpa_union) |> st_make_valid()
unprot_zone <- st_difference(aoi, all_protected) |> st_make_valid()
unprot_sf <- st_sf(zone = "Unprotected", geometry = st_geometry(unprot_zone)) |>
  st_set_crs(st_crs(aoi))

# Transform to WGS84
aoi_wgs     <- st_transform(aoi, 4326)
nci_aoi_wgs <- st_transform(nci_aoi, 4326)
wdpa_wgs    <- st_transform(wdpa_zone_sf, 4326)
unprot_wgs  <- st_transform(unprot_sf, 4326)

aoi_area    <- as.numeric(st_area(aoi)) / 1e6
nci_area    <- as.numeric(st_area(nci_union)) / 1e6
wdpa_area   <- as.numeric(st_area(wdpa_zone)) / 1e6
unprot_area <- as.numeric(st_area(unprot_zone)) / 1e6

# Labels: NCI > 200 km² + WDPA Strict > 50 km²
nci_labels <- nci_aoi_wgs |>
  filter(area_km2_clipped > 200) |>
  arrange(desc(area_km2_clipped)) |>
  mutate(zone_type = "NCI", area_name = nombre_1,
         area_km2 = round(area_km2_clipped, 0))

wdpa_labels <- wdpa_strict |>
  filter(area_km2_clip > 50) |>
  arrange(desc(area_km2_clip)) |>
  st_transform(4326) |>
  mutate(zone_type = "WDPA", area_name = NAME,
         area_km2 = round(area_km2_clip, 0))

all_labels <- bind_rows(
  nci_labels  |> select(zone_type, area_name, area_km2, geometry),
  wdpa_labels |> select(zone_type, area_name, area_km2, geometry)
) |>
  mutate(map_id = seq_len(n()), map_label = as.character(map_id),
         centroid = st_centroid(geometry),
         x = st_coordinates(centroid)[, 1],
         y = st_coordinates(centroid)[, 2])

label_coords <- all_labels |> st_drop_geometry()

# Legend text
nci_entries <- label_coords |> filter(zone_type == "NCI") |> arrange(map_id) |>
  mutate(entry = sprintf("[%d] %s (%d km\u00b2)", map_id, area_name, area_km2)) |> pull(entry)
wdpa_entries <- label_coords |> filter(zone_type == "WDPA") |> arrange(map_id) |>
  mutate(entry = sprintf("[%d] %s (%d km\u00b2)", map_id, area_name, area_km2)) |> pull(entry)

wrap_entries <- function(entries) {
  if (length(entries) == 0) return("(none above threshold)")
  lines <- split(entries, ceiling(seq_along(entries) / 2))
  paste(sapply(lines, function(x) paste(x, collapse = "    ")), collapse = "\n")
}

ref_caption <- paste0(
  "NCI conservation areas:\n", wrap_entries(nci_entries),
  "\n\nWDPA state-managed (Cat Ib/II/IV):\n", wrap_entries(wdpa_entries),
  "\n\nNCI takes priority over WDPA. Community-managed WDPA areas (Cat VI) excluded.")

# Build map
fig_map <- ggplot() +
  geom_sf(data = unprot_wgs, fill = COL_UNPROT, color = NA, alpha = 0.7) +
  geom_sf(data = wdpa_wgs, fill = COL_WDPA, color = "white", linewidth = 0.15, alpha = 0.75) +
  geom_sf(data = nci_aoi_wgs, fill = COL_NCI, color = "white", linewidth = 0.2, alpha = 0.85) +
  geom_sf(data = aoi_wgs, fill = NA, color = COL_AOI, linewidth = 0.6) +
  geom_point(data = label_coords, aes(x = x, y = y),
             shape = 21, size = 2.5, fill = "white", color = "#333333", stroke = 0.6) +
  geom_label_repel(data = label_coords, aes(x = x, y = y, label = map_label),
                   size = 2.8, fontface = "bold", color = "#1a1a2e", fill = "white",
                   label.size = 0.3, label.padding = unit(0.15, "lines"),
                   box.padding = unit(0.4, "lines"), point.padding = unit(0.25, "lines"),
                   segment.color = "#333333", segment.size = 0.4,
                   min.segment.length = 0.2, max.overlaps = 30, force = 2, seed = 42) +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold", size = 13),
        plot.subtitle = element_text(size = 8.5, color = "grey40"),
        plot.caption = element_text(size = 6.5, color = "grey40", hjust = 0,
                                    margin = margin(t = 10), family = "mono", lineheight = 1.3),
        panel.grid = element_line(color = "grey90", linewidth = 0.3),
        axis.title = element_blank(), plot.margin = margin(t = 5, r = 5, b = 5, l = 5)) +
  labs(title = "Study Area \u2014 NCI, WDPA (State-Managed), and Unprotected Land",
       subtitle = sprintf(
         paste0("\u25a0 NCI: %.0f km\u00b2 (%.1f%%)   ",
                "\u25a0 WDPA-Strict: %.0f km\u00b2 (%.1f%%)   ",
                "\u25a0 Unprotected: %.0f km\u00b2 (%.1f%%)   ",
                "|   AOI: %.0f km\u00b2"),
         nci_area, nci_area / aoi_area * 100,
         wdpa_area, wdpa_area / aoi_area * 100,
         unprot_area, unprot_area / aoi_area * 100, aoi_area),
       caption = ref_caption)

ggsave(file.path(OUTPUT_B, "fig1_zone_map_filtered.png"),
       fig_map, width = 10, height = 10, dpi = 200, bg = "white")
cat("\u2713 fig1_zone_map_filtered.png\n")


# ═══════════════════════════════════════════════════════════════════════════
#  SUMMARY
# ═══════════════════════════════════════════════════════════════════════════

cat("\n\n================================================================\n")
cat("  WDPA FILTERING PATCH COMPLETE\n")
cat("================================================================\n\n")

cat("Changes applied:\n")
cat(sprintf("  - %d WDPA points excluded (94 international + 85 community)\n", n_exclude))
cat(sprintf("  - %d WDPA-Strict points retained\n", n_keep))
cat("  - B1 diagnosis re-run with filtered WDPA\n")
cat("  - Siete Iglesias added to buffer comparison\n")
cat("  - Zone map updated (9 strict national areas only)\n\n")

cat("NOT changed (no re-run needed):\n")
cat("  - NCI vs Unprotected matching (Phase C)\n")
cat("  - DiD analysis (Phase C)\n")
cat("  - Nacional vs Subnacional matching (Phase D1)\n")
cat("  - Governance regression (Phase D3)\n\n")

cat("Output files:\n")
cat(sprintf("  %s\n", "Output/Threat_Analysis_v2/Sampling/dat_v2_filtered.csv"))
for (f in list.files(OUTPUT_B, pattern = "filtered"))
  cat(sprintf("  %s\n", file.path(OUTPUT_B, f)))
cat(sprintf("  %s\n", file.path(OUTPUT_D, "buffer_comparison.csv")))
cat("\nNEXT: Rebuild the expanded report with corrected WDPA.\n")
