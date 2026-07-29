# ============================================================================
# NCI THREAT ANALYSIS v2 — SCRIPT B1: THREE-ZONE LANDSCAPE DIAGNOSIS
# ============================================================================
# Descriptive comparison of NCI vs WDPA vs Unprotected with:
#   - Forest loss (Hansen v1.13, 2001-2025)
#   - Forest gain (Potapov/GLAD GLCLUC 2000-2020, controlled)
#   - Fire pressure (FIRMS)
#   - Governance breakdown within NCI
#   - Annual trends
#   - Pre/post establishment analysis
#
# GAIN ANALYSIS — Controlled metrics:
#   Raw gain rates penalise well-protected areas that had less disturbance
#   (and therefore less recovery opportunity). Three controlled metrics:
#
#   1. Recovery efficiency: among LOST points, % that recovered
#   2. Deforestation permanence: among LOST points, % NOT recovered
#   3. Net forest retention: (stable + recovered) / baseline forested
#
# Author:   Wilderson Medina PhD / NCI Biodiversity Assessment
# Date:     June 2026
# ============================================================================

library(tidyverse)
library(patchwork)

OUTPUT_DIR <- "Output/Threat_Analysis_v2/Diagnosis"
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

COL_NCI    <- "#2d8a4e"
COL_WDPA   <- "#4a7dc4"
COL_UNPROT <- "#c8a96e"
COL_LOSS   <- "#c0392b"
COL_GAIN   <- "#27ae60"
COL_STABLE <- "#1d5c36"
COL_PERM   <- "#8b0000"

ZONE_COLORS <- c("NCI" = COL_NCI, "WDPA" = COL_WDPA,
                  "Unprotected" = COL_UNPROT)
ZONE_ORDER  <- c("NCI", "WDPA", "Unprotected")

GOV_COLORS <- c("Comunidad" = "#e67e22", "ONG" = "#8e44ad",
                "Nacional" = COL_WDPA, "Subnacional" = COL_NCI)
GOV_ORDER  <- c("Comunidad", "ONG", "Nacional", "Subnacional")

# ─────────────────────────────────────────────────────────────────────────────
# 1. LOAD DATA
# ─────────────────────────────────────────────────────────────────────────────

cat("Loading dat_v2_complete.csv...\n")

dat <- read_csv("Output/Threat_Analysis_v2/Sampling/dat_v2_complete.csv",
                show_col_types = FALSE) |>
  mutate(
    zone_broad = factor(zone_broad, levels = ZONE_ORDER),
    gov_type   = factor(gov_type, levels = GOV_ORDER),
    loss_any   = as.integer(loss_any),
    loss_recent = as.integer(loss_recent),
    loss_cal_year = ifelse(loss_year > 0, 2000L + as.integer(loss_year),
                           NA_integer_),
    # Derived: forested baseline (treecover2000 > 25%)
    forested_2000 = as.integer(treecover2000 > 25),
    # Log transforms for covariates
    log_dist_roads = log1p(dist_roads),
    log_population = log1p(population),
    ecoregion      = factor(ecoregion)
  )

cat(sprintf("  Rows: %d | Zones: %s\n", nrow(dat),
            paste(levels(dat$zone_broad), collapse = ", ")))

# ─────────────────────────────────────────────────────────────────────────────
# 2. THREE-ZONE SUMMARY TABLE
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  THREE-ZONE LANDSCAPE SUMMARY\n")
cat("================================================================\n\n")

zone_summary <- dat |>
  group_by(zone_broad) |>
  summarise(
    n_points           = n(),
    # LOSS
    loss_hist_pct      = round(mean(loss_any) * 100, 2),
    loss_recent_pct    = round(mean(loss_recent) * 100, 2),
    # GAIN — raw (with caveat)
    gain_potapov_pct   = round(mean(gain_potapov_2020) * 100, 2),
    recovery_pct       = round(mean(recovery_2020) * 100, 2),
    gain_any_pct       = round(mean(gain_any_2020) * 100, 2),
    # FOREST STATE
    stable_forest_pct  = round(mean(stable_forest_2020) * 100, 2),
    deforest_norecover = round(mean(deforest_no_recovery) * 100, 2),
    treecover_mean     = round(mean(treecover2000), 1),
    # FIRE
    fire_hist_mean     = round(mean(fire_count_all), 3),
    fire_recent_mean   = round(mean(fire_count_recent), 3),
    .groups = "drop"
  )

cat("RAW RATES (unadjusted):\n")
print(as.data.frame(zone_summary))

# ─────────────────────────────────────────────────────────────────────────────
# 3. CONTROLLED GAIN METRICS
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  CONTROLLED GAIN ANALYSIS\n")
cat("================================================================\n\n")

# ── Metric 1: Recovery efficiency (among lost points) ─────────────────────
recovery_eff <- dat |>
  filter(loss_any == 1) |>
  group_by(zone_broad) |>
  summarise(
    n_lost               = n(),
    n_recovered          = sum(recovery_2020, na.rm = TRUE),
    recovery_rate_pct    = round(n_recovered / n_lost * 100, 2),
    n_not_recovered      = sum(deforest_no_recovery, na.rm = TRUE),
    permanence_rate_pct  = round(n_not_recovered / n_lost * 100, 2),
    .groups = "drop"
  )

cat("RECOVERY EFFICIENCY — Among points that experienced loss:\n")
cat("  (Controls for the 'opportunity to gain' problem)\n")
cat("─────────────────────────────────────────────────────────\n")
print(as.data.frame(recovery_eff))

# ── Metric 2: Net forest retention ────────────────────────────────────────
forest_retention <- dat |>
  filter(forested_2000 == 1) |>
  group_by(zone_broad) |>
  summarise(
    n_forested_2000    = n(),
    n_stable           = sum(stable_forest_2020, na.rm = TRUE),
    n_recovered        = sum(recovery_2020, na.rm = TRUE),
    n_lost_permanent   = sum(deforest_no_recovery, na.rm = TRUE),
    retained_pct       = round((n_stable + n_recovered) /
                                 n_forested_2000 * 100, 2),
    lost_permanent_pct = round(n_lost_permanent / n_forested_2000 * 100, 2),
    .groups = "drop"
  )

cat("\nNET FOREST RETENTION — Of baseline forested points (treecover >25%):\n")
cat("  % still forested or recovered by 2020\n")
cat("─────────────────────────────────────────────────────────\n")
print(as.data.frame(forest_retention))

# ── Metric 3: Gain on non-forest baseline (afforestation) ────────────────
afforestation <- dat |>
  filter(forested_2000 == 0) |>
  group_by(zone_broad) |>
  summarise(
    n_nonforest_2000   = n(),
    n_gained           = sum(gain_potapov_2020, na.rm = TRUE),
    afforestation_pct  = round(n_gained / n_nonforest_2000 * 100, 2),
    .groups = "drop"
  )

cat("\nAFFORESTATION — Non-forested baseline points that became forest:\n")
cat("─────────────────────────────────────────────────────────\n")
print(as.data.frame(afforestation))

# ─────────────────────────────────────────────────────────────────────────────
# 4. GOVERNANCE BREAKDOWN (NCI only)
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  GOVERNANCE BREAKDOWN (NCI ONLY)\n")
cat("================================================================\n\n")

gov_summary <- dat |>
  filter(zone_broad == "NCI") |>
  group_by(gov_type) |>
  summarise(
    n             = n(),
    loss_hist_pct = round(mean(loss_any) * 100, 2),
    loss_recent   = round(mean(loss_recent) * 100, 2),
    gain_any_pct  = round(mean(gain_any_2020) * 100, 2),
    stable_pct    = round(mean(stable_forest_2020) * 100, 2),
    fire_recent   = round(mean(fire_count_recent), 3),
    treecover     = round(mean(treecover2000), 1),
    elev_mean     = round(mean(elevation), 0),
    slope_mean    = round(mean(slope), 1),
    .groups = "drop"
  )

cat("Loss, gain, and fire by governance type:\n")
print(as.data.frame(gov_summary))

# Recovery efficiency by governance
gov_recovery <- dat |>
  filter(zone_broad == "NCI", loss_any == 1) |>
  group_by(gov_type) |>
  summarise(
    n_lost         = n(),
    recovery_pct   = round(mean(recovery_2020) * 100, 2),
    permanence_pct = round(mean(deforest_no_recovery) * 100, 2),
    .groups = "drop"
  )

cat("\nRecovery efficiency by governance (among lost NCI points):\n")
print(as.data.frame(gov_recovery))

# ─────────────────────────────────────────────────────────────────────────────
# 5. COVARIATE PROFILES BY ZONE (for context)
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  COVARIATE PROFILES BY ZONE\n")
cat("================================================================\n\n")

cov_profile <- dat |>
  group_by(zone_broad) |>
  summarise(
    elevation_mean    = round(mean(elevation), 0),
    slope_mean        = round(mean(slope), 1),
    dist_roads_mean   = round(mean(dist_roads), 0),
    population_mean   = round(mean(population), 4),
    precipitation_mean = round(mean(precipitation), 0),
    treecover_mean    = round(mean(treecover2000), 1),
    .groups = "drop"
  )

cat("Why raw comparisons are misleading — terrain differences:\n")
print(as.data.frame(cov_profile))

# ─────────────────────────────────────────────────────────────────────────────
# 6. REGRESSION-ADJUSTED GAIN COMPARISON
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  REGRESSION-ADJUSTED COMPARISONS\n")
cat("================================================================\n\n")

cat("Logistic regression controlling for terrain confounders.\n")
cat("Reference category: Unprotected\n\n")

# Prepare data for regression
reg_dat <- dat |>
  filter(!is.na(elevation), !is.na(slope), !is.na(log_dist_roads),
         !is.na(log_population), !is.na(precipitation)) |>
  mutate(
    zone_broad = relevel(zone_broad, ref = "Unprotected"),
    elevation_s  = scale(elevation)[,1],
    slope_s      = scale(slope)[,1],
    dist_roads_s = scale(log_dist_roads)[,1],
    pop_s        = scale(log_population)[,1],
    treecover_s  = scale(treecover2000)[,1],
    precip_s     = scale(precipitation)[,1]
  )

# Helper function for clean output
run_adjusted <- function(data, outcome_var, label) {
  f <- as.formula(paste(outcome_var,
                        "~ zone_broad + elevation_s + slope_s + dist_roads_s +",
                        "pop_s + treecover_s + precip_s + ecoregion"))
  mod <- glm(f, data = data, family = binomial())
  coefs <- coef(summary(mod))
  ci    <- confint.default(mod)

  results <- tibble(
    outcome   = label,
    zone      = c("NCI", "WDPA"),
    or        = round(exp(coefs[c("zone_broadNCI","zone_broadWDPA"), "Estimate"]), 3),
    or_low    = round(exp(ci[c("zone_broadNCI","zone_broadWDPA"), 1]), 3),
    or_high   = round(exp(ci[c("zone_broadNCI","zone_broadWDPA"), 2]), 3),
    p_value   = round(coefs[c("zone_broadNCI","zone_broadWDPA"), "Pr(>|z|)"], 4)
  )
  return(results)
}

# Loss outcomes
adj_loss_hist   <- run_adjusted(reg_dat, "loss_any",    "Historical loss (2001-2025)")
adj_loss_recent <- run_adjusted(reg_dat, "loss_recent", "Recent loss (2020-2025)")

# Gain outcomes
adj_gain_any    <- run_adjusted(reg_dat, "gain_any_2020", "Any gain (2000-2020)")
adj_recovery    <- run_adjusted(reg_dat, "recovery_2020", "Recovery after disturbance")
adj_stable      <- run_adjusted(reg_dat, "stable_forest_2020", "Stable forest 2000-2020")

# Fire (binary: any fire recent)
reg_dat <- reg_dat |>
  mutate(fire_any_recent = as.integer(fire_count_recent > 0))
adj_fire <- run_adjusted(reg_dat, "fire_any_recent", "Fire presence (2020-2025)")

adj_all <- bind_rows(adj_loss_hist, adj_loss_recent,
                     adj_gain_any, adj_recovery, adj_stable,
                     adj_fire)

cat("Terrain-adjusted odds ratios (vs Unprotected):\n")
cat("  OR < 1 → zone has LESS of that outcome than Unprotected\n")
cat("  OR > 1 → zone has MORE of that outcome than Unprotected\n\n")
print(as.data.frame(adj_all))

write_csv(adj_all, file.path(OUTPUT_DIR, "adjusted_comparisons.csv"))
cat("\n  ✓ adjusted_comparisons.csv\n")

# ─────────────────────────────────────────────────────────────────────────────
# 7. RECOVERY EFFICIENCY REGRESSION
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  RECOVERY EFFICIENCY — REGRESSION-ADJUSTED\n")
cat("================================================================\n\n")

cat("Among points with loss_any == 1 only:\n")
cat("Tests whether NCI/WDPA manage disturbance recovery better\n")
cat("than Unprotected, after controlling for terrain.\n\n")

lost_only <- reg_dat |>
  filter(loss_any == 1)

if (nrow(lost_only) > 50) {
  adj_recov_cond <- run_adjusted(lost_only, "recovery_2020",
                                 "Recovery (among lost points)")
  print(as.data.frame(adj_recov_cond))

  adj_perm_cond <- run_adjusted(lost_only, "deforest_no_recovery",
                                "Permanent loss (among lost points)")
  cat("\n")
  print(as.data.frame(adj_perm_cond))
} else {
  cat("  Too few lost points for conditional regression.\n")
}

# ─────────────────────────────────────────────────────────────────────────────
# 8. ANNUAL LOSS TRENDS
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  ANNUAL LOSS TRENDS\n")
cat("================================================================\n\n")

all_years <- tibble(loss_cal_year = 2001:2025)
zone_n    <- dat |> count(zone_broad, name = "n_total")

annual_loss <- dat |>
  filter(!is.na(loss_cal_year)) |>
  count(zone_broad, loss_cal_year, name = "n_loss") |>
  right_join(
    expand_grid(zone_broad = factor(ZONE_ORDER, levels = ZONE_ORDER),
                loss_cal_year = 2001:2025),
    by = c("zone_broad", "loss_cal_year")
  ) |>
  mutate(n_loss = replace_na(n_loss, 0L)) |>
  left_join(zone_n, by = "zone_broad") |>
  mutate(rate_pct = round(n_loss / n_total * 100, 4))

write_csv(annual_loss, file.path(OUTPUT_DIR, "annual_loss_by_zone.csv"))

# ─────────────────────────────────────────────────────────────────────────────
# 9. PRE/POST ESTABLISHMENT (NCI only)
# ─────────────────────────────────────────────────────────────────────────────

cat("Pre/post establishment loss breakdown (NCI only):\n")
cat("─────────────────────────────────────────────────\n")

prepost <- dat |>
  filter(zone_broad == "NCI", loss_any == 1, !is.na(est_year)) |>
  mutate(
    loss_timing = case_when(
      loss_cal_year < est_year  ~ "Before establishment",
      loss_cal_year >= est_year ~ "After establishment",
      TRUE                     ~ NA_character_
    )
  ) |>
  filter(!is.na(loss_timing)) |>
  count(loss_timing, name = "n_loss")

total_nci_loss <- sum(prepost$n_loss)
prepost <- prepost |>
  mutate(pct = round(n_loss / total_nci_loss * 100, 1))

print(as.data.frame(prepost))
cat(sprintf("\n  %% of NCI loss occurring BEFORE establishment: %.1f%%\n",
            prepost$pct[prepost$loss_timing == "Before establishment"]))

# ─────────────────────────────────────────────────────────────────────────────
# 10. FIGURES
# ─────────────────────────────────────────────────────────────────────────────

cat("\nGenerating figures...\n")

# ── Fig 1: Three-zone loss comparison (bar) ──────────────────────────────

fig1_dat <- zone_summary |>
  select(zone_broad, loss_hist_pct, loss_recent_pct) |>
  pivot_longer(cols = starts_with("loss"),
               names_to = "period", values_to = "rate") |>
  mutate(
    period = recode(period,
                    loss_hist_pct   = "Historical (2001\u20132025)",
                    loss_recent_pct = "Recent (2020\u20132025)"),
    period = factor(period, levels = c("Recent (2020\u20132025)",
                                       "Historical (2001\u20132025)"))
  )

fig1 <- ggplot(fig1_dat, aes(x = zone_broad, y = rate, fill = zone_broad)) +
  geom_col(width = 0.6, alpha = 0.9) +
  geom_text(aes(label = sprintf("%.2f%%", rate)),
            vjust = -0.4, size = 3.5, fontface = "bold") +
  facet_wrap(~period) +
  scale_fill_manual(values = ZONE_COLORS, guide = "none") +
  scale_y_continuous(labels = function(x) paste0(x, "%"),
                     expand = expansion(mult = c(0, 0.2))) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 13),
        plot.subtitle = element_text(size = 10, color = "grey40"),
        plot.caption = element_text(size = 8, color = "grey50",
                                    hjust = 0, margin = margin(t = 8)),
        panel.grid.major.x = element_blank(),
        panel.grid.minor   = element_blank(),
        axis.title.x = element_blank()) +
  labs(title = "Forest Cover Loss — NCI vs WDPA vs Unprotected",
       subtitle = "Raw rates (unadjusted) | Hansen GFC v1.13",
       y = "% area with loss",
       caption = paste0("NCI: n=5,900 | WDPA: n=3,000 | Unprotected: n=5,000\n",
                        "Raw rates — not adjusted for terrain. See regression results."))

ggsave(file.path(OUTPUT_DIR, "fig1_loss_three_zone.png"),
       fig1, width = 9, height = 5, dpi = 150, bg = "white")
cat("  \u2713 fig1_loss_three_zone.png\n")

# ── Fig 2: Annual loss trends (3 zones) ──────────────────────────────────

fig2 <- ggplot(annual_loss,
               aes(x = loss_cal_year, y = rate_pct,
                   color = zone_broad, group = zone_broad)) +
  geom_line(linewidth = 1.0, alpha = 0.9) +
  geom_point(size = 1.5, alpha = 0.8) +
  scale_color_manual(values = ZONE_COLORS, name = NULL) +
  scale_x_continuous(breaks = seq(2002, 2024, by = 2)) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 13),
        plot.subtitle = element_text(size = 10, color = "grey40"),
        plot.caption = element_text(size = 8, color = "grey50",
                                    hjust = 0, margin = margin(t = 8)),
        panel.grid.minor = element_blank(),
        legend.position = "top",
        axis.title.x = element_blank()) +
  labs(title = "Annual Forest Loss Rate — Three Zones (2001\u20132025)",
       subtitle = "Hansen GFC v1.13 | per-year loss as % of zone sample",
       y = "% area with loss per year",
       caption = "WDPA consistently lowest; NCI intermediate; Unprotected highest.")

ggsave(file.path(OUTPUT_DIR, "fig2_annual_trends.png"),
       fig2, width = 10, height = 5, dpi = 150, bg = "white")
cat("  \u2713 fig2_annual_trends.png\n")

# ── Fig 3: Forest fate diagram (stacked bars) ────────────────────────────

fig3_dat <- dat |>
  filter(forested_2000 == 1) |>
  group_by(zone_broad) |>
  summarise(
    n_total        = n(),
    Stable         = sum(stable_forest_2020) / n_total * 100,
    Recovered      = sum(recovery_2020) / n_total * 100,
    `Lost (permanent)` = sum(deforest_no_recovery) / n_total * 100,
    Other          = 100 - Stable - Recovered - `Lost (permanent)`,
    .groups = "drop"
  ) |>
  pivot_longer(cols = c(Stable, Recovered, `Lost (permanent)`, Other),
               names_to = "fate", values_to = "pct") |>
  mutate(
    fate = factor(fate, levels = c("Stable", "Recovered",
                                   "Other", "Lost (permanent)"))
  )

fig3 <- ggplot(fig3_dat, aes(x = zone_broad, y = pct, fill = fate)) +
  geom_col(width = 0.6, alpha = 0.9) +
  geom_text(aes(label = ifelse(pct > 2,
                                sprintf("%.1f%%", pct), "")),
            position = position_stack(vjust = 0.5),
            size = 3, fontface = "bold", color = "white") +
  scale_fill_manual(values = c("Stable"          = COL_STABLE,
                               "Recovered"       = COL_GAIN,
                               "Other"           = "grey70",
                               "Lost (permanent)" = COL_PERM),
                    name = "Forest fate 2000\u20132020") +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 13),
        plot.subtitle = element_text(size = 10, color = "grey40"),
        plot.caption = element_text(size = 8, color = "grey50",
                                    hjust = 0, margin = margin(t = 8)),
        panel.grid.major.x = element_blank(),
        panel.grid.minor   = element_blank(),
        axis.title.x = element_blank(),
        legend.position = "right") +
  labs(title = "Forest Fate 2000\u20132020 — Baseline Forested Points",
       subtitle = "What happened to land that was forested in 2000?",
       y = "% of baseline forested area",
       caption = paste0("Baseline = treecover2000 > 25%. ",
                        "Stable = forested throughout. ",
                        "Recovered = lost then regrew.\n",
                        "Lost (permanent) = deforested, not recovered by 2020. ",
                        "Other = reclassified (cropland, water, etc.)."))

ggsave(file.path(OUTPUT_DIR, "fig3_forest_fate.png"),
       fig3, width = 8, height = 6, dpi = 150, bg = "white")
cat("  \u2713 fig3_forest_fate.png\n")

# ── Fig 4: Recovery efficiency (controlled) ──────────────────────────────

fig4_dat <- recovery_eff |>
  pivot_longer(cols = c(recovery_rate_pct, permanence_rate_pct),
               names_to = "metric", values_to = "rate") |>
  mutate(
    metric = recode(metric,
                    recovery_rate_pct   = "Recovered",
                    permanence_rate_pct = "Permanently lost"),
    metric = factor(metric, levels = c("Recovered", "Permanently lost"))
  )

fig4 <- ggplot(fig4_dat, aes(x = zone_broad, y = rate, fill = metric)) +
  geom_col(position = "dodge", width = 0.6, alpha = 0.9) +
  geom_text(aes(label = sprintf("%.1f%%", rate)),
            position = position_dodge(width = 0.6),
            vjust = -0.4, size = 3.5, fontface = "bold") +
  scale_fill_manual(values = c("Recovered"        = COL_GAIN,
                               "Permanently lost" = COL_PERM),
                    name = NULL) +
  scale_y_continuous(labels = function(x) paste0(x, "%"),
                     expand = expansion(mult = c(0, 0.2))) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 13),
        plot.subtitle = element_text(size = 10, color = "grey40"),
        plot.caption = element_text(size = 8, color = "grey50",
                                    hjust = 0, margin = margin(t = 8)),
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank(),
        axis.title.x = element_blank(),
        legend.position = "top") +
  labs(title = "Recovery Efficiency — Among Points That Experienced Loss",
       subtitle = "Controls for 'opportunity to gain' | What happened to disturbed forest?",
       y = "% of lost points",
       caption = paste0("Only points with loss_any == 1 included. ",
                        "This is the fair gain comparison\n",
                        "because it conditions on disturbance having occurred, ",
                        "not on baseline forest state."))

ggsave(file.path(OUTPUT_DIR, "fig4_recovery_efficiency.png"),
       fig4, width = 8, height = 5, dpi = 150, bg = "white")
cat("  \u2713 fig4_recovery_efficiency.png\n")

# ── Fig 5: Adjusted OR forest plot (all outcomes) ────────────────────────

fig5_dat <- adj_all |>
  mutate(
    outcome = factor(outcome, levels = rev(unique(outcome))),
    significant = p_value < 0.05,
    direction = case_when(
      or < 1 & p_value < 0.05 ~ "Less than Unprotected (sig.)",
      or > 1 & p_value < 0.05 ~ "More than Unprotected (sig.)",
      TRUE                    ~ "Not significant"
    )
  )

fig5 <- ggplot(fig5_dat, aes(x = or, y = outcome,
                              color = zone, shape = significant)) +
  geom_vline(xintercept = 1, linetype = "dashed",
             color = "grey50", linewidth = 0.7) +
  geom_errorbar(aes(xmin = or_low, xmax = or_high),
                width = 0.2, linewidth = 0.9,
                position = position_dodge(width = 0.5),
                orientation = "y") +
  geom_point(size = 3.5,
             position = position_dodge(width = 0.5)) +
  scale_color_manual(values = c("NCI" = COL_NCI, "WDPA" = COL_WDPA),
                     name = NULL) +
  scale_shape_manual(values = c("TRUE" = 16, "FALSE" = 1),
                     labels = c("TRUE" = "p < 0.05",
                                "FALSE" = "p \u2265 0.05"),
                     name = "Significance") +
  scale_x_log10() +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold", size = 13),
        plot.subtitle = element_text(size = 10, color = "grey40"),
        plot.caption = element_text(size = 8, color = "grey50",
                                    hjust = 0, margin = margin(t = 8)),
        panel.grid.minor = element_blank(),
        axis.title.y = element_blank(),
        legend.position = "bottom",
        legend.box = "vertical") +
  labs(title = "Terrain-Adjusted Effect — NCI and WDPA vs Unprotected",
       subtitle = "Odds ratios from logistic regression | log scale | 7 covariates",
       x = "Odds ratio vs Unprotected (log scale)",
       caption = paste0("OR < 1: zone has LESS of that outcome than Unprotected.\n",
                        "OR > 1: zone has MORE. Filled = significant (p<0.05).\n",
                        "Covariates: elevation, slope, log(dist roads), ",
                        "log(population), treecover2000, precipitation, ecoregion."))

ggsave(file.path(OUTPUT_DIR, "fig5_adjusted_forest_plot.png"),
       fig5, width = 9, height = 7, dpi = 150, bg = "white")
cat("  \u2713 fig5_adjusted_forest_plot.png\n")

# ── Fig 6: Governance comparison (NCI only) ──────────────────────────────

fig6_dat <- gov_summary |>
  select(gov_type, loss_hist_pct, loss_recent, gain_any_pct, stable_pct) |>
  pivot_longer(cols = -gov_type,
               names_to = "metric", values_to = "value") |>
  mutate(
    metric = recode(metric,
                    loss_hist_pct = "Historical loss",
                    loss_recent   = "Recent loss",
                    gain_any_pct  = "Any gain",
                    stable_pct    = "Stable forest"),
    metric = factor(metric, levels = c("Historical loss", "Recent loss",
                                       "Any gain", "Stable forest"))
  )

fig6 <- ggplot(fig6_dat, aes(x = gov_type, y = value, fill = gov_type)) +
  geom_col(width = 0.6, alpha = 0.9) +
  geom_text(aes(label = sprintf("%.1f%%", value)),
            vjust = -0.3, size = 3, fontface = "bold") +
  facet_wrap(~metric, scales = "free_y", nrow = 1) +
  scale_fill_manual(values = GOV_COLORS, guide = "none") +
  scale_y_continuous(labels = function(x) paste0(x, "%"),
                     expand = expansion(mult = c(0, 0.25))) +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold", size = 13),
        plot.subtitle = element_text(size = 10, color = "grey40"),
        plot.caption = element_text(size = 8, color = "grey50",
                                    hjust = 0, margin = margin(t = 8)),
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank(),
        axis.title.x = element_blank(),
        axis.text.x = element_text(angle = 45, hjust = 1, size = 9)) +
  labs(title = "Governance Type Comparison — Within NCI Areas",
       subtitle = "Raw rates by governance type (unadjusted for terrain)",
       y = "Rate (%)",
       caption = paste0("Comunidad: n=350 | ONG: n=550 | ",
                        "Nacional: n=2,000 | Subnacional: n=3,000\n",
                        "Raw rates — see adjusted regression for terrain-controlled comparison."))

ggsave(file.path(OUTPUT_DIR, "fig6_governance_comparison.png"),
       fig6, width = 11, height = 5, dpi = 150, bg = "white")
cat("  \u2713 fig6_governance_comparison.png\n")

# ─────────────────────────────────────────────────────────────────────────────
# 11. SAVE SUMMARY TABLES
# ─────────────────────────────────────────────────────────────────────────────

write_csv(zone_summary,     file.path(OUTPUT_DIR, "zone_summary.csv"))
write_csv(recovery_eff,     file.path(OUTPUT_DIR, "recovery_efficiency.csv"))
write_csv(forest_retention, file.path(OUTPUT_DIR, "forest_retention.csv"))
write_csv(gov_summary,      file.path(OUTPUT_DIR, "governance_summary.csv"))
write_csv(gov_recovery,     file.path(OUTPUT_DIR, "governance_recovery.csv"))
write_csv(cov_profile,      file.path(OUTPUT_DIR, "covariate_profiles.csv"))

cat("\nAll CSVs saved to:", OUTPUT_DIR, "\n")

# ─────────────────────────────────────────────────────────────────────────────
# 12. FINAL SUMMARY
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  SCRIPT B1 COMPLETE — THREE-ZONE DIAGNOSIS\n")
cat("================================================================\n\n")

cat("KEY RESULTS:\n\n")
cat("LOSS (raw):\n")
for (z in ZONE_ORDER) {
  r <- zone_summary |> filter(zone_broad == z)
  cat(sprintf("  %-12s: %.2f%% historical, %.2f%% recent\n",
              z, r$loss_hist_pct, r$loss_recent_pct))
}
cat("\nGAIN — CONTROLLED (recovery efficiency among lost points):\n")
for (z in ZONE_ORDER) {
  r <- recovery_eff |> filter(zone_broad == z)
  cat(sprintf("  %-12s: %d lost, %.1f%% recovered, %.1f%% permanent\n",
              z, r$n_lost, r$recovery_rate_pct, r$permanence_rate_pct))
}
cat("\nFOREST RETENTION (baseline forested → still forested/recovered by 2020):\n")
for (z in ZONE_ORDER) {
  r <- forest_retention |> filter(zone_broad == z)
  cat(sprintf("  %-12s: %.1f%% retained\n", z, r$retained_pct))
}

cat("\nFigures created:\n")
for (f in list.files(OUTPUT_DIR, pattern = "fig.*\\.png")) {
  cat(sprintf("  %s\n", file.path(OUTPUT_DIR, f)))
}

cat("\nNEXT: Review figures and proceed to Phase C (matching) and D (governance).\n")

