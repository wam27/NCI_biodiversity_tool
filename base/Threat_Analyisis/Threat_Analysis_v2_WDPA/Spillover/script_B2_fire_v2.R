# ============================================================================
# NCI THREAT ANALYSIS v2 — SCRIPT B2: FIRE AS A FIRST-CLASS THREAT
# ============================================================================
# Fire is elevated to the same analytical depth as deforestation and gain.
# In B1 fire appeared only as a single mean-count column; here it gets the
# full treatment the other threats already receive:
#
#   1. Three-zone incidence (historical + recent) — parallels loss.
#   2. Fire intensity (mean detections per point) — magnitude, not just presence.
#   3. Terrain-adjusted fire ORs (hist + recent) vs Unprotected.
#   4. Fire-deforestation co-occurrence: how often fire and loss coincide,
#      i.e. how much deforestation is fire-driven in each zone.
#   5. Fire by governance type within NCI.
#
# Design mirrors B1 so the two threats can sit side by side in the report.
#
# NOTE on an annual fire TREND: both GEE extraction scripts store fire as
# COUNTS (firms.count() -> fire_count_all / fire_count_recent), not a per-point
# fire YEAR, so a year-by-year fire curve like the loss trend cannot be built
# from this file. To add one, modify the FIRMS block in the extraction to map
# each year 2001-2025 to its own fire-count band, e.g.:
#   var fireByYear = ee.Image(ee.List.sequence(2001,2025).map(function(y){
#     y = ee.Number(y);
#     var s = ee.Date.fromYMD(y,1,1), e = ee.Date.fromYMD(y,12,31);
#     return firms.filterDate(s,e).count().unmask(0)
#              .rename(ee.String('fire_').cat(y.format('%d')));
#   }).iterate(function(img,acc){return ee.Image(acc).addBands(img);},
#     ee.Image().select()));
# then re-extract. Until then, this script covers every fire angle the current
# count-based data supports.
#
# INPUT : Output/Threat_Analysis_v2/Sampling/dat_v2_filtered.csv  (three zones,
#         WDPA restricted to strict national parks)
# OUTPUT: Output/Threat_Analysis_v2/Fire/
#
# Author:   Wilderson Medina PhD / NCI Biodiversity Assessment
# Date:     July 2026
# ============================================================================

library(tidyverse)

OUTPUT_F <- "Output/Threat_Analysis_v2/Fire"
dir.create(OUTPUT_F, recursive = TRUE, showWarnings = FALSE)

DATA_CSV <- "Output/Threat_Analysis_v2/Sampling/dat_v2_filtered.csv"

COL_NCI    <- "#2d8a4e"
COL_WDPA   <- "#4a7dc4"
COL_UNPROT <- "#c8a96e"
COL_FIRE   <- "#e67e22"
COL_LOSS   <- "#c0392b"

ZONE_COLORS <- c("NCI" = COL_NCI, "WDPA" = COL_WDPA, "Unprotected" = COL_UNPROT)
ZONE_ORDER  <- c("NCI", "WDPA", "Unprotected")

GOV_COLORS <- c("Comunidad" = "#e67e22", "ONG" = "#8e44ad",
                "Nacional" = COL_WDPA, "Subnacional" = COL_NCI)
GOV_ORDER  <- c("Comunidad", "ONG", "Nacional", "Subnacional")

# ─────────────────────────────────────────────────────────────────────────────
# 1. LOAD
# ─────────────────────────────────────────────────────────────────────────────

cat("Loading dat_v2_filtered.csv...\n")

dat <- read_csv(DATA_CSV, show_col_types = FALSE) |>
  filter(zone_broad != "Excluded") |>
  mutate(
    zone_broad      = factor(zone_broad, levels = ZONE_ORDER),
    gov_type        = factor(gov_type, levels = GOV_ORDER),
    loss_any        = as.integer(loss_any),
    loss_recent     = as.integer(loss_recent),
    fire_any_hist   = as.integer(fire_count_all    > 0),
    fire_any_recent = as.integer(fire_count_recent > 0),
    log_dist_roads  = log1p(dist_roads),
    log_population  = log1p(population),
    ecoregion       = factor(ecoregion)
  )

# ─────────────────────────────────────────────────────────────────────────────
# 2. THREE-ZONE FIRE INCIDENCE + INTENSITY
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  FIRE INCIDENCE & INTENSITY BY ZONE\n")
cat("================================================================\n\n")

fire_zone <- dat |>
  group_by(zone_broad) |>
  summarise(
    n                 = n(),
    fire_hist_pct     = round(mean(fire_any_hist)   * 100, 2),  # incidence
    fire_recent_pct   = round(mean(fire_any_recent) * 100, 2),
    fire_hist_mean    = round(mean(fire_count_all), 3),          # intensity
    fire_recent_mean  = round(mean(fire_count_recent), 3),
    .groups = "drop"
  )

cat("Incidence = % of points with >=1 detection; Intensity = mean detections.\n\n")
print(as.data.frame(fire_zone))
write_csv(fire_zone, file.path(OUTPUT_F, "fire_by_zone.csv"))

# ─────────────────────────────────────────────────────────────────────────────
# 3. TERRAIN-ADJUSTED FIRE ORs (hist + recent) vs UNPROTECTED
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  TERRAIN-ADJUSTED FIRE ORs (vs Unprotected)\n")
cat("================================================================\n\n")
cat("Same covariate set used for loss/gain, so fire ORs are directly\n")
cat("comparable to the deforestation ORs in B1/C1.\n\n")

reg_dat <- dat |>
  filter(!is.na(elevation), !is.na(slope), !is.na(log_dist_roads),
         !is.na(log_population), !is.na(precipitation)) |>
  mutate(
    zone_broad  = relevel(zone_broad, ref = "Unprotected"),
    elevation_s = scale(elevation)[, 1],
    slope_s     = scale(slope)[, 1],
    dist_roads_s = scale(log_dist_roads)[, 1],
    pop_s       = scale(log_population)[, 1],
    treecover_s = scale(treecover2000)[, 1],
    precip_s    = scale(precipitation)[, 1]
  )

run_adjusted <- function(data, outcome_var, label) {
  f <- as.formula(paste(outcome_var,
                        "~ zone_broad + elevation_s + slope_s + dist_roads_s +",
                        "pop_s + treecover_s + precip_s + ecoregion"))
  mod <- glm(f, data = data, family = binomial())
  coefs <- coef(summary(mod)); ci <- confint.default(mod)
  tibble(
    outcome = label,
    zone    = c("NCI", "WDPA"),
    or      = round(exp(coefs[c("zone_broadNCI", "zone_broadWDPA"), "Estimate"]), 3),
    or_low  = round(exp(ci[c("zone_broadNCI", "zone_broadWDPA"), 1]), 3),
    or_high = round(exp(ci[c("zone_broadNCI", "zone_broadWDPA"), 2]), 3),
    p_value = round(coefs[c("zone_broadNCI", "zone_broadWDPA"), "Pr(>|z|)"], 4)
  )
}

fire_adj <- bind_rows(
  run_adjusted(reg_dat, "fire_any_hist",   "Fire presence (2001-2025)"),
  run_adjusted(reg_dat, "fire_any_recent", "Fire presence (2020-2025)")
)

cat("Terrain-adjusted fire odds ratios:\n")
print(as.data.frame(fire_adj))
write_csv(fire_adj, file.path(OUTPUT_F, "fire_adjusted_or.csv"))

cat("\n  Report these next to the deforestation ORs. If the adjusted fire OR\n")
cat("  is closer to 1 than the loss OR, that is the honest, evidence-based\n")
cat("  reason fire reads as a weaker NCI signal \u2014 state it, don't hide it.\n\n")

# ─────────────────────────────────────────────────────────────────────────────
# 4. FIRE–DEFORESTATION CO-OCCURRENCE
# ─────────────────────────────────────────────────────────────────────────────

cat("================================================================\n")
cat("  FIRE-DEFORESTATION CO-OCCURRENCE\n")
cat("================================================================\n\n")
cat("Links the two threats: of points that burned, how many also lost\n")
cat("forest? A high share means fire is a deforestation pathway there.\n\n")

cooccur <- dat |>
  group_by(zone_broad) |>
  summarise(
    n_fire            = sum(fire_any_hist),
    n_fire_and_loss   = sum(fire_any_hist == 1 & loss_any == 1),
    pct_fire_with_loss = ifelse(sum(fire_any_hist) > 0,
                                round(mean(loss_any[fire_any_hist == 1]) * 100, 1),
                                NA_real_),
    n_loss            = sum(loss_any),
    pct_loss_with_fire = ifelse(sum(loss_any) > 0,
                                round(mean(fire_any_hist[loss_any == 1]) * 100, 1),
                                NA_real_),
    .groups = "drop"
  )

print(as.data.frame(cooccur))
write_csv(cooccur, file.path(OUTPUT_F, "fire_loss_cooccurrence.csv"))

# ─────────────────────────────────────────────────────────────────────────────
# 5. FIRE BY GOVERNANCE (within NCI)
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  FIRE BY GOVERNANCE TYPE (within NCI)\n")
cat("================================================================\n\n")

fire_gov <- dat |>
  filter(zone_broad == "NCI") |>
  group_by(gov_type) |>
  summarise(
    n               = n(),
    fire_hist_pct   = round(mean(fire_any_hist)   * 100, 2),
    fire_recent_pct = round(mean(fire_any_recent) * 100, 2),
    elev_mean       = round(mean(elevation)),
    .groups = "drop"
  )
print(as.data.frame(fire_gov))
write_csv(fire_gov, file.path(OUTPUT_F, "fire_by_governance.csv"))

# ─────────────────────────────────────────────────────────────────────────────
# 6. FIGURES — fire gets the same figure budget as loss
# ─────────────────────────────────────────────────────────────────────────────

cat("\nGenerating fire figures...\n")

# Fig 1: three-zone fire incidence (hist + recent) — mirrors B1 fig1 (loss)
fig1_dat <- fire_zone |>
  select(zone_broad, fire_hist_pct, fire_recent_pct) |>
  pivot_longer(cols = starts_with("fire"), names_to = "period", values_to = "rate") |>
  mutate(period = recode(period,
                         fire_hist_pct   = "Historical (2001-2025)",
                         fire_recent_pct = "Recent (2020-2025)"),
         period = factor(period, levels = c("Recent (2020-2025)",
                                            "Historical (2001-2025)")))

fig1 <- ggplot(fig1_dat, aes(x = zone_broad, y = rate, fill = zone_broad)) +
  geom_col(width = 0.6, alpha = 0.9) +
  geom_text(aes(label = sprintf("%.2f%%", rate)), vjust = -0.4, size = 3.5,
            fontface = "bold") +
  facet_wrap(~period) +
  scale_fill_manual(values = ZONE_COLORS, guide = "none") +
  scale_y_continuous(labels = function(x) paste0(x, "%"),
                     expand = expansion(mult = c(0, 0.2))) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 13),
        plot.subtitle = element_text(size = 10, color = "grey40"),
        plot.caption = element_text(size = 8, color = "grey50", hjust = 0,
                                    margin = margin(t = 8)),
        panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
        axis.title.x = element_blank()) +
  labs(title = "Fire Incidence \u2014 NCI vs WDPA vs Unprotected",
       subtitle = "% of points with >=1 fire detection | FIRMS",
       y = "% area with fire",
       caption = "Presented with the same design as the deforestation figure so the two threats are directly comparable.")
ggsave(file.path(OUTPUT_F, "fire_fig1_incidence_three_zone.png"),
       fig1, width = 9, height = 5, dpi = 150, bg = "white")
cat("  \u2713 fire_fig1_incidence_three_zone.png\n")

# Fig 2: fire vs deforestation side by side (recent), terrain-adjusted OR
fig2_dat <- fire_adj |>
  filter(outcome == "Fire presence (2020-2025)") |>
  mutate(threat = "Fire (recent)")

# NOTE: pair with the loss ORs from B1's adjusted_comparisons_filtered.csv if
# you want fire and loss on one plot; here we show fire's own adjusted ORs.
fig2 <- ggplot(fire_adj, aes(x = or, y = outcome, color = zone)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "grey50", linewidth = 0.7) +
  geom_errorbar(aes(xmin = or_low, xmax = or_high), width = 0.2, linewidth = 0.9,
                position = position_dodge(width = 0.5), orientation = "y") +
  geom_point(aes(shape = p_value < 0.05), size = 3.5,
             position = position_dodge(width = 0.5)) +
  scale_color_manual(values = c("NCI" = COL_NCI, "WDPA" = COL_WDPA), name = NULL) +
  scale_shape_manual(values = c("TRUE" = 16, "FALSE" = 1),
                     labels = c("TRUE" = "p < 0.05", "FALSE" = "p \u2265 0.05"),
                     name = "Significance") +
  scale_x_log10() +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold", size = 13),
        plot.subtitle = element_text(size = 9, color = "grey40"),
        panel.grid.minor = element_blank(), axis.title.y = element_blank(),
        legend.position = "bottom", legend.box = "vertical") +
  labs(title = "Terrain-Adjusted Fire Effect \u2014 NCI & WDPA vs Unprotected",
       subtitle = "Odds ratios | log scale | same 7 covariates as loss/gain",
       x = "Odds ratio vs Unprotected (log scale)")
ggsave(file.path(OUTPUT_F, "fire_fig2_adjusted_or.png"),
       fig2, width = 9, height = 4.5, dpi = 150, bg = "white")
cat("  \u2713 fire_fig2_adjusted_or.png\n")

# Fig 3: fire-loss co-occurrence
fig3_dat <- cooccur |>
  select(zone_broad, `Fire that led to loss` = pct_fire_with_loss,
         `Loss that involved fire` = pct_loss_with_fire) |>
  pivot_longer(cols = -zone_broad, names_to = "direction", values_to = "pct")

fig3 <- ggplot(fig3_dat, aes(x = zone_broad, y = pct, fill = direction)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.6, alpha = 0.9) +
  geom_text(aes(label = sprintf("%.0f%%", pct)),
            position = position_dodge(width = 0.7), vjust = -0.3, size = 3) +
  scale_fill_manual(values = c("Fire that led to loss" = COL_FIRE,
                               "Loss that involved fire" = COL_LOSS), name = NULL) +
  scale_y_continuous(labels = function(x) paste0(x, "%"),
                     expand = expansion(mult = c(0, 0.2))) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 13),
        plot.subtitle = element_text(size = 9, color = "grey40"),
        panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
        legend.position = "top", axis.title.x = element_blank()) +
  labs(title = "Fire and Deforestation Co-occurrence by Zone",
       subtitle = "How tightly the two threats are linked in each zone",
       y = "%")
ggsave(file.path(OUTPUT_F, "fire_fig3_cooccurrence.png"),
       fig3, width = 8, height = 5, dpi = 150, bg = "white")
cat("  \u2713 fire_fig3_cooccurrence.png\n")

# Fig 4: fire by governance
fig4_dat <- fire_gov |>
  select(gov_type, fire_hist_pct, fire_recent_pct) |>
  pivot_longer(cols = starts_with("fire"), names_to = "period", values_to = "rate") |>
  mutate(period = recode(period,
                         fire_hist_pct   = "Historical",
                         fire_recent_pct = "Recent"))

fig4 <- ggplot(fig4_dat, aes(x = gov_type, y = rate, fill = gov_type)) +
  geom_col(width = 0.6, alpha = 0.9) +
  geom_text(aes(label = sprintf("%.1f%%", rate)), vjust = -0.3, size = 3) +
  facet_wrap(~period) +
  scale_fill_manual(values = GOV_COLORS, guide = "none") +
  scale_y_continuous(labels = function(x) paste0(x, "%"),
                     expand = expansion(mult = c(0, 0.25))) +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold", size = 13),
        panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
        axis.title.x = element_blank(),
        axis.text.x = element_text(angle = 45, hjust = 1, size = 9)) +
  labs(title = "Fire Incidence by Governance Type \u2014 Within NCI",
       subtitle = "Raw rates (unadjusted for terrain)",
       y = "% area with fire")
ggsave(file.path(OUTPUT_F, "fire_fig4_by_governance.png"),
       fig4, width = 10, height = 5, dpi = 150, bg = "white")
cat("  \u2713 fire_fig4_by_governance.png\n")

# ─────────────────────────────────────────────────────────────────────────────
# 7. SUMMARY
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  SCRIPT B2 COMPLETE \u2014 FIRE AS A FIRST-CLASS THREAT\n")
cat("================================================================\n\n")
cat("Fire incidence by zone:\n")
print(as.data.frame(fire_zone |> select(zone_broad, fire_hist_pct, fire_recent_pct)))
cat("\nTerrain-adjusted fire ORs vs Unprotected:\n")
print(as.data.frame(fire_adj |> select(outcome, zone, or, p_value)))
cat("\nFiles written to:", OUTPUT_F, "\n")
cat("\nNEXT: place the fire figures beside the loss figures in the report so the\n")
cat("two threats carry equal visual weight.\n")
