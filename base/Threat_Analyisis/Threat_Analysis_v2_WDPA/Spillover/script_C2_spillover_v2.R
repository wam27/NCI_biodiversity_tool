# ============================================================================
# NCI THREAT ANALYSIS v2 — SCRIPT C2: SPILLOVER ANALYSIS
# ============================================================================
# Tests whether NCI protection displaces or reduces threats in the
# surrounding unprotected landscape (Andam et al. 2008 buffer-ring design).
#
#   Positive spillover  : threats DECLINE near NCI boundaries (protection
#                         benefits leak outward — e.g. shared fire breaks,
#                         patrols, community norms).
#   Leakage / displacement: threats INCREASE near NCI boundaries (activity
#                         pushed just outside the protected edge).
#   No effect            : proximity to NCI does not predict threat once
#                         terrain is controlled.
#
# THREE THREATS ON EQUAL FOOTING — every step is run for:
#   - Deforestation (historical + recent)
#   - Forest gain / recovery
#   - Fire (historical + recent)
#
# Method:
#   1. Distance from every Unprotected point to the nearest NCI boundary
#      (equal-area projection, metres).
#   2. Binned rates by distance band (descriptive).
#   3. Covariate-adjusted logistic regression: outcome ~ log(distance) +
#      terrain covariates. The sign/size of the distance term is the
#      spillover signal AFTER removing terrain confounding.
#   4. Near-vs-far contrast (<2 km vs >10 km) as a plain-language summary.
#
# ROBUSTNESS NOTE (added after first run):
#   HC3 robust standard errors can become numerically unstable (NaN) when a
#   single observation has a hat value near 1 — i.e. the model fits that one
#   point almost perfectly, usually because it sits in a small ecoregion
#   category or at an extreme distance value with few similar neighbours.
#   fit_spillover() below uses HC1 instead (a simple degrees-of-freedom
#   correction, not leverage-based, so it does not blow up this way) and
#   still checks for non-finite results so one problem outcome reports as
#   "Unstable" instead of crashing pmap() for every outcome.
#
# INPUT : Output/Threat_Analysis_v2/Sampling/dat_v2_complete.csv
#         Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp
# OUTPUT: Output/Threat_Analysis_v2/Spillover/
#
# Author:   Wilderson Medina PhD / NCI Biodiversity Assessment
# Date:     July 2026
# ============================================================================

library(tidyverse)
library(sf)
library(sandwich)
library(lmtest)
library(janitor)

sf::sf_use_s2(FALSE)
set.seed(42)

# ─────────────────────────────────────────────────────────────────────────────
# CONFIG
# ─────────────────────────────────────────────────────────────────────────────

OUTPUT_S <- "Output/Threat_Analysis_v2/Spillover"
dir.create(OUTPUT_S, recursive = TRUE, showWarnings = FALSE)

DATA_CSV <- "Output/Threat_Analysis_v2/Sampling/dat_v2_complete.csv"
NCI_SHP  <- "Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp"
AOI_SHP  <- "Data/Protected_Areas/Programas/Supermosaicos/PA_AOI_threat.shp"
EA_CRS   <- "+proj=aea +lat_1=-5 +lat_2=2 +lat_0=-1.5 +lon_0=-78 +datum=WGS84"

COL_NCI    <- "#2d8a4e"
COL_UNPROT <- "#c8a96e"
COL_LOSS   <- "#c0392b"
COL_GAIN   <- "#27ae60"
COL_FIRE   <- "#e67e22"

# Distance bands (km)
BAND_BREAKS <- c(0, 2, 5, 10, 20, Inf)
BAND_LABELS <- c("0-2 km", "2-5 km", "5-10 km", "10-20 km", ">20 km")

# The five outcomes, all treated identically. `good_is_high` flags gain
# (where a HIGHER rate near NCI would be the "positive" direction) so
# figures and verdicts can read direction correctly.
OUTCOMES <- tribble(
  ~var,                 ~label,                    ~family,          ~good_is_high,
  "loss_any",           "Deforestation (2001-2025)", "Deforestation", FALSE,
  "loss_recent",        "Deforestation (2020-2025)", "Deforestation", FALSE,
  "gain_any_2020",      "Forest gain (2000-2020)",   "Gain",          TRUE,
  "fire_any_hist",      "Fire (2001-2025)",          "Fire",          FALSE,
  "fire_any_recent",    "Fire (2020-2025)",          "Fire",          FALSE
)

# ─────────────────────────────────────────────────────────────────────────────
# 1. LOAD DATA
# ─────────────────────────────────────────────────────────────────────────────

cat("Loading sample data...\n")

dat <- read_csv(DATA_CSV, show_col_types = FALSE) |>
  mutate(
    loss_any        = as.integer(loss_any),
    loss_recent     = as.integer(loss_recent),
    gain_any_2020   = as.integer(gain_any_2020),
    fire_any_hist   = as.integer(fire_count_all    > 0),
    fire_any_recent = as.integer(fire_count_recent > 0),
    log_dist_roads  = log1p(dist_roads),
    log_population  = log1p(population),
    ecoregion       = factor(ecoregion)
  )

# ─────────────────────────────────────────────────────────────────────────────
# 2. DISTANCE FROM UNPROTECTED POINTS TO NEAREST NCI BOUNDARY
# ─────────────────────────────────────────────────────────────────────────────

cat("Computing distances to nearest NCI boundary...\n")

# NCI boundary (dissolved union, clipped to AOI) as a single geometry
aoi <- st_read(AOI_SHP, quiet = TRUE) |>
  st_zm(drop = TRUE) |> st_make_valid() |> st_transform(EA_CRS) |>
  st_union() |> st_make_valid() |> st_sf(geometry = _)

nci_full <- st_read(NCI_SHP, quiet = TRUE) |>
  clean_names() |> st_zm(drop = TRUE) |> st_make_valid() |>
  st_transform(EA_CRS)

nci_union <- suppressWarnings(st_intersection(nci_full, aoi)) |>
  st_make_valid() |> filter(!st_is_empty(geometry)) |>
  st_union() |> st_make_valid()

# Unprotected points as sf
unprot_sf <- dat |>
  filter(zone_broad == "Unprotected", !is.na(longitude), !is.na(latitude)) |>
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326) |>
  st_transform(EA_CRS)

# Distance (m) from each unprotected point to the NCI zone edge.
# st_distance to the dissolved polygon returns the shortest distance to its
# boundary for points that lie outside it.
dist_m <- st_distance(unprot_sf, nci_union)
unprot_sf$dist_nci_m  <- as.numeric(dist_m[, 1])
unprot_sf$dist_nci_km <- unprot_sf$dist_nci_m / 1000

# Distance distribution (context: how wide is the control fringe?)
dist_summary <- unprot_sf |>
  st_drop_geometry() |>
  summarise(
    n            = n(),
    median_km    = round(median(dist_nci_km), 2),
    mean_km      = round(mean(dist_nci_km), 2),
    pct_within2  = round(mean(dist_nci_km <= 2)  * 100, 1),
    pct_within10 = round(mean(dist_nci_km <= 10) * 100, 1),
    max_km       = round(max(dist_nci_km), 2)
  )

cat("\nDistance of Unprotected points to nearest NCI boundary:\n")
print(as.data.frame(dist_summary))
cat("\n  NOTE: the control zone is a narrow fringe around NCI. Spillover\n")
cat("  findings therefore describe the NEAR-NCI landscape, not Ecuador broadly.\n\n")

write_csv(dist_summary, file.path(OUTPUT_S, "distance_distribution.csv"))

# Attach distances + bands back to a flat data frame
spill <- unprot_sf |>
  st_drop_geometry() |>
  mutate(
    dist_band = cut(dist_nci_km, breaks = BAND_BREAKS, labels = BAND_LABELS,
                    include.lowest = TRUE, right = FALSE),
    log_dist_nci = log1p(dist_nci_km)
  )

# ─────────────────────────────────────────────────────────────────────────────
# 2b. SANITY CHECK — near-perfect-fit points that destabilise robust SEs
# ─────────────────────────────────────────────────────────────────────────────

cat("Checking for thin ecoregion cells among Unprotected points...\n")
eco_counts <- spill |> count(ecoregion, name = "n_pts") |> arrange(n_pts)
print(as.data.frame(eco_counts))
thin_eco <- eco_counts |> filter(n_pts < 20) |> pull(ecoregion)
if (length(thin_eco) > 0) {
  cat(sprintf("\n  NOTE: ecoregion(s) %s have <20 Unprotected points. A model with\n",
              paste(thin_eco, collapse = ", ")))
  cat("  ecoregion as a factor can fit these almost perfectly, which is what\n")
  cat("  destabilised HC3 in the first run. HC1 (used below) is not leverage-\n")
  cat("  based, so it does not have this failure mode, but the underlying thin\n")
  cat("  cell is still worth knowing about when you interpret the CI width.\n\n")
}

# ─────────────────────────────────────────────────────────────────────────────
# 3. BINNED RATES BY DISTANCE BAND (DESCRIPTIVE) — ALL THREATS
# ─────────────────────────────────────────────────────────────────────────────

cat("================================================================\n")
cat("  BINNED RATES BY DISTANCE BAND (raw, unadjusted)\n")
cat("================================================================\n\n")

binned <- spill |>
  group_by(dist_band) |>
  summarise(
    n              = n(),
    loss_hist_pct  = round(mean(loss_any)        * 100, 2),
    loss_rec_pct   = round(mean(loss_recent)     * 100, 2),
    gain_pct       = round(mean(gain_any_2020)   * 100, 2),
    fire_hist_pct  = round(mean(fire_any_hist)   * 100, 2),
    fire_rec_pct   = round(mean(fire_any_recent) * 100, 2),
    elev_mean      = round(mean(elevation)),
    slope_mean     = round(mean(slope), 1),
    dist_roads_m   = round(mean(dist_roads)),
    .groups = "drop"
  )

print(as.data.frame(binned))
write_csv(binned, file.path(OUTPUT_S, "spillover_binned.csv"))

cat("\n  Read the terrain columns alongside the rates: if elevation/slope/road\n")
cat("  distance also change across bands, raw rate gradients are confounded.\n\n")

# ─────────────────────────────────────────────────────────────────────────────
# 4. COVARIATE-ADJUSTED SPILLOVER REGRESSION — ALL THREATS
# ─────────────────────────────────────────────────────────────────────────────

cat("================================================================\n")
cat("  ADJUSTED SPILLOVER REGRESSION\n")
cat("================================================================\n\n")
cat("Model: outcome ~ log(dist_to_NCI) + terrain covariates\n")
cat("  OR of the distance term is expressed PER LOG-KM.\n")
cat("  For a THREAT (loss, fire): OR < 1  => threat falls as you move AWAY\n")
cat("     from NCI => threat is HIGHER near NCI => LEAKAGE / displacement.\n")
cat("     OR > 1 => threat is LOWER near NCI => POSITIVE SPILLOVER.\n")
cat("  (Interpretation flips for gain, a benefit rather than a threat.)\n\n")

fit_spillover <- function(data, outcome_var, label, good_is_high) {
  f <- as.formula(paste(
    outcome_var,
    "~ log_dist_nci + elevation + slope + log_dist_roads +",
    "log_population + treecover2000 + precipitation + ecoregion"))
  mod <- glm(f, data = data, family = binomial())

  # HC1 (simple df-adjusted "sandwich") rather than HC3: HC3 divides by
  # (1 - hat_i)^2 for each point, which produces NaN/Inf when any single
  # observation is fit almost perfectly (hat_i ~ 1) — exactly what happened
  # on the first run. HC1 has no such division and is the standard fallback
  # for exactly this situation.
  se_mat <- tryCatch(vcovHC(mod, type = "HC1"), error = function(e) NULL)
  b <- coef(mod)["log_dist_nci"]

  if (is.null(se_mat) || !"log_dist_nci" %in% rownames(se_mat)) {
    cat(sprintf("  %-28s MODEL FAILED (could not fit)\n", label))
    return(tibble(outcome = outcome_var, label = label,
                  or_per_logkm = NA_real_, or_low = NA_real_, or_high = NA_real_,
                  p_value = NA_real_, verdict = "Model failed"))
  }

  s  <- sqrt(diag(se_mat))["log_dist_nci"]

  if (!is.finite(b) || !is.finite(s) || s <= 0) {
    cat(sprintf("  %-28s UNSTABLE (non-finite SE — check thin ecoregion cells)\n", label))
    return(tibble(outcome = outcome_var, label = label,
                  or_per_logkm = round(exp(b), 3), or_low = NA_real_, or_high = NA_real_,
                  p_value = NA_real_, verdict = "Unstable (non-finite SE)"))
  }

  or  <- exp(b); orl <- exp(b - 1.96 * s); orh <- exp(b + 1.96 * s)
  pv  <- 2 * pnorm(abs(b / s), lower.tail = FALSE)

  # Translate direction into plain conservation language
  verdict <- if (!is.finite(pv)) {
    "Unstable (NA p-value)"
  } else if (pv >= 0.05) {
    "No spillover (ns)"
  } else if (!good_is_high) {                 # threat outcome
    # log_dist_nci is DISTANCE from NCI, so OR>1 means the threat rises as
    # you move AWAY from NCI, i.e. it is LOWER right at the boundary.
    if (or < 1) "Leakage (threat higher near NCI)"
    else        "Positive spillover (threat lower near NCI)"
  } else {                                    # benefit outcome (gain)
    # Same logic: OR>1 means the benefit rises moving away from NCI, i.e.
    # it is LOWER near the boundary.
    if (or < 1) "Positive spillover (benefit higher near NCI)"
    else        "Displacement of benefit (benefit lower near NCI)"
  }

  cat(sprintf("  %-28s OR/log-km=%.3f [%.3f, %.3f]  p=%s  %s\n",
              label, or, orl, orh,
              ifelse(is.finite(pv), sprintf("%.4f", pv), "NA"), verdict))

  tibble(outcome = outcome_var, label = label,
         or_per_logkm = round(or, 3),
         or_low = round(orl, 3), or_high = round(orh, 3),
         p_value = round(pv, 4), verdict = verdict)
}

spill_reg <- pmap_dfr(
  list(OUTCOMES$var, OUTCOMES$label, OUTCOMES$good_is_high),
  function(v, l, g) fit_spillover(spill, v, l, g)
)

write_csv(spill_reg, file.path(OUTPUT_S, "spillover_regression.csv"))
cat("\n  ✓ spillover_regression.csv\n")

if (any(spill_reg$verdict %in% c("Unstable (non-finite SE)", "Unstable (NA p-value)", "Model failed"))) {
  cat("\n  ⚠ One or more outcomes above are flagged unstable/failed even under\n")
  cat("  HC1. If that persists, the most likely fix is dropping or collapsing\n")
  cat("  the smallest ecoregion categories for THIS regression only (they do\n")
  cat("  not need to match the matching-script ecoregion handling), e.g.:\n")
  cat("    spill <- spill |> filter(ecoregion %in% c(\"460\",\"483\",\"593\"))\n")
  cat("  then re-run section 4.\n\n")
}

# ─────────────────────────────────────────────────────────────────────────────
# 5. NEAR-vs-FAR CONTRAST (<2 km vs >10 km) — plain-language summary
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  NEAR (<2 km) vs FAR (>10 km) CONTRAST\n")
cat("================================================================\n\n")

nearfar <- spill |>
  filter(dist_nci_km <= 2 | dist_nci_km > 10) |>
  mutate(prox = if_else(dist_nci_km <= 2, "Near (<2 km)", "Far (>10 km)"))

nearfar_tab <- nearfar |>
  group_by(prox) |>
  summarise(
    n             = n(),
    loss_hist_pct = round(mean(loss_any)        * 100, 2),
    loss_rec_pct  = round(mean(loss_recent)     * 100, 2),
    gain_pct      = round(mean(gain_any_2020)   * 100, 2),
    fire_hist_pct = round(mean(fire_any_hist)   * 100, 2),
    fire_rec_pct  = round(mean(fire_any_recent) * 100, 2),
    .groups = "drop"
  )
print(as.data.frame(nearfar_tab))
write_csv(nearfar_tab, file.path(OUTPUT_S, "spillover_near_vs_far.csv"))

cat("\n  These are RAW near/far rates. Trust the adjusted regression (section 4)\n")
cat("  for the terrain-controlled verdict — the far band is thinly sampled and\n")
cat("  its terrain differs, so a raw near/far gap is easily an artefact.\n\n")

# ─────────────────────────────────────────────────────────────────────────────
# 6. FIGURES — one panel per threat family, fire on equal footing
# ─────────────────────────────────────────────────────────────────────────────

cat("Generating figures...\n")

# Fig 1: binned rates vs distance, all threats, faceted
fig1_dat <- binned |>
  select(dist_band, n,
         `Deforestation (hist)` = loss_hist_pct,
         `Deforestation (recent)` = loss_rec_pct,
         `Forest gain`   = gain_pct,
         `Fire (hist)`   = fire_hist_pct,
         `Fire (recent)` = fire_rec_pct) |>
  pivot_longer(cols = -c(dist_band, n), names_to = "threat", values_to = "rate") |>
  mutate(
    family = case_when(
      str_detect(threat, "Deforestation") ~ "Deforestation",
      str_detect(threat, "gain")          ~ "Forest gain",
      str_detect(threat, "Fire")          ~ "Fire"),
    family = factor(family, levels = c("Deforestation", "Forest gain", "Fire")),
    dist_band = factor(dist_band, levels = BAND_LABELS))

fig1 <- ggplot(fig1_dat, aes(x = dist_band, y = rate, group = threat, color = threat)) +
  geom_line(linewidth = 1.0) + geom_point(size = 2.2) +
  facet_wrap(~family, scales = "free_y") +
  scale_color_manual(values = c(
    "Deforestation (hist)" = COL_LOSS, "Deforestation (recent)" = "#e07a6a",
    "Forest gain" = COL_GAIN,
    "Fire (hist)" = COL_FIRE, "Fire (recent)" = "#f5b878"), name = NULL) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold", size = 13),
        plot.subtitle = element_text(size = 9, color = "grey40"),
        plot.caption = element_text(size = 8, color = "grey50", hjust = 0,
                                    margin = margin(t = 8)),
        panel.grid.minor = element_blank(),
        legend.position = "bottom", axis.title.x = element_blank(),
        axis.text.x = element_text(angle = 30, hjust = 1)) +
  labs(title = "Threat Rates by Distance from NCI Boundary",
       subtitle = "Unprotected land only | raw rates by distance band",
       y = "Rate (%)",
       caption = paste0("Deforestation, forest gain and fire shown on equal footing. ",
                        "Raw rates — see adjusted regression for the terrain-controlled test."))
ggsave(file.path(OUTPUT_S, "sp_fig1_binned_all_threats.png"),
       fig1, width = 11, height = 5, dpi = 150, bg = "white")
cat("  ✓ sp_fig1_binned_all_threats.png\n")

# Fig 2: adjusted spillover OR forest plot (all threats together)
# Drop any unstable/failed rows so the plot doesn't choke on NA CIs.
fig2_dat <- spill_reg |>
  filter(is.finite(or_per_logkm), is.finite(or_low), is.finite(or_high)) |>
  left_join(OUTCOMES |> select(var, family), by = c("outcome" = "var")) |>
  mutate(label = factor(label, levels = rev(label)),
         significant = p_value < 0.05)

if (nrow(fig2_dat) > 0) {
  fig2 <- ggplot(fig2_dat, aes(x = or_per_logkm, y = label, color = family)) +
    geom_vline(xintercept = 1, linetype = "dashed", color = "grey50", linewidth = 0.7) +
    geom_errorbar(aes(xmin = or_low, xmax = or_high), width = 0.2, linewidth = 0.9,
                  orientation = "y") +
    geom_point(aes(shape = significant), size = 4) +
    scale_color_manual(values = c("Deforestation" = COL_LOSS,
                                  "Gain" = COL_GAIN, "Fire" = COL_FIRE),
                       name = "Threat family") +
    scale_shape_manual(values = c("TRUE" = 16, "FALSE" = 1),
                       labels = c("TRUE" = "p < 0.05", "FALSE" = "p ≥ 0.05"),
                       name = "Significance") +
    scale_x_log10() +
    theme_minimal(base_size = 11) +
    theme(plot.title = element_text(face = "bold", size = 13),
          plot.subtitle = element_text(size = 9, color = "grey40"),
          plot.caption = element_text(size = 8, color = "grey50", hjust = 0,
                                      margin = margin(t = 8)),
          panel.grid.minor = element_blank(), axis.title.y = element_blank(),
          legend.position = "bottom", legend.box = "vertical") +
    labs(title = "Spillover Effect of NCI on the Surrounding Landscape",
         subtitle = "Odds ratio per log-km of distance from NCI boundary | terrain-adjusted",
         x = "OR per log-km from NCI (log scale)",
         caption = paste0("For threats (loss, fire): OR>1 = threat lower near NCI (positive spillover); ",
                          "OR<1 = higher near NCI (leakage).\nFilled = p<0.05. ",
                          "7 covariates + ecoregion. HC1 robust CIs."))
  ggsave(file.path(OUTPUT_S, "sp_fig2_adjusted_forest_plot.png"),
         fig2, width = 9, height = 6, dpi = 150, bg = "white")
  cat("  ✓ sp_fig2_adjusted_forest_plot.png\n")
} else {
  cat("  ⚠ sp_fig2_adjusted_forest_plot.png SKIPPED — all outcomes unstable/failed.\n")
}

# Fig 3: near vs far bars, all threats
fig3_dat <- nearfar_tab |>
  pivot_longer(cols = c(loss_hist_pct, loss_rec_pct, gain_pct,
                        fire_hist_pct, fire_rec_pct),
               names_to = "threat", values_to = "rate") |>
  mutate(
    threat = recode(threat,
                    loss_hist_pct = "Deforestation (hist)",
                    loss_rec_pct  = "Deforestation (recent)",
                    gain_pct      = "Forest gain",
                    fire_hist_pct = "Fire (hist)",
                    fire_rec_pct  = "Fire (recent)"),
    threat = factor(threat, levels = c("Deforestation (hist)", "Deforestation (recent)",
                                       "Forest gain", "Fire (hist)", "Fire (recent)")),
    prox = factor(prox, levels = c("Near (<2 km)", "Far (>10 km)")))

fig3 <- ggplot(fig3_dat, aes(x = threat, y = rate, fill = prox)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.6, alpha = 0.9) +
  geom_text(aes(label = sprintf("%.1f%%", rate)),
            position = position_dodge(width = 0.7), vjust = -0.3, size = 2.8) +
  scale_fill_manual(values = c("Near (<2 km)" = COL_NCI, "Far (>10 km)" = "grey60"),
                    name = NULL) +
  scale_y_continuous(labels = function(x) paste0(x, "%"),
                     expand = expansion(mult = c(0, 0.2))) +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold", size = 13),
        plot.subtitle = element_text(size = 9, color = "grey40"),
        panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
        legend.position = "top", axis.title.x = element_blank(),
        axis.text.x = element_text(angle = 25, hjust = 1)) +
  labs(title = "Near vs Far from NCI — All Threats (Unprotected Land)",
       subtitle = "Raw rates: points within 2 km vs beyond 10 km of an NCI boundary",
       y = "Rate (%)")
ggsave(file.path(OUTPUT_S, "sp_fig3_near_vs_far.png"),
       fig3, width = 10, height = 5, dpi = 150, bg = "white")
cat("  ✓ sp_fig3_near_vs_far.png\n")

# ─────────────────────────────────────────────────────────────────────────────
# 7. SUMMARY
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  SCRIPT C2 COMPLETE — SPILLOVER\n")
cat("================================================================\n\n")
cat(sprintf("Control fringe: median %.2f km to NCI, %.0f%% within 10 km.\n",
            dist_summary$median_km, dist_summary$pct_within10))
cat("\nAdjusted spillover verdicts:\n")
spill_reg |> select(label, or_per_logkm, p_value, verdict) |>
  as.data.frame() |> print(row.names = FALSE)
cat("\nFiles written to:", OUTPUT_S, "\n")
cat("\nNEXT: fold spillover into the converging-evidence synthesis (all four\n")
cat("methods: diagnosis, spillover, matching, DiD) with fire alongside loss.\n")
