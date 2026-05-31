# ============================================================================
# NCI THREAT ANALYSIS — SCRIPT 7: DIFFERENCE-IN-DIFFERENCES
# ============================================================================
# Estimates the CAUSAL effect of NCI establishment on forest loss using
# a before/after, treatment/control comparison (DiD).
#
# Design follows Andam et al. (2008) two-period validation:
#   Analysis A — Pre-establishment period (placebo test)
#     Should show NO significant NCI effect — NCI didn't exist yet.
#     If significant: matching is failing or pre-trends differed.
#
#   Analysis B — Post-establishment period (treatment test)
#     Should show significant protective effect if NCI works.
#
#   DiD = B − A (the change in the NCI/control gap at establishment)
#
# Cohorts:
#   Primary:   NCI areas established 2015–2019 (n = 2,817 points)
#              Pre-period: 2001 to (est_year − 1)
#              Post-period: est_year to 2024
#              Control break year: 2017 (cohort median)
#
#   Secondary: NCI areas established before 2015 (n = 139 points)
#              Exploratory only — small sample
#
# Author:   Wilderson Medina PhD / NCI Biodiversity Assessment
# Date:     May 2026
# ============================================================================

# ─────────────────────────────────────────────────────────────────────────────
# 1. SETUP
# ─────────────────────────────────────────────────────────────────────────────

pkgs <- c("tidyverse", "sandwich", "lmtest", "patchwork")
miss <- pkgs[!pkgs %in% installed.packages()[, "Package"]]
if (length(miss) > 0) install.packages(miss)

library(tidyverse)
library(sandwich)
library(lmtest)
library(patchwork)

GEE_CSV    <- "Output/Threat_Analysis/Sampling/GEE_NCI_threat/aoi_threat_extraction_v2.csv"
OUTPUT_DIR <- "Output/Threat_Analysis/DiD"
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

COL_NCI    <- "#2d8a4e"
COL_UNPROT <- "#c8a96e"
COL_PRE    <- "#4a7dc4"
COL_POST   <- "#c0392b"

CTRL_BREAK_YEAR <- 2017L   # control group break (cohort median)
CTRL_BREAK_H    <- CTRL_BREAK_YEAR - 2000L  # in Hansen scale

set.seed(42)

# ─────────────────────────────────────────────────────────────────────────────
# 2. LOAD AND PREPARE DATA
# ─────────────────────────────────────────────────────────────────────────────

cat("Loading data...\n")

dat_raw <- read_csv(GEE_CSV, show_col_types = FALSE) |>
  filter(zone %in% c("NCI", "Unprotected")) |>
  mutate(
    loss_year     = as.integer(loss_year),
    loss_any      = as.integer(loss_any),
    loss_recent   = as.integer(loss_recent),
    est_year      = as.integer(est_year),
    treat         = as.integer(zone == "NCI"),
    log_dist_roads   = log1p(dist_roads),
    log_population   = log1p(population),
    ecoregion        = factor(ecoregion),
    loss_cal_year    = ifelse(loss_year > 0, 2000L + loss_year, NA_integer_)
  )

cat(sprintf("  Total rows: %d (NCI: %d, Unprotected: %d)\n",
            nrow(dat_raw),
            sum(dat_raw$treat == 1),
            sum(dat_raw$treat == 0)))

# NCI cohort structure
cat("\nNCI establishment cohort breakdown:\n")
nci_cohorts <- dat_raw |>
  filter(treat == 1) |>
  mutate(cohort = case_when(
    is.na(est_year)    ~ "Unknown",
    est_year < 2015    ~ "Pre-2015",
    est_year <= 2019   ~ "2015-2019 (primary)",
    TRUE               ~ "2020+"
  )) |>
  count(cohort, name = "n_points")
print(as.data.frame(nci_cohorts))

# ─────────────────────────────────────────────────────────────────────────────
# 3. BUILD PRIMARY COHORT (2015–2019)
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  PRIMARY COHORT: 2015-2019\n")
cat("================================================================\n\n")

# NCI primary cohort — each point uses its own establishment year as break
nci_primary <- dat_raw |>
  filter(treat == 1, est_year >= 2015, est_year <= 2019, !is.na(est_year)) |>
  mutate(
    break_h   = est_year - 2000L,          # Hansen-scale break
    loss_pre  = as.integer(loss_year > 0 & loss_year < break_h),
    loss_post = as.integer(loss_year > 0 & loss_year >= break_h),
    pre_years  = break_h - 1L,             # number of pre-period Hansen years
    post_years = 24L - break_h + 1L        # number of post-period Hansen years
  )

# Control points — all unprotected, break = 2017
ctrl_primary <- dat_raw |>
  filter(treat == 0) |>
  mutate(
    break_h   = CTRL_BREAK_H,
    loss_pre  = as.integer(loss_year > 0 & loss_year < break_h),
    loss_post = as.integer(loss_year > 0 & loss_year >= break_h),
    pre_years  = break_h - 1L,
    post_years = 24L - break_h + 1L
  )

dat_primary <- bind_rows(nci_primary, ctrl_primary) |>
  mutate(
    ecoregion_s      = as.integer(ecoregion),
    elevation_s      = scale(elevation)[, 1],
    slope_s          = scale(slope)[, 1],
    log_dist_roads_s = scale(log_dist_roads)[, 1],
    log_population_s = scale(log_population)[, 1],
    treecover_s      = scale(treecover2000)[, 1],
    precip_s         = scale(precipitation)[, 1]
  )

cat(sprintf("Primary cohort — NCI:       %d points\n", nrow(nci_primary)))
cat(sprintf("Primary cohort — Controls:  %d points\n", nrow(ctrl_primary)))
cat(sprintf("NCI establishment years:    %s\n",
            paste(sort(unique(nci_primary$est_year)), collapse = ", ")))
cat(sprintf("Control break year:         %d\n\n", CTRL_BREAK_YEAR))

# Pre/post loss rates (raw 2x2)
cat("RAW 2×2 SUMMARY (unadjusted):\n")
cat("─────────────────────────────\n")

raw_2x2 <- dat_primary |>
  group_by(treat) |>
  summarise(
    zone         = if_else(first(treat) == 1, "NCI (2015-2019)", "Unprotected"),
    n_points     = n(),
    rate_pre     = round(mean(loss_pre,  na.rm = TRUE) * 100, 3),
    rate_post    = round(mean(loss_post, na.rm = TRUE) * 100, 3),
    change       = round(rate_post - rate_pre, 3),
    .groups = "drop"
  )

print(as.data.frame(raw_2x2 |> select(-treat)))

did_raw <- raw_2x2$change[raw_2x2$treat == 1] -
  raw_2x2$change[raw_2x2$treat == 0]

cat(sprintf("\nRaw DiD = NCI change − Control change\n"))
cat(sprintf("         = (%.3f%%) − (%.3f%%) = %.3f pp\n",
            raw_2x2$change[raw_2x2$treat == 1],
            raw_2x2$change[raw_2x2$treat == 0],
            did_raw))
cat(sprintf("Negative DiD means NCI areas declined MORE in loss after establishment\n\n"))

# ─────────────────────────────────────────────────────────────────────────────
# 4. PARALLEL TRENDS TEST
# ─────────────────────────────────────────────────────────────────────────────

cat("================================================================\n")
cat("  PARALLEL TRENDS TEST\n")
cat("================================================================\n\n")

cat("Testing whether NCI cohort and control zone had similar pre-trends\n")
cat("before NCI establishment (2001 to 2014).\n\n")

# Annual loss rates per group per year (all years 2001-2024)
n_nci_prim <- nrow(nci_primary)
n_ctrl     <- nrow(ctrl_primary)

# Annual loss rates — include ALL years 2001-2024, zero-fill missing
all_years <- tibble(loss_cal_year = 2001:2024)

annual_nci_prim <- all_years |>
  left_join(
    nci_primary |>
      filter(!is.na(loss_cal_year)) |>
      count(loss_cal_year, name = "n_loss"),
    by = "loss_cal_year"
  ) |>
  mutate(
    n_loss = replace_na(n_loss, 0L),
    rate   = n_loss / n_nci_prim * 100,
    zone   = "NCI (2015\u20132019 cohort)"
  )

annual_ctrl_prim <- all_years |>
  left_join(
    ctrl_primary |>
      filter(!is.na(loss_cal_year)) |>
      count(loss_cal_year, name = "n_loss"),
    by = "loss_cal_year"
  ) |>
  mutate(
    n_loss = replace_na(n_loss, 0L),
    rate   = n_loss / n_ctrl * 100,
    zone   = "Unprotected"
  )

annual_both_prim <- bind_rows(annual_nci_prim, annual_ctrl_prim) |>
  rename(year = loss_cal_year)

# Pre-period trend test: does the NCI-control gap trend over time 2001-2014?
# Pre-period trend test — compute gap without pivot_wider rename issues
pre_trends <- annual_both_prim |>
  filter(year <= 2014) |>
  select(year, zone, rate) |>
  mutate(zone_simple = if_else(str_detect(zone, "NCI"), "NCI", "CTRL")) |>
  select(year, zone_simple, rate) |>
  pivot_wider(names_from = zone_simple, values_from = rate) |>
  mutate(gap = NCI - CTRL) |>
  filter(!is.na(gap))

cat(sprintf("Pre-period rows available for trend test: %d\n", nrow(pre_trends)))

if (nrow(pre_trends) < 3) {
  cat("  WARNING: Too few pre-period rows — skipping trend test\n")
  trend_p  <- 1.0
  trend_r2 <- 0.0
  pt_verdict <- "not tested"
} else {
  trend_mod <- lm(gap ~ year, data = pre_trends)
  trend_p   <- summary(trend_mod)$coefficients["year", "Pr(>|t|)"]
  trend_r2  <- summary(trend_mod)$r.squared
  
  cat(sprintf("Pre-period gap trend (2001–2014):\n"))
  cat(sprintf("  Slope: %.4f pp/year  |  p=%.4f  |  R²=%.3f\n",
              coef(trend_mod)["year"], trend_p, trend_r2))
  
  if (trend_p >= 0.05) {
    cat("  ✓ PARALLEL TRENDS SUPPORTED\n")
    pt_verdict <- "supported"
  } else {
    cat("  ⚠ PARALLEL TRENDS VIOLATED\n")
    pt_verdict <- "violated"
  }
}

# Regression: is there a significant time trend in the pre-period gap?
trend_mod <- lm(gap ~ year, data = pre_trends)
trend_p   <- summary(trend_mod)$coefficients["year", "Pr(>|t|)"]
trend_r2  <- summary(trend_mod)$r.squared

cat(sprintf("Pre-period gap trend (2001-2014):\n"))
cat(sprintf("  Slope of NCI–Control gap over time: %.4f pp/year\n",
            coef(trend_mod)["year"]))
cat(sprintf("  p-value for trend: %.4f\n", trend_p))
cat(sprintf("  R²: %.3f\n\n", trend_r2))

if (trend_p >= 0.05) {
  cat("  ✓ PARALLEL TRENDS SUPPORTED: no significant pre-period trend in gap\n")
  pt_verdict <- "supported"
} else {
  cat("  ⚠ PARALLEL TRENDS VIOLATED: significant pre-period trend detected\n")
  cat("    DiD estimates should be interpreted with caution.\n")
  pt_verdict <- "violated"
}

write_csv(annual_both_prim,
          file.path(OUTPUT_DIR, "parallel_trends_annual.csv"))
cat(sprintf("\n  ✓ parallel_trends_annual.csv\n"))

# ─────────────────────────────────────────────────────────────────────────────
# 5. REGRESSION-ADJUSTED DID (stacked pre/post data)
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  REGRESSION-ADJUSTED DID — PRIMARY COHORT\n")
cat("================================================================\n\n")

# Stack: each point contributes two rows (pre and post)
dat_stacked <- bind_rows(
  dat_primary |> mutate(outcome = loss_pre,  post = 0L),
  dat_primary |> mutate(outcome = loss_post, post = 1L)
) |>
  mutate(post = factor(post, levels = c(0L, 1L)))

cat(sprintf("Stacked rows: %d (%d points × 2 periods)\n\n",
            nrow(dat_stacked), nrow(dat_primary)))

# DiD model: outcome ~ treat * post + covariates
# The treat:post1 coefficient IS the DiD estimate
did_formula <- outcome ~ treat * post +
  elevation_s + slope_s + log_dist_roads_s +
  log_population_s + treecover_s + precip_s + ecoregion

did_mod <- glm(did_formula,
               data   = dat_stacked,
               family = binomial())

# Cluster-robust SEs on pt_id (each point appears in both periods)
se_did <- sqrt(diag(vcovCL(did_mod, cluster = ~pt_id, type = "HC3")))

# Extract key coefficients
coefs   <- coef(did_mod)
ses     <- se_did

# Main effects
est_treat    <- coefs["treat"]
est_post     <- coefs["post1"]
est_did      <- coefs["treat:post1"]

se_treat     <- ses["treat"]
se_post      <- ses["post1"]
se_did_se    <- ses["treat:post1"]

p_treat      <- 2 * pnorm(abs(est_treat / se_treat), lower.tail = FALSE)
p_post       <- 2 * pnorm(abs(est_post  / se_post),  lower.tail = FALSE)
p_did        <- 2 * pnorm(abs(est_did   / se_did_se),lower.tail = FALSE)

did_or       <- exp(est_did)
did_or_low   <- exp(est_did - 1.96 * se_did_se)
did_or_high  <- exp(est_did + 1.96 * se_did_se)

cat("DiD regression results:\n")
cat("─────────────────────────────────────────────────────────────\n")
cat(sprintf("  treat (NCI vs Control in pre-period):   OR=%.3f  p=%.4f\n",
            exp(est_treat), p_treat))
cat(sprintf("  post  (pre vs post in controls):        OR=%.3f  p=%.4f\n",
            exp(est_post), p_post))
cat(sprintf("  treat:post  *** THE DiD ESTIMATE ***:   OR=%.3f  p=%.4f\n\n",
            did_or, p_did))
cat(sprintf("  DiD OR: %.3f [%.3f, %.3f]  (p=%.4f)\n",
            did_or, did_or_low, did_or_high, p_did))

if (p_did < 0.05) {
  if (did_or < 1) {
    cat("\n  ★ DiD SIGNIFICANT: NCI establishment reduced loss probability\n")
    cat(sprintf("    relative to the unprotected trend (p=%.4f)\n", p_did))
  } else {
    cat("\n  ★ DiD SIGNIFICANT: NCI associated with increased loss after establishment\n")
  }
} else {
  cat(sprintf("\n  DiD NOT SIGNIFICANT (p=%.3f)\n", p_did))
  cat("  Note: Check raw 2x2 and parallel trends for context.\n")
}

# Interpret in context of Analysis A and B
cat("\nAnalysis A (treat coefficient = NCI effect in PRE-period):\n")
cat(sprintf("  OR=%.3f [%.3f, %.3f]  p=%.4f",
            exp(est_treat),
            exp(est_treat - 1.96 * se_treat),
            exp(est_treat + 1.96 * se_treat),
            p_treat))
if (p_treat >= 0.05) {
  cat("  ✓ PLACEBO PASSED: No significant pre-period NCI effect\n")
} else {
  cat("  ⚠ PLACEBO FAILED: Significant pre-period difference detected\n")
}

cat("\nAnalysis B (treat + treat:post = NCI effect in POST-period):\n")
est_b  <- est_treat + est_did
se_b   <- sqrt(se_treat^2 + se_did_se^2 + 2*vcovCL(did_mod, cluster=~pt_id,
                                                     type="HC3")["treat","treat:post1"])
p_b    <- 2 * pnorm(abs(est_b / se_b), lower.tail = FALSE)
cat(sprintf("  OR=%.3f [%.3f, %.3f]  p=%.4f\n\n",
            exp(est_b),
            exp(est_b - 1.96 * se_b),
            exp(est_b + 1.96 * se_b),
            p_b))

# ─────────────────────────────────────────────────────────────────────────────
# 6. SECONDARY COHORT (Pre-2015, exploratory)
# ─────────────────────────────────────────────────────────────────────────────

cat("================================================================\n")
cat("  SECONDARY COHORT: PRE-2015 (EXPLORATORY)\n")
cat("================================================================\n\n")

nci_secondary <- dat_raw |>
  filter(treat == 1, est_year < 2015, !is.na(est_year)) |>
  mutate(
    break_h   = est_year - 2000L,
    loss_pre  = as.integer(loss_year > 0 & loss_year < break_h),
    loss_post = as.integer(loss_year > 0 & loss_year >= break_h),
    elevation_s      = scale(elevation)[, 1],
    slope_s          = scale(slope)[, 1],
    log_dist_roads_s = scale(log_dist_roads)[, 1],
    log_population_s = scale(log_population)[, 1],
    treecover_s      = scale(treecover2000)[, 1],
    precip_s         = scale(precipitation)[, 1]
  )

ctrl_secondary <- ctrl_primary |>
  mutate(
    break_h   = as.integer(median(nci_secondary$est_year, na.rm = TRUE) - 2000),
    loss_pre  = as.integer(loss_year > 0 & loss_year < break_h),
    loss_post = as.integer(loss_year > 0 & loss_year >= break_h)
  )

cat(sprintf("Secondary cohort — NCI:      %d points\n", nrow(nci_secondary)))
cat(sprintf("Establishment years:         %s\n",
            paste(sort(unique(nci_secondary$est_year)), collapse = ", ")))
cat(sprintf("Control break year:          %d\n\n",
            median(nci_secondary$est_year, na.rm = TRUE)))

# NOTE: with only 139 NCI points, the secondary DiD has very limited power
cat("NOTE: Only %d NCI points in secondary cohort.\n", nrow(nci_secondary))
cat("Estimates will have wide CIs — treat as exploratory.\n\n")

dat_secondary <- bind_rows(
  nci_secondary |> mutate(treat = 1L),
  ctrl_secondary |> mutate(treat = 0L)
)

raw_2x2_sec <- dat_secondary |>
  group_by(treat) |>
  summarise(
    zone     = if_else(first(treat) == 1, "NCI (pre-2015)", "Unprotected"),
    n_points = n(),
    rate_pre  = round(mean(loss_pre,  na.rm = TRUE) * 100, 3),
    rate_post = round(mean(loss_post, na.rm = TRUE) * 100, 3),
    change    = round(rate_post - rate_pre, 3),
    .groups = "drop"
  )

print(as.data.frame(raw_2x2_sec |> select(-treat)))

did_raw_sec <- raw_2x2_sec$change[raw_2x2_sec$treat == 1] -
  raw_2x2_sec$change[raw_2x2_sec$treat == 0]
cat(sprintf("\nRaw DiD (secondary): %.3f pp\n\n", did_raw_sec))

# Stacked DiD for secondary
dat_stacked_sec <- bind_rows(
  dat_secondary |> mutate(outcome = loss_pre,  post = 0L),
  dat_secondary |> mutate(outcome = loss_post, post = 1L)
) |>
  mutate(post = factor(post, levels = c(0L, 1L)),
         elevation_s      = scale(elevation)[, 1],
         slope_s          = scale(slope)[, 1],
         log_dist_roads_s = scale(log_dist_roads)[, 1],
         log_population_s = scale(log_population)[, 1],
         treecover_s      = scale(treecover2000)[, 1],
         precip_s         = scale(precipitation)[, 1])

did_mod_sec <- tryCatch(
  glm(did_formula, data = dat_stacked_sec, family = binomial()),
  error = function(e) { cat("Secondary DiD model failed:", e$message, "\n"); NULL }
)

if (!is.null(did_mod_sec)) {
  se_sec  <- sqrt(diag(vcovCL(did_mod_sec, cluster = ~pt_id, type = "HC3")))
  est_sec <- coef(did_mod_sec)["treat:post1"]
  se_sec_e <- se_sec["treat:post1"]
  p_sec   <- 2 * pnorm(abs(est_sec / se_sec_e), lower.tail = FALSE)
  cat(sprintf("Secondary DiD OR: %.3f [%.3f, %.3f]  p=%.4f\n",
              exp(est_sec),
              exp(est_sec - 1.96 * se_sec_e),
              exp(est_sec + 1.96 * se_sec_e),
              p_sec))
}

# ─────────────────────────────────────────────────────────────────────────────
# 7. SAVE RESULTS
# ─────────────────────────────────────────────────────────────────────────────

did_results <- tibble(
  cohort     = c("Primary 2015-2019", "Secondary pre-2015"),
  n_nci      = c(nrow(nci_primary), nrow(nci_secondary)),
  n_control  = c(nrow(ctrl_primary), nrow(ctrl_secondary)),
  ctrl_break = c(CTRL_BREAK_YEAR,
                 median(nci_secondary$est_year, na.rm = TRUE)),
  # Raw 2x2
  rate_pre_nci    = c(raw_2x2$rate_pre[raw_2x2$treat == 1],
                      raw_2x2_sec$rate_pre[raw_2x2_sec$treat == 1]),
  rate_post_nci   = c(raw_2x2$rate_post[raw_2x2$treat == 1],
                      raw_2x2_sec$rate_post[raw_2x2_sec$treat == 1]),
  rate_pre_ctrl   = c(raw_2x2$rate_pre[raw_2x2$treat == 0],
                      raw_2x2_sec$rate_pre[raw_2x2_sec$treat == 0]),
  rate_post_ctrl  = c(raw_2x2$rate_post[raw_2x2$treat == 0],
                      raw_2x2_sec$rate_post[raw_2x2_sec$treat == 0]),
  raw_did_pp = c(did_raw, did_raw_sec),
  # Regression DiD
  adj_did_or     = c(did_or,
                     if(!is.null(did_mod_sec)) exp(est_sec) else NA_real_),
  adj_did_or_low = c(did_or_low,
                     if(!is.null(did_mod_sec))
                       exp(est_sec - 1.96*se_sec_e) else NA_real_),
  adj_did_or_high= c(did_or_high,
                     if(!is.null(did_mod_sec))
                       exp(est_sec + 1.96*se_sec_e) else NA_real_),
  adj_did_p      = c(p_did,
                     if(!is.null(did_mod_sec)) p_sec else NA_real_),
  parallel_trends= c(pt_verdict, "not tested"),
  placebo_p      = c(round(p_treat, 4), NA_real_)
)

write_csv(did_results, file.path(OUTPUT_DIR, "did_results.csv"))
cat("  ✓ did_results.csv\n")

# ─────────────────────────────────────────────────────────────────────────────
# 8. FIGURES
# ─────────────────────────────────────────────────────────────────────────────

cat("\nGenerating figures...\n")

# ── Figure 1: Parallel trends plot ───────────────────────────────────────────

fig1 <- ggplot(annual_both_prim,
               aes(x = year, y = rate,
                   color = zone, group = zone)) +
  # Shade pre-period
  annotate("rect", xmin = 2001, xmax = 2015,
           ymin = -Inf, ymax = Inf,
           fill = "grey95", alpha = 0.8) +
  annotate("text", x = 2008, y = Inf,
           label = "Pre-establishment\n(parallel trends zone)",
           vjust = 1.5, size = 3, color = "grey50", fontface = "italic") +
  # Shade NCI establishment window
  annotate("rect", xmin = 2015, xmax = 2019,
           ymin = -Inf, ymax = Inf,
           fill = "#e8f5ec", alpha = 0.6) +
  annotate("text", x = 2017, y = Inf,
           label = "NCI\nestab.",
           vjust = 1.4, size = 2.8, color = COL_NCI, fontface = "bold") +
  geom_line(linewidth = 1.1, alpha = 0.9) +
  geom_point(size = 2.0, alpha = 0.85) +
  geom_vline(xintercept = c(2015, 2019),
             linetype = "dashed", color = COL_NCI,
             linewidth = 0.5, alpha = 0.7) +
  scale_color_manual(values = c(
    "NCI (2015–2019 cohort)" = COL_NCI,
    "Unprotected"            = COL_UNPROT),
    name = NULL) +
  scale_x_continuous(breaks = seq(2002, 2024, by = 2)) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  annotate("text", x = 2022, y = max(annual_both_prim$rate) * 0.9,
           label = sprintf("Pre-trend test\np = %.3f (%s)",
                           trend_p,
                           if(trend_p >= 0.05) "parallel" else "non-parallel"),
           size = 3, color = "grey40", hjust = 0.5,
           fontface = "italic") +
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
    title    = "Parallel Trends Test — NCI Cohort 2015–2019 vs Unprotected",
    subtitle = "Annual forest loss rate 2001–2024 | grey = pre-establishment zone",
    y        = "% area with loss per year",
    caption  = paste0(
      "Grey band (2001–2014): the pre-establishment period used to test parallel trends.\n",
      "Green band (2015–2019): establishment window for the primary NCI cohort.\n",
      "Parallel trends supported if the two lines track closely in the grey band."
    )
  )

ggsave(file.path(OUTPUT_DIR, "did_fig1_parallel_trends.png"),
       fig1, width = 10, height = 5, dpi = 150, bg = "white")
cat("  ✓ did_fig1_parallel_trends.png\n")

# ── Figure 2: 2x2 bar chart (pre/post rates) ─────────────────────────────────

fig2_dat <- raw_2x2 |>
  select(treat, zone, rate_pre, rate_post) |>
  pivot_longer(cols = c(rate_pre, rate_post),
               names_to = "period", values_to = "rate") |>
  mutate(
    period = recode(period,
                    rate_pre  = "Pre-establishment",
                    rate_post = "Post-establishment"),
    period = factor(period,
                    levels = c("Pre-establishment", "Post-establishment")),
    zone   = factor(zone, levels = c("NCI (2015-2019)", "Unprotected"))
  )

# Add change arrows manually
change_dat <- raw_2x2 |>
  select(treat, zone, rate_pre, rate_post) |>
  mutate(
    x_pos = c(1, 2),
    zone  = factor(zone, levels = c("NCI (2015-2019)", "Unprotected"))
  )

fig2 <- ggplot(fig2_dat, aes(x = period, y = rate, fill = zone)) +
  geom_col(position = position_dodge(width = 0.65),
           width = 0.55, alpha = 0.9) +
  geom_text(aes(label = sprintf("%.2f%%", rate)),
            position = position_dodge(width = 0.65),
            vjust = -0.4, size = 3.5, fontface = "bold") +
  scale_fill_manual(values = c("NCI (2015-2019)" = COL_NCI,
                               "Unprotected"     = COL_UNPROT),
                    name = NULL) +
  scale_y_continuous(labels = function(x) paste0(x, "%"),
                     expand = expansion(mult = c(0, 0.2))) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title    = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 10, color = "grey40"),
    plot.caption  = element_text(size = 8, color = "grey50",
                                 hjust = 0, margin = margin(t = 8)),
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank(),
    legend.position    = "top",
    axis.title.x       = element_blank()
  ) +
  labs(
    title    = "Forest Loss — Before and After NCI Establishment",
    subtitle = sprintf("Primary cohort 2015–2019 | Raw DiD = %.3f percentage points",
                       did_raw),
    y        = "% area with loss",
    caption  = paste0(
      "NCI pre-period: 2001 to (est_year − 1), specific to each area's establishment year.\n",
      "Control pre-period: 2001–2016 (break = 2017, cohort median).\n",
      "Raw rates, unadjusted for covariates."
    )
  )

ggsave(file.path(OUTPUT_DIR, "did_fig2_prepost_rates.png"),
       fig2, width = 7, height = 5, dpi = 150, bg = "white")
cat("  ✓ did_fig2_prepost_rates.png\n")

# ── Figure 3: DiD coefficient forest plot ────────────────────────────────────

did_coef_dat <- tibble(
  term  = c("NCI effect\n(pre-period\nplacebo)",
            "Time effect\n(control trend\npre→post)",
            "DiD estimate\n(NCI causal effect\nat establishment)"),
  or    = c(exp(est_treat), exp(est_post), did_or),
  low   = c(exp(est_treat - 1.96*se_treat),
            exp(est_post  - 1.96*se_post),
            did_or_low),
  high  = c(exp(est_treat + 1.96*se_treat),
            exp(est_post  + 1.96*se_post),
            did_or_high),
  pval  = c(p_treat, p_post, p_did),
  type  = c("Placebo", "Time trend", "DiD")
) |>
  mutate(
    significant = pval < 0.05,
    term = factor(term, levels = rev(unique(term)))
  )

fig3 <- ggplot(did_coef_dat,
               aes(x = or, y = term, color = type)) +
  geom_vline(xintercept = 1, linetype = "dashed",
             color = "grey50", linewidth = 0.8) +
  geom_errorbar(aes(xmin = low, xmax = high),
                width = 0.2, linewidth = 1.1, orientation = "y") +
  geom_point(aes(shape = significant), size = 4.5) +
  geom_text(aes(label = sprintf("OR=%.2f\np=%.3f", or, pval)),
            hjust = -0.15, size = 3.2, color = "grey30",
            fontface = "italic") +
  scale_color_manual(
    values = c("Placebo"    = "grey60",
               "Time trend" = COL_UNPROT,
               "DiD"        = COL_NCI),
    name = NULL
  ) +
  scale_shape_manual(
    values = c("TRUE" = 16, "FALSE" = 1),
    labels = c("TRUE" = "p < 0.05", "FALSE" = "p \u2265 0.05"),
    name = "Significance"
  ) +
  scale_x_continuous(limits = c(
    min(did_coef_dat$low) * 0.8,
    max(did_coef_dat$high) * 1.5
  )) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title    = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 10, color = "grey40"),
    plot.caption  = element_text(size = 8, color = "grey50",
                                 hjust = 0, margin = margin(t = 8)),
    panel.grid.minor = element_blank(),
    axis.title.y     = element_blank(),
    legend.position  = "bottom"
  ) +
  labs(
    title    = "Difference-in-Differences — Regression Coefficients",
    subtitle = "Primary cohort 2015–2019 | covariate-adjusted | cluster-robust CIs",
    x        = "Odds ratio",
    caption  = paste0(
      "Placebo: NCI effect in pre-period — should be non-significant if matching is valid.\n",
      "Time trend: how loss changed from pre to post in the control zone.\n",
      "DiD: the differential change in NCI areas vs controls at establishment — ",
      "the causal estimate.\n",
      "Covariates: elevation, slope, log(dist roads), log(population), ",
      "tree cover 2000, precipitation, ecoregion."
    )
  )

ggsave(file.path(OUTPUT_DIR, "did_fig3_coefficients.png"),
       fig3, width = 9, height = 6, dpi = 150, bg = "white")
cat("  ✓ did_fig3_coefficients.png\n")

# ── Figure 4: Summary — all three steps together ─────────────────────────────

summary_dat <- tibble(
  step   = c("Step 1\nLandscape\ndiagnosis\n(raw)",
             "Step 3\nPropensity\nmatching\n(adjusted)",
             "Step 4\nDiD pre-period\n(placebo)",
             "Step 4\nDiD post-period\n(causal)"),
  or     = c(
    # Raw: NCI 2.83% vs Unprotected 8.92% historical (from Script 4)
    (0.0283 / (1 - 0.0283)) / (0.0892 / (1 - 0.0892)),
    # Matched ATT historical (from Script 6)
    0.384,
    # DiD Analysis A (placebo) — NCI in pre-period
    exp(est_treat),
    # DiD Analysis B (post) — NCI + DiD effect
    exp(est_b)
  ),
  low = c(NA,
          0.271,
          exp(est_treat - 1.96 * se_treat),
          exp(est_b - 1.96 * se_b)),
  high = c(NA,
           0.544,
           exp(est_treat + 1.96 * se_treat),
           exp(est_b + 1.96 * se_b)),
  pval = c(NA, 0.0000, p_treat, p_b),
  method_type = c("Unadjusted", "Matched", "Placebo", "Causal DiD")
) |>
  mutate(
    step = factor(step, levels = rev(unique(step))),
    significant = if_else(is.na(pval), NA, pval < 0.05)
  )

fig4 <- ggplot(summary_dat,
               aes(x = or, y = step, color = method_type)) +
  geom_vline(xintercept = 1, linetype = "dashed",
             color = "grey50", linewidth = 0.8) +
  geom_errorbar(aes(xmin = low, xmax = high),
                width = 0.2, linewidth = 1.1,
                orientation = "y",
                na.rm = TRUE) +
  geom_point(size = 4.5) +
  geom_text(aes(label = sprintf("OR=%.2f", or)),
            hjust = -0.2, size = 3.5, color = "grey30",
            fontface = "bold") +
  scale_color_manual(
    values = c("Unadjusted" = "grey60",
               "Matched"    = COL_UNPROT,
               "Placebo"    = "grey40",
               "Causal DiD" = COL_NCI),
    name = NULL
  ) +
  scale_x_continuous(limits = c(0.1, 2.0)) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title    = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 10, color = "grey40"),
    plot.caption  = element_text(size = 8, color = "grey50",
                                 hjust = 0, margin = margin(t = 8)),
    panel.grid.minor = element_blank(),
    axis.title.y     = element_blank(),
    legend.position  = "bottom"
  ) +
  labs(
    title    = "NCI Deforestation Effect — Converging Evidence Across Methods",
    subtitle = "Historical forest loss (2001–2024) | OR < 1 = NCI has less loss",
    x        = "Odds ratio (NCI vs comparison)",
    caption  = paste0(
      "Step 1: raw NCI vs unprotected comparison (no covariate control).\n",
      "Step 3: propensity score matched ATT (terrain-adjusted current state).\n",
      "Step 4 Placebo: NCI pre-establishment (should be ~1.0 if design is valid).\n",
      "Step 4 Causal DiD: NCI post-establishment differential change (causal)."
    )
  )

ggsave(file.path(OUTPUT_DIR, "did_fig4_converging_evidence.png"),
       fig4, width = 9, height = 6, dpi = 150, bg = "white")
cat("  ✓ did_fig4_converging_evidence.png\n")

# ─────────────────────────────────────────────────────────────────────────────
# 9. FINAL SUMMARY
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  SCRIPT 7 COMPLETE — DID RESULTS\n")
cat("================================================================\n\n")

cat("PRIMARY COHORT (2015-2019):\n\n")
cat(sprintf("  Parallel trends:   p=%.3f (%s)\n",
            trend_p, if(trend_p >= 0.05) "SUPPORTED" else "VIOLATED"))
cat(sprintf("  Placebo (pre):     OR=%.3f  p=%.4f  (%s)\n",
            exp(est_treat), p_treat,
            if(p_treat >= 0.05) "PASS — no pre-period NCI effect"
            else "FAIL — pre-period difference detected"))
cat(sprintf("  DiD estimate:      OR=%.3f [%.3f, %.3f]  p=%.4f\n",
            did_or, did_or_low, did_or_high, p_did))
cat(sprintf("  Post-period NCI:   OR=%.3f  p=%.4f\n\n",
            exp(est_b), p_b))

cat("SECONDARY COHORT (pre-2015, exploratory):\n")
cat(sprintf("  Raw DiD:     %.3f pp\n", did_raw_sec))
if (!is.null(did_mod_sec))
  cat(sprintf("  Adjusted OR: %.3f  p=%.4f\n\n", exp(est_sec), p_sec))

cat("Files created:\n")
for (f in c("did_results.csv", "parallel_trends_annual.csv",
            "did_fig1_parallel_trends.png", "did_fig2_prepost_rates.png",
            "did_fig3_coefficients.png", "did_fig4_converging_evidence.png")) {
  cat(sprintf("  %s\n", file.path(OUTPUT_DIR, f)))
}
cat("\nNEXT: Build DiD report then combine all steps into final report.\n")
