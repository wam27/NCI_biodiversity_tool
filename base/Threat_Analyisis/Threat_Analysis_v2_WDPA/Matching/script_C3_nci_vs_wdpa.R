# ============================================================================
# SCRIPT C3 — NCI vs WDPA DIRECT MATCHED COMPARISON
# ============================================================================
# Fills the gap identified in review: the analysis matches NCI vs Unprotected
# (m_main) and Nacional vs Subnacional (m_gov), but never compares the two
# protected networks to each other. Section 5 currently contrasts OR 0.12
# (WDPA) against OR 0.36 (NCI) — but those are two coefficients from ONE
# regression sharing "unprotected" as the reference group. They cannot be
# differenced to get the NCI-WDPA effect.
#
# IMPORTANT — this comparison is NOT "does protection work". Both groups are
# protected. It asks: on land where the two networks are environmentally
# comparable, does state management differ from community-based management?
#
# CRITICAL CAVEAT: WDPA sits ~600 m higher than NCI and 2.4x farther from
# roads. Common support may be thin. PART 1 checks this BEFORE estimating
# anything. If overlap is poor, the honest output is "not estimable", not a
# number. Do not skip Part 1.
#
# Author: Wilderson Medina PhD / NCI Biodiversity Assessment
# ============================================================================

library(tidyverse)
library(MatchIt)
library(cobalt)
library(sandwich)
library(lmtest)

set.seed(42)

OUTPUT_C3 <- "Output/Threat_Analysis_v2/C3_NCI_vs_WDPA"
dir.create(OUTPUT_C3, recursive = TRUE, showWarnings = FALSE)

COL_NCI <- "#2d8a4e"; COL_WDPA <- "#4a7dc4"

# ─────────────────────────────────────────────────────────────────────────────
# 0. DATA — self-sufficient, does NOT require C1 to have run in this session
# ─────────────────────────────────────────────────────────────────────────────
# The derived columns (log_dist_roads, log_population, ecoregion factor, etc.)
# are created inside C1's load-time mutate(). If you restarted R, or read
# dat_v2_complete.csv directly, `dat` exists but those columns do not — which
# is what causes "object 'log_dist_roads' not found". This block rebuilds any
# missing column rather than assuming C1 ran first.

DAT_PATH <- "Output/Threat_Analysis_v2/Sampling/dat_v2_complete.csv"

if (!exists("dat")) {
  cat("`dat` not in environment - reading from", DAT_PATH, "\n")
  dat <- read_csv(DAT_PATH, show_col_types = FALSE)
}

# Rebuild any derived column that is missing. Safe to run even if C1 already
# created them - each line only fires when the column is absent.
ensure_cols <- function(d) {
  if (!"treat" %in% names(d))
    d <- d |> mutate(treat = as.integer(zone_broad == "NCI"))
  if (!"log_dist_roads" %in% names(d)) {
    stopifnot("dist_roads" %in% names(d))
    d <- d |> mutate(log_dist_roads = log1p(dist_roads))
  }
  if (!"log_population" %in% names(d)) {
    stopifnot("population" %in% names(d))
    d <- d |> mutate(log_population = log1p(population))
  }
  if (!"fire_any_recent" %in% names(d))
    d <- d |> mutate(fire_any_recent = as.integer(fire_count_recent > 0))
  if (!"fire_any_hist" %in% names(d))
    d <- d |> mutate(fire_any_hist = as.integer(fire_count_all > 0))
  if (!is.factor(d$ecoregion))
    d <- d |> mutate(ecoregion = factor(ecoregion))
  # binary outcomes sometimes arrive as logical/double from read_csv
  for (v in c("loss_any", "loss_recent", "gain_any_2020",
              "recovery_2020", "stable_forest_2020")) {
    if (v %in% names(d)) d[[v]] <- as.integer(d[[v]])
  }
  d
}

dat <- ensure_cols(dat)

# Fail loudly and specifically if something is still missing
needed <- c("zone_broad", "elevation", "slope", "log_dist_roads",
            "log_population", "precipitation", "treecover2000", "ecoregion")
missing <- setdiff(needed, names(dat))
if (length(missing) > 0) {
  stop("Still missing required column(s): ", paste(missing, collapse = ", "),
       "\nCheck that dat_v2_complete.csv was built by gee_sampling_join.R.")
}
cat("All required columns present.\n")

dat_nw <- dat |>
  filter(zone_broad %in% c("NCI", "WDPA")) |>
  filter(!is.na(elevation), !is.na(slope), !is.na(log_dist_roads),
         !is.na(log_population), !is.na(precipitation), !is.na(ecoregion)) |>
  mutate(
    # WDPA = treated. Rationale: WDPA is the smaller, more environmentally
    # extreme group, so ATT-for-WDPA asks "on WDPA-like land, how does NCI
    # compare" and draws controls from NCI's large 5,900-point pool. The
    # reverse (NCI treated) would need WDPA controls resembling NCI's
    # lowland frontier areas, which mostly do not exist.
    treat_wdpa = as.integer(zone_broad == "WDPA")
    # fire_any_hist / fire_any_recent already guaranteed by ensure_cols() above
  ) |>
  # Drop ecoregion levels that existed only in Unprotected land. Without this
  # the factor keeps empty levels, which makes glm()/matchit() rank-deficient
  # and produces NA coefficients - the same failure mode as ecoregion 590 in C1.
  mutate(ecoregion = droplevels(ecoregion))

# Any ecoregion present in only ONE of the two zones is structurally
# unmatchable. Drop those points rather than letting them silently distort
# the propensity model.
eco_both <- dat_nw |>
  count(ecoregion, treat_wdpa) |>
  pivot_wider(names_from = treat_wdpa, values_from = n,
              names_prefix = "g", values_fill = 0) |>
  filter(g0 > 0, g1 > 0) |>
  pull(ecoregion)

n_dropped <- sum(!dat_nw$ecoregion %in% eco_both)
if (n_dropped > 0) {
  cat(sprintf("Dropping %d point(s) in ecoregions present in only one zone.\n",
              n_dropped))
  dat_nw <- dat_nw |>
    filter(ecoregion %in% eco_both) |>
    mutate(ecoregion = droplevels(ecoregion))
}

cat(sprintf("\nWDPA (treated): %d | NCI (control): %d\n",
            sum(dat_nw$treat_wdpa == 1), sum(dat_nw$treat_wdpa == 0)))

# ─────────────────────────────────────────────────────────────────────────────
# 1. COMMON SUPPORT DIAGNOSTIC  — RUN THIS AND READ IT BEFORE TRUSTING PART 3
# ─────────────────────────────────────────────────────────────────────────────
cat("\n=== PART 1: COMMON SUPPORT CHECK ===\n")

ps_formula <- treat_wdpa ~ treecover2000 + elevation + slope +
  log_dist_roads + log_population + precipitation + ecoregion

ps_mod <- glm(ps_formula, data = dat_nw, family = binomial())
dat_nw$ps <- predict(ps_mod, type = "response")

ps_range <- dat_nw |>
  group_by(treat_wdpa) |>
  summarise(min = min(ps), q05 = quantile(ps, .05),
            median = median(ps), q95 = quantile(ps, .95), max = max(ps))
print(ps_range)

# Region of common support
overlap_lo <- max(min(dat_nw$ps[dat_nw$treat_wdpa == 1]),
                  min(dat_nw$ps[dat_nw$treat_wdpa == 0]))
overlap_hi <- min(max(dat_nw$ps[dat_nw$treat_wdpa == 1]),
                  max(dat_nw$ps[dat_nw$treat_wdpa == 0]))

in_support <- dat_nw$ps >= overlap_lo & dat_nw$ps <= overlap_hi
cat(sprintf("\nCommon support: [%.4f, %.4f]\n", overlap_lo, overlap_hi))
cat(sprintf("WDPA in support: %d / %d (%.1f%%)\n",
            sum(in_support & dat_nw$treat_wdpa == 1),
            sum(dat_nw$treat_wdpa == 1),
            100 * mean(in_support[dat_nw$treat_wdpa == 1])))
cat(sprintf("NCI  in support: %d / %d (%.1f%%)\n",
            sum(in_support & dat_nw$treat_wdpa == 0),
            sum(dat_nw$treat_wdpa == 0),
            100 * mean(in_support[dat_nw$treat_wdpa == 0])))

# DECISION RULE — be strict here.
pct_wdpa_supported <- 100 * mean(in_support[dat_nw$treat_wdpa == 1])
if (pct_wdpa_supported < 60) {
  cat("\n*** WARNING: <60% of WDPA points have NCI counterparts.\n")
  cat("*** The matched estimate below describes only a minority of WDPA and\n")
  cat("*** should be reported as 'not reliably estimable', NOT as a headline.\n")
} else {
  cat("\nCommon support adequate — matched estimate is interpretable,\n")
  cat("but note it applies to the supported subregion only.\n")
}

# Elevation overlap is the specific worry flagged in review — check directly
elev_check <- dat_nw |>
  group_by(treat_wdpa) |>
  summarise(elev_min = min(elevation), elev_q25 = quantile(elevation, .25),
            elev_med = median(elevation), elev_q75 = quantile(elevation, .75),
            elev_max = max(elevation), .groups = "drop")
cat("\nElevation distributions (the main non-overlap risk):\n")
print(elev_check)

# Ecoregion overlap — same structural problem that hit ecoregion 590 in C1
eco_cross <- dat_nw |> count(ecoregion, treat_wdpa) |>
  pivot_wider(names_from = treat_wdpa, values_from = n,
              names_prefix = "grp_", values_fill = 0)
cat("\nEcoregion cross-tab (grp_0 = NCI, grp_1 = WDPA).\n")
cat("Rows with a zero are structurally unmatchable:\n")
print(eco_cross)

png(file.path(OUTPUT_C3, "c3_fig1_ps_overlap.png"), 1800, 1100, res = 180)
print(
  ggplot(dat_nw, aes(x = ps, fill = factor(treat_wdpa))) +
    geom_density(alpha = .55, colour = NA) +
    geom_vline(xintercept = c(overlap_lo, overlap_hi),
               linetype = "dashed", colour = "grey30") +
    scale_fill_manual(values = c("0" = COL_NCI, "1" = COL_WDPA),
                      labels = c("0" = "NCI", "1" = "WDPA"),
                      name = NULL) +
    labs(title = "Propensity score overlap — WDPA vs NCI",
         subtitle = "Dashed lines bound the region of common support",
         x = "Propensity score (probability of being WDPA)", y = "Density") +
    theme_minimal(base_size = 11)
)
dev.off()

# ─────────────────────────────────────────────────────────────────────────────
# 2. MATCHING (restricted to common support)
# ─────────────────────────────────────────────────────────────────────────────
cat("\n=== PART 2: MATCHING ===\n")

dat_sup <- dat_nw[in_support, ]

m_nw <- matchit(ps_formula, data = dat_sup,
                method = "full", distance = "glm",
                link = "logit", estimand = "ATT")

print(summary(m_nw, un = FALSE))
md_nw <- match.data(m_nw)

bal_nw <- bal.tab(m_nw, un = TRUE, m.threshold = 0.1, binary = "std")
print(bal_nw)

bal_df <- bal_nw$Balance |>
  rownames_to_column("covariate") |>
  select(covariate, smd_before = Diff.Un, smd_after = Diff.Adj) |>
  mutate(across(starts_with("smd"), ~ round(abs(.x), 3)),
         balanced = smd_after < 0.1)
write_csv(bal_df, file.path(OUTPUT_C3, "c3_balance.csv"))

cat(sprintf("\nBalanced: %d / %d covariates\n",
            sum(bal_df$balanced, na.rm = TRUE), nrow(bal_df)))

png(file.path(OUTPUT_C3, "c3_fig2_balance.png"), 1800, 1200, res = 180)
print(love.plot(m_nw, thresholds = c(m = .1), abs = TRUE,
                var.order = "unadjusted",
                colors = c(COL_NCI, COL_WDPA),
                title = "Covariate Balance — WDPA vs NCI (Full Matching, ATT)"))
dev.off()

# ─────────────────────────────────────────────────────────────────────────────
# 3. ATT FOR EACH OUTCOME
# ─────────────────────────────────────────────────────────────────────────────
cat("\n=== PART 3: MATCHED ATT (WDPA relative to NCI) ===\n")

outcomes <- tribble(
  ~var,                  ~label,
  "loss_any",            "Historical loss (2001-2025)",
  "loss_recent",         "Recent loss (2020-2025)",
  "gain_any_2020",       "Any gain (2000-2020)",
  "recovery_2020",       "Recovery after disturbance",
  "stable_forest_2020",  "Stable forest (2000-2020)",
  "fire_any_hist",       "Fire presence (2001-2025)",
  "fire_any_recent",     "Fire presence (2020-2025)"
)

fit_att <- function(v, lab) {
  if (!v %in% names(md_nw)) return(NULL)
  n_ev <- sum(md_nw[[v]], na.rm = TRUE)
  # Guard: too few events => model is meaningless
  if (n_ev < 10) {
    return(tibble(outcome = v, label = lab, rate_wdpa = NA, rate_nci = NA,
                  odds_ratio = NA, or_ci_low = NA, or_ci_high = NA,
                  p_value = NA, note = sprintf("Only %d events - not estimable", n_ev)))
  }
  f <- as.formula(paste(v, "~ treat_wdpa"))
  mod <- glm(f, data = md_nw, family = binomial(), weights = md_nw$weights)
  # HC1 not HC3 - HC3 blew up on thin cells in the spillover script
  ct <- coeftest(mod, vcov. = vcovHC(mod, type = "HC1"))
  b <- ct["treat_wdpa", "Estimate"]; se <- ct["treat_wdpa", "Std. Error"]
  tibble(
    outcome = v, label = lab,
    rate_wdpa = round(weighted.mean(md_nw[[v]][md_nw$treat_wdpa == 1],
                                    md_nw$weights[md_nw$treat_wdpa == 1]), 4),
    rate_nci  = round(weighted.mean(md_nw[[v]][md_nw$treat_wdpa == 0],
                                    md_nw$weights[md_nw$treat_wdpa == 0]), 4),
    odds_ratio = round(exp(b), 3),
    or_ci_low  = round(exp(b - 1.96 * se), 3),
    or_ci_high = round(exp(b + 1.96 * se), 3),
    p_value    = round(ct["treat_wdpa", "Pr(>|z|)"], 4),
    note = ifelse(n_ev < 30, sprintf("Sparse (%d events) - wide CI", n_ev), "")
  )
}

att_nw <- map2_dfr(outcomes$var, outcomes$label, fit_att)
print(att_nw, width = Inf)
write_csv(att_nw, file.path(OUTPUT_C3, "c3_nci_vs_wdpa_att.csv"))

cat("\nINTERPRETATION: odds_ratio is WDPA relative to NCI.\n")
cat("  OR < 1  = outcome LESS likely in WDPA than on comparable NCI land\n")
cat("  OR > 1  = outcome MORE likely in WDPA\n")
cat("  CI spanning 1 = the two networks are statistically indistinguishable,\n")
cat("                  which given the elevation gap is the likeliest result.\n")

png(file.path(OUTPUT_C3, "c3_fig3_att_forest.png"), 1800, 1200, res = 180)
plot_df <- att_nw |> filter(!is.na(odds_ratio))
print(
  ggplot(plot_df, aes(x = odds_ratio, y = fct_rev(factor(label)))) +
    geom_vline(xintercept = 1, linetype = "dashed", colour = "grey40") +
    geom_errorbarh(aes(xmin = or_ci_low, xmax = or_ci_high),
                   height = .18, colour = COL_WDPA) +
    geom_point(size = 3, colour = COL_WDPA) +
    scale_x_log10() +
    labs(title = "Matched effect — WDPA relative to NCI",
         subtitle = "Restricted to region of common covariate support. OR < 1 favours WDPA.",
         x = "Odds ratio vs NCI (log scale)", y = NULL) +
    theme_minimal(base_size = 11)
)
dev.off()

cat(sprintf("\nOutputs written to %s\n", OUTPUT_C3))
cat("\nBefore quoting any number from Part 3, re-read the Part 1 support\n")
cat("check. If <60%% of WDPA points were supported, report the result as\n")
cat("applying to the supported subregion only, not to WDPA as a whole.\n")
