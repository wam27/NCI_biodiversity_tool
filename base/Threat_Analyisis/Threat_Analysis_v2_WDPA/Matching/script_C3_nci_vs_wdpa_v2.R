# ============================================================================
# SCRIPT C3 v2 — NCI vs WDPA DIRECT MATCHED COMPARISON
# ============================================================================
# SUPERSEDES script_C3_nci_vs_wdpa.R. Do not use v1 output — v1 had three
# defects that together made its Part 3 numbers unusable:
#
#   (1) It used all 3,000 WDPA points, including the 88 international /
#       community-managed points the report explicitly excludes. The report's
#       WDPA zone is 2,912 strict (Cat Ib/II/IV) points.
#   (2) It gated on common-support % (86%, passed) but never gated on
#       BALANCE AFTER MATCHING, which failed badly: 2/10 covariates balanced,
#       and treecover2000 went from SMD -0.24 before to +0.57 after. Matching
#       made the key covariate worse. A gate on the wrong quantity.
#   (3) Standard errors used HC1 without clustering on subclass. C1 clusters
#       on subclass; full matching creates within-subclass correlation, so
#       unclustered SEs are too small.
#
# v2 fixes all three, and adds a caliper + exact ecoregion matching to give
# balance a real chance. If balance STILL fails, the script says so and
# refuses to present the ATT as a usable result — which is the correct
# scientific outcome, not a failure of the script.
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
# 0. DATA (self-sufficient — does not require C1 to have run this session)
# ─────────────────────────────────────────────────────────────────────────────
DAT_PATH <- "Output/Threat_Analysis_v2/Sampling/dat_v2_complete.csv"

if (!exists("dat")) {
  cat("`dat` not in environment - reading from", DAT_PATH, "\n")
  dat <- read_csv(DAT_PATH, show_col_types = FALSE)
}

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
  for (v in c("loss_any", "loss_recent", "gain_any_2020",
              "recovery_2020", "stable_forest_2020")) {
    if (v %in% names(d)) d[[v]] <- as.integer(d[[v]])
  }
  d
}
dat <- ensure_cols(dat)

# ─── FIX (1): restrict WDPA to the STRICT subset used everywhere else ───────
# The report's WDPA zone = 2,912 points (Cat Ib/II/IV national designations).
# The raw zone_broad == "WDPA" gives 3,000, which wrongly folds in the 88
# international-duplicate / community-managed (Cat VI) points, including
# Siete Iglesias. Those are community-governed — including them in a "state
# management" group defeats the entire purpose of the comparison.
#
# script_wdpa_filter_patch.R computes `in_strict` per point and builds
# `exclude_ids`. Supply those ids here by whichever route you saved them.

STRICT_IDS_PATH <- "Output/Threat_Analysis_v2/Sampling/wdpa_strict_pt_ids.csv"

if ("in_strict" %in% names(dat)) {
  cat("Using in_strict column already present in `dat`.\n")
  dat <- dat |> mutate(wdpa_ok = zone_broad != "WDPA" | in_strict)
} else if (file.exists(STRICT_IDS_PATH)) {
  keep <- read_csv(STRICT_IDS_PATH, show_col_types = FALSE)$pt_id
  dat <- dat |> mutate(wdpa_ok = zone_broad != "WDPA" | pt_id %in% keep)
  cat(sprintf("Applied strict filter from %s\n", STRICT_IDS_PATH))
} else if (exists("exclude_ids")) {
  dat <- dat |> mutate(wdpa_ok = !(pt_id %in% exclude_ids))
  cat("Applied strict filter from in-session `exclude_ids`.\n")
} else {
  stop(
    "Cannot identify strict WDPA points.\n",
    "Run script_wdpa_filter_patch.R first (it creates `exclude_ids`), or save\n",
    "the strict pt_ids to ", STRICT_IDS_PATH, ".\n",
    "Do NOT proceed without this - using all 3,000 WDPA points mixes\n",
    "community-managed Cat VI areas into the state-management group."
  )
}

dat <- dat |> filter(wdpa_ok)

n_wdpa <- sum(dat$zone_broad == "WDPA")
cat(sprintf("WDPA points after strict filter: %d (report expects 2,912)\n", n_wdpa))
if (abs(n_wdpa - 2912) > 5)
  warning("WDPA count differs from the report's 2,912 - check the filter.")

# ─────────────────────────────────────────────────────────────────────────────
dat_nw <- dat |>
  filter(zone_broad %in% c("NCI", "WDPA")) |>
  filter(!is.na(elevation), !is.na(slope), !is.na(log_dist_roads),
         !is.na(log_population), !is.na(precipitation), !is.na(ecoregion)) |>
  mutate(treat_wdpa = as.integer(zone_broad == "WDPA"),
         ecoregion  = droplevels(ecoregion))

eco_both <- dat_nw |>
  count(ecoregion, treat_wdpa) |>
  pivot_wider(names_from = treat_wdpa, values_from = n,
              names_prefix = "g", values_fill = 0) |>
  filter(g0 > 0, g1 > 0) |> pull(ecoregion)

n_dropped <- sum(!dat_nw$ecoregion %in% eco_both)
if (n_dropped > 0) {
  cat(sprintf("Dropping %d point(s) in single-zone ecoregions.\n", n_dropped))
  dat_nw <- dat_nw |> filter(ecoregion %in% eco_both) |>
    mutate(ecoregion = droplevels(ecoregion))
}

cat(sprintf("\nWDPA (treated): %d | NCI (control): %d\n",
            sum(dat_nw$treat_wdpa == 1), sum(dat_nw$treat_wdpa == 0)))

# ─────────────────────────────────────────────────────────────────────────────
# 1. COMMON SUPPORT
# ─────────────────────────────────────────────────────────────────────────────
cat("\n=== PART 1: COMMON SUPPORT ===\n")

ps_formula <- treat_wdpa ~ treecover2000 + elevation + slope +
  log_dist_roads + log_population + precipitation + ecoregion

ps_mod <- glm(ps_formula, data = dat_nw, family = binomial())
dat_nw$ps <- predict(ps_mod, type = "response")

overlap_lo <- max(tapply(dat_nw$ps, dat_nw$treat_wdpa, min))
overlap_hi <- min(tapply(dat_nw$ps, dat_nw$treat_wdpa, max))
in_support <- dat_nw$ps >= overlap_lo & dat_nw$ps <= overlap_hi

cat(sprintf("Common support: [%.4f, %.4f]\n", overlap_lo, overlap_hi))
cat(sprintf("WDPA in support: %.1f%% | NCI in support: %.1f%%\n",
            100 * mean(in_support[dat_nw$treat_wdpa == 1]),
            100 * mean(in_support[dat_nw$treat_wdpa == 0])))

dat_sup <- dat_nw[in_support, ]

# ─────────────────────────────────────────────────────────────────────────────
# 2. MATCHING — caliper + exact ecoregion to give balance a real chance
# ─────────────────────────────────────────────────────────────────────────────
cat("\n=== PART 2: MATCHING (caliper + exact ecoregion) ===\n")

# FIX (2a): v1 used unconstrained full matching, which matched points with
# similar propensity scores but wildly different tree cover. A caliper on the
# PS logit forces matches to be genuinely close; exact-matching ecoregion
# stops cross-ecoregion pairing.
m_nw <- matchit(
  ps_formula, data = dat_sup,
  method   = "full",
  distance = "glm", link = "logit",
  estimand = "ATT",
  exact    = ~ ecoregion,
  caliper  = 0.2, std.caliper = TRUE
)

print(summary(m_nw, un = FALSE))
md_nw <- match.data(m_nw)

bal_nw  <- bal.tab(m_nw, un = TRUE, m.threshold = 0.1, binary = "std")
print(bal_nw)

bal_df <- bal_nw$Balance |>
  rownames_to_column("covariate") |>
  select(covariate, smd_before = Diff.Un, smd_after = Diff.Adj) |>
  mutate(across(starts_with("smd"), ~ round(abs(.x), 3)),
         balanced = smd_after < 0.1)
write_csv(bal_df, file.path(OUTPUT_C3, "c3v2_balance.csv"))

# ─── FIX (2b): THE REAL GATE — balance, not common-support % ────────────────
cov_rows  <- bal_df |> filter(covariate != "distance")
n_bal     <- sum(cov_rows$balanced, na.rm = TRUE)
n_tot     <- nrow(cov_rows)
worst_smd <- max(cov_rows$smd_after, na.rm = TRUE)
ess_ctrl  <- summary(m_nw)$nn["Matched (ESS)", "Control"]

cat(sprintf("\nBalance: %d/%d covariates <0.1 | worst SMD %.3f | control ESS %.0f\n",
            n_bal, n_tot, worst_smd, ess_ctrl))

BALANCE_OK <- (n_bal / n_tot >= 0.7) && (worst_smd < 0.25) && (ess_ctrl >= 100)

if (!BALANCE_OK) {
  cat("\n")
  cat("**********************************************************************\n")
  cat("*  MATCHING FAILED — DO NOT REPORT THE PART 3 ESTIMATES AS RESULTS.  *\n")
  cat("**********************************************************************\n")
  cat("Criteria: >=70% covariates balanced, worst SMD <0.25, control ESS >=100.\n\n")
  if (n_bal / n_tot < 0.7)
    cat(sprintf("  FAIL: only %.0f%% of covariates balanced.\n", 100*n_bal/n_tot))
  if (worst_smd >= 0.25)
    cat(sprintf("  FAIL: worst SMD %.3f - matched groups still differ materially.\n", worst_smd))
  if (ess_ctrl < 100)
    cat(sprintf("  FAIL: control ESS %.0f - too little independent information.\n", ess_ctrl))
  cat("\nThe correct conclusion is that NCI and WDPA are NOT comparable enough\n")
  cat("in this AOI to support a direct matched contrast. That is a real and\n")
  cat("reportable finding: it means the question 'does state or community\n")
  cat("protection perform better here' cannot be answered with these data,\n")
  cat("and the report's existing caution is CORRECT rather than over-hedged.\n\n")
} else {
  cat("\nBalance acceptable - Part 3 estimates are interpretable for the\n")
  cat("supported, matched subregion only.\n\n")
}

png(file.path(OUTPUT_C3, "c3v2_fig1_balance.png"), 1800, 1200, res = 180)
print(love.plot(m_nw, thresholds = c(m = .1), abs = TRUE, stars = "std",
                var.order = "unadjusted", colors = c(COL_NCI, COL_WDPA),
                title = "Covariate Balance — WDPA vs NCI (caliper + exact ecoregion)"))
dev.off()

# ─────────────────────────────────────────────────────────────────────────────
# 3. ATT — subclass-clustered SEs
# ─────────────────────────────────────────────────────────────────────────────
cat("=== PART 3: MATCHED ATT (WDPA relative to NCI) ===\n")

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
  if (n_ev < 10)
    return(tibble(outcome = v, label = lab, odds_ratio = NA_real_,
                  or_ci_low = NA_real_, or_ci_high = NA_real_,
                  p_value = NA_real_,
                  note = sprintf("Only %d events - not estimable", n_ev)))

  mod <- glm(as.formula(paste(v, "~ treat_wdpa")), data = md_nw,
             family = quasibinomial(), weights = md_nw$weights)

  # FIX (3): cluster on subclass, matching C1's approach. Full matching
  # induces within-subclass correlation; HC1 alone understates SEs.
  ct <- coeftest(mod, vcov. = vcovCL(mod, cluster = md_nw$subclass, type = "HC1"))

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
    p_value    = round(ct["treat_wdpa", 4], 4),
    note = ifelse(n_ev < 30, sprintf("Sparse (%d events)", n_ev), "")
  )
}

att_nw <- map2_dfr(outcomes$var, outcomes$label, fit_att) |>
  mutate(USABLE = BALANCE_OK)

print(att_nw, width = Inf)
write_csv(att_nw, file.path(OUTPUT_C3, "c3v2_nci_vs_wdpa_att.csv"))

if (!BALANCE_OK) {
  cat("\n>>> REMINDER: BALANCE_OK = FALSE. The table above is diagnostic\n")
  cat(">>> output only. Do not put these odds ratios in the report.\n")
}

# ─── Interpretation guardrail for the two results v1 flagged as significant ──
cat("\nCONTEXT FOR TWO OUTCOMES THAT WILL LOOK DRAMATIC:\n\n")
cat("STABLE FOREST: any apparent WDPA advantage is largely mechanical if\n")
cat("  treecover2000 remains imbalanced - baseline canopy cover is close to a\n")
cat("  definitional input to 'stable forest'. Check the treecover2000 SMD in\n")
cat("  c3v2_balance.csv before interpreting this at all.\n\n")
cat("RECENT FIRE: WDPA's high fire counts come substantially from paramo and\n")
cat("  high-elevation grassland in Sangay and Llanganates, where fire is a\n")
cat("  natural or managed ecosystem process - not a protection failure. The\n")
cat("  report already makes this point in Section 4.2. A raw 'WDPA burns more'\n")
cat("  claim from this model would contradict the report's own caveat and\n")
cat("  should not be made without an ecosystem-stratified breakdown.\n")

cat(sprintf("\nOutputs written to %s\n", OUTPUT_C3))
