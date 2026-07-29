# ============================================================================
# C3c — FINAL NCI vs WDPA MATCHED ATT
# ============================================================================
# Run after C3 v2 (needs dat_sup). Uses the treecover caliper of 0.15 SD
# identified by the C3b sweep: 8/9 covariates balanced, worst SMD 0.214,
# control ESS 208.
# ============================================================================

library(tidyverse); library(MatchIt); library(cobalt)
library(sandwich); library(lmtest)

set.seed(42)
OUTPUT_C3 <- "Output/Threat_Analysis_v2/C3_NCI_vs_WDPA"
stopifnot(exists("dat_sup"))

ps_formula <- treat_wdpa ~ treecover2000 + elevation + slope +
  log_dist_roads + log_population + precipitation + ecoregion

m_fin <- matchit(ps_formula, data = dat_sup, method = "full",
                 distance = "glm", link = "logit", estimand = "ATT",
                 exact = ~ ecoregion,
                 caliper = c(0.2, treecover2000 = 0.15),
                 std.caliper = c(TRUE, TRUE))

md <- match.data(m_fin)

bal <- bal.tab(m_fin, un = TRUE, m.threshold = 0.1, binary = "std")
print(bal)

bal_df <- bal$Balance |>
  rownames_to_column("covariate") |>
  select(covariate, smd_before = Diff.Un, smd_after = Diff.Adj) |>
  mutate(across(starts_with("smd"), ~ round(abs(.x), 3)),
         balanced = smd_after < 0.1)
write_csv(bal_df, file.path(OUTPUT_C3, "c3_final_balance.csv"))

nn <- summary(m_fin)$nn
cat(sprintf("\nWDPA matched: %.0f | WDPA dropped: %.0f | control ESS: %.0f\n",
            nn["Matched", "Treated"], nn["Unmatched", "Treated"],
            nn["Matched (ESS)", "Control"]))

# ─── ATT ────────────────────────────────────────────────────────────────────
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
  if (!v %in% names(md)) return(NULL)
  n_ev <- sum(md[[v]], na.rm = TRUE)
  if (n_ev < 10)
    return(tibble(outcome = v, label = lab, odds_ratio = NA_real_,
                  or_ci_low = NA_real_, or_ci_high = NA_real_,
                  p_value = NA_real_, n_events = n_ev))

  mod <- glm(as.formula(paste(v, "~ treat_wdpa")), data = md,
             family = quasibinomial(), weights = md$weights)
  ct <- coeftest(mod, vcov. = vcovCL(mod, cluster = md$subclass, type = "HC1"))
  b <- ct["treat_wdpa", "Estimate"]; se <- ct["treat_wdpa", "Std. Error"]

  tibble(
    outcome = v, label = lab,
    rate_wdpa = round(100 * weighted.mean(md[[v]][md$treat_wdpa == 1],
                                          md$weights[md$treat_wdpa == 1]), 2),
    rate_nci  = round(100 * weighted.mean(md[[v]][md$treat_wdpa == 0],
                                          md$weights[md$treat_wdpa == 0]), 2),
    odds_ratio = round(exp(b), 3),
    or_ci_low  = round(exp(b - 1.96 * se), 3),
    or_ci_high = round(exp(b + 1.96 * se), 3),
    p_value    = round(ct["treat_wdpa", 4], 4),
    n_events   = n_ev
  )
}

att <- map2_dfr(outcomes$var, outcomes$label, fit_att)
print(att, width = Inf)
write_csv(att, file.path(OUTPUT_C3, "c3_final_att.csv"))

png(file.path(OUTPUT_C3, "c3_final_forest.png"), 1800, 1200, res = 180)
print(
  ggplot(att |> filter(!is.na(odds_ratio)),
         aes(x = odds_ratio, y = fct_rev(factor(label)))) +
    geom_vline(xintercept = 1, linetype = "dashed", colour = "grey40") +
    geom_errorbarh(aes(xmin = or_ci_low, xmax = or_ci_high),
                   height = .18, colour = "#4a7dc4") +
    geom_point(size = 3, colour = "#4a7dc4") +
    scale_x_log10() +
    labs(title = "WDPA state-managed parks relative to NCI",
         subtitle = "Matched on seven covariates. OR < 1 = outcome less likely in WDPA.",
         x = "Odds ratio vs NCI (log scale)", y = NULL) +
    theme_minimal(base_size = 11)
)
dev.off()

cat("\nSend c3_final_att.csv and the balance table to write up Section 4.10.\n")
