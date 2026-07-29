# ============================================================================
# C3b — ONE FOCUSED ATTEMPT TO FIX THE treecover2000 IMBALANCE
# ============================================================================
# Run AFTER script_C3_nci_vs_wdpa_v2.R (needs dat_sup from it).
#
# v2 got to 6/9 balanced with worst SMD 0.350 on treecover2000 — close, but
# failing. Everything else is fine: ecoregions exactly 0, slope/roads/pop all
# balanced, elevation down to 0.155.
#
# The single binding constraint is baseline canopy. So rather than accept
# "not estimable" on the first failure, this applies a variable-specific
# caliper on treecover2000 — forcing matched pairs to sit within a fraction
# of a standard deviation of each other on that one covariate.
#
# THE TRADE-OFF IS REAL: tighter calipers discard treated units that have no
# acceptable partner. If ESS collapses below ~100, or a large share of WDPA
# goes unmatched, you have bought balance with representativeness and the
# result describes an ever-smaller sliver of WDPA. The loop below reports
# both so you can see the frontier rather than guessing.
# ============================================================================

library(tidyverse); library(MatchIt); library(cobalt)
library(sandwich); library(lmtest)

set.seed(42)
OUTPUT_C3 <- "Output/Threat_Analysis_v2/C3_NCI_vs_WDPA"

stopifnot(exists("dat_sup"))   # from C3 v2

ps_formula <- treat_wdpa ~ treecover2000 + elevation + slope +
  log_dist_roads + log_population + precipitation + ecoregion

# ─── Sweep the treecover caliper from loose to tight ────────────────────────
grid <- c(1.00, 0.50, 0.35, 0.25, 0.20, 0.15)

sweep <- map_dfr(grid, function(tc_cal) {
  m <- tryCatch(
    matchit(ps_formula, data = dat_sup, method = "full",
            distance = "glm", link = "logit", estimand = "ATT",
            exact = ~ ecoregion,
            caliper = c(0.2, treecover2000 = tc_cal),
            std.caliper = c(TRUE, TRUE)),
    error = function(e) NULL)
  if (is.null(m)) return(tibble(tc_caliper = tc_cal, status = "matchit error"))

  b <- bal.tab(m, m.threshold = 0.1, binary = "std")$Balance |>
    rownames_to_column("cov") |> filter(cov != "distance") |>
    mutate(smd = abs(Diff.Adj))

  nn <- summary(m)$nn
  tibble(
    tc_caliper   = tc_cal,
    n_balanced   = sum(b$smd < 0.1, na.rm = TRUE),
    n_cov        = nrow(b),
    worst_smd    = round(max(b$smd, na.rm = TRUE), 3),
    smd_treecov  = round(b$smd[b$cov == "treecover2000"], 3),
    ess_control  = round(nn["Matched (ESS)", "Control"], 0),
    wdpa_matched = round(nn["Matched", "Treated"], 0),
    wdpa_dropped = round(nn["Unmatched", "Treated"], 0),
    status       = "ok"
  )
})

cat("\n=== CALIPER SWEEP ON treecover2000 ===\n")
cat("Looking for: n_balanced/n_cov >= 0.7, worst_smd < 0.25, ess_control >= 100,\n")
cat("AND wdpa_dropped small enough that the result still describes WDPA.\n\n")
print(sweep, width = Inf)
write_csv(sweep, file.path(OUTPUT_C3, "c3b_caliper_sweep.csv"))

viable <- sweep |>
  filter(status == "ok",
         n_balanced / n_cov >= 0.7,
         worst_smd < 0.25,
         ess_control >= 100)

if (nrow(viable) == 0) {
  cat("\n**********************************************************************\n")
  cat("*  NO CALIPER ACHIEVES BALANCE WITHOUT DESTROYING THE SAMPLE.        *\n")
  cat("**********************************************************************\n")
  cat("This is the definitive answer: the NCI-WDPA contrast is NOT estimable\n")
  cat("in this AOI. It is a structural property of where the two networks sit\n")
  cat("on the landscape, not a tuning failure. Report it as such - and note\n")
  cat("that having tested a range of calipers is what makes that claim\n")
  cat("defensible rather than merely asserted.\n")
} else {
  best <- viable |> arrange(desc(ess_control)) |> slice(1)
  cat(sprintf("\nViable caliper found: treecover2000 = %.2f SD\n", best$tc_caliper))
  cat(sprintf("  %d/%d balanced | worst SMD %.3f | ESS %d | WDPA dropped %d\n",
              best$n_balanced, best$n_cov, best$worst_smd,
              best$ess_control, best$wdpa_dropped))
  cat("\nCAUTION: re-read wdpa_dropped. If a large share of WDPA was discarded,\n")
  cat("the estimate applies to the retained subregion only and must be\n")
  cat("described that way - 'WDPA points comparable to NCI', never 'WDPA'.\n")
  cat("\nRe-run C3 v2's Part 3 with this caliper to get the ATT.\n")
}
