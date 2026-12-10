# =============================================================================
# 06_match.R  -  matched comparison land for every NCI cohort          (v0.3)
# v0.6: extra analysis groups from config GROUPS (D57); RUN_PROGRAMMES may be set in the console.
# v0.5: smd() and match_cohort() moved to R/estimation.R (no change in results).
# v0.4: pre_covariates() moved to R/estimation.R (no change in results).
# v0.3: comparison weights rescaled per cohort before pooling (bug fix, D48);
#       two-tier balance gate (D48); sixth run with extra calipers (sensitivity).
# v0.2: Mahalanobis matching within the propensity-score caliper (D47); the
#       propensity score alone left remoteness unbalanced. Fifth run without
#       the 1 km buffer (sensitivity).
# -----------------------------------------------------------------------------
# Step 4 of ANALYSIS_PLAN.md (D40, D46). One programme at a time (RUN_PROGRAMMES).
#
# Idea in one sentence: for every group of NCI units designated in the same year
# (a "cohort"), find comparison points that looked the same as the NCI points
# just BEFORE that year; whatever differs afterwards is the candidate effect.
#
# Runs (each matched separately):
#   A_unprotected  NCI units (most specific unit) vs unprotected land      main
#   A_national_pa  NCI units vs national protected areas   (P3, P4, P6, P8, P9)
#   U_unprotected  umbrella-only land vs unprotected land  (where it exists; D15)
#   A_unprotected_nobuffer  as A_unprotected, comparison points within 1 km of
#                  NCI land allowed (sensitivity, D47)
#   C_selection    units designated from MATCH$pipeline_from on vs unprotected
#                  land, matched on FIXED characteristics only (no history),
#                  because their history is what the selection test examines (D36)
#
# For runs A and U, per cohort Y (designation year <= MATCH$last_outcome_year):
#   - at risk: only points that were NATURAL in year Y-1 (land already farmed
#     cannot be "converted"), NCI and comparison alike;
#   - exact matching on ecosystem type in Y-1 (D31) and country (D31, D34);
#   - propensity score (logit) on: elevation, slope, travel time, road distance,
#     population 2000, tree cover 2000, years under human use 1985..Y-1,
#     conversion in the MATCH$recent_years before Y, fire years 2001..Y-1 and,
#     where there are Peruvian points, a mining claim filed before Y;
#   - for each NCI point, the MATCH$ratio comparison points closest on ALL the
#     variables at once (Mahalanobis distance), chosen only among points whose
#     propensity score is within MATCH$caliper_sd SD (logit scale); with replacement;
#   - comparison points within the 1 km exclusion buffer are not used (D41).
# Points carry their area weight (w = spacing^2, D42) as sampling weights.
#
# Checks: balance before/after (standardised differences, area-weighted) per
# cohort and pooled; every |difference| after matching must be within
# MATCH$balance_gate, otherwise the run is flagged "not estimable" (gate), never
# forced. Coverage: share of NCI land (area) that found matches, per cohort and unit.
#
# Outputs in <PROJ_DIR>/04_diagnostics/matching/P##/ and 05_results/matched/P##/
#   matched/P##/<run>.rds          stacked matched data (pt_id, cohort, treat, weights, w, covariates)
#   balance_<run>.csv              per cohort and pooled, before and after
#   coverage_<run>.csv             NCI area matched per cohort and per unit
#   balance_<run>.png              balance plot (pooled)
#   summary.csv                    one line per run: gate, coverage, points
# =============================================================================

SCRIPT_DIR <- "Z:/NCI_2026/Scripts/Git/NCI_biodiversity_tool/base/programas_counterfactual"
source(file.path(SCRIPT_DIR, "00_config.R"))
source(file.path(SCRIPT_DIR, "R", "estimation.R"))

if (!exists("RUN_PROGRAMMES")) RUN_PROGRAMMES <- c(4)   # or set RUN_PROGRAMMES <- c(...) in the console first

for (pk in c("MatchIt", "cobalt"))
  if (!requireNamespace(pk, quietly = TRUE))
    stop("Install first: install.packages(c(\"MatchIt\", \"cobalt\"))", call. = FALSE)

start_run("06_match.R")
require_decided("MATCH", "OUTCOME", "SAMPLE")
log_msg("MatchIt ", as.character(utils::packageVersion("MatchIt")),
        " | cobalt ", as.character(utils::packageVersion("cobalt")))
Y0 <- min(OUTCOME$lc_years)                       # 1985

# pre_covariates() now lives in R/estimation.R (shared with 08_placebo_areas.R; v0.4).
STATIC  <- c("elev_m", "slope_deg", "log_travel", "log_road", "log_pop")
HISTORY <- c("treecover2000", "hist_human_years", "recent_conv", "fire_pre", "claim_pre")

# smd() and match_cohort() now live in R/estimation.R (shared with 09_spillover.R; v0.5).

# ---- One run ---------------------------------------------------------------------------------
run_match <- function(d, P, run, treated, pool, cohorts, at_risk, vars, OUTD, OUTR, extra_cal = NULL) {
  log_msg(sprintf("    %s: %d cohort(s)", run, length(cohorts)))
  res <- list(); used_vars <- character(0)
  for (Y in cohorts) {
    r <- tryCatch(match_cohort(treated[treated$unit_year == Y, ], pool, Y, vars,
                               c("eco_pre", "country")[c(at_risk, TRUE)], at_risk, extra_cal),
                  error = function(e) { log_msg(sprintf("      cohort %d FAILED: %s", Y, conditionMessage(e))); NULL })
    if (is.null(r)) { log_msg(sprintf("      cohort %d: nothing to match", Y)); next }
    res[[as.character(Y)]] <- r$x; used_vars <- union(used_vars, r$vars)
  }
  if (!length(res)) return(NULL)
  cols <- unique(c("pt_id", "cohort", "treat", "mw", "w", "pscore", "unit_id", "unit_name", "unit_year",
                   "group", "zone_class", "country", "eco_pre", "state_pre", used_vars))
  X <- do.call(rbind, lapply(res, function(x) { for (v in setdiff(cols, names(x))) x[[v]] <- NA; x[, cols] }))

  # Put every cohort on the same footing before pooling (v0.3 fix). MatchIt scales
  # comparison weights within each call (cohort), so pooled as returned, some
  # cohorts' comparison land would count for a fraction of their NCI land. Here,
  # in each cohort, comparison weights are rescaled so that their area-weighted
  # total equals that of the matched NCI land (matching weights mw), and, for the
  # "before" figures, so that the whole comparison pool equals the cohort's NCI land (wb).
  X <- rescale_cohorts(X)                                  # R/estimation.R

  # Balance per cohort and pooled, before (area weights) and after (area x matching weights).
  bal <- do.call(rbind, lapply(c(split(X, X$cohort), list(pooled = X)), function(x) {
    data.frame(cohort = if (length(unique(x$cohort)) == 1) as.character(x$cohort[1]) else "pooled",
               variable = used_vars,
               nci_points = sum(x$treat == 1), nci_matched = sum(x$treat == 1 & x$mw > 0),
               smd_before = vapply(used_vars, function(v) smd(x[[v]], x$treat, x$wb), numeric(1)),
               smd_after  = vapply(used_vars, function(v) smd(x[[v]], x$treat, x$w * x$mw), numeric(1)),
               stringsAsFactors = FALSE)
  }))
  bal$smd_before <- round(bal$smd_before, 3); bal$smd_after <- round(bal$smd_after, 3)
  bal$passes <- !is.na(bal$smd_after) & abs(bal$smd_after) <= MATCH$balance_gate
  bal$tier <- ifelse(is.na(bal$smd_after), "not computable",
              ifelse(abs(bal$smd_after) <= MATCH$balance_gate, "good",
              ifelse(abs(bal$smd_after) <= MATCH$balance_gate_dr, "acceptable with adjustment", "fails")))
  bal$small_cohort <- bal$nci_points < MATCH$min_cohort_points
  write_output(cbind(prog = P, run = run, bal), file.path(OUTD, paste0("balance_", run, ".csv")))

  # Coverage: NCI area matched, by cohort and by unit.
  tr <- X[X$treat == 1, ]
  cov_c <- do.call(rbind, lapply(split(tr, tr$cohort), function(x) data.frame(
    level = "cohort", key = as.character(x$cohort[1]), name = "", nci_area_km2 = round(sum(x$w), 2),
    matched_area_km2 = round(sum(x$w[x$mw > 0]), 2), stringsAsFactors = FALSE)))
  cov_u <- do.call(rbind, lapply(split(tr, tr$unit_id), function(x) data.frame(
    level = "unit", key = as.character(x$unit_id[1]), name = as.character(x$unit_name[1]),
    nci_area_km2 = round(sum(x$w), 2), matched_area_km2 = round(sum(x$w[x$mw > 0]), 2), stringsAsFactors = FALSE)))
  cov <- rbind(cov_c, cov_u)
  cov$matched_pct <- round(100 * cov$matched_area_km2 / cov$nci_area_km2, 1)
  write_output(cbind(prog = P, run = run, cov), file.path(OUTD, paste0("coverage_", run, ".csv")))

  # Plot (pooled).
  pb <- bal[bal$cohort == "pooled", ]
  pl <- rbind(data.frame(variable = pb$variable, when = "before matching", smd = pb$smd_before),
              data.frame(variable = pb$variable, when = "after matching",  smd = pb$smd_after))
  g <- ggplot(pl, aes(x = smd, y = variable, shape = when, colour = when)) +
    annotate("rect", xmin = -MATCH$balance_gate_dr, xmax = MATCH$balance_gate_dr, ymin = -Inf, ymax = Inf,
             fill = "grey95") +
    annotate("rect", xmin = -MATCH$balance_gate, xmax = MATCH$balance_gate, ymin = -Inf, ymax = Inf,
             fill = "grey85") +
    geom_vline(xintercept = 0, colour = "grey40") + geom_point(size = 2.5) +
    scale_colour_manual(values = c("before matching" = "#c8a24a", "after matching" = "#1f6b45"), name = NULL) +
    scale_shape_manual(values = c("before matching" = 1, "after matching" = 16), name = NULL) +
    labs(x = "Standardised difference (NCI minus comparison; area-weighted)", y = NULL,
         title = sprintf("%s  %s: balance before and after matching", P, run),
         subtitle = sprintf("Dark band +/-%.2f = good; light band +/-%.2f = acceptable with regression adjustment. %d cohort(s).",
                            MATCH$balance_gate, MATCH$balance_gate_dr, length(res))) +
    theme_minimal(base_size = 9) + theme(legend.position = "bottom")
  pf <- file.path(OUTD, paste0("balance_", run, ".png"))
  ggsave(pf, g, width = 7, height = 4.5, dpi = 150, bg = "white"); register_file(pf)

  rf <- file.path(OUTR, paste0(run, ".rds")); saveRDS(X, rf); register_file(rf, nrow(X))

  pooled_ok <- all(pb$passes)
  pooled_dr <- all(!is.na(pb$smd_after) & abs(pb$smd_after) <= MATCH$balance_gate_dr)
  gate <- if (pooled_ok) "passes" else if (pooled_dr) "passes with regression adjustment (doubly robust)" else "NOT ESTIMABLE (balance)"
  fail_coh <- unique(bal$cohort[bal$cohort != "pooled" & !bal$passes & !bal$small_cohort])
  matched_pct <- round(100 * sum(tr$w[tr$mw > 0]) / sum(tr$w), 1)
  log_msg(sprintf("      pooled balance: %s (max |SMD| after %.3f); NCI area matched %.1f%%; cohorts outside +/-%.2f: %s",
                  gate, max(abs(pb$smd_after), na.rm = TRUE), matched_pct, MATCH$balance_gate,
                  if (length(fail_coh)) paste(fail_coh, collapse = ", ") else "none"))
  data.frame(prog = P, run = run, cohorts = length(res), nci_points = nrow(tr),
             nci_points_matched = sum(tr$mw > 0), comparison_points_used = sum(X$treat == 0 & X$mw > 0),
             nci_area_matched_pct = matched_pct,
             max_abs_smd_after = round(max(abs(pb$smd_after), na.rm = TRUE), 3),
             gate = gate,
             cohorts_failing = paste(fail_coh, collapse = " "), stringsAsFactors = FALSE)
}

# =============================================================================
for (p in RUN_PROGRAMMES) {
  P <- sprintf("P%02d", p)
  log_msg(sprintf("\n================ %s ================", P))
  OUTD <- file.path(DIR$diagnostics, "matching", P); OUTR <- file.path(DIR$results, "matched", P)
  archive_outputs(OUTD, paste0("matching_", P)); archive_outputs(OUTR, paste0("matched_", P))
  dir.create(OUTD, recursive = TRUE, showWarnings = FALSE); dir.create(OUTR, recursive = TRUE, showWarnings = FALSE)
  rds <- file.path(DIR$covariates, "outcomes", P, paste0(P, "_points.rds"))
  invisible(register_inputs(setNames(list(rds), paste0(P, "_outcomes"))))
  d <- readRDS(rds)

  unprot <- d[d$group == "unprotected" & !d$in_exclusion_buffer, ]
  natpa  <- d[d$group == "national_pa" & !d$in_exclusion_buffer, ]
  nci    <- d[d$group == "nci" & d$zone_class == "nci_specific" & !is.na(d$unit_year), ]
  umb    <- d[d$group == "nci" & d$zone_class == "nci_umbrella_only" & !is.na(d$unit_year), ]
  log_msg(sprintf("  NCI points %d (umbrella-only %d); comparison: unprotected %d, national PAs %d (outside the 1 km buffer)",
                  nrow(nci), nrow(umb), nrow(unprot), nrow(natpa)))

  coh_A <- sort(unique(nci$unit_year[nci$unit_year <= MATCH$last_outcome_year]))
  coh_U <- sort(unique(umb$unit_year[umb$unit_year <= MATCH$last_outcome_year]))
  coh_C <- sort(unique(nci$unit_year[nci$unit_year >= MATCH$pipeline_from]))
  S <- list()
  t0 <- Sys.time()
  S$A1 <- run_match(d, P, "A_unprotected", nci, unprot, coh_A, TRUE, c(STATIC, HISTORY), OUTD, OUTR)
  S$A1b <- run_match(d, P, "A_unprotected_nobuffer", nci, d[d$group == "unprotected", ], coh_A, TRUE,
                     c(STATIC, HISTORY), OUTD, OUTR)
  S$A1c <- run_match(d, P, "A_unprotected_calipers", nci, unprot, coh_A, TRUE, c(STATIC, HISTORY), OUTD, OUTR,
                     extra_cal = MATCH$sensitivity_calipers)
  if (p %in% SAMPLE$national_pa_programmes && nrow(natpa))
    S$A2 <- run_match(d, P, "A_national_pa", nci, natpa, coh_A, TRUE, c(STATIC, HISTORY), OUTD, OUTR)
  if (nrow(umb) && length(coh_U))
    S$U <- run_match(d, P, "U_unprotected", umb, unprot, coh_U, TRUE, c(STATIC, HISTORY), OUTD, OUTR)
  if (length(coh_C))
    S$C <- run_match(d, P, "C_selection", nci, unprot, coh_C, FALSE, STATIC, OUTD, OUTR)
  # Extra analysis groups (D57).
  for (gname in names(GROUPS[[as.character(p)]])) {
    g <- GROUPS[[as.character(p)]][[gname]]
    base <- d[d$group == "nci" & !is.na(d$unit_year) &
              (d$zone_class == "nci_specific" | (isTRUE(g$include_umbrella) & d$zone_class == "nci_umbrella_only")), ]
    if (length(g$exclude_units)) base <- base[!slugify(base$unit_name) %in% slugify(g$exclude_units), ]
    if (length(g$designation))   base <- base[base$designation_type %in% g$designation, ]
    cg <- sort(unique(base$unit_year[base$unit_year <= MATCH$last_outcome_year]))
    if (!nrow(base) || !length(cg)) { log_msg("    group ", gname, ": no NCI land"); next }
    log_msg(sprintf("    group %s (%s): %d NCI points", gname, g$label, nrow(base)))
    S[[paste0("G_", gname)]] <- run_match(d, P, paste0("A_unprotected_", gname), base, unprot, cg, TRUE,
                                          c(STATIC, HISTORY), OUTD, OUTR)
    if (p %in% SAMPLE$national_pa_programmes && nrow(natpa))
      S[[paste0("GN_", gname)]] <- run_match(d, P, paste0("A_national_pa_", gname), base, natpa, cg, TRUE,
                                             c(STATIC, HISTORY), OUTD, OUTR)
  }
  summ <- do.call(rbind, Filter(Negate(is.null), S))
  write_output(summ, file.path(OUTD, "summary.csv"))
  log_msg(sprintf("\n  %s matching summary (%.1f min):", P, as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  print(summ[, c("run", "cohorts", "nci_points", "nci_points_matched", "comparison_points_used",
                 "nci_area_matched_pct", "max_abs_smd_after", "gate")], row.names = FALSE)
}
end_run()
