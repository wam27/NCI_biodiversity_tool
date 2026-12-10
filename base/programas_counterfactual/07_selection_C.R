# =============================================================================
# 07_selection_C.R  -  selection test: was NCI land already different?  (v0.1)
# -----------------------------------------------------------------------------
# Step 7 of ANALYSIS_PLAN.md (D36, D51). One programme at a time (RUN_PROGRAMMES).
#
# Units designated from MATCH$pipeline_from (2023) on are too young to have had
# any effect by 2024. Comparing their land with comparable land BEFORE
# designation therefore shows where NCI works (targeting), not what protection
# does. Comparison: the C_selection matched set from 06 (matched on fixed
# characteristics only: terrain, access, population, country).
#
# Measures, all before designation year Y (per cohort, then pooled by NCI area):
#   natural_pre      share of land natural in Y-1 (2024 for 2026 units)
#   human_use_years  years under human use 1985..Y-1 (mean, in years)
#   conversion_10yr  share of land with a conversion (>= 3 years of human use
#                    after natural land) starting in Y-10 .. Y-3, i.e. fully
#                    observed before designation: was the land under ACTIVE pressure?
#   hansen_loss_pre  share of 2000 forest (>= 30% canopy) lost 2001..Y-1
#   claim_pre        share of Peruvian land under a mining claim filed before Y
# Method: doubly robust regression on the fixed characteristics within each
# cohort (weights = area x matching weights), pooled by NCI area; block
# bootstrap (NCI land by unit, comparison land by ESTIMATE$block_km blocks).
#
# Reading: a negative gap in conversion_10yr means NCI stepped in where recent
# pressure was LOWER than on comparable land; zero or positive means it stepped
# in where pressure was as high or higher. This does not change the step-5
# estimates, which already matched on history.
#
# Outputs in <PROJ_DIR>/05_results/selection/P##/
#   selection.csv, selection.png
# =============================================================================

SCRIPT_DIR <- "Z:/NCI_2026/Scripts/Git/NCI_biodiversity_tool/base/programas_counterfactual"
source(file.path(SCRIPT_DIR, "00_config.R"))
source(file.path(SCRIPT_DIR, "R", "estimation.R"))

if (!exists("RUN_PROGRAMMES")) RUN_PROGRAMMES <- c(4)   # or set RUN_PROGRAMMES <- c(...) in the console first

start_run("07_selection_C.R")
require_decided("ESTIMATE", "MATCH", "OUTCOME")
E <- ESTIMATE
MEASURES <- c("natural_pre", "human_use_years", "conversion_10yr", "hansen_loss_pre", "claim_pre")
UNITS    <- c(natural_pre = "% of land", human_use_years = "years", conversion_10yr = "% of land",
              hansen_loss_pre = "% of 2000 forest", claim_pre = "% of Peruvian land")

# Any conversion starting between years a and b (inclusive), scanning the whole
# history so that "last state before the run" is the real one.
conv_between <- function(L, a, b, Y0 = EST_Y0, NY = EST_NY, K = EST_K) {
  n <- nrow(L); hit_any <- rep(FALSE, n); last <- rep("", n)
  for (t in seq_len(min(NY, b - Y0 + 1))) {
    yr <- Y0 + t - 1
    if (yr >= a && t + K - 1 <= NY) {
      run <- rep(TRUE, n)
      for (k in 0:(K - 1)) run <- run & L[, t + k] == "H"
      hit_any <- hit_any | (run & last == "N")
    }
    upd <- L[, t] != "O"; last[upd] <- L[upd, t]
  }
  hit_any
}

# Outcome matrix (one column per measure) and the rows at risk per measure.
cohort_measures <- function(x, L, Y) {
  # "Before designation" ends at Y-1, or at the last observed year (2024) for
  # units designated in 2026, whose year before designation (2025) has no data.
  n <- nrow(x); p1 <- min(Y - 1, EST_Y0 + EST_NY - 1) - EST_Y0 + 1
  natural <- as.numeric(L[, p1] == "N")
  hyears  <- vapply(seq_len(n), function(i) sum(L[i, seq_len(p1)] == "H"), numeric(1))
  conv10  <- as.numeric(conv_between(L, Y - 10, Y - EST_K))
  f30 <- !is.na(x$forest2000_30) & x$forest2000_30
  hloss <- as.numeric(!is.na(x$loss_year) & x$loss_year >= 2001 & x$loss_year <= Y - 1)
  claim <- as.numeric(!is.na(x$claim_first_year) & x$claim_first_year < Y)
  list(Y = cbind(natural_pre = natural, human_use_years = hyears, conversion_10yr = conv10,
                 hansen_loss_pre = hloss, claim_pre = claim),
       risk = cbind(natural_pre = TRUE, human_use_years = TRUE, conversion_10yr = TRUE,
                    hansen_loss_pre = f30, claim_pre = x$country == "Peru"))
}

estimate_sel <- function(cohorts, f = NULL) {
  res <- list()
  for (cy in names(cohorts)) {
    cc <- cohorts[[cy]]; x <- cc$x
    wt <- x$w * x$mw * (if (is.null(f)) 1 else f[cc$cl])
    res[[cy]] <- lapply(setNames(MEASURES, MEASURES), function(m) {
      if (!any(cc$m$risk[, m])) return(NULL)
      r <- dr_fit(x, cc$m$Y[, m, drop = FALSE], wt * cc$m$risk[, m], covs = DR_COVS_STATIC)
      if (is.null(r)) NULL else c(eff = r$eff, rate_t = r$rate_t, area = r$area)
    })
  }
  res
}
pool_sel <- function(res) {
  t(vapply(MEASURES, function(m) {
    num <- 0; rt <- 0; den <- 0
    for (cy in names(res)) { r <- res[[cy]][[m]]; if (is.null(r)) next
      num <- num + r[["area"]] * r[["eff"]]; rt <- rt + r[["area"]] * r[["rate_t"]]; den <- den + r[["area"]] }
    if (den == 0) c(eff = NA, rate_t = NA, area = 0) else c(eff = num / den, rate_t = rt / den, area = den)
  }, numeric(3)))
}

# =============================================================================
for (p in RUN_PROGRAMMES) {
  P <- sprintf("P%02d", p)
  log_msg(sprintf("\n================ %s ================", P))
  mfile <- file.path(DIR$results, "matched", P, "C_selection.rds")
  if (!file.exists(mfile)) { log_msg("  No C_selection run for ", P, " (no units designated from ",
                                     MATCH$pipeline_from, " on)."); next }
  OUT <- file.path(DIR$results, "selection", P)
  archive_outputs(OUT, paste0("selection_", P)); dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
  ords <- file.path(DIR$covariates, "outcomes", P, paste0(P, "_points.rds"))
  invisible(register_inputs(setNames(list(ords, mfile), c(paste0(P, "_outcomes"), paste0(P, "_C_selection")))))

  d <- readRDS(ords)
  d <- d[, c("pt_id", "lu_seq", "forest2000_30", "loss_year", "claim_first_year", "longitude", "latitude")]
  d <- add_blocks(d, E$block_km)
  X <- readRDS(mfile); X <- X[X$mw > 0, ]
  X <- merge(X, d, by = "pt_id")
  X$cluster <- ifelse(X$treat == 1, paste0("u", X$unit_id), paste0("b", X$bx, "_", X$by))
  clusters <- sort(unique(X$cluster)); X$cl <- match(X$cluster, clusters)
  is_unit <- startsWith(clusters, "u")

  cohorts <- lapply(split(X, X$cohort), function(x) {
    L <- seq_matrix(x$lu_seq)
    list(x = x, m = cohort_measures(x, L, x$cohort[1]), cl = x$cl)
  })
  log_msg(sprintf("  %d cohort(s): %s | NCI points %d, comparison rows %d, %d units, %d blocks",
                  length(cohorts), paste(names(cohorts), collapse = ", "), sum(X$treat == 1),
                  sum(X$treat == 0), sum(is_unit), sum(!is_unit)))

  PTc <- estimate_sel(cohorts); PT <- pool_sel(PTc)
  set.seed(SEED + 8)
  BT <- matrix(NA, E$boot_reps, length(MEASURES), dimnames = list(NULL, MEASURES))
  for (b in seq_len(E$boot_reps)) BT[b, ] <- pool_sel(estimate_sel(cohorts, draw_multiplicity(is_unit)))[, "eff"]

  scale <- ifelse(MEASURES == "human_use_years", 1, 100)
  rows <- list()
  for (k in seq_along(MEASURES)) {
    m <- MEASURES[k]; sc <- scale[k]
    ci <- stats::quantile(BT[, m], c(0.025, 0.975), na.rm = TRUE, names = FALSE)
    rows[[length(rows) + 1]] <- data.frame(prog = P, cohort = "pooled", measure = m, unit = UNITS[[m]],
      nci_area_km2 = round(PT[m, "area"], 2), nci_value = round(sc * PT[m, "rate_t"], 3),
      comparable_value = round(sc * (PT[m, "rate_t"] - PT[m, "eff"]), 3), gap = round(sc * PT[m, "eff"], 3),
      ci_low = round(sc * ci[1], 3), ci_high = round(sc * ci[2], 3), stringsAsFactors = FALSE)
    for (cy in names(PTc)) { r <- PTc[[cy]][[m]]; if (is.null(r)) next
      rows[[length(rows) + 1]] <- data.frame(prog = P, cohort = cy, measure = m, unit = UNITS[[m]],
        nci_area_km2 = round(r[["area"]], 2), nci_value = round(sc * r[["rate_t"]], 3),
        comparable_value = round(sc * (r[["rate_t"]] - r[["eff"]]), 3), gap = round(sc * r[["eff"]], 3),
        ci_low = NA, ci_high = NA, stringsAsFactors = FALSE) }
  }
  R <- do.call(rbind, rows)
  write_output(R, file.path(OUT, "selection.csv"))

  pr <- R[R$cohort == "pooled" & !is.na(R$gap), ]
  pr$label <- paste0(pr$measure, " (", pr$unit, ")")
  g <- ggplot(pr, aes(x = gap, y = label)) + geom_vline(xintercept = 0, colour = "grey50") +
    geom_segment(aes(x = ci_low, xend = ci_high, y = label, yend = label), colour = "#2c5aa0") +
    geom_point(size = 2.5, colour = "#2c5aa0") +
    labs(x = "NCI minus comparable land, BEFORE designation", y = NULL,
         title = sprintf("%s selection test: units designated %d onwards", P, MATCH$pipeline_from),
         subtitle = "Gaps here reflect where NCI works, not an effect of protection. Bars: 95% block-bootstrap interval.") +
    theme_minimal(base_size = 9)
  ff <- file.path(OUT, "selection.png"); ggsave(ff, g, width = 7.5, height = 4, dpi = 150, bg = "white"); register_file(ff)

  log_msg("  Pooled, before designation (NCI vs comparable land):")
  print(pr[, c("measure", "unit", "nci_area_km2", "nci_value", "comparable_value", "gap", "ci_low", "ci_high")],
        row.names = FALSE)
}
end_run()
