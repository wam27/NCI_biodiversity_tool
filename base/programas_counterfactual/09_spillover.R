# =============================================================================
# 09_spillover.R  -  does clearing move next door after designation?    (v0.1)
# -----------------------------------------------------------------------------
# Step 9 of ANALYSIS_PLAN.md (D54). One programme at a time (RUN_PROGRAMMES).
#
# Question: after an NCI unit is designated, is unprotected land just outside it
# cleared MORE (displacement, "leakage") or LESS (a protective "halo") than
# comparable land far away?
#
# Each unprotected point takes the designation year of its NEAREST NCI land
# (cohort) and its ring (SPILL$rings_km: 0-1, 1-5, 5-10 km from NCI land).
# Per country:
#   - Full test, where the programme has >= SPILL$min_far_km2 of unprotected
#     land >= SPILL$far_km from NCI land in that country: each ring is matched,
#     cohort by cohort, to that far land exactly as in step 4 (natural in Y-1;
#     exact on ecosystem and country; Mahalanobis within the propensity-score
#     caliper; history included), then the step-5 doubly robust estimate of
#     conversion by SPILL$last_conf_year, with a pre-designation check (gap in
#     land under human use 5 years before designation) and the block bootstrap.
#   - Otherwise, descriptive only: the 0-1 km ring compared with the 1-5 km ring
#     (doubly robust, no matching). Weaker: the 1-5 km ring may itself be affected.
# Reading: effect > 0 with an interval above zero = leakage; < 0 with an
# interval below zero = halo; otherwise no clear difference.
#
# Outputs in <PROJ_DIR>/05_results/spillover/P##/
#   spillover.csv, spillover_balance.csv, spillover.png
# =============================================================================

SCRIPT_DIR <- "Z:/NCI_2026/Scripts/Git/NCI_biodiversity_tool/base/programas_counterfactual"
source(file.path(SCRIPT_DIR, "00_config.R"))
source(file.path(SCRIPT_DIR, "R", "estimation.R"))

if (!exists("RUN_PROGRAMMES")) RUN_PROGRAMMES <- c(4)   # or set RUN_PROGRAMMES <- c(...) in the console first

if (!requireNamespace("MatchIt", quietly = TRUE)) stop("Install first: install.packages(\"MatchIt\")", call. = FALSE)
start_run("09_spillover.R")
require_decided("SPILL", "MATCH", "ESTIMATE", "OUTCOME")
SP <- SPILL; E <- ESTIMATE

# Doubly robust estimate pooled over cohorts, optionally with bootstrap multiplicities f.
pooled_effect <- function(cohorts, f = NULL) {
  num <- 0; rt <- 0; den <- 0; pn <- 0; pd <- 0
  for (cc in cohorts) {
    wt <- cc$x$w * cc$x$mw * (if (is.null(f)) 1 else f[cc$cl])
    r <- dr_fit(cc$x, cc$Y, wt)
    if (is.null(r)) next
    num <- num + r$area * r$eff[1]; rt <- rt + r$area * r$rate_t[1]; den <- den + r$area
    if (!is.na(r$eff[2])) { pn <- pn + r$area * r$eff[2]; pd <- pd + r$area }
  }
  c(eff = if (den > 0) num / den else NA, rate_t = if (den > 0) rt / den else NA, area = den,
    pre5 = if (pd > 0) pn / pd else NA)
}
prepare <- function(X) {
  lapply(split(X, X$cohort), function(x) {
    Y <- x$cohort[1]
    L <- seq_matrix(x$lu_seq); M <- as.matrix(x[, paste0("lc_", OUTCOME$lc_years)])
    ev <- conv_after(L, M, Y)
    p5 <- (Y - 5) - EST_Y0 + 1
    Ym <- cbind(conv = as.numeric(!is.na(ev) & ev <= SP$last_conf_year),
                pre5 = if (p5 >= 1) as.numeric(L[, p5] == "H") else rep(NA_real_, nrow(x)))
    if (all(is.na(Ym[, 2]))) Ym[, 2] <- 0
    list(x = x, Y = Ym, cl = x$cl)
  })
}
run_test <- function(Tset, Cset, label, ring, cc, matched) {
  coh <- sort(unique(Tset$near_year))
  res <- list()
  for (Y in coh) {
    if (matched) {
      r <- tryCatch(match_cohort(Tset[Tset$near_year == Y, ], Cset, Y, DR_COVS, c("eco_pre", "country"), TRUE),
                    error = function(e) NULL)
      if (is.null(r)) next
      res[[as.character(Y)]] <- r$x
    } else {
      x <- rbind(cbind(pre_covariates(Tset[Tset$near_year == Y, ], Y), treat = 1L),
                 cbind(pre_covariates(Cset[Cset$near_year == Y, ], Y), treat = 0L))
      x <- x[x$state_pre == "N", ]
      if (!any(x$treat == 1) || !any(x$treat == 0)) next
      x$mw <- 1; x$cohort <- Y
      res[[as.character(Y)]] <- x
    }
  }
  if (!length(res)) return(NULL)
  cols <- Reduce(intersect, lapply(res, names))
  X <- do.call(rbind, lapply(res, function(x) x[, cols]))
  X <- X[X$mw > 0, ]
  if (matched) X <- rescale_cohorts(X)
  X$cluster <- paste0(ifelse(X$treat == 1, "t", "c"), X$bx, "_", X$by)
  clusters <- sort(unique(X$cluster)); X$cl <- match(X$cluster, clusters)
  is_t <- startsWith(clusters, "t")
  vars <- DR_COVS[DR_COVS %in% names(X)]
  bal <- data.frame(prog = P, country = cc, ring = ring, test = label, variable = vars,
                    smd_after = round(vapply(vars, function(v) smd(X[[v]], X$treat, X$w * X$mw), numeric(1)), 3))
  cohorts <- prepare(X)
  pt <- pooled_effect(cohorts)
  bt <- t(vapply(seq_len(E$boot_reps), function(b) pooled_effect(cohorts, draw_multiplicity(is_t))[c("eff", "pre5")],
                 numeric(2)))
  ci  <- stats::quantile(bt[, 1], c(0.025, 0.975), na.rm = TRUE, names = FALSE)
  cip <- stats::quantile(bt[, 2], c(0.025, 0.975), na.rm = TRUE, names = FALSE)
  mx <- max(abs(bal$smd_after), na.rm = TRUE)
  reading <- if (ci[1] > 0) "leakage (more clearing next to NCI land)" else
             if (ci[2] < 0) "halo (less clearing next to NCI land)" else "no clear difference"
  list(bal = bal, row = data.frame(
    prog = P, country = cc, test = label, ring = ring, cohorts = length(cohorts),
    ring_area_km2 = round(pt[["area"]], 1),
    ring_rate_pct = round(100 * pt[["rate_t"]], 3),
    comparison_rate_pct = round(100 * (pt[["rate_t"]] - pt[["eff"]]), 3),
    effect_pp = round(100 * pt[["eff"]], 3), ci_low_pp = round(100 * ci[1], 3), ci_high_pp = round(100 * ci[2], 3),
    pre5_gap_pp = round(100 * pt[["pre5"]], 3), pre5_ci_low = round(100 * cip[1], 3), pre5_ci_high = round(100 * cip[2], 3),
    max_abs_smd_after = round(mx, 3),
    balance = if (!matched) "not matched (descriptive)" else if (mx <= MATCH$balance_gate) "good" else
              if (mx <= MATCH$balance_gate_dr) "acceptable with adjustment" else "over 0.25",
    reading = reading, stringsAsFactors = FALSE))
}

# =============================================================================
for (p in RUN_PROGRAMMES) {
  P <- sprintf("P%02d", p)
  log_msg(sprintf("\n================ %s ================", P))
  OUT <- file.path(DIR$results, "spillover", P)
  archive_outputs(OUT, paste0("spillover_", P)); dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
  ords <- file.path(DIR$covariates, "outcomes", P, paste0(P, "_points.rds"))
  invisible(register_inputs(setNames(list(ords), paste0(P, "_outcomes"))))
  d <- add_blocks(readRDS(ords), E$block_km)
  set.seed(SEED + 10)

  # Nearest NCI land (and its designation year) for every unprotected point.
  nci <- d[d$group == "nci" & !is.na(d$unit_year), ]
  up  <- d[d$group == "unprotected", ]
  nn <- sf::st_nearest_feature(sf::st_as_sf(up[, c("x_m", "y_m")], coords = c("x_m", "y_m")),
                               sf::st_as_sf(nci[, c("x_m", "y_m")], coords = c("x_m", "y_m")))
  up$near_year <- nci$unit_year[nn]; up$near_unit <- nci$unit_id[nn]
  rk <- SP$rings_km
  up$ring_sp <- as.character(cut(up$dist_nci_km, c(rk, Inf), right = FALSE,
                                 labels = c(paste0(head(rk, -1), "-", rk[-1], " km"), paste0(">", tail(rk, 1), " km"))))
  # Far comparison land is kept whatever its nearest unit's year; rings only
  # where that year leaves time to confirm a conversion (<= SP$last_conf_year).
  ok_year <- up$near_year <= SP$last_conf_year

  ROWS <- list(); BAL <- list()
  for (cc in sort(unique(up$country))) {
    far <- up[up$country == cc & up$dist_nci_km >= SP$far_km, ]
    far_area <- sum(far$w)
    log_msg(sprintf("  %s: unprotected land >= %g km from NCI: %.0f km2 -> %s", cc, SP$far_km, far_area,
                    if (far_area >= SP$min_far_km2) "full matched test" else "descriptive only (0-1 vs 1-5 km)"))
    if (far_area >= SP$min_far_km2) {
      for (ring in head(paste0(head(rk, -1), "-", rk[-1], " km"), 3)) {
        Tset <- up[up$country == cc & up$ring_sp == ring & ok_year, ]
        if (!nrow(Tset)) next
        r <- run_test(Tset, far, "matched: ring vs land >= 10 km away", ring, cc, TRUE)
        if (!is.null(r)) { ROWS[[length(ROWS) + 1]] <- r$row; BAL[[length(BAL) + 1]] <- r$bal }
      }
    } else {
      Tset <- up[up$country == cc & up$ring_sp == "0-1 km" & ok_year, ]
      Cset <- up[up$country == cc & up$ring_sp == "1-5 km" & ok_year, ]
      if (nrow(Tset) && nrow(Cset)) {
        r <- run_test(Tset, Cset, "descriptive: 0-1 km vs 1-5 km (1-5 km may itself be affected)", "0-1 km", cc, FALSE)
        if (!is.null(r)) { ROWS[[length(ROWS) + 1]] <- r$row; BAL[[length(BAL) + 1]] <- r$bal }
      }
    }
  }
  SPR <- do.call(rbind, ROWS)
  write_output(SPR, file.path(OUT, "spillover.csv"))
  write_output(do.call(rbind, BAL), file.path(OUT, "spillover_balance.csv"))

  if (!is.null(SPR)) {
    SPR$lab <- paste(SPR$country, SPR$ring, ifelse(grepl("^matched", SPR$test), "(matched)", "(descriptive)"))
    g <- ggplot(SPR, aes(x = effect_pp, y = lab)) + geom_vline(xintercept = 0, colour = "grey50") +
      geom_segment(aes(x = ci_low_pp, xend = ci_high_pp, yend = lab), colour = "#6f4e9c") +
      geom_point(size = 2.5, colour = "#6f4e9c") +
      labs(x = "Difference in conversion after designation (pp): ring minus comparison", y = NULL,
           title = sprintf("%s spillover: unprotected land next to NCI units", P),
           subtitle = "Right of zero = more clearing next to NCI land (leakage); left = less (halo). Bars: 95% interval.") +
      theme_minimal(base_size = 9)
    ff <- file.path(OUT, "spillover.png"); ggsave(ff, g, width = 7.5, height = 4, dpi = 150, bg = "white"); register_file(ff)
    log_msg("\n  Spillover:")
    print(SPR[, c("country", "ring", "test", "ring_area_km2", "ring_rate_pct", "comparison_rate_pct", "effect_pp",
                  "ci_low_pp", "ci_high_pp", "pre5_gap_pp", "max_abs_smd_after", "reading")], row.names = FALSE)
  }
}
end_run()
