# =============================================================================
# 07_estimate_A.R  -  effect estimates for the matched runs (A and U)   (v0.4)
# v0.5: estimates every matched run found, incl. group runs (D57).
# v0.4: shared functions moved to R/estimation.R (no change in results).
# v0.3 (D50): last confirmable year per outcome (no censored zeros); share avoided
#       only when the counterfactual >= 0.5%; event-time points show their NCI
#       area and whether they rest mostly on poorly balanced cohorts.
# v0.2: names stripped from regression results before combining (v0.1 bug).
# -----------------------------------------------------------------------------
# Step 5 of ANALYSIS_PLAN.md (D49). One programme at a time (RUN_PROGRAMMES).
#
# Question: of the natural land NCI units protected, how much less was turned to
# human use than on matched comparison land, over the same years after designation?
#
# For every run (ESTIMATE$runs), outcome (ESTIMATE$outcomes) and cohort Y:
#   - rows: the matched sample from 06 (only points used, mw > 0); every point
#     natural in Y-1 (at-risk rule of 06); weights = area x matching weights;
#   - outcome by year t: has the event happened between Y and t?
#       conversion            natural -> human use lasting >= 3 years (D27),
#                             counted from Y on (re-clearing after an earlier
#                             recovery counts)
#       conversion_final      sensitivity: land under human use in year t
#       conversion_c21strict  sensitivity: conversions to class 21 must last 5 years (D45)
#       hansen_loss           Hansen loss in [max(Y, 2001), t], land with >= 30% canopy
#                             in 2000 and no loss before Y
#       tmf_disturbance       TMF degradation or deforestation in [Y, t], land
#                             undisturbed in Y-1 (humid programmes)
#   - doubly robust estimate: weighted linear regression of the outcome on
#     treatment + every matching variable, within the cohort (D48);
#     effect = treatment coefficient (percentage points); counterfactual rate =
#     NCI rate - effect.
# Combined across cohorts, weighted by matched NCI area:
#   - event-time curve: gap 1..ESTIMATE$event_max years after designation;
#   - headline: gap ESTIMATE$horizon years after designation, cohorts with at
#     least ESTIMATE$min_years_after years after designation ("effect", D36);
#   - by 2024: all cohorts (those with fewer years after = "early signal").
# Checks:
#   - pre-designation event study: share of land under human use in each of the
#     ESTIMATE$pre_window years before designation, NCI vs matched land;
#   - placebo in time: designation moved ESTIMATE$placebo_shift years earlier,
#     conversion in the ESTIMATE$placebo_window years after the fake date
#     (a window not targeted by matching); should be ~0;
#   - balance tier of each cohort (from 06), and a sensitivity run using only
#     cohorts within +/-0.25 (A_unprotected_tier2);
#   - uncertainty: block bootstrap (ESTIMATE$boot_reps), NCI land resampled by
#     unit and comparison land by ESTIMATE$block_km blocks, jointly for all
#     cohorts; 95% percentile intervals;
#   - Moran's I of the residuals (Rule 8).
# Expressed as percentage points, share of expected conversion avoided, and km2
# avoided (share x matched NCI area).
#
# Outputs in <PROJ_DIR>/05_results/effects/P##/
#   effects.csv          every estimate (run x outcome x summary x cohort/horizon)
#   moran.csv            spatial autocorrelation of residuals
#   plots: event_time_<run>.png, pretrend_<run>.png, cohorts_<run>.png
# =============================================================================

SCRIPT_DIR <- "Z:/NCI_2026/Scripts/Git/NCI_biodiversity_tool/base/programas_counterfactual"
source(file.path(SCRIPT_DIR, "00_config.R"))
source(file.path(SCRIPT_DIR, "R", "estimation.R"))   # shared estimation functions (v0.4)

if (!exists("RUN_PROGRAMMES")) RUN_PROGRAMMES <- c(4)   # or set RUN_PROGRAMMES <- c(...) in the console first

start_run("07_estimate_A.R")
require_decided("ESTIMATE", "MATCH", "OUTCOME")
E  <- ESTIMATE
Y0 <- min(OUTCOME$lc_years); NY <- length(OUTCOME$lc_years); K <- OUTCOME$persistence_years
COVS <- c("elev_m", "slope_deg", "log_travel", "log_road", "log_pop", "treecover2000",
          "hist_human_years", "recent_conv", "fire_pre", "claim_pre")
HZ <- seq_len(E$event_max)                       # horizons 1..15 (+ "by 2024" column)

# Outcome matrices for one cohort: columns = horizons 1..15 and "by2024".
# Returns list(Y = matrix, valid = logical per column, risk = logical per row).
# Last year an event can be CONFIRMED (v0.3, D50): a conversion must last K
# (or 5 for class 21) consecutive years, so with data ending in 2024 a conversion
# starting after 2022 (or 2020) cannot be confirmed yet. Columns beyond that
# year are not used; "by2024" means "by the last confirmable year".
last_confirmable <- function(outcome) {
  switch(outcome,
         conversion = E$last_year - K + 1,
         conversion_c21strict = E$last_year - OUTCOME$persistence_years_c21 + 1,
         E$last_year)
}
cohort_outcome <- function(x, Y, outcome, L, M) {
  lc <- last_confirmable(outcome)
  years <- c(Y + HZ - 1, lc)
  colv <- years <= lc & years >= Y
  n <- nrow(x); risk <- rep(TRUE, n)
  if (outcome %in% c("conversion", "conversion_c21strict")) {
    ev <- conv_after(L, M, Y, if (outcome == "conversion_c21strict") OUTCOME$persistence_years_c21 else NULL)
    Ym <- vapply(years, function(t) as.numeric(!is.na(ev) & ev <= t), numeric(n))
  } else if (outcome == "conversion_final") {
    Ym <- vapply(years, function(t) if (t <= E$last_year) as.numeric(L[, t - Y0 + 1] == "H") else rep(0, n), numeric(n))
  } else if (outcome == "hansen_loss") {
    start <- max(Y, 2001)
    risk <- !is.na(x$forest2000_30) & x$forest2000_30 & (is.na(x$loss_year) | x$loss_year >= start)
    Ym <- vapply(years, function(t) as.numeric(!is.na(x$loss_year) & x$loss_year >= start & x$loss_year <= t), numeric(n))
    colv <- colv & years >= 2001
  } else if (outcome == "tmf_disturbance") {
    if (!"tmf_seq" %in% names(x) || all(is.na(x$tmf_seq))) return(NULL)
    TS <- seq_matrix(x$tmf_seq)                                   # years 1990..2024
    pY1 <- max(1, (Y - 1) - 1990 + 1)
    risk <- TS[, pY1] == "1"
    ev <- rep(NA_integer_, n)
    for (t in max(Y, 1990):E$last_year) {
      hit <- is.na(ev) & TS[, t - 1990 + 1] %in% c("2", "3"); ev[hit] <- t
    }
    Ym <- vapply(years, function(t) as.numeric(!is.na(ev) & ev <= t), numeric(n))
  }
  if (is.null(dim(Ym))) Ym <- matrix(Ym, nrow = n)
  colnames(Ym) <- c(paste0("e", HZ), "by2024")
  list(Y = Ym, valid = colv, risk = risk)
}

# Estimate everything for one run, given row multiplicities (bootstrap) f.
estimate_run <- function(cohorts, outcome, f = NULL, keep_resid = FALSE) {
  out <- list()
  for (cy in names(cohorts)) {
    cc <- cohorts[[cy]]; x <- cc$x
    wt <- x$w * x$mw * (if (is.null(f)) 1 else f[cc$cl])
    oc <- cc$oc[[outcome]]; if (is.null(oc)) next
    r <- dr_fit(x, oc$Y, wt * oc$risk)
    if (is.null(r)) next
    out[[cy]] <- list(eff = r$eff, rate_t = r$rate_t, area = r$area, valid = oc$valid,
                      resid = if (keep_resid) list(res = r$resid, rows = r$rows) else NULL)
  }
  out
}
aggregate_cols <- function(res, cohort_ok = function(Y) TRUE, poor = character(0)) {
  cols <- c(paste0("e", HZ), "by2024")
  sapply(cols, function(cn) {
    num <- 0; den <- 0; rt <- 0; dp <- 0; nc <- 0
    for (cy in names(res)) {
      r <- res[[cy]]; j <- match(cn, cols)
      if (!r$valid[j] || !cohort_ok(as.integer(cy)) || is.na(r$eff[j])) next
      num <- num + r$area * unname(r$eff[j]); rt <- rt + r$area * unname(r$rate_t[j]); den <- den + r$area
      nc <- nc + 1; if (cy %in% poor) dp <- dp + r$area
    }
    if (den == 0) c(eff = NA, rate_t = NA, area = 0, poor_share = NA, cohorts = 0)
    else c(eff = unname(num / den), rate_t = unname(rt / den), area = den, poor_share = dp / den, cohorts = nc)
  })
}

# Pre-designation event study: share under human use k years before designation.
# Outcomes are prepared once per cohort (prep_checks); only weights change in the bootstrap.
prep_checks <- function(cc, Y) {
  ks <- seq_len(E$pre_window); pos <- (Y - ks) - Y0 + 1; use <- pos >= 1
  pre <- NULL
  if (any(use)) {
    Ym <- vapply(pos[use], function(p) as.numeric(cc$L[, p] == "H"), numeric(nrow(cc$x)))
    if (is.null(dim(Ym))) Ym <- matrix(Ym, nrow = nrow(cc$x))
    pre <- list(Y = Ym, use = use)
  }
  Yf <- Y - E$placebo_shift; pr <- (Yf - 1) - Y0 + 1; pla <- NULL
  if (pr >= 1) {
    ev <- conv_after(cc$L, cc$M, Yf)
    pla <- list(Y = matrix(as.numeric(!is.na(ev) & ev <= Yf + E$placebo_window - 1), ncol = 1),
                risk = cc$L[, pr] == "N")
  }
  list(pre = pre, pla = pla)
}
pretrend_run <- function(cohorts, f = NULL) {
  ks <- seq_len(E$pre_window)
  agg <- matrix(0, 3, length(ks), dimnames = list(c("num", "den", "rt"), paste0("k", ks)))
  for (cy in names(cohorts)) {
    cc <- cohorts[[cy]]; pre <- cc$chk$pre; if (is.null(pre)) next
    wt <- cc$x$w * cc$x$mw * (if (is.null(f)) 1 else f[cc$cl])
    r <- dr_fit(cc$x, pre$Y, wt); if (is.null(r)) next
    use <- pre$use
    agg["num", use] <- agg["num", use] + r$area * r$eff
    agg["rt", use]  <- agg["rt", use] + r$area * r$rate_t
    agg["den", use] <- agg["den", use] + r$area
  }
  rbind(eff = agg["num", ] / agg["den", ], rate_t = agg["rt", ] / agg["den", ])
}

# Placebo in time.
placebo_run <- function(cohorts, f = NULL) {
  num <- 0; den <- 0; rt <- 0
  for (cy in names(cohorts)) {
    cc <- cohorts[[cy]]; pla <- cc$chk$pla; if (is.null(pla)) next
    wt <- cc$x$w * cc$x$mw * pla$risk * (if (is.null(f)) 1 else f[cc$cl])
    r <- dr_fit(cc$x, pla$Y, wt); if (is.null(r)) next
    num <- num + r$area * r$eff; rt <- rt + r$area * r$rate_t; den <- den + r$area
  }
  if (den == 0) c(eff = NA, rate_t = NA) else c(eff = unname(num / den), rate_t = unname(rt / den))
}

# =============================================================================
for (p in RUN_PROGRAMMES) {
  P <- sprintf("P%02d", p)
  log_msg(sprintf("\n================ %s ================", P))
  OUT <- file.path(DIR$results, "effects", P)
  archive_outputs(OUT, paste0("effects_", P)); dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
  ords <- file.path(DIR$covariates, "outcomes", P, paste0(P, "_points.rds"))
  invisible(register_inputs(setNames(list(ords, file.path(DIR$results, "matched", P),
                                          file.path(DIR$diagnostics, "matching", P)),
                                     c(paste0(P, "_outcomes"), paste0(P, "_matched"), paste0(P, "_balance")))))
  d <- readRDS(ords)
  keepcols <- c("pt_id", "lu_seq", paste0("lc_", OUTCOME$lc_years), "forest2000_30", "loss_year",
                intersect("tmf_seq", names(d)), "longitude", "latitude")
  d <- d[, keepcols]
  crs <- local_laea(sf::st_as_sf(d[, c("longitude", "latitude")], coords = c("longitude", "latitude"), crs = 4326))
  xy <- sf::st_coordinates(sf::st_transform(sf::st_as_sf(d[, c("longitude", "latitude")],
                                                          coords = c("longitude", "latitude"), crs = 4326), crs))
  d$bx <- floor(xy[, 1] / (E$block_km * 1000)); d$by <- floor(xy[, 2] / (E$block_km * 1000))
  d$x_m <- xy[, 1]; d$y_m <- xy[, 2]

  # Every matched run present (standard runs first, then group runs; D57); not the selection test.
  found <- sub("\\.rds$", "", list.files(file.path(DIR$results, "matched", P), pattern = "\\.rds$"))
  found <- setdiff(found, "C_selection")
  runs <- c(intersect(E$runs, found), sort(setdiff(found, E$runs)))
  ALL <- list(); BOOT_NOTE <- list()
  set.seed(E$seed %||% (SEED + 7))

  for (run in c(runs, if ("A_unprotected" %in% runs) "A_unprotected_tier2")) {
    t0 <- Sys.time()
    base_run <- sub("_tier2$", "", run)
    X <- readRDS(file.path(DIR$results, "matched", P, paste0(base_run, ".rds")))
    X <- X[X$mw > 0, ]
    bal <- readr::read_csv(file.path(DIR$diagnostics, "matching", P, paste0("balance_", base_run, ".csv")),
                           show_col_types = FALSE)
    bal <- bal[bal$cohort != "pooled", ]
    tier <- tapply(abs(bal$smd_after), bal$cohort, max, na.rm = TRUE)
    if (run == "A_unprotected_tier2") X <- X[X$cohort %in% as.integer(names(tier)[tier <= MATCH$balance_gate_dr]), ]
    X <- merge(X, d, by = "pt_id")
    # Clusters: NCI land by unit; comparison land by block.
    X$cluster <- ifelse(X$treat == 1, paste0("u", X$unit_id), paste0("b", X$bx, "_", X$by))
    clusters <- sort(unique(X$cluster)); X$cl <- match(X$cluster, clusters)
    is_unit <- startsWith(clusters, "u")

    cohorts <- lapply(split(X, X$cohort), function(x) {
      L <- seq_matrix(x$lu_seq); M <- as.matrix(x[, paste0("lc_", OUTCOME$lc_years)])
      Y <- x$cohort[1]
      oc <- lapply(setNames(E$outcomes, E$outcomes), function(o) cohort_outcome(x, Y, o, L, M))
      cc <- list(x = x, L = L, M = M, oc = oc, cl = x$cl)
      cc$chk <- prep_checks(cc, Y)
      cc$L <- NULL; cc$M <- NULL                      # no longer needed: keep memory low
      cc
    })
    log_msg(sprintf("  %s: %d cohorts, %d NCI points, %d comparison rows, %d units, %d blocks",
                    run, length(cohorts), sum(X$treat == 1), sum(X$treat == 0), sum(is_unit), sum(!is_unit)))

    # Point estimates.
    PT <- lapply(setNames(E$outcomes, E$outcomes), function(o) estimate_run(cohorts, o, keep_resid = (o == "conversion")))
    poor <- names(tier)[tier > MATCH$balance_gate_dr]
    AG  <- lapply(PT, aggregate_cols, poor = poor)
    AG5 <- lapply(PT, aggregate_cols, cohort_ok = function(Y) Y <= E$last_year - E$min_years_after, poor = poor)
    PRE <- pretrend_run(cohorts)
    PLA <- placebo_run(cohorts)

    # Bootstrap: units and blocks resampled jointly for all cohorts.
    B <- E$boot_reps
    bootAG <- lapply(E$outcomes, function(o) array(NA, c(B, length(HZ) + 1)))
    names(bootAG) <- E$outcomes; bootAG5 <- bootAG
    bootPRE <- matrix(NA, B, E$pre_window); bootPLA <- rep(NA, B)
    for (b in seq_len(B)) {
      f <- draw_multiplicity(is_unit)
      for (o in E$outcomes) {
        rb <- estimate_run(cohorts, o, f)
        bootAG[[o]][b, ]  <- aggregate_cols(rb)["eff", ]
        bootAG5[[o]][b, ] <- aggregate_cols(rb, function(Y) Y <= E$last_year - E$min_years_after)["eff", ]
      }
      bootPRE[b, ] <- pretrend_run(cohorts, f)["eff", ]
      bootPLA[b]   <- placebo_run(cohorts, f)["eff"]
    }
    ci <- function(v) stats::quantile(v, c(0.025, 0.975), na.rm = TRUE, names = FALSE)

    # Assemble rows.
    rows <- list()
    nci_area <- sum(X$w[X$treat == 1])
    add <- function(summary, outcome, cohort, horizon, eff, rate_t, area, lohi, label,
                    poor_share = NA, n_cohorts = NA) {
      cf <- rate_t - eff
      # Share avoided only when the counterfactual is large enough to divide by (v0.3, D50).
      meaningful <- isTRUE(is.finite(cf) && cf >= E$min_cf_for_share)
      rows[[length(rows) + 1]] <<- data.frame(
        prog = P, run = run, outcome = outcome, summary = summary, cohort = cohort, horizon = horizon,
        nci_area_km2 = round(area, 2), nci_rate_pct = round(100 * rate_t, 3),
        counterfactual_rate_pct = round(100 * cf, 3), effect_pp = round(100 * eff, 3),
        ci_low_pp = round(100 * lohi[1], 3), ci_high_pp = round(100 * lohi[2], 3),
        avoided_share_pct = round(ifelse(meaningful, 100 * (-eff) / cf, NA), 1),
        avoided_km2 = round(-eff * area, 2),
        share_from_poorly_balanced_pct = round(100 * poor_share, 1), cohorts = n_cohorts,
        label = if (!meaningful && summary %in% c("headline_5yr", "by_2024"))
                  paste(label, "| share avoided not meaningful (counterfactual < 0.5%)") else label,
        stringsAsFactors = FALSE)
    }
    cols <- c(paste0("e", HZ), "by2024")
    for (o in E$outcomes) {
      j5 <- match(paste0("e", E$horizon), cols)
      add("headline_5yr", o, "cohorts with >= 5 years after", E$horizon, AG5[[o]]["eff", j5], AG5[[o]]["rate_t", j5],
          AG5[[o]]["area", j5], ci(bootAG5[[o]][, j5]), "effect", AG5[[o]]["poor_share", j5], AG5[[o]]["cohorts", j5])
      jb <- length(cols)
      lcy <- last_confirmable(o)
      add("by_2024", o, "all cohorts", lcy, AG[[o]]["eff", jb], AG[[o]]["rate_t", jb], AG[[o]]["area", jb],
          ci(bootAG[[o]][, jb]), sprintf("by %d (last confirmable year); includes early-signal cohorts", lcy),
          AG[[o]]["poor_share", jb], AG[[o]]["cohorts", jb])
      add("by_2024", o, "cohorts with >= 5 years after", lcy, AG5[[o]]["eff", jb], AG5[[o]]["rate_t", jb],
          AG5[[o]]["area", jb], ci(bootAG5[[o]][, jb]), sprintf("effect; by %d (last confirmable year)", lcy),
          AG5[[o]]["poor_share", jb], AG5[[o]]["cohorts", jb])
      for (h in HZ) add("event_time", o, "pooled", h, AG[[o]]["eff", h], AG[[o]]["rate_t", h], AG[[o]]["area", h],
                        ci(bootAG[[o]][, h]),
                        if (isTRUE(AG[[o]]["poor_share", h] > 0.5)) "mostly cohorts with balance over 0.25" else "",
                        AG[[o]]["poor_share", h], AG[[o]]["cohorts", h])
      for (cy in names(PT[[o]])) {
        r <- PT[[o]][[cy]]; yrs_after <- E$last_year - as.integer(cy)
        add("cohort_by_2024", o, cy, NA, r$eff[jb], r$rate_t[jb], r$area, c(NA, NA),
            sprintf("%s; balance max |SMD| %.2f", if (yrs_after >= E$min_years_after) "effect" else "early signal",
                    tier[[cy]]))
      }
    }
    for (k in seq_len(E$pre_window))
      add("pre_designation", "human_use_share", "pooled", -k, PRE["eff", k], PRE["rate_t", k], NA,
          ci(bootPRE[, k]), "should be ~0")
    add("placebo_in_time", "conversion", "pooled", E$placebo_window, PLA["eff"], PLA["rate_t"], NA,
        ci(bootPLA), sprintf("fake designation %d years earlier; should be ~0", E$placebo_shift))
    R <- do.call(rbind, rows)
    ALL[[run]] <- R

    # Moran's I of residuals (main outcome, by 2024, pooled over cohorts).
    if (run == "A_unprotected") {
      rr <- do.call(rbind, lapply(names(PT$conversion), function(cy) {
        r <- PT$conversion[[cy]]$resid; if (is.null(r)) return(NULL)
        res <- if (is.null(dim(r$res))) r$res else r$res[, ncol(r$res)]
        x <- cohorts[[cy]]$x[r$rows, ]
        data.frame(x = x$x_m, y = x$y_m, res = res)
      }))
      set.seed(SEED)
      rr <- rr[sample(nrow(rr), min(E$moran_points, nrow(rr))), ]
      D <- as.matrix(stats::dist(rr[, c("x", "y")])) / 1000
      W <- (D > 0 & D <= E$moran_band_km) * 1
      rs <- rowSums(W); W[rs > 0, ] <- W[rs > 0, ] / rs[rs > 0]
      z <- rr$res - mean(rr$res)
      I <- (nrow(rr) / sum(W)) * sum(W * outer(z, z)) / sum(z^2)
      write_output(data.frame(prog = P, run = run, outcome = "conversion (by 2024)", points = nrow(rr),
                              band_km = E$moran_band_km, morans_I = round(I, 4),
                              note = "0 = no spatial pattern in residuals; >0 = neighbours alike"),
                   file.path(OUT, "moran.csv"))
      log_msg(sprintf("    Moran's I of residuals (within %g km): %.3f", E$moran_band_km, I))
    }

    # Plots.
    et <- R[R$summary == "event_time" & R$outcome == "conversion" & R$nci_area_km2 > 0, ]
    if (nrow(et)) {
      et$flag <- ifelse(et$share_from_poorly_balanced_pct > 50, "mostly cohorts with balance over 0.25", "balance acceptable")
      g <- ggplot(et, aes(horizon, effect_pp)) + geom_hline(yintercept = 0, colour = "grey50") +
        geom_ribbon(aes(ymin = ci_low_pp, ymax = ci_high_pp), fill = "#1f6b45", alpha = 0.2) +
        geom_line(colour = "#1f6b45") + geom_point(aes(shape = flag, size = nci_area_km2), colour = "#1f6b45") +
        scale_shape_manual(values = c("balance acceptable" = 16, "mostly cohorts with balance over 0.25" = 4), name = NULL) +
        scale_size_continuous(name = "NCI km2 behind the point", range = c(1, 3.5)) +
        labs(x = "Years after designation", y = "Difference in land converted (percentage points)\nNCI minus counterfactual",
             title = sprintf("%s %s: conversion after designation", P, run),
             subtitle = "Below zero = less conversion on NCI land. Band: 95% block-bootstrap interval.") +
        theme_minimal(base_size = 9)
      ff <- file.path(OUT, paste0("event_time_", run, ".png")); ggsave(ff, g, width = 7, height = 4.5, dpi = 150, bg = "white"); register_file(ff)
    }
    pt <- R[R$summary == "pre_designation", ]
    g <- ggplot(pt, aes(horizon, effect_pp)) + geom_hline(yintercept = 0, colour = "grey50") +
      geom_ribbon(aes(ymin = ci_low_pp, ymax = ci_high_pp), fill = "#c8a24a", alpha = 0.25) +
      geom_line(colour = "#8a6d1f") + geom_point(colour = "#8a6d1f") +
      labs(x = "Years before designation", y = "Difference in land under human use (pp)",
           title = sprintf("%s %s: before designation", P, run),
           subtitle = "Should stay near zero: NCI and matched land behaved alike before designation.") +
      theme_minimal(base_size = 9)
    ff <- file.path(OUT, paste0("pretrend_", run, ".png")); ggsave(ff, g, width = 7, height = 4.5, dpi = 150, bg = "white"); register_file(ff)
    ch <- R[R$summary == "cohort_by_2024" & R$outcome == "conversion", ]
    if (nrow(ch)) {
      ch$tier <- ifelse(tier[ch$cohort] <= MATCH$balance_gate, "balance good",
                 ifelse(tier[ch$cohort] <= MATCH$balance_gate_dr, "acceptable with adjustment", "over 0.25"))
      g <- ggplot(ch, aes(x = factor(cohort), y = effect_pp, colour = tier, size = nci_area_km2)) +
        geom_hline(yintercept = 0, colour = "grey50") + geom_point() +
        scale_colour_manual(values = c("balance good" = "#1f6b45", "acceptable with adjustment" = "#c8a24a",
                                       "over 0.25" = "#b2182b"), name = NULL) +
        labs(x = "Designation year (cohort)", y = "Difference in conversion by 2024 (pp)", size = "NCI km2",
             title = sprintf("%s %s: by cohort", P, run)) + theme_minimal(base_size = 9)
      ff <- file.path(OUT, paste0("cohorts_", run, ".png")); ggsave(ff, g, width = 8, height = 4.5, dpi = 150, bg = "white"); register_file(ff)
    }
    log_msg(sprintf("    done in %.1f min", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  }

  EFF <- do.call(rbind, ALL)
  write_output(EFF, file.path(OUT, "effects.csv"))
  log_msg(sprintf("\n  %s headline (5 years after designation; cohorts with >= 5 years after):", P))
  h <- EFF[EFF$summary == "headline_5yr", c("run", "outcome", "nci_area_km2", "nci_rate_pct", "counterfactual_rate_pct",
                                            "effect_pp", "ci_low_pp", "ci_high_pp", "avoided_share_pct", "avoided_km2")]
  print(h, row.names = FALSE)
  log_msg("\n  Checks (main run): placebo in time, and pre-designation gap 1, 5, 10, 15 years before:")
  ck <- EFF[EFF$run == "A_unprotected" & (EFF$summary == "placebo_in_time" |
            (EFF$summary == "pre_designation" & EFF$horizon %in% c(-1, -5, -10, -15))),
            c("summary", "horizon", "effect_pp", "ci_low_pp", "ci_high_pp")]
  print(ck, row.names = FALSE)
}
end_run()
