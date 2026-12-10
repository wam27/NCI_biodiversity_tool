# =============================================================================
# R/estimation.R  -  functions shared by the estimation scripts           (v0.1)
# -----------------------------------------------------------------------------
# Used by 06_match.R, 07_estimate_A.R, 07_selection_C.R and 08_placebo_areas.R. Needs 00_config.R loaded first
# (OUTCOME). One copy only: a fix here applies to every estimate.
# =============================================================================

EST_Y0 <- min(OUTCOME$lc_years)
EST_NY <- length(OUTCOME$lc_years)
EST_K  <- OUTCOME$persistence_years
# Matching variables used for regression adjustment (doubly robust; D48).
DR_COVS <- c("elev_m", "slope_deg", "log_travel", "log_road", "log_pop", "treecover2000",
             "hist_human_years", "recent_conv", "fire_pre", "claim_pre")
# Fixed characteristics only (selection test; D36).
DR_COVS_STATIC <- c("elev_m", "slope_deg", "log_travel", "log_road", "log_pop")

# ---- Text sequences to matrices ------------------------------------------------------
seq_matrix <- function(s) do.call(rbind, strsplit(s, "", fixed = TRUE))

# ---- First qualifying conversion at or after year Y -----------------------------------
# L: n x 40 matrix of N/H/O (1985-2024); M: n x 40 class codes. Natural land in
# Y-1 is assumed (at-risk rule). A conversion = K consecutive years of human use
# after natural land ("other" years skipped when looking back); with k21, a run
# that includes class 21 must last k21 years (D45). Returns the calendar year.
conv_after <- function(L, M, Y, k21 = NULL, Y0 = EST_Y0, NY = EST_NY, K = EST_K) {
  n <- nrow(L); ev <- rep(NA_integer_, n); last <- rep("N", n)
  p0 <- Y - Y0 + 1
  if (p0 > NY) return(ev)
  if (p0 < 1) p0 <- 1
  for (t in p0:NY) {
    if (t + K - 1 <= NY) {
      run <- rep(TRUE, n); has21 <- rep(FALSE, n)
      for (k in 0:(K - 1)) { run <- run & L[, t + k] == "H"; if (!is.null(k21)) has21 <- has21 | (M[, t + k] %in% 21) }
      if (!is.null(k21)) {
        long <- rep(t + k21 - 1 <= NY, n)
        if (t + k21 - 1 <= NY) for (k in 0:(k21 - 1)) long <- long & L[, t + k] == "H"
        run <- run & (!has21 | long)
      }
      hit <- is.na(ev) & run & last == "N"
      ev[hit] <- Y0 + t - 1
    }
    upd <- L[, t] != "O"; last[upd] <- L[upd, t]
  }
  ev
}

# ---- Doubly robust fit within one cohort -------------------------------------------------
# Weighted linear regression of each column of Ym on treatment + covariates.
# Returns the treatment effect per column, the NCI (treated) rate per column,
# the treated weight total (area), residuals and the rows used.
dr_fit <- function(x, Ym, wt, covs = DR_COVS) {
  covs <- covs[covs %in% names(x)]
  covs <- covs[vapply(covs, function(v) { z <- x[[v]][wt > 0]; length(unique(z[!is.na(z)])) > 1 }, logical(1))]
  Xm <- cbind(1, treat = x$treat, as.matrix(x[, covs, drop = FALSE]))
  ok <- wt > 0 & stats::complete.cases(Xm)
  if (sum(ok & x$treat == 1) < 2 || sum(ok & x$treat == 0) < 2) return(NULL)
  f <- stats::lm.wfit(Xm[ok, , drop = FALSE], Ym[ok, , drop = FALSE], wt[ok])
  b <- f$coefficients
  eff <- unname(if (is.null(dim(b))) b[2] else b[2, ])
  tw <- wt[ok] * (x$treat[ok] == 1)
  rate_t <- unname(colSums(Ym[ok, , drop = FALSE] * tw) / sum(tw))
  list(eff = eff, rate_t = rate_t, area = sum(tw), resid = f$residuals, rows = which(ok))
}

# ---- Block bootstrap: multiplicity of each cluster in one draw ----------------------------
# NCI units and comparison blocks are resampled separately, with replacement.
draw_multiplicity <- function(is_unit) {
  f <- numeric(length(is_unit))
  for (grp in list(which(is_unit), which(!is_unit))) {
    if (!length(grp)) next
    tb <- tabulate(sample(grp, length(grp), replace = TRUE), nbins = length(is_unit))
    f[grp] <- tb[grp]
  }
  f
}

# ---- Clusters and projected coordinates for a set of points ------------------------------
add_blocks <- function(d, block_km) {
  ll <- sf::st_as_sf(d[, c("longitude", "latitude")], coords = c("longitude", "latitude"), crs = 4326)
  xy <- sf::st_coordinates(sf::st_transform(ll, local_laea(ll)))
  d$bx <- floor(xy[, 1] / (block_km * 1000)); d$by <- floor(xy[, 2] / (block_km * 1000))
  d$x_m <- xy[, 1]; d$y_m <- xy[, 2]
  d
}

# ---- Covariates measured BEFORE year Y ---------------------------------------------
pre_covariates <- function(d, Y) {
  n_pre <- Y - EST_Y0                                 # years 1985..Y-1
  pre <- substr(d$lu_seq, 1, n_pre)
  d$hist_human_years <- nchar(gsub("[^H]", "", pre))
  d$state_pre <- substr(d$lu_seq, n_pre, n_pre)
  d$eco_pre   <- substr(d$eco_seq, n_pre, n_pre)
  d$recent_conv <- as.integer(!is.na(d$conv_year) & d$conv_year >= Y - MATCH$recent_years & d$conv_year <= Y - 1)
  nf <- max(0, Y - 2001)                          # fire years 2001..Y-1
  d$fire_pre <- if (nf > 0) nchar(gsub("[^1]", "", substr(d$fire_seq, 1, nf))) else 0L
  d$claim_pre <- as.integer(!is.na(d$claim_first_year) & d$claim_first_year < Y)
  d$log_travel <- log1p(d$travel_min); d$log_road <- log1p(d$road_dist_km); d$log_pop <- log1p(d$pop_km2_2000)
  d
}

# ---- Matching (moved from 06_match.R) -------------------------------------------------------
# Area-weighted standardised difference (denominator: SD of the NCI points).
smd <- function(x, t, wt) {
  k <- !is.na(x) & wt > 0
  x <- x[k]; t <- t[k]; wt <- wt[k]
  if (!any(t == 1) || !any(t == 0)) return(NA_real_)
  m1 <- sum(wt[t == 1] * x[t == 1]) / sum(wt[t == 1]); m0 <- sum(wt[t == 0] * x[t == 0]) / sum(wt[t == 0])
  v1 <- sum(wt[t == 1] * (x[t == 1] - m1)^2) / sum(wt[t == 1])
  if (v1 <= 0) return(ifelse(abs(m1 - m0) < 1e-12, 0, NA_real_))
  (m1 - m0) / sqrt(v1)
}

# ---- Match one cohort -------------------------------------------------------------------
match_cohort <- function(dt, dc, Y, vars, exact_vars, at_risk, extra_cal = NULL) {
  dt <- pre_covariates(dt, Y); dc <- pre_covariates(dc, Y)
  if (at_risk) { dt <- dt[dt$state_pre == "N", ]; dc <- dc[dc$state_pre == "N", ] }
  if (!nrow(dt) || !nrow(dc)) return(NULL)
  dt$treat <- 1L; dc$treat <- 0L
  x <- rbind(dt, dc)
  x$cohort <- Y
  # Drop variables with no variation in this cohort; claims only where Peru is present.
  if (!any(x$country == "Peru")) vars <- setdiff(vars, "claim_pre")
  vars <- vars[vapply(vars, function(v) isTRUE(stats::sd(x[[v]], na.rm = TRUE) > 0), logical(1))]
  keep <- stats::complete.cases(x[, c(vars, exact_vars, "w")])
  x <- x[keep, ]
  ex <- exact_vars[vapply(exact_vars, function(v) length(unique(x[[v]])) > 1, logical(1))]
  # Exact strata without any comparison point cannot be matched: drop them openly.
  if (length(ex)) {
    key <- do.call(paste, c(x[ex], sep = "|"))
    ok <- key %in% key[x$treat == 0]
    x <- x[ok, ]
  }
  if (!any(x$treat == 1) || !any(x$treat == 0)) return(NULL)
  f <- stats::as.formula(paste("treat ~", paste(vars, collapse = " + ")))
  cal <- MATCH$caliper_sd                                  # on the propensity score
  if (length(extra_cal)) {                                 # optional per-variable calipers (SD units)
    ec <- extra_cal[names(extra_cal) %in% vars]
    cal <- c(cal, ec)
  }
  m <- MatchIt::matchit(f, data = x, method = "nearest", distance = "glm", link = "linear.logit",   # caliper on the logit scale
                        exact = if (length(ex)) stats::as.formula(paste("~", paste(ex, collapse = " + "))) else NULL,
                        mahvars = stats::as.formula(paste("~", paste(vars, collapse = " + "))),
                        caliper = cal, std.caliper = TRUE,
                        replace = MATCH$replace, ratio = MATCH$ratio, s.weights = ~ w)
  x$mw <- m$weights                                   # matching weights (0 = not used)
  x$pscore <- m$distance
  list(x = x, vars = vars)
}


# ---- Put cohorts on the same footing before pooling (D48) -------------------------------------
# Comparison weights rescaled per cohort so that comparison land equals matched
# NCI (treated) land; wb = the same for the unmatched "before" pool.
rescale_cohorts <- function(X) {
  X$wb <- X$w
  for (cy in unique(X$cohort)) {
    k <- X$cohort == cy; t1 <- k & X$treat == 1; t0 <- k & X$treat == 0
    a1 <- sum(X$w[t1] * X$mw[t1]); a0 <- sum(X$w[t0] * X$mw[t0])
    if (a0 > 0) X$mw[t0] <- X$mw[t0] * a1 / a0
    X$wb[t0] <- X$w[t0] * sum(X$w[t1]) / sum(X$w[t0])
  }
  X
}
