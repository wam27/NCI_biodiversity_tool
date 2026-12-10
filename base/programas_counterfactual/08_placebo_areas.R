# =============================================================================
# 08_placebo_areas.R  -  is the NCI effect unusual among look-alike areas? (v0.3)
# v0.3: remoteness-matched fakes and Holm-adjusted unit p-values (D53).
# v0.2: logistic expected-conversion model (v0.1 linear model gave negative probabilities).
# -----------------------------------------------------------------------------
# Step 8 of ANALYSIS_PLAN.md (D28, D29, D52). One programme at a time.
#
# 1. Expected conversion. For each designation cohort Y, a model is fitted on
#    UNPROTECTED land only (outside the 1 km buffer), on land natural in Y-1,
#    as a logistic model (probabilities stay between 0 and 1):
#    converted by PLACEBO$last_conf_year (>= 3 years of human use, counted from
#    Y on) ~ the matching variables at Y + country + ecosystem in Y-1.
#    Applied to any point it gives "what would be expected here without NCI".
# 2. Real statistic. For each NCI unit (most specific unit; cohorts up to
#    PLACEBO$last_conf_year): observed minus expected conversion, averaged over
#    its at-risk land (area-weighted). Programme statistic: area-weighted mean
#    over units.
# 3. Placebos. For each unit, PLACEBO$n_per_unit fake reserves of the same area
#    and designation year: compact blobs grown around a random seed point on
#    eligible unprotected land (same country, natural in Y-1), measured exactly
#    like the real unit. Taking the b-th fake of every unit gives fake programme b.
# 4. Rank. One-sided: how many fakes did as well as or better (lower
#    observed-minus-expected) than the real unit/programme. p = (1 + count) / (1 + n).
#    "Better than X of n look-alike areas" = n - count.
# Reported for (a) units/programme with >= ESTIMATE$min_years_after years after
# designation ("effect") and (b) all units up to the last confirmable year.
# Note: placebo points also help fit the expected-conversion model (in-sample),
# which pulls placebo residuals slightly towards zero; with tens of thousands of
# points per model the effect is negligible.
#
# Outputs in <PROJ_DIR>/05_results/placebo/P##/
#   placebo_units.csv, placebo_programme.csv, placebo_programme.png
# =============================================================================

SCRIPT_DIR <- "Z:/NCI_2026/Scripts/Git/NCI_biodiversity_tool/base/programas_counterfactual"
source(file.path(SCRIPT_DIR, "00_config.R"))
source(file.path(SCRIPT_DIR, "R", "estimation.R"))

if (!exists("RUN_PROGRAMMES")) RUN_PROGRAMMES <- c(4)   # or set RUN_PROGRAMMES <- c(...) in the console first

start_run("08_placebo_areas.R")
require_decided("PLACEBO", "ESTIMATE", "MATCH", "OUTCOME")
PL <- PLACEBO; E <- ESTIMATE

for (p in RUN_PROGRAMMES) {
  P <- sprintf("P%02d", p)
  log_msg(sprintf("\n================ %s ================", P))
  OUT <- file.path(DIR$results, "placebo", P)
  archive_outputs(OUT, paste0("placebo_", P)); dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
  ords <- file.path(DIR$covariates, "outcomes", P, paste0(P, "_points.rds"))
  invisible(register_inputs(setNames(list(ords), paste0(P, "_outcomes"))))
  d <- readRDS(ords)
  d <- add_blocks(d, E$block_km)                           # gives projected x_m, y_m
  units_pts <- d[d$group == "nci" & d$zone_class == "nci_specific" & !is.na(d$unit_year) &
                 d$unit_year <= PL$last_conf_year, ]
  elig_all  <- d[d$group == "unprotected" & !d$in_exclusion_buffer, ]
  cohorts <- sort(unique(units_pts$unit_year))
  set.seed(SEED + 9)

  U <- list(); FAKE <- list()
  for (Y in cohorts) {
    tr <- pre_covariates(units_pts[units_pts$unit_year == Y, ], Y)
    el <- pre_covariates(elig_all, Y)
    tr <- tr[tr$state_pre == "N", ]; el <- el[el$state_pre == "N", ]
    if (!nrow(tr) || nrow(el) < 50) { log_msg(sprintf("  cohort %d: too little land to model", Y)); next }
    outc <- function(x) {
      ev <- conv_after(seq_matrix(x$lu_seq), as.matrix(x[, paste0("lc_", OUTCOME$lc_years)]), Y)
      as.numeric(!is.na(ev) & ev <= PL$last_conf_year)
    }
    tr$y <- outc(tr); el$y <- outc(el)
    # Expected-conversion model on eligible unprotected land.
    covs <- DR_COVS[DR_COVS %in% names(el)]
    covs <- covs[vapply(covs, function(v) isTRUE(stats::sd(el[[v]], na.rm = TRUE) > 0), logical(1))]
    if (!any(el$country == "Peru")) covs <- setdiff(covs, "claim_pre")
    fac <- c("country", "eco_pre")[vapply(c("country", "eco_pre"), function(v) length(unique(el[[v]])) > 1, logical(1))]
    fml <- stats::as.formula(paste("y ~", paste(c(covs, fac), collapse = " + ")))
    el <- el[stats::complete.cases(el[, c(covs, fac, "y", "w")]), ]
    # Logistic model (v0.2): keeps every expected probability between 0 and 1
    # (the v0.1 linear model predicted negative chances in low-pressure areas).
    # quasibinomial accepts the non-integer area weights.
    mod <- suppressWarnings(stats::glm(fml, data = el, weights = w / mean(w), family = stats::quasibinomial()))
    # Real units: keep only levels the model knows (unknown ecosystem/country -> not predictable).
    for (v in fac) tr <- tr[tr[[v]] %in% unique(el[[v]]), ]
    tr <- tr[stats::complete.cases(tr[, covs]), ]
    if (!nrow(tr)) next
    tr$res <- tr$y - stats::predict(mod, newdata = tr, type = "response")
    el$res <- el$y - stats::fitted(mod)

    for (u in unique(tr$unit_id)) {
      tu <- tr[tr$unit_id == u, ]
      area <- sum(tu$w)
      main_country <- names(which.max(table(tu$country)))
      pool <- el[el$country == main_country, ]
      if (nrow(pool) < 2) next
      real <- sum(tu$w * tu$res) / area
      # Compact blobs: grow around a random seed until the unit's area is reached.
      # Two versions (v0.3, D53): seeds anywhere on eligible land, and seeds only
      # where travel time and elevation fall within the real unit's own range
      # (10th-90th percentile; widened if fewer than PL$min_matched_seeds seeds).
      blobs <- function(seeds) vapply(seq_len(PL$n_per_unit), function(b) {
        s <- seeds[sample.int(length(seeds), 1)]
        dd <- (pool$x_m - pool$x_m[s])^2 + (pool$y_m - pool$y_m[s])^2
        o <- order(dd)
        k <- which(cumsum(pool$w[o]) >= area)[1]; if (is.na(k)) k <- length(o)
        idx <- o[seq_len(k)]
        sum(pool$w[idx] * pool$res[idx]) / sum(pool$w[idx])
      }, numeric(1))
      in_range <- function(q) {
        r1 <- stats::quantile(tu$log_travel, q, na.rm = TRUE); r2 <- stats::quantile(tu$elev_m, q, na.rm = TRUE)
        which(pool$log_travel >= r1[1] & pool$log_travel <= r1[2] & pool$elev_m >= r2[1] & pool$elev_m <= r2[2])
      }
      seeds_m <- in_range(c(0.1, 0.9)); widened <- "10-90%"
      if (length(seeds_m) < PL$min_matched_seeds) { seeds_m <- in_range(c(0, 1)); widened <- "full range" }
      fakes   <- blobs(seq_len(nrow(pool)))
      fakes_m <- if (length(seeds_m) >= 1) blobs(seeds_m) else rep(NA_real_, PL$n_per_unit)
      cnt <- sum(fakes <= real); cnt_m <- sum(fakes_m <= real, na.rm = TRUE)
      U[[length(U) + 1]] <- data.frame(
        prog = P, unit_id = u, unit_name = as.character(tu$unit_name[1]), cohort = Y,
        years_after = E$last_year - Y, at_risk_points = nrow(tu), at_risk_km2 = round(area, 2),
        observed_pct = round(100 * sum(tu$w * tu$y) / area, 3),
        expected_pct = round(100 * (sum(tu$w * tu$y) / area - real), 3),
        real_stat_pp = round(100 * real, 3),
        placebo_median_pp = round(100 * stats::median(fakes), 3),
        better_than_n_of = paste(PL$n_per_unit - cnt, "of", PL$n_per_unit),
        p_one_sided = round((1 + cnt) / (1 + PL$n_per_unit), 4),
        matched_seeds = length(seeds_m), matched_seed_range = widened,
        placebo_median_matched_pp = round(100 * stats::median(fakes_m, na.rm = TRUE), 3),
        better_than_n_of_matched = paste(PL$n_per_unit - cnt_m, "of", PL$n_per_unit),
        p_one_sided_matched = round((1 + cnt_m) / (1 + PL$n_per_unit), 4),
        label = ifelse(nrow(tu) < PL$min_unit_points, "too few points for a unit-level test",
                ifelse(E$last_year - Y >= E$min_years_after, "effect", "early signal")),
        stringsAsFactors = FALSE)
      FAKE[[as.character(u)]] <- list(fakes = fakes, fakes_m = fakes_m, real = real, area = area, cohort = Y)
    }
    log_msg(sprintf("  cohort %d: %d unit(s); model on %d unprotected points", Y,
                    length(unique(tr$unit_id)), nrow(el)))
  }
  UT <- do.call(rbind, U)
  # Multiple testing (v0.3): Holm adjustment across unit-level tests with an "effect" label.
  UT$p_holm <- NA_real_; UT$p_holm_matched <- NA_real_
  k <- UT$label == "effect"
  if (any(k)) {
    UT$p_holm[k] <- round(stats::p.adjust(UT$p_one_sided[k], "holm"), 4)
    UT$p_holm_matched[k] <- round(stats::p.adjust(UT$p_one_sided_matched[k], "holm"), 4)
  }
  write_output(UT, file.path(OUT, "placebo_units.csv"))

  # Programme level: area-weighted mean over units; fake programme b = b-th fake of every unit.
  prog_test <- function(sel, label, which = "fakes") {
    if (!length(sel)) return(NULL)
    a <- vapply(sel, function(u) FAKE[[u]]$area, numeric(1))
    real <- sum(a * vapply(sel, function(u) FAKE[[u]]$real, numeric(1))) / sum(a)
    fk <- Reduce(`+`, lapply(seq_along(sel), function(i) a[i] * FAKE[[sel[i]]][[which]])) / sum(a)
    label <- paste0(label, if (which == "fakes_m") " | remoteness-matched fakes" else " | fakes anywhere")
    cnt <- sum(fk <= real)
    list(row = data.frame(prog = P, set = label, units = length(sel), at_risk_km2 = round(sum(a), 1),
                          real_stat_pp = round(100 * real, 3), placebo_median_pp = round(100 * stats::median(fk), 3),
                          placebo_p05_pp = round(100 * stats::quantile(fk, 0.05), 3),
                          better_than_n_of = paste(PL$n_per_unit - cnt, "of", PL$n_per_unit),
                          p_one_sided = round((1 + cnt) / (1 + PL$n_per_unit), 4), stringsAsFactors = FALSE),
         fk = fk, real = real)
  }
  ids <- names(FAKE)
  coh <- vapply(ids, function(u) FAKE[[u]]$cohort, numeric(1))
  sel5 <- ids[E$last_year - coh >= E$min_years_after]
  T1  <- prog_test(sel5, "units with >= 5 years after designation (effect)")
  T1m <- prog_test(sel5, "units with >= 5 years after designation (effect)", "fakes_m")
  T2  <- prog_test(ids, sprintf("all units designated up to %d", PL$last_conf_year))
  T2m <- prog_test(ids, sprintf("all units designated up to %d", PL$last_conf_year), "fakes_m")
  PT <- do.call(rbind, list(T1$row, T1m$row, T2$row, T2m$row))
  write_output(PT, file.path(OUT, "placebo_programme.csv"))

  if (!is.null(T1)) {
    hd <- rbind(data.frame(v = 100 * T1$fk, fakes = "anywhere on unprotected land"),
                data.frame(v = 100 * T1m$fk, fakes = "remoteness-matched"))
    g <- ggplot(hd, aes(v)) + facet_wrap(~ fakes, ncol = 1) +
      geom_histogram(bins = 40, fill = "grey75", colour = "white") +
      geom_vline(xintercept = 100 * T1$real, colour = "#1f6b45", linewidth = 1) +
      labs(x = "Observed minus expected conversion (percentage points)", y = "Fake programmes",
           title = sprintf("%s: real NCI units vs %d look-alike programmes", P, PL$n_per_unit),
           subtitle = sprintf("Green line = real NCI units (>= 5 years after). Better than %s (anywhere) / %s (matched).",
                              T1$row$better_than_n_of, T1m$row$better_than_n_of)) +
      theme_minimal(base_size = 9)
    ff <- file.path(OUT, "placebo_programme.png"); ggsave(ff, g, width = 7, height = 4.5, dpi = 150, bg = "white"); register_file(ff)
  }
  log_msg("\n  Programme-level placebo test:")
  print(PT[, c("set", "units", "at_risk_km2", "real_stat_pp", "placebo_median_pp", "better_than_n_of", "p_one_sided")],
        row.names = FALSE)
  log_msg("\n  Units (effect, >= 30 points), sorted by p:")
  uu <- UT[UT$label == "effect", ]
  print(uu[order(uu$p_one_sided_matched), c("unit_name", "cohort", "at_risk_km2", "observed_pct", "expected_pct",
                                    "real_stat_pp", "better_than_n_of", "p_holm", "better_than_n_of_matched",
                                    "p_holm_matched")], row.names = FALSE)
}
end_run()
