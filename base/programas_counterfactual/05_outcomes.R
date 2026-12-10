# =============================================================================
# 05_outcomes.R  -  outcomes and pressure layers per analysis point     (v0.2)
# v0.2: class 21 sensitivity = stricter persistence (D45), replacing "21 as natural".
# -----------------------------------------------------------------------------
# Step 3 of ANALYSIS_PLAN.md (D44). One programme at a time (RUN_PROGRAMMES).
#
# What this does
#   1. Reads the Earth Engine parts (E1 static, E2 land cover, E3 forest, E4 fire)
#      and checks them against the analysis sample: all parts present, every
#      point exactly once per task, no unknown points.
#   2. Country of each point from its MapBiomas map (D34). In P2, P3 and P5,
#      points outside the programme's main country are dropped (D31). Points
#      with no MapBiomas value are dropped. Both are counted.
#   3. Pressure layers: distance to the nearest GRIP4 road; Peru mining claims
#      (GEOCATMIN: filing year of the first claim covering the point, with and
#      without expired claims; D39); RAISG 2025-26 snapshot flags (mining
#      concession, oil block, recorded illegal mining) - descriptive only.
#   4. Outcomes from the yearly MapBiomas series 1985-2024:
#        lu_seq        one letter per year: N natural, H human use, O other
#        eco_seq       one letter per year: F forest, G grassland/paramo,
#                      S shrubland, X other natural, H human use, O other
#        conv_year     first year natural land turns to human use and stays so
#                      for >= OUTCOME$persistence_years consecutive years (D27);
#                      "other" years (water, cloud...) are skipped when looking
#                      back for the last state
#        conv_driver   what replaced natural land (driver group of that year's class)
#        conv_year_final    sensitivity: natural before, human use in 2024
#        conv_year_c21strict sensitivity (D45): as the main rule, but a conversion
#                      to class 21 (mosaic of agriculture and pasture) must last
#                      >= OUTCOME$persistence_years_c21 consecutive years
#        rec_year      recovery: >= 3 years of human use, then >= 3 years natural
#        human_1985    already human use in 1985 (never "at risk")
#      plus Hansen (loss_year, forest2000_30, forest2000_10), TMF in humid
#      programmes (tmf_seq, tmf_degr_year, tmf_defor_year) and fire (fire_seq,
#      fire_years).
#   5. Sanity check: conversion (natural 1985 -> human use 2024) and Hansen loss
#      per zone class must agree with the step-2 profile within its 95% interval.
#
# Outputs in <PROJ_DIR>/03_covariates/outcomes/P##/
#   P##_points.rds       one row per point, every variable (R format; readRDS())
#   dropped.csv          points removed and why
#   outcome_rates.csv    area-weighted rates per zone class
#   pressure.csv         share of points under each pressure, per group
#   sanity_check.csv     comparison with the profile
#   blanks.csv           missing values per column
# =============================================================================

SCRIPT_DIR <- "Z:/NCI_2026/Scripts/Git/NCI_biodiversity_tool/base/programas_counterfactual"
source(file.path(SCRIPT_DIR, "00_config.R"))

if (!exists("RUN_PROGRAMMES")) RUN_PROGRAMMES <- c(4)   # or set RUN_PROGRAMMES <- c(...) in the console first

start_run("05_outcomes.R")
require_decided("LU_GROUPS", "OUTCOME", "SAMPLE", "LC_SOURCE_COUNTRY")

lu <- as.data.frame(LU_GROUPS)
lu$code <- as.integer(lu$code)
if (!all(c("driver", "ecosystem") %in% names(lu)))
  stop("config/mapbiomas_land_use_groups.csv needs 'driver' and 'ecosystem' columns (D44).", call. = FALSE)
YEARS <- OUTCOME$lc_years
NY <- length(YEARS)
K <- OUTCOME$persistence_years

prog <- read_layer(IN$programmes)
prog$prog_id <- as.integer(prog[[PROG_FIELDS$id]])
prog$slug <- sprintf("P%02d_%s", prog$prog_id, slugify(prog[[PROG_FIELDS$name]]))
pf <- readr::read_csv(file.path(DIR$covariates, "profile_points_covariates.csv"),
                      show_col_types = FALSE, guess_max = 100000)
gdbs <- grip4_gdbs()

# ---- Helpers ---------------------------------------------------------------------
read_task <- function(dir, P, task, sample_ids) {
  f <- list.files(dir, pattern = sprintf("^%s_%s_.*_part[0-9]+of[0-9]+\\.csv$", P, task), full.names = TRUE)
  if (!length(f)) stop(task, ": no files in ", dir)
  parts <- as.integer(sub(".*_part([0-9]+)of[0-9]+\\.csv$", "\\1", basename(f)))
  tot   <- unique(as.integer(sub(".*_part[0-9]+of([0-9]+)\\.csv$", "\\1", basename(f))))
  if (length(tot) != 1 || !setequal(parts, seq_len(tot)))
    stop(task, ": parts missing or mixed (found ", paste(sort(parts), collapse = ","), " of ", paste(tot, collapse = "/"), ")")
  x <- do.call(rbind, lapply(f, readr::read_csv, show_col_types = FALSE, progress = FALSE,
                             col_types = readr::cols(pt_id = "c", .default = "d")))
  if (anyDuplicated(x$pt_id)) stop(task, ": ", sum(duplicated(x$pt_id)), " duplicated points")
  miss <- setdiff(sample_ids, x$pt_id); extra <- setdiff(x$pt_id, sample_ids)
  if (length(miss) || length(extra))
    stop(task, ": ", length(miss), " sample points missing, ", length(extra), " unknown points")
  log_msg(sprintf("    %s: %d part(s), %d points", task, tot, nrow(x)))
  x
}

# Group / driver / ecosystem of every cell of a class matrix, with country overrides.
lookup_matrix <- function(M, country, field) {
  base <- lu[lu$applies_to == "all", ]
  out <- matrix(base[[field]][match(M, base$code)], nrow = nrow(M))
  ov <- lu[lu$applies_to != "all", ]
  for (i in seq_len(nrow(ov))) {
    hit <- !is.na(M) & M == ov$code[i] & matrix(country == ov$applies_to[i], nrow(M), ncol(M))
    hit[is.na(hit)] <- FALSE
    out[hit] <- ov[[field]][i]
  }
  out
}

# First year a run of K consecutive "H" starts while the last non-"O" state before it was "N".
first_conversion <- function(G) {
  n <- nrow(G); conv <- rep(NA_integer_, n); last <- rep("", n)
  for (t in seq_len(NY - K + 1)) {
    runH <- rep(TRUE, n)
    for (k in 0:(K - 1)) runH <- runH & G[, t + k] == "H"
    hit <- is.na(conv) & runH & last == "N"
    conv[hit] <- t
    upd <- G[, t] != "O"
    last[upd] <- G[upd, t]
  }
  conv
}
# Sensitivity (D45): a run whose first K years include class 21 must last K21 years.
first_conversion_strict21 <- function(G, M, K21) {
  n <- nrow(G); conv <- rep(NA_integer_, n); last <- rep("", n)
  for (t in seq_len(NY - K + 1)) {
    runH <- rep(TRUE, n); has21 <- rep(FALSE, n)
    for (k in 0:(K - 1)) { runH <- runH & G[, t + k] == "H"; has21 <- has21 | (!is.na(M[, t + k]) & M[, t + k] == 21) }
    long <- rep(t + K21 - 1 <= NY, n)
    if (t + K21 - 1 <= NY) for (k in 0:(K21 - 1)) long <- long & G[, t + k] == "H"
    hit <- is.na(conv) & runH & (!has21 | long) & last == "N"
    conv[hit] <- t
    upd <- G[, t] != "O"
    last[upd] <- G[upd, t]
  }
  conv
}
# Sensitivity: human use in the last year, natural at some point before.
final_conversion <- function(G) {
  n <- nrow(G); lastN <- rep(NA_integer_, n)
  for (t in seq_len(NY)) lastN[G[, t] == "N"] <- t
  ok <- G[, NY] == "H" & !is.na(lastN) & lastN < NY
  ifelse(ok, lastN + 1L, NA_integer_)
}
# Recovery: K years natural after a completed run of K years human use.
first_recovery <- function(G) {
  n <- nrow(G); rec <- rep(NA_integer_, n); hrun <- rep(0L, n); hadH <- rep(FALSE, n)
  for (t in seq_len(NY)) {
    if (t <= NY - K + 1) {
      runN <- rep(TRUE, n)
      for (k in 0:(K - 1)) runN <- runN & G[, t + k] == "N"
      hit <- is.na(rec) & hadH & runN
      rec[hit] <- t
    }
    hrun <- ifelse(G[, t] == "H", hrun + 1L, ifelse(G[, t] == "O", hrun, 0L))
    hadH <- hadH | hrun >= K
  }
  rec
}
seq_string <- function(M) do.call(paste0, as.data.frame(M, stringsAsFactors = FALSE))
wshare <- function(x, w) { k <- !is.na(x); if (!any(k)) NA_real_ else 100 * sum(w[k] * x[k]) / sum(w[k]) }
wilson <- function(x, n) {
  if (n == 0) return(c(NA, NA)); z <- 1.96; p <- x / n
  c((p + z^2/(2*n) - z*sqrt(p*(1-p)/n + z^2/(4*n^2))) / (1 + z^2/n),
    (p + z^2/(2*n) + z*sqrt(p*(1-p)/n + z^2/(4*n^2))) / (1 + z^2/n)) * 100
}

# =============================================================================
# Process one programme
# =============================================================================
process <- function(p) {
  P <- sprintf("P%02d", p)
  pr <- prog[prog$prog_id == p, ]
  IN_DIR <- file.path(DIR$covariates, "analysis", P)
  OUT <- file.path(DIR$covariates, "outcomes", P)
  archive_outputs(OUT, paste0("outcomes_", P))
  dir.create(OUT, recursive = TRUE, showWarnings = FALSE)

  # ---- 1. Read and check -------------------------------------------------------
  log_msg("  [1] Earth Engine parts")
  sfile <- file.path(DIR$samples, "analysis", paste0(pr$slug, "_sample.gpkg"))
  invisible(register_inputs(setNames(list(sfile, IN_DIR), c(paste0(P, "_sample"), paste0(P, "_extraction")))))
  s <- sf::st_drop_geometry(sf::st_read(sfile, layer = "sample", quiet = TRUE))
  humid <- p %in% c(1, 2, 3, 4, 6, 8)
  d <- s
  for (t in c("E1", "E2", "E3", "E4")) d <- merge(d, read_task(IN_DIR, P, t, s$pt_id), by = "pt_id")
  lc_cols <- paste0("lc_", YEARS)
  if (!all(lc_cols %in% names(d))) stop("E2 lacks some years: ", paste(setdiff(lc_cols, names(d)), collapse = ","))

  # ---- 2. Country, and points dropped -----------------------------------------
  d$country <- unname(LC_SOURCE_COUNTRY[as.character(d$lc_source)])
  drop <- data.frame(reason = character(0), group = character(0), n = integer(0))
  note_drop <- function(k, why) {
    if (any(k)) drop <<- rbind(drop, data.frame(reason = why, group = names(table(d$group[k])),
                                                n = as.integer(table(d$group[k]))))
  }
  k <- is.na(d$country); note_drop(k, "no MapBiomas value"); d <- d[!k, ]
  if (p %in% OUTCOME$clip_second_country) {
    main <- names(which.max(table(d$country[d$group == "nci"])))
    k <- d$country != main; note_drop(k, paste("outside main country", main, "(D31)")); d <- d[!k, ]
  }
  log_msg(sprintf("    %d points kept; %d dropped", nrow(d), sum(drop$n)))

  # ---- 3. Pressure layers --------------------------------------------------------
  log_msg("  [2] Pressure layers")
  rd <- road_distance_window(d[, c("pt_id", "longitude", "latitude")], gdbs, PROFILE$road_window_deg)
  d <- merge(d, rd$d, by = "pt_id")
  log_msg(sprintf("    roads: %s segments; median %.1f km; %d uncertain",
                  format(rd$n_roads, big.mark = ","), stats::median(d$road_dist_km, na.rm = TRUE),
                  sum(d$road_uncertain)))

  ll  <- sf::st_as_sf(d[, c("pt_id", "longitude", "latitude", "country")],
                      coords = c("longitude", "latitude"), crs = 4326)
  crs <- local_laea(ll)
  pl  <- sf::st_transform(ll, crs)
  win <- window_polygon(ll, 0.05)

  d$claim_first_year <- NA_integer_; d$claim_first_year_active <- NA_integer_; d$n_claims <- 0L
  if (any(d$country == "Peru")) {
    cf <- list.files(IN$geocatmin_dir, pattern = "\\.shp$", full.names = TRUE)
    cl <- do.call(rbind, lapply(cf, function(f) {
      x <- read_in_window(f, win)
      if (!nrow(x)) return(NULL)
      x <- x[grepl(OUTCOME$claim_pattern, x$D_ESTADO, ignore.case = TRUE), ]
      if (!nrow(x)) return(NULL)
      x <- sf::st_transform(x, crs)
      sf::st_sf(year = as.integer(format(as.Date(x$FEC_DENU), "%Y")),
                expired = grepl(OUTCOME$expired_pattern, x$D_ESTADO, ignore.case = TRUE),
                geometry = sf::st_geometry(x))
    }))
    if (!is.null(cl) && nrow(cl)) {
      ip <- which(d$country == "Peru")
      hit <- sf::st_intersects(pl[ip, ], cl)
      first_yr <- function(y) { y <- y[!is.na(y)]; if (length(y)) min(y) else NA_real_ }
      fy  <- vapply(hit, function(h) first_yr(cl$year[h]), numeric(1))
      fya <- vapply(hit, function(h) first_yr(cl$year[h[!cl$expired[h]]]), numeric(1))
      d$claim_first_year[ip] <- as.integer(fy); d$claim_first_year_active[ip] <- as.integer(fya)
      d$n_claims[ip] <- lengths(hit)
      log_msg(sprintf("    Peru claims: %s in window; %d Peruvian points under at least one claim",
                      format(nrow(cl), big.mark = ","), sum(d$n_claims > 0)))
    }
  }
  snap <- function(dsn, field, label) {
    x <- tryCatch(read_in_window(dsn, win), error = function(e) NULL)
    res <- rep(NA_character_, nrow(d))
    if (is.null(x) || !nrow(x)) return(res)
    x <- sf::st_transform(x, crs)
    hit <- sf::st_intersects(pl, x)
    has <- lengths(hit) > 0
    res[has] <- vapply(hit[has], function(h) paste(sort(unique(as.character(x[[field]][h]))), collapse = "; "), "")
    log_msg(sprintf("    %s: %d points inside", label, sum(has)))
    res
  }
  d$raisg_mining <- snap(IN$raisg_mining, "leyenda", "RAISG mining concessions (2025-26)")
  d$raisg_oil    <- snap(IN$raisg_oil, "leyenda", "RAISG oil blocks (2025-26)")
  d$raisg_illegal_year <- snap(IN$raisg_illegal, "fecha_situ", "RAISG illegal mining records")

  # ---- 4. Outcomes ------------------------------------------------------------------
  log_msg("  [3] Outcomes")
  M <- as.matrix(d[, lc_cols]); storage.mode(M) <- "integer"
  G   <- lookup_matrix(M, d$country, "group")
  if (anyNA(G[!is.na(M)])) stop("MapBiomas classes missing from the table: ",
                               paste(unique(M[is.na(G) & !is.na(M)]), collapse = ", "))
  L <- ifelse(G == "natural", "N", ifelse(G == "human_use", "H", "O")); L[is.na(L)] <- "O"
  eco <- lookup_matrix(M, d$country, "ecosystem")
  E <- ifelse(L == "N", c(forest = "F", grassland_paramo = "G", shrubland = "S", other_natural = "X")[eco], L)
  E[is.na(E)] <- "X"
  d$lu_seq  <- seq_string(L)
  d$eco_seq <- seq_string(E)
  d$human_1985 <- L[, 1] == "H"

  ci <- first_conversion(L)
  d$conv_year   <- ifelse(is.na(ci), NA_integer_, YEARS[ci])
  drv <- lookup_matrix(M, d$country, "driver")
  d$conv_driver <- ifelse(is.na(ci), NA_character_, drv[cbind(seq_len(nrow(d)), ifelse(is.na(ci), 1L, ci))])
  cf2 <- final_conversion(L)
  d$conv_year_final <- ifelse(is.na(cf2), NA_integer_, YEARS[cf2])
  c21 <- first_conversion_strict21(L, M, OUTCOME$persistence_years_c21)
  d$conv_year_c21strict <- ifelse(is.na(c21), NA_integer_, YEARS[c21])
  ri <- first_recovery(L)
  d$rec_year <- ifelse(is.na(ri), NA_integer_, YEARS[ri])

  observed <- !is.na(d$datamask) & d$datamask == 1
  d$loss_year <- ifelse(observed & d$lossyear > 0, 2000L + as.integer(d$lossyear), NA_integer_)
  d$forest2000_30 <- ifelse(observed, d$treecover2000 >= 30, NA)
  d$forest2000_10 <- ifelse(observed, d$treecover2000 >= 10, NA)
  tmf_cols <- grep("^tmf_[0-9]{4}$", names(d), value = TRUE)
  if (humid && length(tmf_cols)) {
    TM <- as.matrix(d[, tmf_cols]); TM[is.na(TM)] <- 0
    d$tmf_seq <- seq_string(TM)
    d$tmf_degr_year  <- ifelse(d$tmf_degr_year  > 0, as.integer(d$tmf_degr_year),  NA_integer_)
    d$tmf_defor_year <- ifelse(d$tmf_defor_year > 0, as.integer(d$tmf_defor_year), NA_integer_)
    d <- d[, setdiff(names(d), tmf_cols)]
  }
  fire_cols <- grep("^fire_[0-9]{4}$", names(d), value = TRUE)
  Fm <- as.matrix(d[, fire_cols]); Fm[is.na(Fm)] <- 0
  d$fire_seq <- seq_string(Fm); d$fire_years <- rowSums(Fm > 0)
  d <- d[, setdiff(names(d), fire_cols)]
  d$w <- d$spacing_m^2 / 1e6                         # km2 each point represents (D42)

  # ---- 5. Rates, pressure, sanity check ------------------------------------------------
  d$conv_any_8524 <- L[, 1] == "N" & L[, NY] == "H"   # profile definition (natural 1985 -> human use 2024)
  rates <- do.call(rbind, lapply(split(d, d$zone_class), function(g) data.frame(
    prog_id = p, zone_class = g$zone_class[1], group = g$group[1], points = nrow(g),
    area_km2 = round(sum(g$w), 1),
    conversion_pct = round(wshare(!is.na(g$conv_year), g$w), 2),
    conversion_final_pct = round(wshare(!is.na(g$conv_year_final), g$w), 2),
    conversion_c21strict_pct = round(wshare(!is.na(g$conv_year_c21strict), g$w), 2),
    human_1985_pct = round(wshare(g$human_1985, g$w), 2),
    recovery_pct = round(wshare(!is.na(g$rec_year), g$w), 2),
    hansen_loss_pct = round(wshare(!is.na(g$loss_year), g$w), 2),
    tmf_degraded_pct = if ("tmf_degr_year" %in% names(g)) round(wshare(!is.na(g$tmf_degr_year), g$w), 2) else NA,
    fire_any_pct = round(wshare(g$fire_years > 0, g$w), 2), stringsAsFactors = FALSE)))
  write_output(rates, file.path(OUT, "outcome_rates.csv"))

  drv_tab <- as.data.frame(table(group = d$group, driver = d$conv_driver))
  drv_tab <- drv_tab[drv_tab$Freq > 0, ]
  write_output(drv_tab, file.path(OUT, "conversion_drivers.csv"))

  press <- do.call(rbind, lapply(split(d, d$group), function(g) data.frame(
    prog_id = p, group = g$group[1], points = nrow(g),
    road_km_median = round(stats::median(g$road_dist_km, na.rm = TRUE), 2),
    peru_claim_any_pct = round(100 * mean(g$n_claims > 0), 2),
    peru_claim_active_pct = round(100 * mean(!is.na(g$claim_first_year_active)), 2),
    raisg_mining_pct = round(100 * mean(!is.na(g$raisg_mining)), 2),
    raisg_oil_pct = round(100 * mean(!is.na(g$raisg_oil)), 2),
    raisg_illegal_pct = round(100 * mean(!is.na(g$raisg_illegal_year)), 2), stringsAsFactors = FALSE)))
  write_output(press, file.path(OUT, "pressure.csv"))

  san <- do.call(rbind, lapply(split(d, d$zone_class), function(g) {
    q <- pf[pf$prog_id == p & pf$zone_class == g$zone_class[1], ]
    if (!nrow(q)) return(NULL)
    xc <- sum(q$natural_to_human, na.rm = TRUE); nc <- sum(!is.na(q$natural_to_human))
    xl <- sum(q$loss_any, na.rm = TRUE); nl <- sum(!is.na(q$loss_any))
    cc <- wilson(xc, nc); cl2 <- wilson(xl, nl)
    a_c <- wshare(g$conv_any_8524, g$w); a_l <- wshare(!is.na(g$loss_year), g$w)
    data.frame(prog_id = p, zone_class = g$zone_class[1],
               conversion_pct = round(a_c, 2), profile_conversion_pct = round(100 * xc / max(nc, 1), 2),
               profile_low = round(cc[1], 2), profile_high = round(cc[2], 2),
               hansen_loss_pct = round(a_l, 2), profile_loss_pct = round(100 * xl / max(nl, 1), 2),
               profile_loss_low = round(cl2[1], 2), profile_loss_high = round(cl2[2], 2),
               check = ifelse(a_c >= cc[1] & a_c <= cc[2] & a_l >= cl2[1] & a_l <= cl2[2], "ok", "FLAG"),
               stringsAsFactors = FALSE)
  }))
  write_output(san, file.path(OUT, "sanity_check.csv"))

  bl <- vapply(d, function(x) sum(is.na(x)), integer(1))
  bl <- bl[!names(bl) %in% c("conv_year", "conv_driver", "conv_year_final", "conv_year_c21strict", "rec_year",
                             "loss_year", "tmf_degr_year", "tmf_defor_year", "claim_first_year",
                             "claim_first_year_active", "raisg_mining", "raisg_oil", "raisg_illegal_year",
                             "pa_name", "unit_id", "unit_name", "unit_year", "designation_type",
                             "governance_type", "nci_category", "stack_depth")]
  write_output(data.frame(column = names(bl), blanks = as.integer(bl), pct = round(100 * bl / nrow(d), 3)),
               file.path(OUT, "blanks.csv"))
  write_output(drop, file.path(OUT, "dropped.csv"))

  rf <- file.path(OUT, paste0(P, "_points.rds"))
  saveRDS(d, rf)
  register_file(rf, nrow(d))

  log_msg("  Outcome rates by zone class (area-weighted %):")
  print(rates[, c("zone_class", "points", "conversion_pct", "conversion_final_pct", "conversion_c21strict_pct",
                  "hansen_loss_pct", "tmf_degraded_pct", "fire_any_pct", "recovery_pct")], row.names = FALSE)
  log_msg("  Sanity check against the profile:")
  print(san[, c("zone_class", "conversion_pct", "profile_low", "profile_high",
                "hansen_loss_pct", "profile_loss_low", "profile_loss_high", "check")], row.names = FALSE)
  log_msg("  Pressure by group:"); print(press[, -1], row.names = FALSE)
  big <- bl[bl > 0.01 * nrow(d)]
  if (length(big)) log_msg("  Columns with > 1% blanks: ", paste(names(big), collapse = ", "))
  invisible(TRUE)
}

# =============================================================================
for (p in RUN_PROGRAMMES) {
  log_msg(sprintf("\n================ P%02d ================", p))
  tryCatch(process(p), error = function(e) log_msg("  FAILED: ", conditionMessage(e)))
}
end_run()
