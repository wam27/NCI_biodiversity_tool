# =============================================================================
# 03_profile.R  -  what each zone looks like, and what each programme can test
#                                                                         (v0.1)
# -----------------------------------------------------------------------------
# What this does
#   1. Reads the Earth Engine profile CSVs (step 2), joins the parts, and checks
#      them against the profiling points made by 02a (every point once).
#   2. Adds distance to the nearest road from GRIP4 (exact point-to-line
#      distance in each programme's equal-area projection).
#   3. Derives simple variables (elevation band, forest by Hansen and by
#      MapBiomas, natural / human-use group in 1985 and 2024).
#   4. Describes each zone class, and measures how different NCI land is from
#      each comparison group (standardised difference, area-weighted).
#   5. Judges feasibility: how much forest loss and conversion there is to
#      measure, and whether Hansen can be trusted as the forest source.
#   6. Writes one programme card per programme (Markdown + figure).
#
#   Nothing here estimates any effect. The settings in PROFILE (00_config.R)
#   are for description only; the analysis forest definition is still pending.
#
# Area weighting
#   Profiling points are NOT spread in proportion to area (e.g. 2,000 points
#   for NCI land, 1,000 for umbrella-only land, whatever their size). Every
#   figure that pools zone classes therefore weights each point by
#   (area of its zone class / points in that class).
#
# Fire fixes
#   If files named fire_fix*.csv (columns pt_id, fire_months, fire_years) are
#   present in 03_covariates/profile/, their values replace the fire columns
#   for those points. Used only if the fire diagnostic requires a re-export.
#
# Outputs
#   03_covariates/profile_points_covariates.csv   every point, every variable
#   04_diagnostics/profile/blanks.csv             missing values per programme
#   04_diagnostics/profile/road_distance_check.csv
#   04_diagnostics/profile/zone_profile.csv       per zone class: medians, shares
#   04_diagnostics/profile/balance_smd.csv        NCI vs each comparison group
#   04_diagnostics/profile/forest_agreement.csv   Hansen vs MapBiomas per programme
#   04_diagnostics/profile/feasibility.csv        events to measure per zone class
#   programme_cards/P##_<slug>.md (+ figs/)       one card per programme
# =============================================================================

SCRIPT_DIR <- "Z:/NCI_2026/Scripts/Git/NCI_biodiversity_tool/base/programas_counterfactual"
source(file.path(SCRIPT_DIR, "00_config.R"))

start_run("03_profile.R")
require_decided("LU_GROUPS", "PROFILE", "LC_SOURCE_COUNTRY")

PROF_DIR <- file.path(DIR$covariates, "profile")
ZONE_DIR <- file.path(DIR$audit, "zones")
OUT      <- file.path(DIR$diagnostics, "profile")
archive_outputs(OUT, "profile")
archive_outputs(DIR$cards, "cards")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(DIR$cards, "figs"), recursive = TRUE, showWarnings = FALSE)

fmt <- function(x, d = 1) ifelse(is.na(x), "-", formatC(x, format = "f", digits = d, big.mark = ","))
md_table <- function(df) {
  df[] <- lapply(df, as.character)
  df[is.na(df)] <- "-"
  c(paste0("| ", paste(names(df), collapse = " | "), " |"),
    paste0("|", paste(rep("---", ncol(df)), collapse = "|"), "|"),
    apply(df, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |")))
}

# =============================================================================
# 1. Read and check
# =============================================================================
log_msg("\n[1] Reading the Earth Engine profiles")
files <- list.files(PROF_DIR, pattern = "^P[0-9]{2}_profile.*\\.csv$", full.names = TRUE)
if (!length(files)) stop("No P##_profile*.csv files in ", PROF_DIR, call. = FALSE)
invisible(register_inputs(list(
  profile_csvs   = PROF_DIR,
  profile_points = file.path(ZONE_DIR, "profile_points.csv"),
  zone_summary   = file.path(ZONE_DIR, "zone_summary.csv"),
  grip4          = IN$grip4_dir,
  gee_script     = file.path(SCRIPT_DIR, "gee", "02b_profile_points.js"))))

pr <- do.call(rbind, lapply(files, function(f) {
  x <- readr::read_csv(f, show_col_types = FALSE, progress = FALSE,
                       col_types = readr::cols(pt_id = "c", zone_class = "c", .default = "d"))
  x <- x[, setdiff(names(x), c("road_dist_m", "system:index", ".geo"))]   # roads come from R (D23)
  x$source_file <- basename(f)
  x
}))
log_msg(sprintf("  %d files, %d rows", length(files), nrow(pr)))
if (anyDuplicated(pr$pt_id))
  stop(sum(duplicated(pr$pt_id)), " points appear more than once (overlapping export parts?).", call. = FALSE)

zp <- readr::read_csv(file.path(ZONE_DIR, "profile_points.csv"), show_col_types = FALSE,
                      col_types = readr::cols(pt_id = "c", zone = "c", zone_class = "c",
                                              governance_type = "c", mgmt_type = "c", .default = "d"))
missing_pts <- setdiff(zp$pt_id, pr$pt_id)
extra_pts   <- setdiff(pr$pt_id, zp$pt_id)
if (length(missing_pts) || length(extra_pts))
  stop(sprintf("Profiles do not match 02a: %d points missing, %d unknown (e.g. %s).",
               length(missing_pts), length(extra_pts),
               paste(head(c(missing_pts, extra_pts), 3), collapse = ", ")), call. = FALSE)
d <- merge(zp, pr[, c("pt_id", setdiff(names(pr), names(zp)))], by = "pt_id")
chk <- merge(zp[, c("pt_id", "prog_id", "zone_class")], pr[, c("pt_id", "prog_id", "zone_class")],
             by = "pt_id", suffixes = c("", "_ee"))
if (any(chk$prog_id != chk$prog_id_ee | chk$zone_class != chk$zone_class_ee))
  stop("prog_id or zone_class differ between 02a and Earth Engine for some points.", call. = FALSE)
log_msg(sprintf("  All %d profiling points present, each once; programme and zone agree with 02a.", nrow(d)))

# The Earth Engine values belong to the coordinates that were uploaded. If 02a
# was re-run and a point moved, its values would silently describe the wrong
# place, so the current points are compared with the uploaded copy.
gee_copy <- file.path(DIR$samples, "profile_points_gee.csv")
if (!file.exists(gee_copy)) stop("Missing ", gee_copy, " (the copy uploaded to Earth Engine).", call. = FALSE)
up <- readr::read_csv(gee_copy, show_col_types = FALSE,
                      col_types = readr::cols(pt_id = "c", zone_class = "c", .default = "d"))
mv <- merge(zp[, c("pt_id", "prog_id", "longitude", "latitude")],
            up[, c("pt_id", "longitude", "latitude")], by = "pt_id", all.x = TRUE, suffixes = c("", "_up"))
mv$moved <- is.na(mv$longitude_up) | abs(mv$longitude - mv$longitude_up) > 1e-5 |
            abs(mv$latitude - mv$latitude_up) > 1e-5                     # ~1 m
if (any(mv$moved)) {
  tb <- table(mv$prog_id[mv$moved])
  stop("Profiling points differ from the copy uploaded to Earth Engine in: ",
       paste(sprintf("P%02d (%d points)", as.integer(names(tb)), as.integer(tb)), collapse = ", "),
       ". Re-export step 2 for those programmes before running 03.", call. = FALSE)
}
log_msg("  Coordinates match the copy uploaded to Earth Engine (no point has moved).")

# Optional fire fixes (see header).
fix_files <- list.files(PROF_DIR, pattern = "^fire_fix.*\\.csv$", full.names = TRUE)
if (length(fix_files)) {
  fx <- do.call(rbind, lapply(fix_files, readr::read_csv, show_col_types = FALSE,
                              col_types = readr::cols(pt_id = "c", .default = "d")))
  fx <- fx[!duplicated(fx$pt_id, fromLast = TRUE), c("pt_id", "fire_months", "fire_years")]
  i <- match(fx$pt_id, d$pt_id)
  if (anyNA(i)) stop("fire_fix files contain unknown pt_id values.", call. = FALSE)
  # Control: where 02b already had a value, the fix must give the same value.
  # A blank in the fix where 02b had a value counts as a difference.
  had <- !is.na(d$fire_months[i])
  differs <- had & (is.na(fx$fire_months) | is.na(fx$fire_years) |
                    d$fire_months[i] != fx$fire_months | d$fire_years[i] != fx$fire_years)
  differs[is.na(differs)] <- TRUE
  log_msg(sprintf("  Fire fix control: %d points had a 02b value; %d differ (%.1f%%)",
                  sum(had), sum(differs), 100 * sum(differs) / max(sum(had), 1)))
  if (sum(differs) > 0.01 * sum(had))
    stop("More than 1% of control points differ between 02b and the fire fix. ",
         "The fix is not trustworthy; fire values were not replaced.", call. = FALSE)
  # Replace only where the fix has a value; never overwrite a value with a blank.
  ok <- !is.na(fx$fire_months) & !is.na(fx$fire_years)
  d$fire_months[i[ok]] <- fx$fire_months[ok]
  d$fire_years[i[ok]]  <- fx$fire_years[ok]
  log_msg(sprintf("  Fire values filled from %s for %d points; %d still blank",
                  paste(basename(fix_files), collapse = ", "), sum(ok & !had),
                  sum(is.na(d$fire_months[i]))))
}

# The class lists in the Earth Engine script must match the confirmed table.
lu <- as.data.frame(LU_GROUPS)
lu$code <- as.integer(lu$code)
js <- readLines(file.path(SCRIPT_DIR, "gee", "02b_profile_points.js"), warn = FALSE)
js_list <- function(name) {
  k <- grep(paste0("^var ", name, "\\s*="), js)
  if (length(k) != 1) stop("Cannot find ", name, " in 02b_profile_points.js", call. = FALSE)
  txt <- ""
  repeat {
    txt <- paste(txt, sub("//.*$", "", js[k]))
    if (grepl("]", js[k], fixed = TRUE)) break
    k <- k + 1
  }
  txt <- sub("^[^[]*\\[", "", txt)
  txt <- sub("].*$", "", txt)
  sort(as.integer(regmatches(txt, gregexpr("[0-9]+", txt))[[1]]))
}
for (g in list(c("LU_NATURAL", "natural"), c("LU_HUMAN", "human_use"), c("LU_OTHER", "other"))) {
  a <- js_list(g[1]); b <- sort(lu$code[lu$applies_to == "all" & lu$group == g[2]])
  if (!identical(a, b))
    stop(g[1], " in the Earth Engine script differs from config/mapbiomas_land_use_groups.csv: ",
         paste(setdiff(union(a, b), intersect(a, b)), collapse = ", "), call. = FALSE)
}
if (any(d$lu_unmapped_years > 0, na.rm = TRUE))
  stop(sum(d$lu_unmapped_years > 0, na.rm = TRUE), " points have MapBiomas classes missing from the table.",
       call. = FALSE)
log_msg("  Earth Engine class lists match the confirmed table; no unmapped classes.")

# =============================================================================
# 2. Distance to the nearest road (GRIP4)
# =============================================================================
log_msg("\n[2] Road distance from GRIP4")
grip_dir <- file.path(DIR$inputs, "grip4")
dir.create(grip_dir, recursive = TRUE, showWarnings = FALSE)
for (z in list.files(IN$grip4_dir, pattern = "\\.zip$", full.names = TRUE)) {
  gdb <- unique(sub("/.*$", "", grep("\\.gdb/", utils::unzip(z, list = TRUE)$Name, value = TRUE)))
  if (length(gdb) && !dir.exists(file.path(grip_dir, gdb[1]))) {
    log_msg("  Unzipping ", basename(z), " (once)")
    utils::unzip(z, exdir = grip_dir)
  }
}
gdbs <- list.dirs(grip_dir, recursive = FALSE)
gdbs <- gdbs[grepl("\\.gdb$", gdbs)]
if (!length(gdbs)) stop("No GRIP4 .gdb found in ", grip_dir, call. = FALSE)

road_distance <- function(pts) {
  ll <- sf::st_as_sf(pts, coords = c("longitude", "latitude"), crs = 4326)
  bb <- sf::st_bbox(ll); w <- PROFILE$road_window_deg
  x0 <- bb[["xmin"]] - w; x1 <- bb[["xmax"]] + w; y0 <- bb[["ymin"]] - w; y1 <- bb[["ymax"]] + w
  # Window edges densified every 0.05 degrees so they stay true when projected.
  sx <- seq(x0, x1, length.out = max(2, ceiling((x1 - x0) / 0.05)))
  sy <- seq(y0, y1, length.out = max(2, ceiling((y1 - y0) / 0.05)))
  ring <- rbind(cbind(sx, y0), cbind(x1, sy[-1]), cbind(rev(sx)[-1], y1), cbind(x0, rev(sy)[-1]))
  win <- sf::st_sfc(sf::st_polygon(list(unname(ring))), crs = 4326)
  wkt <- sf::st_as_text(sf::st_as_sfc(sf::st_bbox(win)))
  roads <- do.call(c, lapply(gdbs, function(g) {
    lyr <- sf::st_layers(g)$name[1]
    sf::st_geometry(sf::st_read(g, layer = lyr, wkt_filter = wkt, quiet = TRUE))
  }))
  out <- data.frame(pt_id = pts$pt_id, road_dist_km = NA_real_, road_uncertain = TRUE,
                    stringsAsFactors = FALSE)
  if (!length(roads)) return(list(d = out, n_roads = 0))
  crs <- local_laea(ll)
  p <- sf::st_transform(ll, crs)
  r <- sf::st_transform(roads, crs)
  nn <- sf::st_nearest_feature(p, r)
  dist <- as.numeric(sf::st_distance(p, r[nn], by_element = TRUE))
  # The nearest road found is certain only if it is closer than the edge of the
  # window searched; otherwise a nearer road could lie outside the window.
  edge <- sf::st_boundary(sf::st_transform(win, crs))
  margin <- as.numeric(sf::st_distance(p, edge))
  out$road_dist_km  <- dist / 1000
  out$road_uncertain <- dist > margin
  list(d = out, n_roads = length(r))
}

rd_all <- list(); rd_chk <- list()
for (p in sort(unique(d$prog_id))) {
  t0 <- Sys.time()
  r <- tryCatch(road_distance(d[d$prog_id == p, c("pt_id", "longitude", "latitude")]),
                error = function(e) { log_msg("  P", sprintf("%02d", p), " FAILED: ", conditionMessage(e)); NULL })
  if (is.null(r)) next
  rd_all[[as.character(p)]] <- r$d
  rd_chk[[as.character(p)]] <- data.frame(
    prog_id = p, roads_read = r$n_roads, points = nrow(r$d),
    median_km = round(stats::median(r$d$road_dist_km, na.rm = TRUE), 2),
    max_km = round(max(r$d$road_dist_km, na.rm = TRUE), 1),
    uncertain_points = sum(r$d$road_uncertain), stringsAsFactors = FALSE)
  log_msg(sprintf("  P%02d: %s road segments, median %.1f km, %d uncertain (%.0f s)",
                  p, format(r$n_roads, big.mark = ","), stats::median(r$d$road_dist_km, na.rm = TRUE),
                  sum(r$d$road_uncertain), as.numeric(difftime(Sys.time(), t0, units = "secs"))))
}
rd <- do.call(rbind, rd_all)
d <- merge(d, rd, by = "pt_id", all.x = TRUE)
write_output(do.call(rbind, rd_chk), file.path(OUT, "road_distance_check.csv"))

# =============================================================================
# 3. Derived variables
# =============================================================================
log_msg("\n[3] Derived variables")
d$elev_band <- cut(d$elev_m, breaks = seq(-500, 7000, by = PROFILE$elev_band_m),
                   right = FALSE, dig.lab = 5)
observed <- !is.na(d$datamask) & d$datamask == 1
for (th in PROFILE$hansen_thresholds)
  d[[paste0("hansen_forest", th)]] <- ifelse(observed, d$treecover2000 >= th, NA)
d$loss_any    <- ifelse(observed, d$lossyear > 0, NA)
d$loss_recent <- ifelse(observed, d$lossyear >= PROFILE$recent_from - 2000, NA)

d$lc_country <- unname(LC_SOURCE_COUNTRY[as.character(d$lc_source)])
base_lu <- lu[lu$applies_to == "all", ]
override_lu <- lu[lu$applies_to != "all", ]
group_of <- function(code, country) {
  g <- base_lu$group[match(code, base_lu$code)]
  for (i in seq_len(nrow(override_lu))) {
    hit <- !is.na(code) & code == override_lu$code[i] & !is.na(country) & country == override_lu$applies_to[i]
    g[hit] <- override_lu$group[i]
  }
  g
}
d$lu_1985 <- group_of(d$lc_1985, d$lc_country)
d$lu_2024 <- group_of(d$lc_2024, d$lc_country)
d$mb_forest2000    <- ifelse(is.na(d$lc_2000), NA, d$lc_2000 %in% PROFILE$forest_classes)
d$natural_to_human <- ifelse(is.na(d$lu_1985) | is.na(d$lu_2024), NA,
                             d$lu_1985 == "natural" & d$lu_2024 == "human_use")
d$any_switch <- d$lu_switches > 0
d$fire_any   <- d$fire_years > 0
d$pop_change <- d$pop_km2_2020 - d$pop_km2_2000

# Area weight of each point: area of its zone class / points in that class.
zs <- readr::read_csv(file.path(ZONE_DIR, "zone_summary.csv"), show_col_types = FALSE)
npts <- stats::aggregate(pt_id ~ prog_id + zone_class, data = d, FUN = length)
names(npts)[3] <- "n_points"
zs <- merge(zs, npts, by = c("prog_id", "zone_class"), all.x = TRUE)
d <- merge(d, zs[, c("prog_id", "zone_class", "area_km2", "n_points")], by = c("prog_id", "zone_class"))
d$w <- d$area_km2 / d$n_points
d <- d[order(d$pt_id), ]
write_output(d, file.path(DIR$covariates, "profile_points_covariates.csv"))

# =============================================================================
# 4. Blanks, zone profiles, balance, forest agreement, feasibility
# =============================================================================
log_msg("\n[4] Summaries")
VARS <- c("elev_m", "slope_deg", "treecover2000", "lossyear", "lc_2024", "lu_human_years",
          "fire_years", "pop_km2_2020", "travel_min", "road_dist_km")
blanks <- do.call(rbind, lapply(split(d, d$prog_id), function(g) data.frame(
  prog_id = g$prog_id[1], variable = VARS,
  n_blank = vapply(VARS, function(v) sum(is.na(g[[v]])), integer(1)),
  pct_blank = round(100 * vapply(VARS, function(v) mean(is.na(g[[v]])), numeric(1)), 1),
  stringsAsFactors = FALSE)))
write_output(blanks, file.path(OUT, "blanks.csv"))

wmean <- function(x, w) { k <- !is.na(x) & !is.na(w); if (!any(k)) NA_real_ else sum(x[k] * w[k]) / sum(w[k]) }
wvar  <- function(x, w) { k <- !is.na(x) & !is.na(w); if (sum(k) < 2) NA_real_ else {
  m <- sum(x[k] * w[k]) / sum(w[k]); sum(w[k] * (x[k] - m)^2) / sum(w[k]) } }
q <- function(x, p) if (all(is.na(x))) NA_real_ else unname(stats::quantile(x, p, na.rm = TRUE))
share <- function(x) if (all(is.na(x))) NA_real_ else 100 * mean(x, na.rm = TRUE)

zone_profile <- do.call(rbind, lapply(split(d, list(d$prog_id, d$zone_class), drop = TRUE), function(g)
  data.frame(prog_id = g$prog_id[1], zone_class = g$zone_class[1], area_km2 = g$area_km2[1],
             points = nrow(g),
             elev_median = q(g$elev_m, .5), elev_p25 = q(g$elev_m, .25), elev_p75 = q(g$elev_m, .75),
             slope_median = q(g$slope_deg, .5),
             travel_min_median = q(g$travel_min, .5), road_km_median = q(g$road_dist_km, .5),
             pop_km2_2020_median = q(g$pop_km2_2020, .5),
             hansen_forest30_pct = share(g$hansen_forest30), hansen_forest10_pct = share(g$hansen_forest10),
             mb_forest2000_pct = share(g$mb_forest2000),
             loss_any_pct = share(g$loss_any), loss_recent_pct = share(g$loss_recent),
             natural_1985_pct = share(g$lu_1985 == "natural"), human_2024_pct = share(g$lu_2024 == "human_use"),
             natural_to_human_pct = share(g$natural_to_human), any_switch_pct = share(g$any_switch),
             fire_any_pct = share(g$fire_any), stringsAsFactors = FALSE)))
zone_profile <- zone_profile[order(zone_profile$prog_id, zone_profile$zone_class), ]
num <- vapply(zone_profile, is.numeric, logical(1)) & !names(zone_profile) %in% c("prog_id", "points")
zone_profile[num] <- lapply(zone_profile[num], round, 2)
write_output(zone_profile, file.path(OUT, "zone_profile.csv"))

# Balance: NCI (all NCI classes, area-weighted) vs each comparison group.
BAL_VARS <- list(elevation_m = function(g) g$elev_m, slope_deg = function(g) g$slope_deg,
                 log_travel_min = function(g) log1p(g$travel_min),
                 log_road_km = function(g) log1p(g$road_dist_km),
                 log_pop_2000 = function(g) log1p(g$pop_km2_2000),
                 tree_cover_2000 = function(g) g$treecover2000,
                 human_use_years = function(g) g$lu_human_years,
                 fire_years = function(g) g$fire_years)
smd <- function(a, wa, b, wb) {
  s <- sqrt((wvar(a, wa) + wvar(b, wb)) / 2)
  if (is.na(s) || s == 0) NA_real_ else (wmean(a, wa) - wmean(b, wb)) / s
}
balance <- do.call(rbind, lapply(split(d, d$prog_id), function(g) {
  t <- g[g$zone == "nci", ]
  if (!nrow(t)) return(NULL)
  comps <- c(list(unprotected = g[g$zone == "unprotected", ],
                  all_other_official = g[g$zone == "other_official", ]),
             split(g[g$zone == "other_official", ], g$zone_class[g$zone == "other_official"]))
  comps <- comps[vapply(comps, nrow, integer(1)) > 0]
  do.call(rbind, lapply(names(comps), function(cn) {
    cc <- comps[[cn]]
    do.call(rbind, lapply(names(BAL_VARS), function(v) {
      a <- BAL_VARS[[v]](t); b <- BAL_VARS[[v]](cc)
      s <- smd(a, t$w, b, cc$w)
      data.frame(prog_id = g$prog_id[1], comparison = cn, variable = v,
                 mean_nci = round(wmean(a, t$w), 2), mean_comparison = round(wmean(b, cc$w), 2),
                 smd = round(s, 2),
                 flag = ifelse(is.na(s), "", ifelse(abs(s) > PROFILE$smd_large, "LARGE",
                               ifelse(abs(s) > PROFILE$smd_notable, "notable", ""))),
                 stringsAsFactors = FALSE)
    }))
  }))
}))
write_output(balance, file.path(OUT, "balance_smd.csv"))

# Hansen vs MapBiomas, per programme (area-weighted).
forest_agreement <- do.call(rbind, lapply(split(d, d$prog_id), function(g) {
  k <- !is.na(g$mb_forest2000) & !is.na(g$hansen_forest30)
  g <- g[k, ]
  pw <- function(x) 100 * sum(g$w[x]) / sum(g$w)
  mb <- g$mb_forest2000
  data.frame(prog_id = g$prog_id[1], points = nrow(g),
             mapbiomas_forest_pct = round(pw(mb), 1),
             hansen30_forest_pct = round(pw(g$hansen_forest30), 1),
             hansen10_forest_pct = round(pw(g$hansen_forest10), 1),
             mb_forest_missed_by_hansen30_pct = round(100 * sum(g$w[mb & !g$hansen_forest30]) / sum(g$w[mb]), 1),
             mb_forest_missed_by_hansen10_pct = round(100 * sum(g$w[mb & !g$hansen_forest10]) / sum(g$w[mb]), 1),
             hansen30_not_mb_forest_pct = round(100 * sum(g$w[g$hansen_forest30 & !mb]) / sum(g$w[g$hansen_forest30]), 1),
             stringsAsFactors = FALSE)
}))
forest_agreement$hansen_flag <- ifelse(forest_agreement$mb_forest_missed_by_hansen30_pct > PROFILE$hansen_miss_flag,
                                       "Hansen (30%) misses much MapBiomas forest", "")
write_output(forest_agreement, file.path(OUT, "forest_agreement.csv"))

# Feasibility: events in the sample and estimated area, per zone class.
wilson <- function(x, n) {
  if (n == 0) return(c(NA, NA)); z <- 1.96; p <- x / n
  c((p + z^2 / (2 * n) - z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))) / (1 + z^2 / n),
    (p + z^2 / (2 * n) + z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))) / (1 + z^2 / n))
}
feasibility <- do.call(rbind, lapply(split(d, list(d$prog_id, d$zone_class), drop = TRUE), function(g) {
  nl <- sum(!is.na(g$loss_any)); xl <- sum(g$loss_any, na.rm = TRUE)
  nc <- sum(!is.na(g$natural_to_human)); xc <- sum(g$natural_to_human, na.rm = TRUE)
  cil <- wilson(xl, nl)
  data.frame(prog_id = g$prog_id[1], zone = g$zone[1], zone_class = g$zone_class[1],
             area_km2 = round(g$area_km2[1], 1), points = nrow(g),
             loss_points = xl, loss_pct = round(100 * xl / max(nl, 1), 2),
             loss_pct_low = round(100 * cil[1], 2), loss_pct_high = round(100 * cil[2], 2),
             est_loss_km2 = round(g$area_km2[1] * xl / max(nl, 1), 1),
             conversion_points = xc, est_conversion_km2 = round(g$area_km2[1] * xc / max(nc, 1), 1),
             switch_points = sum(g$any_switch, na.rm = TRUE),
             enough_loss_events = xl >= PROFILE$min_events,
             enough_conversion_events = xc >= PROFILE$min_events, stringsAsFactors = FALSE)
}))
feasibility <- feasibility[order(feasibility$prog_id, feasibility$zone_class), ]
write_output(feasibility, file.path(OUT, "feasibility.csv"))

# =============================================================================
# 5. Programme cards
# =============================================================================
log_msg("\n[5] Programme cards")
prog <- sf::st_drop_geometry(sf::st_read(IN$programmes, quiet = TRUE))
prog_name <- setNames(as.character(prog[[PROG_FIELDS$name]]), as.integer(prog[[PROG_FIELDS$id]]))
ZLAB <- c(nci_specific = "NCI unit", nci_umbrella_only = "NCI, umbrella only",
          official_national_state = "Official: national", official_subnational_state = "Official: sub-national",
          official_community = "Official: community", official_private = "Official: private",
          official_water_protection = "Official: water protection", unprotected = "Unprotected")
zlab <- function(x) ifelse(x %in% names(ZLAB), ZLAB[x], x)

for (p in sort(unique(d$prog_id))) {
  g    <- d[d$prog_id == p, ]
  slug <- zs$slug[zs$prog_id == p][1]
  zsp  <- zs[zs$prog_id == p, ]
  zpp  <- zone_profile[zone_profile$prog_id == p, ]
  fa   <- forest_agreement[forest_agreement$prog_id == p, ]
  fe   <- feasibility[feasibility$prog_id == p, ]
  bl   <- balance[balance$prog_id == p, ]
  bk   <- blanks[blanks$prog_id == p & blanks$pct_blank > 0, ]
  rc   <- rd_chk[[as.character(p)]]

  # Figure: key variables by zone class.
  fig <- file.path(DIR$cards, "figs", paste0(slug, "_profile.png"))
  long <- rbind(
    data.frame(zone_class = g$zone_class, variable = "Elevation (m)", value = g$elev_m),
    data.frame(zone_class = g$zone_class, variable = "Slope (degrees)", value = g$slope_deg),
    data.frame(zone_class = g$zone_class, variable = "Travel time to city (min, log scale)", value = g$travel_min),
    data.frame(zone_class = g$zone_class, variable = "Distance to road (km, log scale)", value = g$road_dist_km),
    data.frame(zone_class = g$zone_class, variable = "People per km2 2020 (log scale)", value = g$pop_km2_2020),
    data.frame(zone_class = g$zone_class, variable = "Years under human use (of 40)", value = g$lu_human_years))
  logv <- grepl("log scale", long$variable)
  long$value[logv] <- log10(pmax(long$value[logv], 0) + 1)
  long$zone_class <- factor(zlab(long$zone_class), levels = zlab(names(ZLAB)))
  pl <- ggplot(long[!is.na(long$value), ], aes(x = zone_class, y = value)) +
    geom_boxplot(outlier.size = 0.3, fill = "grey90") +
    facet_wrap(~ variable, scales = "free_y", ncol = 2) +
    labs(x = NULL, y = NULL, title = sprintf("P%02d %s: what the land looks like, by zone", p, prog_name[as.character(p)]),
         caption = "Log-scale panels show log10(value + 1). Profiling sample from step 2.") +
    theme_minimal(base_size = 9) + theme(axis.text.x = element_text(angle = 30, hjust = 1))
  ggsave(fig, pl, width = 8, height = 8, dpi = 150, bg = "white")
  register_file(fig)

  # Designation types of NCI land (from the zones GeoPackage, attributes only).
  des <- tryCatch({
    z <- sf::st_drop_geometry(sf::st_read(file.path(ZONE_DIR, "gpkg", paste0(slug, "_zones.gpkg")),
                                          layer = "zones", quiet = TRUE))
    z <- z[z$zone == "nci", ]
    a <- stats::aggregate(area_km2 ~ designation_type, data = z, FUN = sum)
    a[order(-a$area_km2), ]
  }, error = function(e) NULL)

  # Automatic flags.
  flags <- character(0)
  if (nrow(fa) && isTRUE(fa$mb_forest_missed_by_hansen30_pct > PROFILE$hansen_miss_flag))
    flags <- c(flags, sprintf("Hansen at 30%% canopy misses %s%% of the forest MapBiomas maps (%s%% at 10%%). Hansen alone is not a reliable forest source here.",
                              fmt(fa$mb_forest_missed_by_hansen30_pct), fmt(fa$mb_forest_missed_by_hansen10_pct)))
  lg <- bl[bl$comparison == "unprotected" & bl$flag == "LARGE", ]
  if (nrow(lg))
    flags <- c(flags, sprintf("NCI land differs strongly from unprotected land in: %s. A plain comparison would be unfair; matching must correct for these.",
                              paste(lg$variable, collapse = ", ")))
  nci_loss <- sum(fe$loss_points[fe$zone == "nci"]); nci_conv <- sum(fe$conversion_points[fe$zone == "nci"])
  if (nci_loss < PROFILE$min_events)
    flags <- c(flags, sprintf("Only %d forest-loss points on NCI land in the sample (threshold %d): an effect on Hansen loss may be undetectable.",
                              nci_loss, PROFILE$min_events))
  if (nci_conv < PROFILE$min_events)
    flags <- c(flags, sprintf("Only %d natural-to-human-use points on NCI land in the sample (threshold %d).",
                              nci_conv, PROFILE$min_events))
  if (nrow(bk) && any(bk$pct_blank > 5))
    flags <- c(flags, sprintf("Missing values above 5%%: %s.",
                              paste(sprintf("%s (%s%%)", bk$variable[bk$pct_blank > 5], fmt(bk$pct_blank[bk$pct_blank > 5])), collapse = ", ")))
  if (!is.null(rc) && rc$uncertain_points > 0)
    flags <- c(flags, sprintf("%d points have an uncertain road distance (nearest road may lie beyond the search window).", rc$uncertain_points))
  nci_pct <- sum(zsp$pct_of_programme[zsp$zone == "nci"])
  if (nci_pct < 5)
    flags <- c(flags, sprintf("NCI covers only %s%% of the programme.", fmt(nci_pct)))
  if (!length(flags)) flags <- "No automatic flags."

  zt <- data.frame(Zone = zlab(zsp$zone_class), `Area (km2)` = fmt(zsp$area_km2),
                   `% of programme` = fmt(zsp$pct_of_programme, 2), `Profile points` = zsp$n_points,
                   check.names = FALSE)
  pt <- data.frame(Zone = zlab(zpp$zone_class), `Elevation median (m)` = fmt(zpp$elev_median, 0),
                   `Slope median (deg)` = fmt(zpp$slope_median), `Travel median (min)` = fmt(zpp$travel_min_median, 0),
                   `Road median (km)` = fmt(zpp$road_km_median), `People/km2 2020` = fmt(zpp$pop_km2_2020_median),
                   `Hansen forest >=30% (%)` = fmt(zpp$hansen_forest30_pct), `MapBiomas forest 2000 (%)` = fmt(zpp$mb_forest2000_pct),
                   `Burned at least once (%)` = fmt(zpp$fire_any_pct), check.names = FALSE)
  bw <- bl[bl$comparison %in% c("unprotected", "all_other_official"), ]
  bt <- if (nrow(bw)) {
    x <- reshape(bw[, c("comparison", "variable", "smd")], idvar = "variable", timevar = "comparison", direction = "wide")
    names(x) <- sub("^smd\\.", "NCI vs ", names(x)); x
  } else data.frame(note = "no comparison groups")
  ft <- data.frame(Zone = zlab(fe$zone_class), `Area (km2)` = fmt(fe$area_km2), Points = fe$points,
                   `Loss points` = fe$loss_points,
                   `Loss 2001-24 (%, 95% CI)` = sprintf("%s (%s-%s)", fmt(fe$loss_pct, 2), fmt(fe$loss_pct_low, 2), fmt(fe$loss_pct_high, 2)),
                   `Est. loss (km2)` = fmt(fe$est_loss_km2), `Conversion points` = fe$conversion_points,
                   `Est. conversion (km2)` = fmt(fe$est_conversion_km2), check.names = FALSE)

  card <- c(
    sprintf("# P%02d %s", p, prog_name[as.character(p)]), "",
    sprintf("Programme card generated by `03_profile.R` (run %s, config %s). Every number is computed; do not edit by hand.",
            .RUN$id, CONFIG_VERSION), "",
    "Purpose: describe the land in each zone and judge which questions this programme can answer. No effect is estimated here.", "",
    "## 1. Zones", "", md_table(zt), "",
    sprintf("![Zone map](../01_audit/zones/maps/%s_zones.png)", slug), "",
    "## 2. NCI land by designation type", "",
    if (!is.null(des) && nrow(des)) md_table(data.frame(`Designation type` = des$designation_type,
                                                         `Area (km2)` = fmt(des$area_km2), check.names = FALSE))
    else "Not available.", "",
    "## 3. What the land looks like", "",
    "Medians per zone class (half the points are above, half below).", "", md_table(pt), "",
    sprintf("![Profile](figs/%s_profile.png)", slug), "",
    "## 4. How different is NCI land from the comparison land?", "",
    sprintf("Standardised difference (area-weighted). Around 0 = similar; beyond +/-%s = notable; beyond +/-%s = large (a plain comparison would be unfair). Positive = higher on NCI land.",
            PROFILE$smd_notable, PROFILE$smd_large), "",
    md_table(bt), "",
    "## 5. Forest: Hansen vs MapBiomas", "",
    if (nrow(fa)) c(
      sprintf("- MapBiomas forest in 2000: %s%% of the programme; Hansen tree cover >=30%%: %s%%; >=10%%: %s%%.",
              fmt(fa$mapbiomas_forest_pct), fmt(fa$hansen30_forest_pct), fmt(fa$hansen10_forest_pct)),
      sprintf("- Of the land MapBiomas calls forest, Hansen misses %s%% at 30%% canopy and %s%% at 10%%.",
              fmt(fa$mb_forest_missed_by_hansen30_pct), fmt(fa$mb_forest_missed_by_hansen10_pct)),
      sprintf("- Of the land Hansen calls forest (30%%), %s%% is not forest in MapBiomas (often mosaic of uses or shrubland).",
              fmt(fa$hansen30_not_mb_forest_pct))) else "Not available.", "",
    "## 6. Events to measure (2001-2024 forest loss; 1985-2024 natural to human use)", "",
    md_table(ft), "",
    sprintf("A zone needs at least %d event points in the sample for a credible test (D25).", PROFILE$min_events), "",
    "## 7. Automatic flags", "", paste("-", flags), "",
    "## 8. Decisions this card informs", "",
    "- Forest definition and land-cover source for this programme (P3, P4)",
    "- Analysis years (P5) and outcomes in scope (P6)",
    "- Which comparisons to run: NCI vs unprotected, vs other official land, by type (P7, P8)",
    "- Cross-border land, where relevant (P9)", "")
  cf <- file.path(DIR$cards, paste0(slug, ".md"))
  writeLines(card, cf, useBytes = TRUE)
  register_file(cf)
  log_msg(sprintf("  P%02d card: %d flag(s)", p, if (identical(flags, "No automatic flags.")) 0L else length(flags)))
}

# =============================================================================
# 6. Summary
# =============================================================================
log_msg("\n=================================== SUMMARY ===================================")
log_msg("Hansen vs MapBiomas (area-weighted, % of MapBiomas forest that Hansen misses):")
print(forest_agreement[, c("prog_id", "mapbiomas_forest_pct", "hansen30_forest_pct",
                           "mb_forest_missed_by_hansen30_pct", "mb_forest_missed_by_hansen10_pct")], row.names = FALSE)
log_msg("\nForest-loss and conversion points on NCI land vs unprotected land:")
s <- feasibility[feasibility$zone %in% c("nci", "unprotected"), ]
s <- stats::aggregate(cbind(loss_points, conversion_points) ~ prog_id + zone, data = s, FUN = sum)
print(reshape(s, idvar = "prog_id", timevar = "zone", direction = "wide"), row.names = FALSE)
log_msg("\nLarge differences, NCI vs unprotected (|SMD| > ", PROFILE$smd_large, "):")
lg <- balance[balance$comparison == "unprotected" & balance$flag == "LARGE", ]
if (nrow(lg)) print(stats::aggregate(variable ~ prog_id, data = lg, FUN = paste, collapse = ", "), row.names = FALSE)
log_msg("\nBlanks above 1%:")
b <- blanks[blanks$pct_blank > 1, ]
if (nrow(b)) print(b, row.names = FALSE) else log_msg("  none")
log_msg(sprintf("\nCards written to %s", DIR$cards))
end_run()
