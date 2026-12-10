# =============================================================================
# 04_sample.R  -  analysis sample: a fixed grid per programme          (v0.2)
# v0.2: fixed the conversion-rate lookup (v0.1 recycled a shorter condition
#       vector, giving wrong expected events and keeping P8 at 500 m);
#       small NCI units densified to the 250 m grid (D42); each point carries
#       grid_m (grid of its ID) and spacing_m (area weight = spacing_m^2);
#       per-unit area differences of 2-5% are noted as edge effects.
# -----------------------------------------------------------------------------
# Step 1 of ANALYSIS_PLAN.md (D40, D41).
#
# What this does
#   1. Chooses the grid spacing per programme: starts from SAMPLE$spacing_m and
#      halves it (never below SAMPLE$min_spacing_m) until NCI land has at least
#      SAMPLE$min_events expected conversion events, using the step-2 profile
#      rates. A remaining shortfall is recorded, not hidden.
#   2. Lays a fixed grid in the programme's equal-area projection, shifted by a
#      recorded random offset. Point IDs come from the grid position
#      (P04_g500_x100123_y099876), so unchanged land always gives the same IDs.
#   3. Keeps ALL points on NCI land (every zone class of zone "nci", including
#      units designated 2023-2026) and, per comparison group (unprotected land;
#      national protected areas where D28/D32/D33 use them), keeps every k1-th
#      grid column and k2-th row so the group has about SAMPLE$comparison_ratio
#      points per NCI point, evenly spread. Groups with fewer keep them all.
#   4. Labels each point (zone, unit, designation year and type, ...), and gives
#      comparison points their distance to NCI land, the 1 km exclusion flag and
#      the spillover ring.
#
#   Ecosystem type is NOT known here (it comes from MapBiomas in step 2), so the
#   5:1 ratio is per comparison group; ecosystems are balanced later by exact
#   matching (D31, D41). Second-country slivers (D31) are removed in step 3,
#   when each point's country is known from MapBiomas (D34).
#
# Outputs in <PROJ_DIR>/02_samples/analysis/
#   P##_<slug>_sample.gpkg      the points (WGS84), layer "sample"
#   maps/P##_<slug>_sample.png  map (display subsample if very large)
#   gee_upload/P##_points.csv   pt_id, prog_id, longitude, latitude (no BOM)
#   feasibility.csv             spacing decision per programme
#   groups.csv                  points per programme and group
#   units.csv                   points per NCI unit, area check, flags
#   checks.csv                  automatic checks per programme
#   failures.csv
# =============================================================================

SCRIPT_DIR <- "Z:/NCI_2026/Scripts/Git/NCI_biodiversity_tool/base/programas_counterfactual"
source(file.path(SCRIPT_DIR, "00_config.R"))

start_run("04_sample.R")
require_decided("SAMPLE", "SEED")

OUT <- file.path(DIR$samples, "analysis")     # profile upload copy in 02_samples/ is left untouched
archive_outputs(OUT, "analysis_sample")
dir.create(file.path(OUT, "maps"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(OUT, "gee_upload"), recursive = TRUE, showWarnings = FALSE)
ZONE_DIR <- file.path(DIR$audit, "zones")

FAIL <- list()
fail <- function(step, item, e) {
  log_msg("    FAILED [", step, "] ", item, ": ", conditionMessage(e))
  FAIL[[length(FAIL) + 1]] <<- data.frame(step = step, item = item, error = conditionMessage(e))
  NULL
}

# =============================================================================
# 1. Inputs
# =============================================================================
log_msg("\n[1] Inputs")
invisible(register_inputs(list(
  zones_gpkg   = file.path(ZONE_DIR, "gpkg"),
  zone_summary = file.path(ZONE_DIR, "zone_summary.csv"),
  profiles     = file.path(DIR$covariates, "profile_points_covariates.csv"),
  programmes   = IN$programmes)))

prog <- read_layer(IN$programmes)
prog$prog_id <- as.integer(prog[[PROG_FIELDS$id]])
prog <- prog[order(prog$prog_id), ]
prog$slug <- sprintf("P%02d_%s", prog$prog_id, slugify(prog[[PROG_FIELDS$name]]))

pf <-readr::read_csv(file.path(DIR$covariates, "profile_points_covariates.csv"),
                      show_col_types = FALSE, guess_max = 100000)

# Expected conversion rate (share of points converted 1985-2024), area-weighted.
rate_of <- function(p, cond) {
  g <- pf[pf$prog_id == p, ]            # v0.2: filter the programme first, then the condition
  g <- g[cond(g), ]
  k <- !is.na(g$natural_to_human)
  if (!any(k)) return(NA_real_)
  sum(g$w[k] * g$natural_to_human[k]) / sum(g$w[k])
}

# =============================================================================
# 2. Sample one programme
# =============================================================================
sample_programme <- function(pr) {
  p    <- pr$prog_id
  crs  <- local_laea(pr)
  zfile <- file.path(ZONE_DIR, "gpkg", paste0(pr$slug, "_zones.gpkg"))
  z <- sf::st_transform(sf::st_read(zfile, layer = "zones", quiet = TRUE), crs)

  groups <- c("nci", "unprotected", if (p %in% SAMPLE$national_pa_programmes) "national_pa")
  z$group <- ifelse(z$zone == "nci", "nci",
             ifelse(z$zone_class == "unprotected", "unprotected",
             ifelse(z$zone_class == "official_national_state" & "national_pa" %in% groups, "national_pa", NA)))
  z <- z[!is.na(z$group), ]
  area <- setNames(vapply(groups, function(g) sum(z$area_km2[z$group == g]), numeric(1)), groups)
  if (area[["nci"]] <= 0) stop("no NCI land in this programme")

  # ---- Spacing: densify until NCI land has enough expected events -------------
  r_nci <- rate_of(p, function(g) g$zone == "nci")
  s <- unname(SAMPLE$spacing_m[as.character(p)])
  s0 <- s
  expected <- function(s) area[["nci"]] * 1e6 / s^2 * r_nci
  while (isTRUE(expected(s) < SAMPLE$min_events) && s / 2 >= SAMPLE$min_spacing_m) s <- s / 2
  feas <- data.frame(prog_id = p, slug = pr$slug, start_spacing_m = s0, spacing_m = s,
                     nci_km2 = round(area[["nci"]], 1), nci_conversion_rate_pct = round(100 * r_nci, 2),
                     expected_nci_points = round(area[["nci"]] * 1e6 / s^2),
                     expected_nci_events = round(expected(s), 1),
                     meets_event_target = isTRUE(expected(s) >= SAMPLE$min_events),
                     stringsAsFactors = FALSE)
  log_msg(sprintf("    spacing %d m (start %d m); expected NCI events %.0f%s", s, s0, expected(s),
                  if (feas$meets_event_target) "" else "  << below target, shortfall recorded"))

  # ---- Grid: fixed origin, recorded random offset ------------------------------
  set.seed(SEED + p)
  off <- stats::runif(2, 0, s)
  grid_points <- function(geom, k) {
    # Points of the global grid (offset off, spacing s) inside the bbox of geom,
    # keeping columns whose index is a multiple of k[1] and rows a multiple of k[2].
    bb <- sf::st_bbox(geom)
    i <- seq(ceiling((bb[["xmin"]] - off[1]) / s), floor((bb[["xmax"]] - off[1]) / s))
    j <- seq(ceiling((bb[["ymin"]] - off[2]) / s), floor((bb[["ymax"]] - off[2]) / s))
    i <- i[i %% k[1] == 0]; j <- j[j %% k[2] == 0]
    if (!length(i) || !length(j)) return(NULL)
    ij <- expand.grid(i = i, j = j)
    data.frame(i = ij$i, j = ij$j, x = off[1] + ij$i * s, y = off[2] + ij$j * s)
  }

  # Thinning steps (columns, rows) whose product is closest to the reduction
  # needed, without thinning below the target ratio by more than one step.
  thin_steps <- function(f) {
    if (f < 1.5) return(c(1L, 1L))
    best <- c(1L, 1L); err <- Inf
    for (ki in seq_len(ceiling(sqrt(f)) + 1)) {
      kj <- max(1L, as.integer(round(f / ki)))
      e <- abs(ki * kj - f)
      if (e < err) { err <- e; best <- c(as.integer(ki), kj) }
    }
    best
  }
  n_nci_full <- area[["nci"]] * 1e6 / s^2
  pts_all <- list(); grp_rows <- list()
  for (gname in groups) {
    zg <- z[z$group == gname, ]
    if (!nrow(zg)) next
    n_full <- area[[gname]] * 1e6 / s^2
    k <- if (gname == "nci") c(1L, 1L) else thin_steps(n_full / (SAMPLE$comparison_ratio * n_nci_full))
    cand <- grid_points(zg, k)
    if (is.null(cand)) next
    cp <- sf::st_as_sf(cand, coords = c("x", "y"), crs = crs, remove = FALSE)
    hit <- sf::st_intersects(cp, zg)
    nh <- lengths(hit)
    keep <- nh > 0
    if (!any(keep)) next
    cp <- cp[keep, ]
    j1 <- vapply(hit[keep], `[`, integer(1), 1)
    a <- sf::st_drop_geometry(zg)[j1, ]
    cp$group <- gname; cp$k_thin <- paste0(k[1], "x", k[2]); cp$n_zone_hits <- nh[keep]
    for (col in c("zone", "zone_class", "unit_id", "unit_name", "unit_year", "designation_type",
                  "governance_type", "nci_category", "stack_depth", "pa_name"))
      cp[[col]] <- if (col %in% names(a)) a[[col]] else NA
    pts_all[[gname]] <- cp
    grp_rows[[gname]] <- data.frame(prog_id = p, group = gname, area_km2 = round(area[[gname]], 1),
                                    thinning = paste0("every ", k[1], " column(s) x every ", k[2], " row(s)"),
                                    points = nrow(cp),
                                    points_per_nci_point = NA_real_, stringsAsFactors = FALSE)
  }
  pts <- do.call(rbind, unname(pts_all))
  if (is.null(pts) || !nrow(pts)) stop("no points")
  grp <- do.call(rbind, unname(grp_rows))
  pts$grid_m <- s        # grid the ID refers to
  pts$spacing_m <- s     # area each point represents (spacing^2); used as weight

  # ---- Densify small NCI units (D42) -------------------------------------------
  # Units that would get fewer than SAMPLE$min_unit_points points are sampled on
  # the finer grid (SAMPLE$min_spacing_m), nested in the main grid: same origin,
  # so main-grid nodes are fine-grid nodes too. Main-grid points already inside
  # these units are kept (their spacing_m becomes the fine spacing); fine-grid
  # points are added between them. IDs stay stable (they name their own grid).
  fs <- SAMPLE$min_spacing_m
  small <- integer(0)
  if (s > fs) {
    zn_all <- z[z$group == "nci", ]
    uids <- unique(zn_all$unit_id)
    cnt <- table(pts$unit_id[pts$group == "nci"])
    nu <- as.integer(cnt[as.character(uids)]); nu[is.na(nu)] <- 0L
    small <- uids[nu < SAMPLE$min_unit_points]
    m <- as.integer(round(s / fs))
    fine <- lapply(small, function(u) {
      zu <- zn_all[zn_all$unit_id == u, ]
      bb <- sf::st_bbox(zu)
      fi <- seq(ceiling((bb[["xmin"]] - off[1]) / fs), floor((bb[["xmax"]] - off[1]) / fs))
      fj <- seq(ceiling((bb[["ymin"]] - off[2]) / fs), floor((bb[["ymax"]] - off[2]) / fs))
      if (!length(fi) || !length(fj)) return(NULL)
      ij <- expand.grid(i = fi, j = fj)
      ij <- ij[!(ij$i %% m == 0 & ij$j %% m == 0), ]          # main-grid nodes: already sampled
      if (!nrow(ij)) return(NULL)
      cp <- sf::st_as_sf(data.frame(i = ij$i, j = ij$j, x = off[1] + ij$i * fs, y = off[2] + ij$j * fs),
                         coords = c("x", "y"), crs = crs, remove = FALSE)
      hit <- sf::st_intersects(cp, zu)
      nh <- lengths(hit); keep <- nh > 0
      if (!any(keep)) return(NULL)
      cp <- cp[keep, ]
      a <- sf::st_drop_geometry(zu)[vapply(hit[keep], `[`, integer(1), 1), ]
      cp$group <- "nci"; cp$k_thin <- "1x1"; cp$n_zone_hits <- nh[keep]
      for (col in c("zone", "zone_class", "unit_id", "unit_name", "unit_year", "designation_type",
                    "governance_type", "nci_category", "stack_depth", "pa_name"))
        cp[[col]] <- if (col %in% names(a)) a[[col]] else NA
      cp$grid_m <- fs; cp$spacing_m <- fs
      cp
    })
    fine <- do.call(rbind, Filter(Negate(is.null), fine))
    if (length(small)) {
      pts$spacing_m[pts$group == "nci" & pts$unit_id %in% small] <- fs
      if (!is.null(fine) && nrow(fine)) pts <- rbind(pts, fine[, names(pts)])
      log_msg(sprintf("    %d small unit(s) densified to %d m (+%d points)", length(small), fs,
                      if (is.null(fine)) 0L else nrow(fine)))
    }
  }
  n_nci <- sum(pts$group == "nci")
  grp$points[grp$group == "nci"] <- n_nci
  grp$points_per_nci_point <- round(grp$points / max(n_nci, 1), 2)

  # ---- Distance to NCI land, exclusion buffer, spillover rings -----------------
  pts$dist_nci_km <- 0
  comp <- pts$group != "nci"
  if (any(comp) && n_nci > 0) {
    zn <- z[z$group == "nci", ]
    nn <- sf::st_nearest_feature(pts[comp, ], zn)
    pts$dist_nci_km[comp] <- as.numeric(sf::st_distance(pts[comp, ], zn[nn, ], by_element = TRUE)) / 1000
  }
  pts$in_exclusion_buffer <- comp & pts$dist_nci_km < SAMPLE$exclusion_buffer_km
  rk <- SAMPLE$rings_km
  pts$ring <- ifelse(!comp, "nci",
              as.character(cut(pts$dist_nci_km, breaks = c(rk, Inf), right = FALSE,
                               labels = c(paste0(head(rk, -1), "-", rk[-1], " km"), paste0(">", tail(rk, 1), " km")))))

  # ---- IDs, coordinates --------------------------------------------------------
  pts$prog_id <- p
  pts$pt_id <- sprintf("P%02d_g%d_x%06d_y%06d", p, as.integer(pts$grid_m),
                       as.integer(pts$i) + 100000L, as.integer(pts$j) + 100000L)
  ll <- sf::st_coordinates(sf::st_transform(pts, 4326))
  pts$longitude <- round(ll[, 1], 6); pts$latitude <- round(ll[, 2], 6)

  # ---- Checks ------------------------------------------------------------------
  nci_area_pts <- sum(pts$spacing_m[pts$group == "nci"]^2) / 1e6
  un <- NULL
  if (n_nci > 0) {
    zn_attr <- sf::st_drop_geometry(z[z$group == "nci", ])
    zu <- stats::aggregate(area_km2 ~ unit_id, data = zn_attr, FUN = sum)
    first <- zn_attr[match(zu$unit_id, zn_attr$unit_id), ]
    zu$unit_name <- first$unit_name; zu$unit_year <- first$unit_year
    zu$designation_type <- first$designation_type; zu$zone_class <- first$zone_class
    pn <- pts[pts$group == "nci", ]
    np <- table(pn$unit_id)
    ap <- tapply(pn$spacing_m^2 / 1e6, pn$unit_id, sum)
    zu$points <- as.integer(np[as.character(zu$unit_id)]); zu$points[is.na(zu$points)] <- 0L
    zu$densified <- zu$unit_id %in% small
    zu$area_from_points_km2 <- round(as.numeric(ap[as.character(zu$unit_id)]), 2)
    zu$area_from_points_km2[is.na(zu$area_from_points_km2)] <- 0
    zu$area_diff_pct <- round(100 * (zu$area_from_points_km2 - zu$area_km2) / zu$area_km2, 2)
    # A grid over a narrow or ragged unit over- or under-counts its edges, so a
    # few % difference is expected even with hundreds of points.
    zu$area_check <- ifelse(zu$points < 400, "too few points to check",
                     ifelse(abs(zu$area_diff_pct) <= 100 * SAMPLE$area_check_tol, "ok",
                     ifelse(abs(zu$area_diff_pct) <= 100 * SAMPLE$unit_area_tol, "note: edge effect",
                            "INVESTIGATE")))
    zu$too_small_alone <- zu$points < SAMPLE$min_unit_points
    zu$years_after_2024 <- 2024 - zu$unit_year
    un <- cbind(prog_id = p, zu[order(-zu$area_km2), ])
  }
  chk <- data.frame(
    prog_id = p, spacing_m = s, total_points = nrow(pts), nci_points = n_nci,
    nci_area_km2 = round(area[["nci"]], 1), nci_area_from_points_km2 = round(nci_area_pts, 1),
    nci_area_diff_pct = round(100 * (nci_area_pts - area[["nci"]]) / area[["nci"]], 2),
    ids_unique = !anyDuplicated(pts$pt_id),
    points_on_zone_border = sum(pts$n_zone_hits > 1),
    nci_points_without_year = sum(pts$group == "nci" & is.na(pts$unit_year)),
    stringsAsFactors = FALSE)
  chk$check <- ifelse(abs(chk$nci_area_diff_pct) <= 100 * SAMPLE$area_check_tol &&
                      chk$ids_unique && chk$nci_points_without_year == 0, "ok", "INVESTIGATE")
  if (!chk$ids_unique) stop("duplicate point IDs")

  cols <- c("pt_id", "prog_id", "grid_m", "spacing_m", "i", "j", "group", "zone", "zone_class", "unit_id",
            "unit_name", "unit_year", "designation_type", "governance_type", "nci_category",
            "stack_depth", "pa_name", "dist_nci_km", "in_exclusion_buffer", "ring", "k_thin",
            "longitude", "latitude")
  pts <- sf::st_drop_geometry(pts)[, cols]          # plain table; geometry rebuilt from lon/lat
  pts$dist_nci_km <- round(pts$dist_nci_km, 3)
  list(pts = pts, feas = feas, grp = grp, units = un, chk = chk, crs = crs)
}

# ---- Map ---------------------------------------------------------------------------
sample_map <- function(res, pr, file) {
  pts <- res$pts
  if (nrow(pts) > 60000) { set.seed(SEED); pts <- pts[sort(sample(nrow(pts), 60000)), ] }
  pts <- sf::st_as_sf(pts, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)
  pp <- sf::st_transform(pr, res$crs)
  bb <- sf::st_bbox(pp); asp <- (bb[["ymax"]] - bb[["ymin"]]) / (bb[["xmax"]] - bb[["xmin"]])
  w <- 7.5; h <- min(11, max(5.5, w * asp + 2))
  pts$shown <- ifelse(pts$group == "nci", "NCI land",
               ifelse(pts$in_exclusion_buffer, "Comparison, within 1 km (excluded)",
               ifelse(pts$group == "national_pa", "Comparison: national PA", "Comparison: unprotected")))
  cols <- c("NCI land" = "#1f6b45", "Comparison: unprotected" = "#c8a24a",
            "Comparison: national PA" = "#2c5aa0", "Comparison, within 1 km (excluded)" = "#bdbdbd")
  pl <- ggplot() +
    geom_sf(data = pp, fill = "grey97", colour = "grey30", linewidth = 0.3) +
    geom_sf(data = pts, aes(colour = shown), size = 0.05, alpha = 0.6) +
    scale_colour_manual(values = cols, name = NULL) +
    coord_sf(crs = res$crs, datum = sf::st_crs(4326)) +
    guides(colour = guide_legend(override.aes = list(size = 2, alpha = 1))) +
    labs(title = sprintf("P%02d  %s", pr$prog_id, pr[[PROG_FIELDS$name]]),
         subtitle = sprintf("Analysis sample: %s points on a %d m grid%s",
                            format(nrow(res$pts), big.mark = ","), res$feas$spacing_m,
                            if (nrow(res$pts) > 60000) " (60,000 shown)" else ""),
         caption = sprintf("NCI points %s | comparison points %s",
                           format(sum(res$pts$group == "nci"), big.mark = ","),
                           format(sum(res$pts$group != "nci"), big.mark = ","))) +
    theme_minimal(base_size = 9) +
    theme(legend.position = "bottom", plot.title.position = "plot")
  ggsave(file, pl, width = w, height = h, dpi = 150, bg = "white")
  register_file(file)
}

# =============================================================================
# 3. Run every programme
# =============================================================================
log_msg("\n[2] Sampling")
R <- list(feas = list(), grp = list(), units = list(), chk = list())
for (i in seq_len(nrow(prog))) {
  pr <- prog[i, ]
  log_msg(sprintf("\n  P%02d %s", pr$prog_id, pr[[PROG_FIELDS$name]]))
  t0 <- Sys.time()
  res <- tryCatch(sample_programme(pr), error = function(e) fail("sample", pr$slug, e))
  if (is.null(res)) next
  key <- pr$slug
  R$feas[[key]] <- res$feas; R$grp[[key]] <- res$grp; R$units[[key]] <- res$units; R$chk[[key]] <- res$chk
  log_msg(sprintf("    %s points (NCI %s); area check %s%%; %s (%.0f s)",
                  format(nrow(res$pts), big.mark = ","), format(sum(res$pts$group == "nci"), big.mark = ","),
                  res$chk$nci_area_diff_pct, res$chk$check,
                  as.numeric(difftime(Sys.time(), t0, units = "secs"))))

  tryCatch({
    f <- file.path(OUT, paste0(key, "_sample.gpkg"))
    sf::st_write(sf::st_as_sf(res$pts, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE),
                 f, layer = "sample", delete_dsn = TRUE, quiet = TRUE)
    register_file(f, nrow(res$pts))
    g <- file.path(OUT, "gee_upload", sprintf("P%02d_points.csv", pr$prog_id))
    readr::write_csv(res$pts[, c("pt_id", "prog_id", "longitude", "latitude")], g)   # no BOM: Earth Engine
    register_file(g, nrow(res$pts))
  }, error = function(e) fail("write", key, e))
  tryCatch(sample_map(res, pr, file.path(OUT, "maps", paste0(key, "_sample.png"))),
           error = function(e) fail("map", key, e))
}

bind <- function(x) { x <- Filter(Negate(is.null), x); if (length(x)) do.call(rbind, unname(x)) else NULL }
tabs <- lapply(R, bind)
write_output(tabs$feas,  file.path(OUT, "feasibility.csv"))
write_output(tabs$grp,   file.path(OUT, "groups.csv"))
write_output(tabs$units, file.path(OUT, "units.csv"))
write_output(tabs$chk,   file.path(OUT, "checks.csv"))
write_output(bind(FAIL), file.path(OUT, "failures.csv"))

# =============================================================================
# 4. Summary
# =============================================================================
log_msg("\n=================================== SUMMARY ===================================")
if (!is.null(tabs$feas)) {
  log_msg("Spacing and expected NCI conversion events (target ", SAMPLE$min_events, "):")
  print(tabs$feas[, c("prog_id", "start_spacing_m", "spacing_m", "expected_nci_points",
                      "expected_nci_events", "meets_event_target")], row.names = FALSE)
}
if (!is.null(tabs$grp)) {
  log_msg("\nPoints per group:")
  w <- reshape(tabs$grp[, c("prog_id", "group", "points")], idvar = "prog_id", timevar = "group", direction = "wide")
  names(w) <- sub("^points\\.", "", names(w)); w[is.na(w)] <- 0
  w$total <- rowSums(w[, setdiff(names(w), "prog_id"), drop = FALSE])
  print(w, row.names = FALSE)
  log_msg(sprintf("Total: %s points", format(sum(w$total), big.mark = ",")))
}
if (!is.null(tabs$chk)) {
  log_msg("\nChecks:")
  print(tabs$chk[, c("prog_id", "nci_area_diff_pct", "ids_unique", "points_on_zone_border",
                     "nci_points_without_year", "check")], row.names = FALSE)
}
if (!is.null(tabs$units)) {
  u <- tabs$units
  log_msg(sprintf("\nNCI units: %d sampled; %d with fewer than %d points (too small alone); %d area checks to investigate",
                  nrow(u), sum(u$too_small_alone), SAMPLE$min_unit_points, sum(u$area_check == "INVESTIGATE")))
}
log_msg(if (length(FAIL)) sprintf("\n%d step(s) failed - see failures.csv", length(FAIL)) else "\nNo failures.")
end_run()
