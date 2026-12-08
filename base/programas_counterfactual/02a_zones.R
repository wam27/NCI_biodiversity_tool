# =============================================================================
# 02a_zones.R  -  analysis zones for every programme                    (v0.2)
# v0.2: coverage check (NCI and official pieces vs the land they were cut
#       from) and geometry-engine messages recorded in zone_accounting.csv.
# -----------------------------------------------------------------------------
# What this does
#   Cuts each programme into non-overlapping pieces of land, so that every
#   hectare belongs to exactly one zone class:
#
#     nci_specific               NCI land. Each piece carries the attributes of
#                                the most specific (smallest) NCI unit covering
#                                it, and how many NCI units overlap there (D12)
#     nci_umbrella_only          NCI land covered only by an umbrella unit (D15)
#     official_national_state    official protected land OUTSIDE NCI land, by
#     official_subnational_state management type (D13, D16). Where official
#     official_community         areas of different types overlap, the smallest
#     official_private           area's type wins (D19)
#     official_water_protection
#     unprotected                everything else in the programme
#
#   It then checks that the pieces add up to the programme area, and writes:
#   the zones, a map, summary tables, and a "profiling sample" of random points
#   per zone class for Earth Engine (step 2) to describe each zone.
#
#   Nothing here estimates any effect. It only defines where things are.
#
# Outputs in <PROJ_DIR>/01_audit/zones/
#   gpkg/P##_<slug>_zones.gpkg     the zones (WGS84), one GeoPackage per programme
#   maps/P##_<slug>_zones.png      one map per programme
#   zone_summary.csv               area and share of each zone class per programme
#   zone_accounting.csv            do the pieces add up to the programme area, and
#                                  do NCI and official pieces cover their land?
#   nci_units_by_programme.csv     per NCI unit: area covered, and area where it is
#                                  the most specific unit
#   official_overlap_effect.csv    land where official areas of different types
#                                  overlapped, and the type it was given
#   zones_by_country.csv           zone areas split by country (approximate)
#   profile_points.csv             random points per zone class, for Earth Engine
#   failures.csv                   anything that could not be computed
# =============================================================================

SCRIPT_DIR <- "Z:/NCI_2026/Scripts/Git/NCI_biodiversity_tool/base/programas_counterfactual"
source(file.path(SCRIPT_DIR, "00_config.R"))

start_run("02a_zones.R")
require_decided("NCI_FIELDS", "UMBRELLA_UNITS", "NCI_GOVERNANCE_MAP", "PA_GOVERNANCE_MAP",
                "PA_OVERLAP_RULE", "SLIVER_MIN_KM2", "PROFILE_POINTS")
if (PA_OVERLAP_RULE != "smallest_feature")
  stop("Only PA_OVERLAP_RULE = 'smallest_feature' is implemented (D19).", call. = FALSE)

OUT <- file.path(DIR$audit, "zones")
archive_outputs(OUT, "zones")
dir.create(file.path(OUT, "gpkg"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(OUT, "maps"), recursive = TRUE, showWarnings = FALSE)

FAIL <- list()
fail <- function(step, item, e) {
  msg <- conditionMessage(e)
  log_msg("    FAILED [", step, "] ", item, ": ", msg)
  FAIL[[length(FAIL) + 1]] <<- data.frame(step = step, item = item, error = msg,
                                          stringsAsFactors = FALSE)
  NULL
}
bind <- function(x) {
  x <- Filter(Negate(is.null), x)
  if (length(x)) do.call(rbind, unname(x)) else NULL
}

ZONE_COLS <- c("prog_id", "slug", "zone", "zone_class",
               "unit_id", "unit_name", "unit_country", "nci_level", "nci_governance",
               "governance_type", "nci_category", "designation_type", "unit_year",
               "pa_layer", "pa_name", "mgmt_type", "n_types", "stack_depth", "area_km2")

ZONE_COLOURS <- c(nci_specific = "#1f6b45", nci_umbrella_only = "#8cc9a0",
                  official_national_state = "#2c5aa0", official_subnational_state = "#6f9fd8",
                  official_community = "#a17cc4", official_private = "#d98c3d",
                  official_water_protection = "#3fb6c9", unprotected = "#efe6d2")
ZONE_LABELS  <- c(nci_specific = "NCI unit", nci_umbrella_only = "NCI, umbrella unit only",
                  official_national_state = "Official: national state",
                  official_subnational_state = "Official: sub-national state",
                  official_community = "Official: community / indigenous",
                  official_private = "Official: private",
                  official_water_protection = "Official: water protection",
                  unprotected = "Unprotected")

# Give every zone table the same columns, in the same order.
standardise <- function(z) {
  for (col in setdiff(ZONE_COLS, names(z))) z[[col]] <- NA
  z[, ZONE_COLS]
}

# =============================================================================
# 1. Inputs
# =============================================================================
log_msg("\n[1] Inputs")
invisible(register_inputs(IN))

prog <- read_layer(IN$programmes)
prog$prog_id <- as.integer(prog[[PROG_FIELDS$id]])
prog <- prog[order(prog$prog_id), ]
prog$slug <- sprintf("P%02d_%s", prog$prog_id, slugify(prog[[PROG_FIELDS$name]]))
prog$laea <- vapply(seq_len(nrow(prog)), function(i) local_laea(prog[i, ]), character(1))

NF  <- NCI_FIELDS
nci <- read_layer(IN$nci)
miss <- setdiff(unlist(NF), names(nci))
if (length(miss)) stop("NCI fields not found: ", paste(miss, collapse = ", "), call. = FALSE)
nci$unit_id <- seq_len(nrow(nci))
nci$unit_area_km2 <- area_km2(sf::st_transform(nci, local_laea(nci)))   # full unit, not clipped

# Umbrella units (D15): matched by name; every listed name must match one unit.
nci$is_umbrella <- slugify(nci[[NF$name]]) %in% slugify(UMBRELLA_UNITS$Nombre)
if (sum(nci$is_umbrella) != nrow(UMBRELLA_UNITS))
  stop("config/nci_umbrella_units.csv: ", nrow(UMBRELLA_UNITS), " names listed but ",
       sum(nci$is_umbrella), " NCI units matched. Check the names.", call. = FALSE)

# Management type of each NCI unit (D16).
nci$governance_type <- NCI_GOVERNANCE_MAP$management_type[
  match(slugify(nci[[NF$governance]]), slugify(NCI_GOVERNANCE_MAP$Tipo_Gover))]
if (anyNA(nci$governance_type))
  stop("NCI governance values without a type: ",
       paste(unique(nci[[NF$governance]][is.na(nci$governance_type)]), collapse = " | "),
       ". Add them to config/nci_governance_types.csv.", call. = FALSE)

# Designation type (D15): used only once the table is confirmed.
if (is_pending(NCI_DESIGNATION_TYPES)) {
  nci$designation_type <- NA_character_
  log_msg("  Designation types not yet confirmed: column left empty (zones are unaffected).")
} else {
  nci$designation_type <- NCI_DESIGNATION_TYPES$designation_type[
    match(slugify(nci[[NF$category]]), slugify(NCI_DESIGNATION_TYPES$Categoria))]
  if (anyNA(nci$designation_type))
    stop("NCI categories without a designation type: ",
         paste(unique(nci[[NF$category]][is.na(nci$designation_type)]), collapse = " | "), call. = FALSE)
}
log_msg(sprintf("  %d NCI units (%d umbrella units)", nrow(nci), sum(nci$is_umbrella)))

log_msg("\n  Official protected-area layers:")
OFF <- load_official_layers()

ctry <- NULL
if (all(vapply(c("rnaturalearth", "rnaturalearthdata"), requireNamespace, logical(1), quietly = TRUE)))
  ctry <- tryCatch(sf::st_make_valid(sf::st_transform(
    rnaturalearth::ne_countries(scale = 50, returnclass = "sf",
                                continent = c("South America", "North America"))[, "admin"], 4326)),
    error = function(e) NULL)

# =============================================================================
# 2. Build the zones of one programme
# =============================================================================
build_zones <- function(p) {
  crs <- p$laea
  pp  <- sf::st_transform(sf::st_geometry(p), crs)
  a_prog <- sum(area_km2(pp))
  cov <- list(nci_footprint_km2 = 0, nci_pieces_km2 = 0,
              off_footprint_km2 = 0, off_pieces_km2 = 0, notes = character(0))

  # ---- NCI land: most specific unit at every location -------------------------
  cl <- clip_to(nci, p, crs)
  nci_z <- NULL; nci_fp <- NULL
  if (nrow(cl)) {
    pt   <- partition(cl)
    pick <- vapply(pt$origins, function(o) o[which.min(cl$unit_area_km2[o])], integer(1))
    umb  <- vapply(pt$origins, function(o) all(cl$is_umbrella[o]), logical(1))
    a    <- sf::st_drop_geometry(cl)[pick, ]
    nci_z <- sf::st_sf(
      zone = "nci", zone_class = ifelse(umb, "nci_umbrella_only", "nci_specific"),
      unit_id = a$unit_id, unit_name = as.character(a[[NF$name]]),
      unit_country = as.character(a[[NF$country]]), nci_level = as.character(a[[NF$level]]),
      nci_governance = as.character(a[[NF$governance]]), governance_type = a$governance_type,
      nci_category = as.character(a[[NF$category]]), designation_type = a$designation_type,
      unit_year = as.integer(a[[NF$year]]),
      stack_depth = pt$n.overlaps, geometry = sf::st_geometry(pt))
    nci_fp <- safe_union(sf::st_geometry(nci_z))
    if (is.null(nci_fp)) stop("could not merge NCI land")
    # Coverage: the pieces must add up to the dissolved NCI land they came from.
    cov$nci_footprint_km2 <- footprint_km2(cl)
    cov$nci_pieces_km2    <- sum(area_km2(nci_z))
    cov$notes <- c(cov$notes, attr(pt, "geos_notes"))
  }

  # ---- Official land outside NCI: smallest area's type wins (D19) -------------
  off_z <- NULL
  cand <- bind(lapply(OFF, function(L) {
    hit <- lengths(suppressMessages(sf::st_intersects(L, p))) > 0
    if (any(hit)) L[hit, ] else NULL
  }))
  if (has_rows(cand)) {
    cp <- sf::st_transform(cand, crs)
    cp$feat_area_km2 <- area_km2(cp)                  # whole area, before clipping
    cp <- safe_intersection(cp, pp)
    if (is.null(cp)) stop("could not clip official areas to the programme")
    cp <- polygons_only(cp)
    if (has_rows(cp) && !is.null(nci_fp)) {
      cp <- safe_difference(cp, nci_fp)
      if (is.null(cp)) stop("could not remove NCI land from official areas")
      cp <- polygons_only(cp)
    }
    if (has_rows(cp)) {
      pt   <- partition(cp)
      pick <- vapply(pt$origins, function(o) o[which.min(cp$feat_area_km2[o])], integer(1))
      ntyp <- vapply(pt$origins, function(o) length(unique(cp$mgmt_type[o])), integer(1))
      a    <- sf::st_drop_geometry(cp)[pick, ]
      off_z <- sf::st_sf(
        zone = "other_official", zone_class = paste0("official_", a$mgmt_type),
        pa_layer = a$layer_key, pa_name = a$pa_name, mgmt_type = a$mgmt_type,
        n_types = ntyp, stack_depth = pt$n.overlaps, geometry = sf::st_geometry(pt))
      # Coverage: pieces must add up to the dissolved official land outside NCI.
      cov$off_footprint_km2 <- footprint_km2(cp)
      cov$off_pieces_km2    <- sum(area_km2(off_z))
      cov$notes <- c(cov$notes, attr(pt, "geos_notes"))
    }
  }

  # ---- Unprotected: everything else ------------------------------------------
  parts <- Filter(Negate(is.null), list(if (!is.null(nci_z)) sf::st_geometry(nci_z),
                                        if (!is.null(off_z)) sf::st_geometry(off_z)))
  unp_g <- if (length(parts)) {
    pu <- safe_union(do.call(c, parts))
    if (is.null(pu)) stop("could not merge protected land")
    g <- safe_difference(pp, pu)
    if (is.null(g)) stop("could not compute unprotected land")
    polygons_only(g)
  } else pp
  unp_z <- if (length(unp_g)) sf::st_sf(zone = "unprotected", zone_class = "unprotected",
                                        geometry = unp_g) else NULL

  # ---- Assemble, drop slivers, check the books --------------------------------
  z <- bind(lapply(Filter(Negate(is.null), list(nci_z, off_z, unp_z)), standardise))
  z$prog_id <- p$prog_id; z$slug <- p$slug
  z$area_km2 <- area_km2(z)
  small <- z$area_km2 < SLIVER_MIN_KM2
  sliver_km2 <- sum(z$area_km2[small])
  acc <- data.frame(prog_id = p$prog_id, slug = p$slug,
                    programme_km2 = round(a_prog, 3),
                    zones_km2 = round(sum(z$area_km2[!small]), 3),
                    slivers_dropped = sum(small), sliver_km2 = round(sliver_km2, 4),
                    stringsAsFactors = FALSE)
  z <- z[!small, ]
  acc$diff_km2 <- round(acc$programme_km2 - acc$zones_km2 - acc$sliver_km2, 3)
  acc$diff_pct <- round(100 * acc$diff_km2 / acc$programme_km2, 4)
  # Coverage check. Unprotected land is "whatever is left", so the check above
  # cannot see a piece lost while splitting NCI or official land: it would just
  # become unprotected. Here each set of pieces (slivers included) is compared
  # with the dissolved land it was cut from.
  gap <- function(fp, got) if (is.na(fp)) NA_real_ else if (fp == 0) 0 else round(100 * (fp - got) / fp, 4)
  acc$nci_footprint_km2 <- round(cov$nci_footprint_km2, 3)
  acc$nci_pieces_km2    <- round(cov$nci_pieces_km2, 3)
  acc$nci_gap_pct       <- gap(cov$nci_footprint_km2, cov$nci_pieces_km2)
  acc$off_footprint_km2 <- round(cov$off_footprint_km2, 3)
  acc$off_pieces_km2    <- round(cov$off_pieces_km2, 3)
  acc$off_gap_pct       <- gap(cov$off_footprint_km2, cov$off_pieces_km2)
  acc$geos_notes        <- paste(unique(cov$notes[nzchar(cov$notes)]), collapse = "; ")
  ok <- abs(acc$diff_pct) <= 0.1 &&
        isTRUE(abs(acc$nci_gap_pct) <= 0.1) && isTRUE(abs(acc$off_gap_pct) <= 0.1)
  acc$check <- if (ok) "ok" else "INVESTIGATE"

  # ---- Per NCI unit: area covered vs area where it is the most specific -------
  units <- NULL
  if (nrow(cl)) {
    nz <- sf::st_drop_geometry(z[z$zone == "nci", ])
    attributed <- tapply(nz$area_km2, nz$unit_id, sum)
    units <- data.frame(
      prog_id = p$prog_id, slug = p$slug, unit_id = cl$unit_id,
      unit_name = as.character(cl[[NF$name]]), country = as.character(cl[[NF$country]]),
      category = as.character(cl[[NF$category]]), governance_type = cl$governance_type,
      unit_year = as.integer(cl[[NF$year]]),
      is_umbrella = cl$is_umbrella,
      unit_total_km2 = round(cl$unit_area_km2, 2),
      area_in_programme_km2 = round(area_km2(cl), 2),
      area_as_most_specific_km2 = round(na_to(as.numeric(attributed[as.character(cl$unit_id)]), 0), 2),
      stringsAsFactors = FALSE)
  }

  # ---- Official land where types overlapped (effect of D19) -------------------
  ov <- NULL
  if (!is.null(off_z)) {
    o <- sf::st_drop_geometry(z[z$zone == "other_official", ])
    off_total <- sum(o$area_km2)
    oc <- o[!is.na(o$n_types) & o$n_types > 1, ]
    ov <- if (nrow(oc)) {
      ag <- aggregate(area_km2 ~ mgmt_type, data = oc, FUN = sum)
      data.frame(prog_id = p$prog_id, slug = p$slug, assigned_type = ag$mgmt_type,
                 overlap_km2 = round(ag$area_km2, 2),
                 pct_of_official_land = round(100 * ag$area_km2 / off_total, 2),
                 stringsAsFactors = FALSE)
    } else data.frame(prog_id = p$prog_id, slug = p$slug, assigned_type = "none",
                      overlap_km2 = 0, pct_of_official_land = 0, stringsAsFactors = FALSE)
  }

  list(z = z, acc = acc, units = units, ov = ov, a_prog = a_prog)
}

# ---- Summary of zone classes ---------------------------------------------------
summarise_zones <- function(z, p, a_prog) {
  d  <- sf::st_drop_geometry(z)
  ag <- aggregate(area_km2 ~ zone + zone_class, data = d, FUN = sum)
  np <- aggregate(area_km2 ~ zone + zone_class, data = d, FUN = length)
  ag$n_pieces <- np$area_km2
  ag$pct_of_programme <- round(100 * ag$area_km2 / a_prog, 2)
  ag$area_km2 <- round(ag$area_km2, 2)
  cbind(prog_id = p$prog_id, slug = p$slug, ag[order(ag$zone, ag$zone_class), ])
}

# ---- Map of one programme --------------------------------------------------------
zone_map <- function(z, p, zs, file) {
  pp  <- sf::st_transform(p, p$laea)
  bbp <- sf::st_bbox(pp)
  asp <- (bbp[["ymax"]] - bbp[["ymin"]]) / (bbp[["xmax"]] - bbp[["xmin"]])
  w <- 7.5; h <- min(11, max(5.5, w * asp + 2))
  present <- intersect(names(ZONE_COLOURS), unique(z$zone_class))
  sh <- function(k) sum(zs$pct_of_programme[zs$zone == k])
  pl <- ggplot() +
    geom_sf(data = z, aes(fill = zone_class), colour = NA) +
    geom_sf(data = pp, fill = NA, colour = "grey25", linewidth = 0.3) +
    scale_fill_manual(values = ZONE_COLOURS[present], labels = ZONE_LABELS[present],
                      breaks = present, name = NULL) +
    coord_sf(crs = p$laea, datum = sf::st_crs(4326)) +
    scale_x_continuous(n.breaks = 4) +
    labs(title = sprintf("P%02d  %s", p$prog_id, p[[PROG_FIELDS$name]]),
         subtitle = "Analysis zones: every hectare belongs to exactly one zone",
         caption = sprintf("NCI %.1f%%   |   other official %.1f%%   |   unprotected %.1f%%",
                           sh("nci"), sh("other_official"), sh("unprotected"))) +
    guides(fill = guide_legend(ncol = 2)) +
    theme_minimal(base_size = 9) +
    theme(legend.position = "bottom", legend.text = element_text(size = 7),
          axis.text = element_text(size = 6.5), plot.title.position = "plot")
  ggsave(file, pl, width = w, height = h, dpi = 150, bg = "white")
  register_file(file)
}

# ---- Profiling sample (D20) ------------------------------------------------------
make_profile <- function(z, p) {
  out <- list()
  classes <- sort(unique(z$zone_class))
  for (ci in seq_along(classes)) {
    cls <- classes[ci]
    zc  <- z[z$zone_class == cls, ]
    target <- if (cls %in% names(PROFILE_POINTS)) PROFILE_POINTS[[cls]] else PROFILE_POINTS$official_per_type
    n <- min(target, floor(sum(zc$area_km2) * 1e6 / 900))     # at most one point per 30 m pixel
    if (n < 1) next
    g <- safe_union(sf::st_geometry(zc))
    if (is.null(g)) stop("could not merge zone class ", cls)
    set.seed(SEED + 1000L * p$prog_id + ci)                    # reproducible per programme and class
    pts <- sf::st_sf(geometry = sf::st_sample(g, size = n, type = "random", exact = TRUE))
    hit <- suppressMessages(sf::st_intersects(pts, zc))
    j   <- vapply(hit, function(h) if (length(h)) h[1] else NA_integer_, integer(1))
    ll  <- sf::st_coordinates(sf::st_transform(pts, 4326))
    out[[cls]] <- data.frame(prog_id = p$prog_id, zone = zc$zone[1], zone_class = cls,
                             unit_id = zc$unit_id[j], governance_type = zc$governance_type[j],
                             mgmt_type = zc$mgmt_type[j], stack_depth = zc$stack_depth[j],
                             longitude = round(ll[, 1], 6), latitude = round(ll[, 2], 6),
                             stringsAsFactors = FALSE)
  }
  r <- bind(out)
  if (is.null(r)) return(NULL)
  r$pt_id <- sprintf("P%02d_%06d", p$prog_id, seq_len(nrow(r)))
  r[, c("pt_id", setdiff(names(r), "pt_id"))]
}

# =============================================================================
# 3. Run every programme
# =============================================================================
log_msg("\n[2] Building zones")
R <- list(summary = list(), acc = list(), units = list(), ov = list(), ctry = list(), prof = list())

for (i in seq_len(nrow(prog))) {
  p <- prog[i, ]
  log_msg(sprintf("\n  P%02d %s", p$prog_id, p[[PROG_FIELDS$name]]))
  res <- tryCatch(build_zones(p), error = function(e) fail("zones", p$slug, e))
  if (is.null(res)) next
  z <- res$z
  zs <- summarise_zones(z, p, res$a_prog)
  R$summary[[p$slug]] <- zs; R$acc[[p$slug]] <- res$acc
  R$units[[p$slug]] <- res$units; R$ov[[p$slug]] <- res$ov
  log_msg(sprintf("    NCI %.1f%% | other official %.1f%% | unprotected %.1f%% | %d pieces | books: %s",
                  sum(zs$pct_of_programme[zs$zone == "nci"]),
                  sum(zs$pct_of_programme[zs$zone == "other_official"]),
                  sum(zs$pct_of_programme[zs$zone == "unprotected"]),
                  nrow(z), res$acc$check))

  tryCatch({
    f <- file.path(OUT, "gpkg", paste0(p$slug, "_zones.gpkg"))
    sf::st_write(sf::st_transform(z, 4326), f, layer = "zones", delete_dsn = TRUE, quiet = TRUE)
    register_file(f, nrow(z))
  }, error = function(e) fail("write_gpkg", p$slug, e))

  tryCatch(zone_map(z, p, zs, file.path(OUT, "maps", paste0(p$slug, "_zones.png"))),
           error = function(e) fail("map", p$slug, e))

  if (!is.null(ctry)) tryCatch({
    cc <- clip_to(ctry, p, p$laea)
    if (nrow(cc)) {
      ix <- safe_intersection(z[, "zone_class"], cc[, "admin"])
      if (has_rows(ix)) {
        ix$a <- area_km2(ix)
        ag <- aggregate(a ~ zone_class + admin, data = sf::st_drop_geometry(ix), FUN = sum)
        R$ctry[[p$slug]] <- data.frame(prog_id = p$prog_id, slug = p$slug,
                                       zone_class = ag$zone_class, country = ag$admin,
                                       area_km2 = round(ag$a, 2), stringsAsFactors = FALSE)
      }
    }
  }, error = function(e) fail("countries", p$slug, e))

  R$prof[[p$slug]] <- tryCatch(make_profile(z, p), error = function(e) fail("profile", p$slug, e))
}

# =============================================================================
# 4. Write tables and summarise
# =============================================================================
tabs <- lapply(R, bind)
write_output(tabs$summary, file.path(OUT, "zone_summary.csv"))
write_output(tabs$acc,     file.path(OUT, "zone_accounting.csv"))
write_output(tabs$units,   file.path(OUT, "nci_units_by_programme.csv"))
write_output(tabs$ov,      file.path(OUT, "official_overlap_effect.csv"))
write_output(tabs$ctry,    file.path(OUT, "zones_by_country.csv"))
write_output(tabs$prof,    file.path(OUT, "profile_points.csv"))
write_output(bind(FAIL),   file.path(OUT, "failures.csv"))

log_msg("\n=================================== SUMMARY ===================================")
if (!is.null(tabs$summary)) {
  s <- tabs$summary
  wide <- do.call(rbind, lapply(split(s, s$prog_id), function(d) data.frame(
    prog = d$prog_id[1],
    nci_pct = sum(d$pct_of_programme[d$zone == "nci"]),
    umbrella_only_pct = sum(d$pct_of_programme[d$zone_class == "nci_umbrella_only"]),
    other_official_pct = sum(d$pct_of_programme[d$zone == "other_official"]),
    unprotected_pct = sum(d$pct_of_programme[d$zone == "unprotected"]))))
  log_msg("Share of each programme by zone (%):"); print(wide, row.names = FALSE)
}
if (!is.null(tabs$acc)) {
  log_msg("\nDo the pieces add up? (diff = programme; gaps = NCI and official land, in %)")
  print(tabs$acc[, c("slug", "programme_km2", "zones_km2", "sliver_km2", "diff_pct",
                     "nci_gap_pct", "off_gap_pct", "check")], row.names = FALSE)
  gn <- tabs$acc[nzchar(tabs$acc$geos_notes), c("slug", "geos_notes")]
  if (nrow(gn)) { log_msg("\nMessages from the geometry engine (see the gaps above for their effect):")
                  print(gn, row.names = FALSE) }
}
if (!is.null(tabs$ov)) {
  o <- tabs$ov[tabs$ov$overlap_km2 > 0, ]
  if (nrow(o)) { log_msg("\nOfficial land where types overlapped, and the type it was given (D19):")
                 print(o[, c("slug", "assigned_type", "overlap_km2", "pct_of_official_land")], row.names = FALSE) }
}
if (!is.null(tabs$prof)) {
  log_msg(sprintf("\nProfiling sample: %d points in %d programmes -> profile_points.csv",
                  nrow(tabs$prof), length(unique(tabs$prof$prog_id))))
}
log_msg(if (length(FAIL)) sprintf("\n%d step(s) failed - see failures.csv", length(FAIL)) else "\nNo failures.")
end_run()
