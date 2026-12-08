# =============================================================================
# 01_inventory.R  -  read-only inventory of every input layer          (v0.2)
# -----------------------------------------------------------------------------
# Establishes the facts before any method is chosen. It makes no decisions,
# never modifies source data, and keeps going if a step fails: failures are
# logged and listed in failures.csv at the end.
#
# v0.2: field names come from the configuration (no guessing); coordinate
# systems missing from source files are assigned from CRS_OVERRIDES; adds
# programme-to-programme overlaps and NCI unit containment (umbrella
# candidates); previous outputs are archived, not mixed with new ones;
# map layout follows each programme's shape.
#
# Outputs in <PROJ_DIR>/01_audit/inventory/
#   layers.csv                       every layer read: size, geometry, CRS, repairs
#   fields.csv                       every field: type, missing, distinct values, examples
#   field_values.csv                 value counts for text fields with <= 60 values
#   programmes.csv                   the ten programmes: ids, area check, extent
#   programme_overlaps.csv           land shared between programmes
#   programme_countries.csv          approximate share of each programme by country
#   pilot_overlap.csv                overlap with the Ecuador pilot AOI
#   nci_field_map.csv                the NCI fields used, from the configuration
#   nci_overlap_pairs.csv            every pair of NCI units that overlap, and by how much
#   nci_containment.csv              per NCI unit: how many units sit inside it (umbrella candidates)
#   nci_name_groups.csv              NCI units that share a name, with their attributes
#   nci_name_group_overlaps.csv      how much same-name units overlap each other
#   nci_by_programme.csv             NCI units per programme: summed vs dissolved area
#   nci_attributes_by_programme.csv  NCI area per programme by country / level / governance / category
#   pa_layers_by_programme.csv       official protected-area coverage per programme and layer
#   nci_pa_overlap.csv               how much NCI land is also official protected land
#   nci_pa_name_matches.csv          NCI units whose name matches an official protected area
#   failures.csv                     anything that could not be computed
#   maps/P##_*.png                   one overview map per programme
# =============================================================================

SCRIPT_DIR <- "Z:/NCI_2026/Scripts/Git/NCI_biodiversity_tool/base/programas_counterfactual"
source(file.path(SCRIPT_DIR, "00_config.R"))

start_run("01_inventory.R")
require_decided("NCI_FIELDS", "PA_NAME_FIELDS", "CRS_OVERRIDES")

# Archive the previous run's outputs so old and new files never mix.
OUT <- file.path(DIR$audit, "inventory")
if (dir.exists(OUT) && length(list.files(OUT, recursive = TRUE))) {
  arch <- file.path(DIR$audit, "_archive", paste0("inventory_before_", .RUN$id))
  dir.create(dirname(arch), recursive = TRUE, showWarnings = FALSE)
  if (suppressWarnings(file.rename(OUT, arch))) {
    log_msg("Previous inventory outputs moved to ", arch)
  } else {
    log_msg("WARNING: could not move the previous outputs (is a file open in Excel?).",
            " They will be overwritten, and files no longer produced may remain.")
  }
}
dir.create(file.path(OUT, "maps"), recursive = TRUE, showWarnings = FALSE)

FAIL <- list(); LAYERS <- list(); FIELDS <- list(); VALUES <- list()

fail <- function(step, item, e) {
  msg <- conditionMessage(e)
  log_msg("  FAILED [", step, "] ", item, ": ", msg)
  FAIL[[length(FAIL) + 1]] <<- data.frame(step = step, item = item, error = msg,
                                          stringsAsFactors = FALSE)
  NULL
}

note_layer <- function(x, label, source) {
  ri <- attr(x, "read_info")
  LAYERS[[label]] <<- data.frame(source = source, label = label, ri, stringsAsFactors = FALSE)
  FIELDS[[label]] <<- describe_fields(x, label)
  VALUES[[label]] <<- categorical_values(x, label)
}

bind <- function(x) if (length(x)) do.call(rbind, unname(x)) else data.frame()

# =============================================================================
# 1. Inputs
# =============================================================================
log_msg("\n[1] Input files")
inputs <- register_inputs(IN)
print(inputs[, c("input", "exists", "modified", "size_mb")], row.names = FALSE)
if (!all(inputs$exists[inputs$input %in% c("programmes", "nci", "pa_zip_dir")]))
  stop("A required input is missing - check the IN paths in 00_config.R", call. = FALSE)

# =============================================================================
# 2. Programmes
# =============================================================================
log_msg("\n[2] Programmes")
prog <- read_layer(IN$programmes)
note_layer(prog, "programmes", "programmes")

f <- PROG_FIELDS
miss <- setdiff(unlist(f), names(prog))
if (length(miss)) stop("Programme fields not found: ", paste(miss, collapse = ", "), call. = FALSE)

prog$prog_id <- as.integer(prog[[f$id]])
if (anyNA(prog$prog_id) || anyDuplicated(prog$prog_id))
  stop("Programme id field '", f$id, "' is missing or not unique.", call. = FALSE)
prog <- prog[order(prog$prog_id), ]
prog$slug <- sprintf("P%02d_%s", prog$prog_id, slugify(prog[[f$name]]))
prog$laea <- vapply(seq_len(nrow(prog)), function(i) local_laea(prog[i, ]), character(1))

n_parts <- function(g) vapply(sf::st_geometry(g), function(z)
  if (inherits(z, "MULTIPOLYGON")) length(z) else 1L, integer(1))

prog_tab <- do.call(rbind, lapply(seq_len(nrow(prog)), function(i) {
  p   <- prog[i, ]
  pp  <- sf::st_transform(p, p$laea)
  a   <- area_km2(pp)
  dec <- suppressWarnings(as.numeric(p[[f$area_ha]])) / 100
  bb  <- sf::st_bbox(p); bbp <- sf::st_bbox(pp)
  ctr <- sf::st_coordinates(sf::st_transform(sf::st_centroid(sf::st_geometry(pp)), 4326))
  data.frame(prog_id = p$prog_id, slug = p$slug, nombre = p[[f$nombre]], name = p[[f$name]],
             ecoregion = p[[f$ecoregion]],
             area_km2 = round(a, 1), area_km2_declared = round(dec, 1),
             area_diff_pct = round(100 * (a - dec) / dec, 2),
             n_parts = n_parts(p),
             lon_centre = round(ctr[1, "X"], 4), lat_centre = round(ctr[1, "Y"], 4),
             lon_min = round(bb[["xmin"]], 4), lon_max = round(bb[["xmax"]], 4),
             lat_min = round(bb[["ymin"]], 4), lat_max = round(bb[["ymax"]], 4),
             width_km  = round((bbp[["xmax"]] - bbp[["xmin"]]) / 1000),
             height_km = round((bbp[["ymax"]] - bbp[["ymin"]]) / 1000),
             stringsAsFactors = FALSE)
}))
write_output(prog_tab, file.path(OUT, "programmes.csv"))

# ---- 2b. Land shared between programmes -------------------------------------
log_msg("\n[2b] Programmes that overlap each other")
pov <- tryCatch({
  hits <- suppressMessages(sf::st_intersects(prog, prog))
  rows <- list()
  for (i in seq_len(nrow(prog))) for (j in hits[[i]]) {
    if (j <= i) next
    pair <- prog[c(i, j), ]
    gp <- sf::st_geometry(sf::st_transform(pair, local_laea(pair)))
    ix <- safe_intersection(gp[1], gp[2])
    sh <- if (is.null(ix) || !length(ix)) 0 else sum(area_km2(polygons_only(ix)))
    if (sh < 0.01) next
    rows[[length(rows) + 1]] <- data.frame(
      prog_a = prog$prog_id[i], slug_a = prog$slug[i],
      prog_b = prog$prog_id[j], slug_b = prog$slug[j], shared_km2 = round(sh, 1),
      pct_of_a = round(100 * sh / area_km2(gp[1]), 1),
      pct_of_b = round(100 * sh / area_km2(gp[2]), 1), stringsAsFactors = FALSE)
  }
  bind(rows)
}, error = function(e) fail("programme_overlaps", "all", e))
write_output(pov, file.path(OUT, "programme_overlaps.csv"))

# =============================================================================
# 3. Countries per programme (approximate; optional package)
# =============================================================================
log_msg("\n[3] Countries per programme")
ctry_tab <- NULL
if (all(vapply(c("rnaturalearth", "rnaturalearthdata"), requireNamespace,
               logical(1), quietly = TRUE))) {
  ctry_tab <- tryCatch({
    ctry <- rnaturalearth::ne_countries(scale = 50, returnclass = "sf",
                                        continent = c("South America", "North America"))
    ctry <- sf::st_make_valid(sf::st_transform(ctry[, "admin"], 4326))
    do.call(rbind, lapply(seq_len(nrow(prog)), function(i) {
      p  <- prog[i, ]
      cl <- clip_to(ctry, p, p$laea)
      if (!nrow(cl)) return(NULL)
      a <- area_km2(cl)
      data.frame(prog_id = p$prog_id, slug = p$slug, country = cl$admin,
                 area_km2 = round(a, 1), share_pct = round(100 * a / sum(a), 1),
                 stringsAsFactors = FALSE)
    }))
  }, error = function(e) fail("countries", "Natural Earth", e))
} else {
  log_msg("  rnaturalearth / rnaturalearthdata not installed - skipped.")
}
write_output(ctry_tab, file.path(OUT, "programme_countries.csv"))

# =============================================================================
# 4. Overlap with the Ecuador pilot AOI (reference only)
# =============================================================================
log_msg("\n[4] Overlap with the Ecuador pilot AOI")
pilot_tab <- tryCatch({
  aoi <- read_layer(IN$pilot_aoi)
  note_layer(aoi, "pilot_aoi", "pilot")
  aoi_u <- sf::st_sf(geometry = safe_union(sf::st_geometry(aoi)))
  do.call(rbind, lapply(seq_len(nrow(prog)), function(i) {
    p  <- prog[i, ]
    cl <- clip_to(aoi_u, p, p$laea)
    a_int  <- if (nrow(cl)) sum(area_km2(cl)) else 0
    a_aoi  <- sum(area_km2(sf::st_transform(aoi_u, p$laea)))
    a_prog <- area_km2(sf::st_transform(p, p$laea))
    data.frame(prog_id = p$prog_id, slug = p$slug, overlap_km2 = round(a_int, 1),
               pct_of_programme = round(100 * a_int / a_prog, 2),
               pct_of_pilot = round(100 * a_int / a_aoi, 2), stringsAsFactors = FALSE)
  }))
}, error = function(e) fail("pilot", "pilot AOI", e))
write_output(pilot_tab, file.path(OUT, "pilot_overlap.csv"))

# =============================================================================
# 5. NCI conservation units: fields, overlaps between units, same-name groups
# =============================================================================
log_msg("\n[5] NCI conservation units")
nci <- read_layer(IN$nci)
note_layer(nci, "nci", "nci")

NF <- NCI_FIELDS
miss <- setdiff(unlist(NF), names(nci))
if (length(miss)) stop("NCI fields in NCI_FIELDS not found in the layer: ",
                       paste(miss, collapse = ", "), call. = FALSE)
write_output(data.frame(role = names(NF), field = unlist(NF), row.names = NULL),
             file.path(OUT, "nci_field_map.csv"))
log_msg(sprintf("  %d units; fields from configuration: %s", nrow(nci),
                paste(sprintf("%s = %s", names(NF), unlist(NF)), collapse = "; ")))

# One equal-area projection for the whole layer: areas are exact anywhere in it.
nci$unit_id  <- seq_len(nrow(nci))
nci$name_key <- slugify(nci[[NF$name]])
nci_p <- sf::st_transform(nci, local_laea(nci))
nci$unit_area_km2 <- area_km2(nci_p)
attr_cols <- unlist(NF[c("country", "level", "governance", "category")])

# ---- 5a. Every pair of NCI units that overlap --------------------------------
log_msg("  Measuring overlaps between NCI units...")
pairs_tab <- tryCatch({
  hits <- suppressMessages(sf::st_intersects(nci_p, nci_p))
  pr <- do.call(rbind, lapply(seq_along(hits), function(i) {
    j <- hits[[i]]; j <- j[j > i]
    if (length(j)) cbind(i, j) else NULL
  }))
  gp <- sf::st_geometry(nci_p)
  if (is.null(pr)) NULL else bind(lapply(seq_len(nrow(pr)), function(k) {
    i <- pr[k, 1]; j <- pr[k, 2]
    ix <- safe_intersection(gp[i], gp[j])
    sh <- if (is.null(ix) || !length(ix)) 0 else sum(area_km2(polygons_only(ix)))
    if (sh < 0.01) return(NULL)
    ai <- nci$unit_area_km2[i]; aj <- nci$unit_area_km2[j]
    data.frame(unit_a = i, name_a = nci[[NF$name]][i], category_a = nci[[NF$category]][i],
               area_a_km2 = round(ai, 1),
               unit_b = j, name_b = nci[[NF$name]][j], category_b = nci[[NF$category]][j],
               area_b_km2 = round(aj, 1),
               shared_km2 = round(sh, 2), pct_of_a = round(100 * sh / ai, 1),
               pct_of_b = round(100 * sh / aj, 1), country = nci[[NF$country]][i],
               stringsAsFactors = FALSE)
  }))
}, error = function(e) fail("nci_overlap_pairs", "all", e))
write_output(pairs_tab, file.path(OUT, "nci_overlap_pairs.csv"))

# ---- 5b. Containment per unit: umbrella candidates ---------------------------
# For each unit: how many other units lie mostly (>= 50%) inside it, and the
# largest share of its own area lying inside any other single unit.
cont_tab <- NULL
if (!is.null(pairs_tab) && nrow(pairs_tab) && !"note" %in% names(pairs_tab)) {
  long <- rbind(
    data.frame(unit_id = pairs_tab$unit_a, other_inside = pairs_tab$pct_of_b, self_inside = pairs_tab$pct_of_a),
    data.frame(unit_id = pairs_tab$unit_b, other_inside = pairs_tab$pct_of_a, self_inside = pairs_tab$pct_of_b))
  agg <- do.call(rbind, lapply(split(long, long$unit_id), function(d) data.frame(
    unit_id = d$unit_id[1], n_overlapping_units = nrow(d),
    n_units_mostly_inside = sum(d$other_inside >= 50),
    max_pct_inside_another = max(d$self_inside))))
  base <- sf::st_drop_geometry(nci)[, c("unit_id", NF$name, attr_cols, "unit_area_km2")]
  cont_tab <- merge(base, agg, by = "unit_id", all.x = TRUE)
  cont_tab$n_overlapping_units[is.na(cont_tab$n_overlapping_units)] <- 0
  cont_tab$n_units_mostly_inside[is.na(cont_tab$n_units_mostly_inside)] <- 0
  cont_tab$role_hint <- ifelse(cont_tab$n_units_mostly_inside >= 2, "umbrella candidate",
                        ifelse(!is.na(cont_tab$max_pct_inside_another) &
                               cont_tab$max_pct_inside_another >= 90, "nested in another unit",
                        ifelse(cont_tab$n_overlapping_units > 0, "partial overlap", "stand-alone")))
  cont_tab$unit_area_km2 <- round(cont_tab$unit_area_km2, 1)
  cont_tab <- cont_tab[order(-cont_tab$n_units_mostly_inside, -cont_tab$unit_area_km2), ]
  log_msg(sprintf("  %d overlapping pairs; %d umbrella candidates; %d units nested in another",
                  nrow(pairs_tab), sum(cont_tab$role_hint == "umbrella candidate"),
                  sum(cont_tab$role_hint == "nested in another unit")))
}
write_output(cont_tab, file.path(OUT, "nci_containment.csv"))

# ---- 5c. Units sharing a name -----------------------------------------------
keys <- names(which(table(nci$name_key) > 1))
log_msg(sprintf("  %d names are shared by more than one unit (%d units involved)",
                length(keys), sum(nci$name_key %in% keys)))
grp_tab <- NULL; grp_ov <- NULL
if (length(keys)) {
  g <- sf::st_drop_geometry(nci[nci$name_key %in% keys,
                                c("unit_id", "name_key", NF$name, attr_cols, "unit_area_km2")])
  grp_tab <- g[order(g$name_key, -g$unit_area_km2), ]
  grp_ov <- bind(lapply(keys, function(k) tryCatch({
    idx <- which(nci$name_key == k)
    pr  <- utils::combn(idx, 2)
    gp  <- sf::st_geometry(nci_p)
    bind(lapply(seq_len(ncol(pr)), function(m) {
      i <- pr[1, m]; j <- pr[2, m]
      ix <- safe_intersection(gp[i], gp[j])
      sh <- if (is.null(ix) || !length(ix)) 0 else sum(area_km2(polygons_only(ix)))
      same <- function(fld) identical(as.character(nci[[fld]][i]), as.character(nci[[fld]][j]))
      data.frame(name_key = k, unit_a = i, unit_b = j,
                 area_a_km2 = round(nci$unit_area_km2[i], 1),
                 area_b_km2 = round(nci$unit_area_km2[j], 1), shared_km2 = round(sh, 1),
                 pct_of_smaller = round(100 * sh / min(nci$unit_area_km2[c(i, j)]), 1),
                 same_level = same(NF$level), same_governance = same(NF$governance),
                 same_category = same(NF$category), stringsAsFactors = FALSE)
    }))
  }, error = function(e) fail("nci_name_groups", k, e))))
}
write_output(grp_tab, file.path(OUT, "nci_name_groups.csv"))
write_output(grp_ov,  file.path(OUT, "nci_name_group_overlaps.csv"))

# =============================================================================
# 6. NCI units within each programme: stacking and attribute mix
# =============================================================================
log_msg("\n[6] NCI units within each programme")
nci_prog <- list(); nci_attr <- list(); nci_clip <- list()

for (i in seq_len(nrow(prog))) {
  p <- prog[i, ]
  r <- tryCatch({
    cl <- clip_to(nci, p, p$laea)
    nci_clip[[p$slug]] <- cl
    a_prog <- area_km2(sf::st_transform(p, p$laea))
    a_sum  <- if (nrow(cl)) sum(area_km2(cl)) else 0
    a_fp   <- footprint_km2(cl)
    data.frame(prog_id = p$prog_id, slug = p$slug, n_units = nrow(cl),
               n_distinct_names = if (nrow(cl)) length(unique(cl$name_key)) else 0L,
               programme_km2 = round(a_prog, 1),
               nci_summed_km2 = round(a_sum, 1), nci_footprint_km2 = round(a_fp, 1),
               stacking_ratio = if (isTRUE(a_fp > 0)) round(a_sum / a_fp, 2) else NA,
               nci_footprint_pct = round(100 * a_fp / a_prog, 1), stringsAsFactors = FALSE)
  }, error = function(e) fail("nci_by_programme", p$slug, e))
  if (is.null(r)) next
  nci_prog[[p$slug]] <- r

  cl <- nci_clip[[p$slug]]
  if (!nrow(cl)) next
  ar <- area_km2(cl)
  for (role in c("country", "level", "governance", "category")) {
    fld <- NF[[role]]
    v <- as.character(cl[[fld]]); v[is.na(v) | trimws(v) == ""] <- "(blank)"
    vals <- sort(unique(v))
    nci_attr[[paste(p$slug, role)]] <- data.frame(
      prog_id = p$prog_id, slug = p$slug, attribute = role, field = fld, value = vals,
      n_units = vapply(vals, function(z) sum(v == z), integer(1)),
      summed_km2 = round(vapply(vals, function(z) sum(ar[v == z]), numeric(1)), 1),
      footprint_km2 = round(vapply(vals, function(z) footprint_km2(cl[v == z, ]), numeric(1)), 1),
      row.names = NULL, stringsAsFactors = FALSE)
  }
}
write_output(bind(nci_prog), file.path(OUT, "nci_by_programme.csv"))
write_output(bind(nci_attr), file.path(OUT, "nci_attributes_by_programme.csv"))

# =============================================================================
# 7. National protected areas: unzip working copies and read every layer
# =============================================================================
log_msg("\n[7] National protected areas")
zips  <- list.files(IN$pa_zip_dir, pattern = "\\.zip$", full.names = TRUE, ignore.case = TRUE)
other <- setdiff(list.files(IN$pa_zip_dir, full.names = TRUE), zips)
log_msg(sprintf("  %d zip file(s) found", length(zips)))
if (length(other)) log_msg("  Also in the folder, not read: ", paste(basename(other), collapse = ", "))

PA <- list()
for (z in zips) {
  zslug <- slugify(tools::file_path_sans_ext(basename(z)))
  if (zslug %in% names(PA_EXCLUDE)) {
    log_msg("  ", basename(z), ": excluded by configuration - ", PA_EXCLUDE[[zslug]])
    next
  }
  dest  <- file.path(DIR$inputs, "national_pas", zslug)
  ok <- tryCatch({
    dir.create(dest, recursive = TRUE, showWarnings = FALSE)
    utils::unzip(z, exdir = dest, overwrite = TRUE)
    for (iz in list.files(dest, pattern = "\\.zip$", recursive = TRUE,
                          full.names = TRUE, ignore.case = TRUE))
      utils::unzip(iz, exdir = file.path(dirname(iz), slugify(tools::file_path_sans_ext(basename(iz)))),
                   overwrite = TRUE)
    TRUE
  }, error = function(e) fail("pa_unzip", basename(z), e))
  if (is.null(ok)) next

  dsns <- find_vector_dsns(dest)
  log_msg(sprintf("  %s: %d dataset(s)", basename(z), length(dsns)))
  for (d in dsns) {
    lyrs <- tryCatch(sf::st_layers(d)$name, error = function(e) fail("pa_layers", d, e))
    for (ly in lyrs) {
      label <- paste(zslug, slugify(ly), sep = "/")
      x <- tryCatch(read_layer(d, ly, crs_override = crs_override_for(d)),
                    error = function(e) fail("pa_read", label, e))
      if (is.null(x)) next
      country <- country_from_name(basename(z))
      if (is.na(country)) country <- country_from_name(ly)
      ri <- attr(x, "read_info")
      note_layer(x, label, paste0("national_pa:", na_to(country, "unknown")))

      cfg_nf <- PA_NAME_FIELDS[[zslug]]
      if (!is.null(cfg_nf) && !cfg_nf %in% names(x)) {
        log_msg("    WARNING: configured name field '", cfg_nf, "' is not in ", label,
                " - falling back to a guess")
        cfg_nf <- NULL
      }
      nf <- cfg_nf %||% name_field(x)
      PA[[label]] <- list(label = label, country = na_to(country, "unknown"), x = x,
                          poly = isTRUE(ri$polygon_layer), name_field = nf,
                          name_source = if (!is.null(cfg_nf)) "config" else "guessed")
      log_msg(sprintf("    %-45s %5d features | %s | %s | name: %s (%s)%s",
                      label, nrow(x), ri$geometry_types, na_to(country, "?"),
                      na_to(nf, "none"), PA[[label]]$name_source,
                      if (isTRUE(ri$crs_assigned)) " | CRS assigned from config" else ""))
    }
  }
}

# =============================================================================
# 8. Official protected-area coverage within each programme
# =============================================================================
log_msg("\n[8] Official protected-area coverage within each programme")
pa_prog <- list(); pa_clip <- list()
for (i in seq_len(nrow(prog))) {
  p <- prog[i, ]
  pa_clip[[p$slug]] <- list()
  a_prog <- area_km2(sf::st_transform(p, p$laea))
  for (L in PA) {
    if (!L$poly) next
    r <- tryCatch({
      cl <- clip_to(L$x, p, p$laea)
      if (!nrow(cl)) NULL else {
        pa_clip[[p$slug]][[L$label]] <- cl
        fp <- footprint_km2(cl)
        data.frame(prog_id = p$prog_id, slug = p$slug, pa_layer = L$label, country = L$country,
                   n_features = nrow(cl), summed_km2 = round(sum(area_km2(cl)), 1),
                   footprint_km2 = round(fp, 1), footprint_pct = round(100 * fp / a_prog, 1),
                   stringsAsFactors = FALSE)
      }
    }, error = function(e) fail("pa_by_programme", paste(p$slug, L$label), e))
    if (!is.null(r)) pa_prog[[paste(p$slug, L$label)]] <- r
  }
}
write_output(bind(pa_prog), file.path(OUT, "pa_layers_by_programme.csv"))

# =============================================================================
# 9. Is NCI land also official protected land?
# =============================================================================
log_msg("\n[9] NCI land inside official protected areas")
ov <- list(); nm <- list()
for (i in seq_len(nrow(prog))) {
  p    <- prog[i, ]
  cl_n <- nci_clip[[p$slug]]
  pas  <- pa_clip[[p$slug]]
  if (is.null(cl_n) || !nrow(cl_n) || !length(pas)) next

  r <- tryCatch({
    pa_all <- do.call(rbind, lapply(pas, function(z) sf::st_sf(geometry = sf::st_geometry(z))))
    n_u <- safe_union(sf::st_geometry(cl_n))
    p_u <- safe_union(sf::st_geometry(pa_all))
    ix  <- safe_intersection(n_u, p_u)
    a_ix <- if (is.null(ix) || !length(ix)) 0 else sum(area_km2(polygons_only(ix)))
    a_n  <- sum(area_km2(n_u)); a_p <- sum(area_km2(p_u))
    data.frame(prog_id = p$prog_id, slug = p$slug,
               nci_footprint_km2 = round(a_n, 1), pa_footprint_km2 = round(a_p, 1),
               nci_inside_pa_km2 = round(a_ix, 1),
               pct_of_nci_inside_pa = round(100 * a_ix / a_n, 1),
               pct_of_pa_inside_nci = round(100 * a_ix / a_p, 1), stringsAsFactors = FALSE)
  }, error = function(e) fail("nci_pa_overlap", p$slug, e))
  if (!is.null(r)) ov[[p$slug]] <- r

  for (lab in names(pas)) {
    L  <- pas[[lab]]
    pf <- PA[[lab]]$name_field
    if (is.na(pf)) next
    mm <- name_matches(cl_n$name_key, slugify(L[[pf]]))
    if (is.null(mm)) next
    for (k in seq_len(nrow(mm))) {
      u  <- cl_n[mm$i[k], ]; fe <- L[mm$j[k], ]
      ix <- safe_intersection(sf::st_geometry(u), sf::st_geometry(fe))
      ai <- if (is.null(ix) || !length(ix)) 0 else sum(area_km2(polygons_only(ix)))
      au <- sum(area_km2(u))
      nm[[length(nm) + 1]] <- data.frame(
        prog_id = p$prog_id, slug = p$slug, nci_unit_id = u$unit_id,
        nci_name = as.character(u[[NF$name]]), pa_layer = lab,
        pa_name = as.character(fe[[pf]]), name_field = pf,
        name_field_source = PA[[lab]]$name_source, match = mm$type[k],
        nci_area_in_programme_km2 = round(au, 1), shared_km2 = round(ai, 1),
        pct_of_nci_unit = round(100 * ai / au, 1), stringsAsFactors = FALSE)
    }
  }
}
write_output(bind(ov), file.path(OUT, "nci_pa_overlap.csv"))
write_output(bind(nm), file.path(OUT, "nci_pa_name_matches.csv"))

# =============================================================================
# 10. Overview maps (one per programme, sized to its shape)
# =============================================================================
log_msg("\n[10] Overview maps")
for (i in seq_len(nrow(prog))) {
  p <- prog[i, ]
  tryCatch({
    pp  <- sf::st_transform(p, p$laea)
    bbp <- sf::st_bbox(pp)
    asp <- (bbp[["ymax"]] - bbp[["ymin"]]) / (bbp[["xmax"]] - bbp[["xmin"]])
    w <- 7; h <- min(11, max(5, w * asp + 1.5))
    pl <- ggplot() +
      geom_sf(data = pp, fill = "grey97", colour = "grey30", linewidth = 0.4)
    pas <- pa_clip[[p$slug]]
    if (length(pas)) {
      pa_all <- do.call(rbind, lapply(pas, function(z) sf::st_sf(geometry = sf::st_geometry(z))))
      pl <- pl + geom_sf(data = pa_all, fill = "#4a7dc4", alpha = 0.35, colour = NA)
    }
    cn <- nci_clip[[p$slug]]
    if (!is.null(cn) && nrow(cn))
      pl <- pl + geom_sf(data = cn, fill = "#2e7d5b", alpha = 0.25, colour = "#1f5a41", linewidth = 0.1)
    pl <- pl + coord_sf(crs = p$laea, datum = sf::st_crs(4326)) +
      scale_x_continuous(n.breaks = 4) +
      labs(title = sprintf("P%02d  %s", p$prog_id, p[[PROG_FIELDS$name]]),
           subtitle = paste0("Green: NCI units (darker where designations overlap)\n",
                             "Blue: official protected areas"),
           caption = "Inventory overview only, not an analysis zone map") +
      theme_minimal(base_size = 9) +
      theme(axis.text = element_text(size = 6.5), plot.title.position = "plot")
    ggsave(file.path(OUT, "maps", paste0(p$slug, ".png")), pl,
           width = w, height = h, dpi = 150, bg = "white")
  }, error = function(e) fail("map", p$slug, e))
}

# =============================================================================
# 11. Write layer and field descriptions, then summarise
# =============================================================================
write_output(bind(LAYERS), file.path(OUT, "layers.csv"))
write_output(bind(FIELDS), file.path(OUT, "fields.csv"))
write_output(bind(VALUES), file.path(OUT, "field_values.csv"))
write_output(bind(FAIL),   file.path(OUT, "failures.csv"))

log_msg("\n=================================== SUMMARY ===================================")
log_msg("Programmes:")
print(prog_tab[, c("prog_id", "name", "area_km2", "area_diff_pct", "lat_centre", "width_km")],
      row.names = FALSE)
if (!is.null(pov) && nrow(pov) && !"note" %in% names(pov)) {
  log_msg("\nProgrammes sharing land:")
  print(pov[, c("prog_a", "prog_b", "shared_km2", "pct_of_a", "pct_of_b")], row.names = FALSE)
}
if (length(nci_prog)) {
  log_msg("\nNCI per programme (stacking ratio 1.00 = no overlapping designations):")
  print(bind(nci_prog)[, c("slug", "n_units", "nci_footprint_pct", "stacking_ratio")], row.names = FALSE)
}
if (!is.null(cont_tab)) {
  um <- cont_tab[cont_tab$role_hint == "umbrella candidate",
                 c("unit_id", NF$name, NF$country, NF$category, "unit_area_km2", "n_units_mostly_inside")]
  if (nrow(um)) { log_msg("\nUmbrella candidates (two or more units lie mostly inside them):")
                  print(um, row.names = FALSE) }
}
if (length(ov)) {
  log_msg("\nShare of NCI land that is also official protected land:")
  print(bind(ov)[, c("slug", "pct_of_nci_inside_pa", "pct_of_pa_inside_nci")], row.names = FALSE)
}
lay <- bind(LAYERS)
issues <- lay[lay$n_invalid_repaired > 0 | lay$n_garbled_text_values > 0 |
              lay$n_nonpolygon_dropped > 0 | lay$crs_assigned,
              c("label", "n_features", "n_invalid_repaired", "n_nonpolygon_dropped", "crs_assigned")]
if (nrow(issues)) {
  log_msg("\nLayers that needed repair or an assigned coordinate system:")
  print(issues, row.names = FALSE)
}
log_msg(if (length(FAIL)) sprintf("\n%d step(s) failed - see failures.csv", length(FAIL)) else "\nNo failures.")
end_run()
