# =============================================================================
# R/utils.R  -  shared helpers for the Programas Counterfactual project
# -----------------------------------------------------------------------------
# Sourced by 00_config.R. Defines functions only; nothing runs on load.
# =============================================================================

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# ---- Pending decisions ------------------------------------------------------
# A configuration value that has not been agreed yet. Any script that needs it
# calls require_decided() and stops, so nothing ever runs on an assumption.

pending <- function(what) structure(list(what = what), class = "pending_decision")
is_pending <- function(x) inherits(x, "pending_decision")
print.pending_decision <- function(x, ...) cat("<pending decision:", x$what, ">\n")

require_decided <- function(...) {
  nms <- c(...)
  bad <- nms[vapply(nms, function(n)
    !exists(n, inherits = TRUE) || is_pending(get(n, inherits = TRUE)), logical(1))]
  if (length(bad))
    stop("Not decided yet: ", paste(bad, collapse = ", "),
         ".\nAgree the value, record it in PROTOCOL.md, then set it in 00_config.R.",
         call. = FALSE)
  invisible(TRUE)
}

# ---- Text -------------------------------------------------------------------

# ASCII-safe lower-case key, for file names and for comparing names.
slugify <- function(x) {
  x <- as.character(x)
  x <- if (requireNamespace("stringi", quietly = TRUE))
         stringi::stri_trans_general(x, "Latin-ASCII")
       else iconv(x, to = "ASCII//TRANSLIT")
  x <- tolower(gsub("[^A-Za-z0-9]+", "_", x))
  gsub("^_+|_+$", "", x)
}

na_to <- function(x, y) ifelse(is.na(x), y, x)

# Guess a country from a file or layer name. Returns NA if not clear.
country_from_name <- function(s) {
  s <- slugify(s)
  pats <- c(Peru     = "peru|(^|_)(per|pe)(_|$)",
            Colombia = "colombia|(^|_)(col|co)(_|$)",
            Ecuador  = "ecuador|(^|_)(ecu|ec)(_|$)",
            Bolivia  = "bolivia|(^|_)(bol|bo)(_|$)",
            Mexico   = "mexico|(^|_)(mex|mx|me)(_|$)")   # NCI zips use ME_
  hit <- names(pats)[vapply(pats, function(p) grepl(p, s), logical(1))]
  if (length(hit) == 1) hit else NA_character_
}

# ---- Projection and area ----------------------------------------------------
# Lambert azimuthal equal-area centred on the feature(s). Equal-area means
# areas are exact wherever the centre sits, and unlike Albers it has no
# standard parallels, so it cannot fail for areas that straddle the equator.

local_laea <- function(x) {
  bb <- sf::st_bbox(sf::st_transform(x, 4326))
  sprintf("+proj=laea +lat_0=%.6f +lon_0=%.6f +x_0=0 +y_0=0 +datum=WGS84 +units=m +no_defs",
          (bb[["ymin"]] + bb[["ymax"]]) / 2, (bb[["xmin"]] + bb[["xmax"]]) / 2)
}

# Area of each feature in km2. Refuses geographic coordinates on purpose.
area_km2 <- function(x) {
  if (!length(sf::st_geometry(x))) return(numeric(0))
  if (isTRUE(sf::st_is_longlat(x)))
    stop("area_km2(): transform to local_laea() before measuring area.", call. = FALSE)
  as.numeric(sf::st_area(x)) / 1e6
}

# ---- Robust geometry operations ---------------------------------------------

polygons_only <- function(x) {
  if (!length(sf::st_geometry(x))) return(x)
  if (any(as.character(sf::st_geometry_type(x)) == "GEOMETRYCOLLECTION"))
    x <- suppressWarnings(sf::st_collection_extract(x, "POLYGON"))
  keep <- grepl("POLYGON", as.character(sf::st_geometry_type(x)))
  if (inherits(x, "sf")) x[keep, ] else x[keep]
}

# Union; on a topology error, retry once on a 1 m precision grid.
safe_union <- function(g) {
  r <- tryCatch(suppressMessages(sf::st_union(g)), error = function(e) NULL)
  if (is.null(r)) {
    g2 <- sf::st_make_valid(sf::st_set_precision(g, 1))
    r  <- tryCatch(suppressMessages(sf::st_union(g2)), error = function(e) NULL)
  }
  r
}

# Intersection; same retry strategy.
safe_intersection <- function(a, b) {
  r <- tryCatch(suppressWarnings(sf::st_intersection(a, b)), error = function(e) NULL)
  if (is.null(r)) {
    a2 <- sf::st_make_valid(sf::st_set_precision(a, 1))
    b2 <- sf::st_make_valid(sf::st_set_precision(b, 1))
    r  <- tryCatch(suppressWarnings(sf::st_intersection(a2, b2)), error = function(e) NULL)
  }
  r
}

# Dissolved area (km2) of a set of projected polygons: overlaps counted once.
footprint_km2 <- function(x) {
  g <- sf::st_geometry(x)
  if (!length(g)) return(0)
  u <- safe_union(g)
  if (is.null(u)) return(NA_real_)
  sum(area_km2(polygons_only(u)))
}

# Clip a WGS84 layer to one programme, returned in the programme projection.
clip_to <- function(layer_wgs, prog_wgs, crs) {
  hit  <- lengths(suppressMessages(sf::st_intersects(layer_wgs, prog_wgs))) > 0
  cand <- sf::st_transform(layer_wgs[hit, ], crs)
  if (!nrow(cand)) return(cand)
  out <- safe_intersection(cand, sf::st_geometry(sf::st_transform(prog_wgs, crs)))
  if (is.null(out)) stop("intersection failed even after precision retry")
  out <- polygons_only(out)
  out[!sf::st_is_empty(out), ]
}

# ---- Reading layers ----------------------------------------------------------
# Reads, drops Z/M, repairs invalid geometry, and returns WGS84. Everything it
# had to fix is recorded in attr(x, "read_info") so the inventory can report it.

# Coordinate system to assign when a file has none, from CRS_OVERRIDES in the
# configuration (keyed by file name without extension). NULL if not listed.
crs_override_for <- function(dsn) {
  if (!exists("CRS_OVERRIDES")) return(NULL)
  CRS_OVERRIDES[[tools::file_path_sans_ext(basename(dsn))]]
}

# Text values that show the classic signs of the wrong character set
# (UTF-8 read as Latin-1 gives A-tilde / A-circumflex; undecodable bytes give the replacement mark).
count_garbled <- function(x) {
  df  <- sf::st_drop_geometry(x)
  chr <- vapply(df, is.character, logical(1))
  if (!any(chr)) return(0L)
  sum(vapply(df[chr], function(col) sum(grepl("\u00c3|\u00c2|\ufffd", col)), integer(1)))
}

read_layer <- function(dsn, layer = NULL, crs_override = NULL) {
  rd <- function(opts = character(0)) {
    if (is.null(layer)) sf::st_read(dsn, quiet = TRUE, options = opts)
    else sf::st_read(dsn, layer = layer, quiet = TRUE, options = opts)
  }
  x <- rd()
  if (!inherits(x, "sf")) stop("no geometry in this layer")

  # Shapefiles without a .cpg leave the character set to guesswork. If the
  # text comes out garbled, re-read it as UTF-8 and keep the cleaner version.
  enc_fixed <- FALSE
  n_moj0 <- count_garbled(x)
  if (n_moj0 > 0 && grepl("\\.shp$", dsn, ignore.case = TRUE)) {
    x2 <- tryCatch(rd("ENCODING=UTF-8"), error = function(e) NULL)
    if (!is.null(x2) && count_garbled(x2) < n_moj0) { x <- x2; enc_fixed <- TRUE }
  }

  crs0 <- sf::st_crs(x)
  crs_assigned <- FALSE
  if (is.na(crs0)) {
    if (is.null(crs_override))
      stop("layer has no coordinate reference system (.prj missing) and no CRS_OVERRIDES entry")
    sf::st_crs(x) <- crs_override
    crs0 <- sf::st_crs(x)
    crs_assigned <- TRUE
  }
  types0 <- sort(unique(as.character(sf::st_geometry_type(x))))
  had_z  <- !is.null(sf::st_z_range(x))
  had_m  <- !is.null(sf::st_m_range(x))

  x  <- sf::st_zm(x, drop = TRUE, what = "ZM")
  n0 <- nrow(x)
  x  <- x[!sf::st_is_empty(x), ]
  n_empty <- n0 - nrow(x)

  v <- suppressWarnings(sf::st_is_valid(x))
  n_bad <- sum(!v | is.na(v))
  if (n_bad > 0) x <- sf::st_make_valid(x)

  n1 <- nrow(x)
  is_poly <- length(types0) > 0 && all(grepl("POLYGON", types0))
  if (is_poly) x <- polygons_only(x)
  x <- x[!sf::st_is_empty(x), ]
  n_nonpoly <- n1 - nrow(x)

  x <- sf::st_transform(x, 4326)

  n_moj <- count_garbled(x)

  attr(x, "read_info") <- list(
    dsn = dsn, layer = layer %||% NA_character_, n_features = nrow(x),
    geometry_types = paste(types0, collapse = ";"), polygon_layer = is_poly,
    had_z = had_z, had_m = had_m,
    source_crs = if (crs_assigned) paste0("EPSG:", crs0$epsg, " (assigned from CRS_OVERRIDES)")
                 else crs0$input %||% "unnamed",
    source_epsg = crs0$epsg %||% NA_integer_, crs_assigned = crs_assigned,
    n_invalid_repaired = n_bad, n_empty_dropped = n_empty,
    n_nonpolygon_dropped = n_nonpoly, n_garbled_text_values = n_moj,
    encoding_fixed = enc_fixed)
  x
}

# ---- Configuration tables (mapping files in <SCRIPT_DIR>/config) ---------------
# Robust to the two ways Excel changes a CSV on saving: older Windows character
# set instead of UTF-8, and semicolons instead of commas (Spanish locale).

read_mapping <- function(path) {
  if (!file.exists(path)) stop("Configuration table not found: ", path, call. = FALSE)
  raw <- readLines(path, warn = FALSE, encoding = "bytes")
  enc <- if (all(validUTF8(raw))) "UTF-8" else "windows-1252"
  first <- raw[1]
  delim <- if (nchar(gsub("[^;]", "", first)) > nchar(gsub("[^,]", "", first))) ";" else ","
  df <- readr::read_delim(path, delim = delim, locale = readr::locale(encoding = enc),
                          col_types = readr::cols(.default = readr::col_character()),
                          trim_ws = TRUE, show_col_types = FALSE)
  attr(df, "source") <- sprintf("%s (%s, '%s')", basename(path), enc, delim)
  df
}

# A table is usable only when every row is marked confirmed; otherwise it stays
# a pending decision and any script that needs it stops.
load_config_table <- function(file, what) {
  t <- read_mapping(file.path(CONFIG_TABLE_DIR, file))
  if ("status" %in% names(t) && any(is.na(t$status) | t$status != "confirmed"))
    return(pending(sprintf("%s: %d of %d rows not yet confirmed in config/%s", what,
                           sum(is.na(t$status) | t$status != "confirmed"), nrow(t), file)))
  t
}

# Classify features with a rules table. Rules apply in file order and the first
# match wins. match = "exact" (accent- and case-insensitive), "regex", or "all".
apply_mapping <- function(attrs, rules, layer_key, type_col = "management_type") {
  r   <- rules[rules$layer_key == layer_key, ]
  out <- rep(NA_character_, nrow(attrs))
  for (k in seq_len(nrow(r))) {
    todo <- is.na(out)
    if (!any(todo)) break
    m <- r$match[k]
    hit <- if (m == "all") todo else {
      fld <- r$field[k]
      if (!fld %in% names(attrs))
        stop("Rule for ", layer_key, " uses field '", fld, "', which is not in the layer.", call. = FALSE)
      v <- as.character(attrs[[fld]])
      if (m == "exact") todo & !is.na(v) & slugify(v) == slugify(r$value[k])
      else if (m == "regex") todo & !is.na(v) &
        grepl(sub("^\\(\\?i\\)", "", r$value[k]), v, ignore.case = TRUE, perl = TRUE)
      else stop("Unknown match type '", m, "' in the rules for ", layer_key, call. = FALSE)
    }
    out[hit] <- r[[type_col]][k]
  }
  out
}

# Stop if any feature was left without a type, listing the values to add.
require_complete_mapping <- function(types, attrs, layer_key, fields) {
  if (!anyNA(types)) return(invisible(TRUE))
  f <- intersect(fields, names(attrs))
  bad <- if (length(f)) unique(as.character(attrs[[f[1]]][is.na(types)])) else "?"
  stop(sprintf(paste0("%s: %d feature(s) have no type. Unmapped values: %s\n",
                      "Add a rule to the configuration table, then run again."),
               layer_key, sum(is.na(types)), paste(head(bad, 10), collapse = " | ")), call. = FALSE)
}

# All vector datasets inside a folder (shapefile, geopackage, file geodatabase...).
find_vector_dsns <- function(dir) {
  f   <- list.files(dir, recursive = TRUE, full.names = TRUE)
  gdb <- unique(dirname(f)[grepl("\\.gdb$", dirname(f), ignore.case = TRUE)])
  f   <- f[!grepl("\\.gdb/", f, ignore.case = TRUE)]
  c(f[grepl("\\.(shp|gpkg|geojson|kml|kmz)$", f, ignore.case = TRUE)], gdb)
}

# ---- Describing attribute tables ---------------------------------------------

describe_fields <- function(x, label) {
  df <- sf::st_drop_geometry(x)
  if (!ncol(df)) return(NULL)
  do.call(rbind, lapply(names(df), function(nm) {
    v  <- df[[nm]]
    blank <- if (is.character(v)) !is.na(v) & trimws(v) == "" else rep(FALSE, length(v))
    vv <- v[!is.na(v)]
    data.frame(layer = label, field = nm, type = class(v)[1], n = length(v),
               n_missing = sum(is.na(v) | blank), n_unique = length(unique(vv)),
               examples = paste(head(unique(as.character(vv)), 5), collapse = " | "),
               stringsAsFactors = FALSE)
  }))
}

# Value counts for text fields with few enough distinct values to be categories.
categorical_values <- function(x, label, max_levels = 60) {
  df  <- sf::st_drop_geometry(x)
  out <- list()
  for (nm in names(df)) {
    v <- df[[nm]]
    if (!(is.character(v) || is.factor(v))) next
    v <- as.character(v)
    if (length(unique(v)) > max_levels) next
    tb <- as.data.frame(table(value = v, useNA = "ifany"), stringsAsFactors = FALSE)
    out[[nm]] <- data.frame(layer = label, field = nm, value = tb$value, n = tb$Freq,
                            stringsAsFactors = FALSE)
  }
  if (length(out)) do.call(rbind, out) else NULL
}

# Fields whose names look like a given role. Reports every candidate.
detect_fields <- function(x, patterns) {
  df <- sf::st_drop_geometry(x)
  do.call(rbind, lapply(names(patterns), function(role) {
    hits <- grep(patterns[[role]], names(df), ignore.case = TRUE, value = TRUE)
    if (!length(hits))
      return(data.frame(role = role, field = NA_character_, n_unique = NA_integer_,
                        examples = NA_character_, stringsAsFactors = FALSE))
    data.frame(role = role, field = hits,
               n_unique = vapply(hits, function(h) length(unique(df[[h]])), integer(1)),
               examples = vapply(hits, function(h)
                 paste(head(unique(as.character(df[[h]])), 4), collapse = " | "), character(1)),
               row.names = NULL, stringsAsFactors = FALSE)
  }))
}

name_field <- function(x) {
  nms <- names(sf::st_drop_geometry(x))
  h <- grep("nomb|^name$|^name_|denomin|^nom$|^nom_", nms, ignore.case = TRUE, value = TRUE)
  if (length(h)) h[1] else NA_character_
}

# Pairs of names that match exactly, or where one contains the other
# (both at least min_chars long, to avoid trivial matches).
name_matches <- function(a_keys, b_keys, min_chars = 6) {
  res <- list()
  for (i in seq_along(a_keys)) {
    a <- a_keys[i]
    if (is.na(a) || !nzchar(a)) next
    long_enough <- nchar(a) >= min_chars & !is.na(b_keys) & nchar(b_keys) >= min_chars
    contains <- grepl(a, b_keys, fixed = TRUE) |
                vapply(b_keys, function(b) !is.na(b) && grepl(b, a, fixed = TRUE), logical(1))
    hit <- which((!is.na(b_keys) & b_keys == a) | (long_enough & contains))
    if (length(hit))
      res[[length(res) + 1]] <- data.frame(i = i, j = hit,
                                           type = ifelse(b_keys[hit] == a, "exact", "partial"))
  }
  if (length(res)) do.call(rbind, res) else NULL
}

# ---- Run logging, input checksums, output manifest ---------------------------

.RUN <- new.env()

log_msg <- function(...) {
  msg <- paste0(...)
  cat(msg, "\n", sep = "")
  if (!is.null(.RUN$log)) cat(msg, "\n", sep = "", file = .RUN$log, append = TRUE)
}

start_run <- function(script) {
  .RUN$script <- script
  .RUN$id     <- format(Sys.time(), "%Y%m%d_%H%M%S")
  .RUN$t0     <- Sys.time()
  .RUN$log    <- file.path(DIR$logs, sprintf("%s_%s.log", .RUN$id, sub("\\.R$", "", script)))
  log_msg("Run ", .RUN$id, " | ", script, " | config ", CONFIG_VERSION)
  log_msg("R ", R.version$major, ".", R.version$minor, " on ", Sys.info()[["sysname"]])
  pk <- c(PKG_REQUIRED, PKG_OPTIONAL)
  pk <- pk[vapply(pk, requireNamespace, logical(1), quietly = TRUE)]
  log_msg("Packages: ", paste(sprintf("%s %s", pk,
          vapply(pk, function(p) as.character(utils::packageVersion(p)), "")), collapse = ", "))
  sv <- sf::sf_extSoftVersion()
  log_msg("GEOS ", unname(sv["GEOS"]), " | GDAL ", unname(sv["GDAL"]),
          " | PROJ ", unname(sv["PROJ"]))
  invisible(.RUN$id)
}

end_run <- function() {
  dt <- as.numeric(difftime(Sys.time(), .RUN$t0, units = "mins"))
  log_msg(sprintf("Finished in %.1f min. Log: %s", dt, .RUN$log))
}

# The files that hold a dataset's content. For a shapefile, only the data
# files: ArcGIS lock files, spatial indexes (.sbn/.sbx) and .xml metadata are
# rewritten whenever the layer is opened, and would make the checksum change
# when the data has not. For a folder, every file except locks.
file_set <- function(path) {
  if (dir.exists(path)) {
    f <- list.files(path, recursive = TRUE, full.names = TRUE)
    return(sort(f[!grepl("\\.lock$", f, ignore.case = TRUE)]))
  }
  if (!grepl("\\.shp$", path, ignore.case = TRUE)) return(path)
  stem <- tools::file_path_sans_ext(basename(path))
  core <- tolower(paste0(stem, c(".shp", ".shx", ".dbf", ".prj", ".cpg")))
  sibs <- list.files(dirname(path), full.names = TRUE)
  sort(sibs[tolower(basename(sibs)) %in% core])
}

# One checksum for a whole dataset (combines the checksum of each file).
checksum <- function(path) {
  f <- file_set(path)
  if (!length(f)) return(NA_character_)
  h  <- tools::md5sum(f)
  tf <- tempfile()
  writeLines(paste(basename(names(h)), unname(h)), tf)
  unname(tools::md5sum(tf))
}

# Records every input with its checksum, and warns if one changed since the
# previous run. History is kept in _logs/input_history.csv.
register_inputs <- function(paths) {
  df <- do.call(rbind, lapply(names(paths), function(nm) {
    p  <- paths[[nm]]
    ex <- file.exists(p)
    data.frame(input = nm, path = p, exists = ex,
               modified = if (ex) format(file.mtime(p), "%Y-%m-%d %H:%M:%S") else NA_character_,
               size_mb  = if (ex) round(sum(file.size(file_set(p))) / 1e6, 2) else NA_real_,
               md5      = if (ex) checksum(p) else NA_character_,
               stringsAsFactors = FALSE)
  }))
  hist <- file.path(DIR$logs, "input_history.csv")
  if (file.exists(hist)) {
    h <- readr::read_csv(hist, show_col_types = FALSE)
    h <- h[!duplicated(h$path, fromLast = TRUE), c("path", "md5")]
    cmp <- merge(df[, c("input", "path", "md5")], h, by = "path", suffixes = c("", "_prev"))
    chg <- cmp[!is.na(cmp$md5_prev) & !is.na(cmp$md5) & cmp$md5 != cmp$md5_prev, ]
    for (i in seq_len(nrow(chg)))
      log_msg("NOTE: input has changed since the previous run -> ", chg$input[i])
  }
  readr::write_excel_csv(cbind(run_id = .RUN$id, df), hist, append = file.exists(hist), na = "")
  df
}

# Write a results table and record it in _logs/manifest.csv. Outputs that are
# not in the manifest were not produced by this pipeline and must not be used.
write_output <- function(df, path) {
  if (is.null(df) || !nrow(df)) df <- data.frame(note = "nothing to report")
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  readr::write_excel_csv(df, path, na = "")
  rec <- data.frame(file = normalizePath(path, winslash = "/", mustWork = FALSE),
                    script = .RUN$script, run_id = .RUN$id,
                    written = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                    nrow = nrow(df), ncol = ncol(df), md5 = unname(tools::md5sum(path)),
                    stringsAsFactors = FALSE)
  mf <- file.path(DIR$logs, "manifest.csv")
  readr::write_excel_csv(rec, mf, append = file.exists(mf), na = "")
  invisible(path)
}

# ---- Helpers for building zones (02a) ------------------------------------------

has_rows <- function(x) !is.null(x) && NROW(x) > 0

# Difference; on a topology error, retry once on a 1 m precision grid.
# Always pass a SINGLE (unioned) geometry as b: st_difference with several
# geometries in b returns one result per pair, not x minus all of b.
safe_difference <- function(a, b) {
  r <- tryCatch(suppressWarnings(sf::st_difference(a, b)), error = function(e) NULL)
  if (is.null(r)) {
    a2 <- sf::st_make_valid(sf::st_set_precision(a, 1))
    b2 <- sf::st_make_valid(sf::st_set_precision(b, 1))
    r  <- tryCatch(suppressWarnings(sf::st_difference(a2, b2)), error = function(e) NULL)
  }
  if (is.null(r)) return(NULL)
  if (inherits(r, "sf")) r[!sf::st_is_empty(r), ] else r[!sf::st_is_empty(r)]
}

# Split overlapping polygons into non-overlapping pieces. Every location ends up
# in exactly one piece; column `origins` lists the rows of x covering it and
# `n.overlaps` how many there are.
partition <- function(x) {
  # sf can skip a piece it cannot compute and only print "geometry errors: n".
  # Everything sf prints or messages here is captured and returned in
  # attr(r, "geos_notes"), so the calling script can record it. Lost pieces
  # themselves are caught by the coverage check in 02a.
  notes <- character(0)
  run <- function(xx) {
    out <- NULL
    txt <- utils::capture.output(out <- withCallingHandlers(
      tryCatch(suppressWarnings(sf::st_intersection(xx)), error = function(e) NULL),
      message = function(m) { notes <<- c(notes, conditionMessage(m)); invokeRestart("muffleMessage") }))
    notes <<- c(notes, txt)
    out
  }
  xx <- sf::st_sf(rid = seq_len(nrow(x)), geometry = sf::st_geometry(x))
  r <- run(xx)
  if (is.null(r)) {
    xx <- sf::st_make_valid(sf::st_set_precision(xx, 1))
    r  <- run(xx)
  }
  if (is.null(r)) stop("could not split overlapping polygons into pieces")
  r <- polygons_only(r)
  r <- r[!sf::st_is_empty(r), ]
  notes <- trimws(notes[nzchar(trimws(notes))])
  attr(r, "geos_notes") <- paste(unique(notes), collapse = "; ")
  r
}

# Move a previous run's output folder into _archive so old and new never mix.
archive_outputs <- function(out_dir, label) {
  if (!dir.exists(out_dir) || !length(list.files(out_dir, recursive = TRUE))) return(invisible(FALSE))
  arch <- file.path(dirname(out_dir), "_archive", paste0(label, "_before_", .RUN$id))
  dir.create(dirname(arch), recursive = TRUE, showWarnings = FALSE)
  ok <- suppressWarnings(file.rename(out_dir, arch))
  if (ok) log_msg("Previous ", label, " outputs moved to ", arch)
  else log_msg("WARNING: could not move the previous ", label, " outputs (is a file open?).",
               " They will be overwritten, and files no longer produced may remain.")
  invisible(ok)
}

# Record a non-table output (GeoPackage, image) in the manifest.
register_file <- function(path, n = NA) {
  rec <- data.frame(file = normalizePath(path, winslash = "/", mustWork = FALSE),
                    script = .RUN$script, run_id = .RUN$id,
                    written = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                    nrow = n, ncol = NA, md5 = unname(tools::md5sum(path)),
                    stringsAsFactors = FALSE)
  mf <- file.path(DIR$logs, "manifest.csv")
  readr::write_excel_csv(rec, mf, append = file.exists(mf), na = "")
  invisible(path)
}

# All official protected-area layers, ready for zoning: one sf per layer with
# layer_key, country, pa_name and mgmt_type (from PA_GOVERNANCE_MAP), WGS84.
# Uses the working copies unzipped by 01_inventory.R, unzipping again if needed.
# Stops if any area has no management type.
load_official_layers <- function() {
  require_decided("PA_GOVERNANCE_MAP", "PA_NAME_FIELDS")
  zips <- list.files(IN$pa_zip_dir, pattern = "\\.zip$", full.names = TRUE, ignore.case = TRUE)
  out  <- list()
  for (z in zips) {
    key <- slugify(tools::file_path_sans_ext(basename(z)))
    if (key %in% names(PA_EXCLUDE)) { log_msg("  ", key, ": excluded (D17)"); next }
    dest <- file.path(DIR$inputs, "national_pas", key)
    if (!dir.exists(dest) || !length(find_vector_dsns(dest))) {
      dir.create(dest, recursive = TRUE, showWarnings = FALSE)
      utils::unzip(z, exdir = dest, overwrite = TRUE)
    }
    for (d in find_vector_dsns(dest)) for (ly in sf::st_layers(d)$name) {
      x <- read_layer(d, ly, crs_override = crs_override_for(d))
      if (!isTRUE(attr(x, "read_info")$polygon_layer)) next
      attrs <- sf::st_drop_geometry(x)
      mt <- apply_mapping(attrs, PA_GOVERNANCE_MAP, key)
      require_complete_mapping(mt, attrs, key,
                               unique(PA_GOVERNANCE_MAP$field[PA_GOVERNANCE_MAP$layer_key == key]))
      nf <- PA_NAME_FIELDS[[key]]
      out[[paste(key, ly, sep = "/")]] <- sf::st_sf(
        layer_key = key, country = na_to(country_from_name(basename(z)), "unknown"),
        pa_name = if (!is.null(nf) && nf %in% names(attrs)) as.character(attrs[[nf]]) else NA_character_,
        mgmt_type = mt, geometry = sf::st_geometry(x))
      tb <- table(mt)
      log_msg(sprintf("  %-34s %5d areas | %s", key, nrow(x),
                      paste(sprintf("%s %d", names(tb), as.integer(tb)), collapse = ", ")))
    }
  }
  out
}


# ---- Search windows and roads (shared by 03_profile.R and 05_outcomes.R) ---------
# A lon/lat rectangle around points, w degrees wider on every side, with edges
# densified every 0.05 degrees so they stay true when projected.
window_polygon <- function(ll, w) {
  bb <- sf::st_bbox(ll)
  x0 <- bb[["xmin"]] - w; x1 <- bb[["xmax"]] + w; y0 <- bb[["ymin"]] - w; y1 <- bb[["ymax"]] + w
  sx <- seq(x0, x1, length.out = max(2, ceiling((x1 - x0) / 0.05)))
  sy <- seq(y0, y1, length.out = max(2, ceiling((y1 - y0) / 0.05)))
  ring <- rbind(cbind(sx, y0), cbind(x1, sy[-1]), cbind(rev(sx)[-1], y1), cbind(x0, rev(sy)[-1]))
  sf::st_sfc(sf::st_polygon(list(unname(ring))), crs = 4326)
}

# GRIP4 file geodatabases: unzipped once into 00_inputs/grip4.
grip4_gdbs <- function() {
  grip_dir <- file.path(DIR$inputs, "grip4")
  dir.create(grip_dir, recursive = TRUE, showWarnings = FALSE)
  for (z in list.files(IN$grip4_dir, pattern = "\\.zip$", full.names = TRUE)) {
    gdb <- unique(sub("/.*$", "", grep("\\.gdb/", utils::unzip(z, list = TRUE)$Name, value = TRUE)))
    if (length(gdb) && !dir.exists(file.path(grip_dir, gdb[1]))) {
      log_msg("  Unzipping ", basename(z), " (once)")
      utils::unzip(z, exdir = grip_dir)
    }
  }
  g <- list.dirs(grip_dir, recursive = FALSE)
  g <- g[grepl("\\.gdb$", g)]
  if (!length(g)) stop("No GRIP4 .gdb found in ", grip_dir, call. = FALSE)
  g
}

# Exact distance (km) from each point (pt_id, longitude, latitude) to the nearest
# GRIP4 road, in an equal-area projection centred on the points. Roads are read
# only within w degrees of the points; a distance is flagged uncertain when the
# edge of that window is closer than the road found.
road_distance_window <- function(pts, gdbs, w) {
  ll  <- sf::st_as_sf(pts, coords = c("longitude", "latitude"), crs = 4326)
  win <- window_polygon(ll, w)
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
  margin <- as.numeric(sf::st_distance(p, sf::st_boundary(sf::st_transform(win, crs))))
  out$road_dist_km   <- dist / 1000
  out$road_uncertain <- dist > margin
  list(d = out, n_roads = length(r))
}

# Read only the features of a layer that fall in a lon/lat window, whatever the
# layer's own coordinate system (the filter must be given in that system).
read_in_window <- function(dsn, win_ll) {
  lyr <- sf::st_layers(dsn)$name[1]
  crs0 <- sf::st_crs(sf::st_read(dsn, query = sprintf('SELECT * FROM "%s" WHERE FID < 1', lyr), quiet = TRUE))
  if (is.na(crs0)) stop("No coordinate system in ", dsn, call. = FALSE)
  wkt <- sf::st_as_text(sf::st_as_sfc(sf::st_bbox(sf::st_transform(win_ll, crs0))))
  x <- sf::st_read(dsn, layer = lyr, wkt_filter = wkt, quiet = TRUE)
  if (!nrow(x)) return(x)
  sf::st_make_valid(sf::st_zm(x))
}
