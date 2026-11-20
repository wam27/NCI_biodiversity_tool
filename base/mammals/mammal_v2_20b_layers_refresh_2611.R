# =============================================================================
# mammal_v2_20b_layers_refresh_2611.R     NEW NCI AREAS (pa), PROJECTED AREAS (potenciales)
#                                          AND NATIONAL PROTECTED AREAS (wdpa)        Nov 2026
#
# WHY: in Nov 2026 three layers were replaced (update_nci_layers_2610.R and
#      update_national_pa_layer_2611.R). The mammal numbers per area live in three progress files
#      written by scripts 04 (land maps), 04b (marine maps) and 19 (IUCN ranges). Re-running 04 / 04b / 19
#      for all six layers would take many hours. Only the rows of the three changed layers are wrong, so this
#      script recomputes ONLY those rows - with exactly the same code as scripts 04, 04b and 19 - and swaps
#      them into the three progress files. It is the same idea as mammal_v2_20_programs_refresh.R (October),
#      extended to three layers. The whole layer is replaced (not only the new codes), so no row of a
#      retired area code stays behind.
#
#      Overlap in km2 (needed for WEGE) is measured for pa and potenciales only, as in script 04;
#      the national layer (wdpa) is presence only, as before.
#
# STEP 1 - SELF TEST (recommended): leave SELF_TEST <- TRUE and Source. It re-does the OLD pa and
#      potenciales layers (the 2510 backups) and compares with the rows already in the progress files.
#      It must say IDENTICAL (or a handful of border slivers). Writes NOTHING. Add "wdpa" to TEST_LAYERS
#      only if you want to wait for the 3,785 old areas too (it is the same code, presence only).
# STEP 2 - REAL RUN: SELF_TEST <- FALSE, Source again. It backs up the three progress files (once,
#      *_before_layers2611.csv) and replaces the rows of pa, potenciales and wdpa. Then, in this order:
#         mammal_v2_09_backbone_v12.R        (long table, sliver rule)
#         mammal_v2_11_metrics.R             (area metrics, WEGE)
#         mammal_v2_15_occ_clean_join.R      (records x layers; reads the layer files itself)
#         build_mammal_occ_area_table.R      (NEW: dashboard table of recorded species per area)
#         mammal_v2_16_occ_effort_adequacy.R
#         mammal_v2_17_report_tables.R       (report tables + report_numbers.csv)
#         mammal_v2_19_iucn_richness.R       (finds every species done -> rebuilds only T01b/T01c)
#         mammal_v2_21b_dashboard_layers_2611.R   (NEW: dashboard file rows of the three layers)
#
# Send me  mammal_v2_20b_layers_refresh_log.txt  (v2 folder).
# TESTED here on copies of your real progress files and layers, with a small stand-in for the 12.5 GB MDD file.
# =============================================================================
suppressPackageStartupMessages({ library(sf) })

#### 0. SETTINGS ####
SELF_TEST   <- FALSE                       # TRUE = check on the OLD layers, write nothing
TEST_LAYERS <- c("pa", "potenciales")     # layers used by the self test (add "wdpa" for a complete test)
LAYERS      <- c("pa", "potenciales", "wdpa")      # layers that are replaced
WEGE_LAYERS <- c("pa", "potenciales")     # overlap km2 is measured here only (as script 04)
if (!exists("ROOT")) ROOT <- "Z:/NCI_2026/Data"
OUT <- file.path(ROOT, "Lists/List of Mammals/v2"); RDS_DIR <- file.path(ROOT, "RDS")
SRC_MDD  <- file.path(ROOT, "Ranges/MAMMALS_MDD/MDD_ALL_spatial.gpkg")
SRC_IUCN <- file.path(ROOT, "Ranges/MAMMALS_IUCN/IUCN_ALL_spatial.gpkg")
LAYER_NEW <- c(pa = "pa_sf.rds", potenciales = "potenciales_sf.rds", wdpa = "wdpa_sf.rds")
LAYER_OLD <- c(pa = "pa_sf_2510_BACKUP.rds", potenciales = "potenciales_sf_2510_BACKUP.rds", wdpa = "wdpa_sf_2510_BACKUP.rds")
CK_LAND   <- file.path(OUT, "overlay_checkpoint.csv")          # script 04
CK_MARINE <- file.path(OUT, "overlay_marine_checkpoint.csv")   # script 04b
CK_IUCN   <- file.path(OUT, "iucn_presence_checkpoint.csv")    # script 19
CK_IUCN_DONE <- file.path(OUT, "iucn_species_done.csv")
BATCH <- 10; IUCN_BATCH <- 25
EQUAL_AREA_CRS <- "+proj=eqearth +datum=WGS84 +units=m +no_defs"
PRESENCE_OK <- 1; ORIGIN_OK <- 1                                # as script 19
sf::sf_use_s2(FALSE)
say  <- function(...) cat(sprintf(...), "\n", sep = ""); hdr <- function(t) cat("\n=====", t, "=====\n")
norm <- function(x) trimws(gsub("_", " ", x))
t0 <- Sys.time(); el <- function() as.numeric(difftime(Sys.time(), t0, units = "mins"))

# one sf per layer: repaired, equal-area, only area_code
prep_layers <- function(files, layers) {
  out <- lapply(layers, function(l) {
    f <- file.path(RDS_DIR, files[[l]]); if (!file.exists(f)) stop("Missing layer file: ", f)
    x <- readRDS(f); if (!"area_code" %in% names(x)) stop(f, " has no area_code")
    x <- sf::st_make_valid(x); x <- x[!sf::st_is_empty(x), ]
    sf::st_make_valid(sf::st_transform(x, EQUAL_AREA_CRS))[, "area_code"]
  }); names(out) <- layers; out
}

# ---- land maps: identical to script 04 ----
overlay_land <- function(nci, names_land) {
  lay <- sf::st_layers(SRC_MDD)$name[1]
  idx <- sf::st_read(SRC_MDD, quiet = TRUE, query = sprintf('SELECT CAST(fid AS INTEGER) AS row_id, sciname FROM "%s"', lay))
  idx$name12 <- norm(idx$sciname); idx <- idx[idx$name12 %in% names_land, ]
  say("land: %d map rows for %d species", nrow(idx), length(unique(idx$name12)))
  lay_union <- lapply(intersect(WEGE_LAYERS, names(nci)), function(l) sf::st_union(sf::st_geometry(nci[[l]]))); names(lay_union) <- intersect(WEGE_LAYERS, names(nci))
  out <- list(); failed <- character(0)
  bs <- split(idx$row_id, ceiling(seq_along(idx$row_id) / BATCH))
  for (b in seq_along(bs)) {
    x <- sf::st_read(SRC_MDD, quiet = TRUE, query = sprintf('SELECT * FROM "%s" WHERE fid IN (%s)', lay, paste(bs[[b]], collapse = ",")))
    if (!nrow(x)) next
    x$name12 <- norm(x$sciname); g_all <- sf::st_geometry(sf::st_transform(x, EQUAL_AREA_CRS))
    for (i in seq_along(g_all)) {
      r <- tryCatch({
        g <- g_all[i]; if (!isTRUE(sf::st_is_valid(g))) g <- sf::st_make_valid(g)
        res <- list()
        for (lid in names(nci)) {
          poly <- nci[[lid]]; h <- sf::st_intersects(g, poly)[[1]]
          if (!length(h)) next
          ov <- rep(NA_real_, length(h))
          if (lid %in% WEGE_LAYERS) {
            gc <- suppressWarnings(sf::st_intersection(g, lay_union[[lid]]))
            ov <- vapply(h, function(k) {
              if (!length(gc) || all(sf::st_is_empty(gc))) return(0)
              it <- suppressWarnings(sf::st_intersection(gc, sf::st_geometry(poly)[k]))
              if (!length(it)) 0 else sum(as.numeric(sf::st_area(it))) / 1e6 }, numeric(1))
          }
          res[[lid]] <- data.frame(batch_start = NA_integer_, name12 = x$name12[i], layer = lid,
                                   area_code = poly$area_code[h], overlap_km2 = ov, stringsAsFactors = FALSE)
        }
        do.call(rbind, res)
      }, error = function(e) { failed <<- c(failed, x$name12[i]); NULL })
      if (!is.null(r)) out[[length(out) + 1]] <- r
    }
    if (b %% 10 == 0 || b == length(bs)) say("  land batch %d/%d  [%.1f min]", b, length(bs), el())
  }
  if (length(failed)) say("land maps that FAILED: %s", paste(unique(failed), collapse = "; "))
  do.call(rbind, out)
}

# ---- marine maps: identical to script 04b (crop to the study region, presence only) ----
overlay_marine <- function(nci, names_marine, crop_box) {
  lay <- sf::st_layers(SRC_MDD)$name[1]
  idx <- sf::st_read(SRC_MDD, quiet = TRUE, query = sprintf('SELECT CAST(fid AS INTEGER) AS row_id, sciname FROM "%s"', lay))
  idx$name12 <- norm(idx$sciname); idx <- idx[idx$name12 %in% names_marine, ]
  say("marine: %d map rows for %d species", nrow(idx), length(unique(idx$name12)))
  out <- list(); failed <- character(0)
  for (rid in idx$row_id) {
    x <- sf::st_read(SRC_MDD, quiet = TRUE, query = sprintf('SELECT * FROM "%s" WHERE fid = %d', lay, rid))
    if (!nrow(x)) next
    nm <- norm(x$sciname[1])
    r <- tryCatch({
      g <- tryCatch(suppressWarnings(sf::st_crop(sf::st_geometry(x)[1], crop_box)),
                    error = function(e) suppressWarnings(sf::st_crop(sf::st_make_valid(sf::st_geometry(x)[1]), crop_box)))
      if (length(g) == 0 || all(sf::st_is_empty(g))) NULL else {
        g <- sf::st_transform(g, EQUAL_AREA_CRS); if (!isTRUE(sf::st_is_valid(g))) g <- sf::st_make_valid(g)
        res <- lapply(names(nci), function(lid) { h <- sf::st_intersects(g, nci[[lid]])[[1]]
          if (!length(h)) NULL else data.frame(batch_start = NA_integer_, name12 = nm, layer = lid,
                                               area_code = nci[[lid]]$area_code[h], overlap_km2 = NA_real_, stringsAsFactors = FALSE) })
        do.call(rbind, res)
      }
    }, error = function(e) { failed <<- c(failed, nm); NULL })
    if (!is.null(r)) out[[length(out) + 1]] <- r
  }
  if (length(failed)) say("marine maps that FAILED: %s", paste(unique(failed), collapse = "; "))
  say("  marine done [%.1f min]", el())
  do.call(rbind, out)
}

# ---- IUCN ranges: identical to script 19 (native + extant, union, touches) ----
overlay_iucn <- function(nci, iucn_names) {
  lay <- sf::st_layers(SRC_IUCN)$name[1]; out <- list()
  bs <- split(iucn_names, ceiling(seq_along(iucn_names) / IUCN_BATCH))
  for (b in seq_along(bs)) {
    nm <- bs[[b]]
    g <- tryCatch(sf::st_read(SRC_IUCN, quiet = TRUE, query = sprintf('SELECT * FROM "%s" WHERE sci_name IN (%s)', lay,
              paste0("'", gsub("'", "''", nm), "'", collapse = ","))), error = function(e) { cat("  query failed:", conditionMessage(e), "\n"); NULL })
    if (is.null(g) || !nrow(g)) next
    names(g) <- ifelse(names(g) == attr(g, "sf_column"), names(g), tolower(names(g)))
    if ("presence" %in% names(g)) g <- g[g$presence %in% PRESENCE_OK, ]
    if ("origin"   %in% names(g)) g <- g[g$origin   %in% ORIGIN_OK, ]
    for (k in seq_along(nm)) {
      gk <- g[g$sci_name == nm[k], ]; if (!nrow(gk)) next
      u <- tryCatch(sf::st_union(sf::st_make_valid(sf::st_transform(sf::st_geometry(gk), EQUAL_AREA_CRS))), error = function(e) NULL)
      if (is.null(u)) next
      for (lid in names(nci)) { h <- sf::st_intersects(u, nci[[lid]])[[1]]
        if (length(h)) out[[length(out) + 1]] <- data.frame(sci_name = nm[k], layer = lid, area_code = nci[[lid]]$area_code[h],
                                                            km2_in_area = NA_real_, stringsAsFactors = FALSE) }
    }
    if (b %% 10 == 0 || b == length(bs)) say("  IUCN batch %d/%d  [%.1f min]", b, length(bs), el())
  }
  do.call(rbind, out)
}

compare <- function(lbl, old_rows, new_rows, key_cols) {
  a <- unique(do.call(paste, old_rows[, key_cols])); b <- unique(do.call(paste, new_rows[, key_cols]))
  same <- length(intersect(a, b)); verdict <- if (length(a) == same && length(b) == same) "IDENTICAL" else "DIFFERENT"
  say("%-7s pairs: existing %d | recomputed %d | both %d | only existing %d | only recomputed %d  -> %s",
      lbl, length(a), length(b), same, length(setdiff(a, b)), length(setdiff(b, a)), verdict)
  if (verdict == "DIFFERENT") { cat("  only existing (first 10):\n"); print(head(setdiff(a, b), 10)); cat("  only recomputed (first 10):\n"); print(head(setdiff(b, a), 10)) }
}

main <- function() {
  say("SCRIPT mammal_v2_20b | SELF_TEST = %s | %s", SELF_TEST, format(Sys.time()))
  use <- if (SELF_TEST) TEST_LAYERS else LAYERS
  files <- if (SELF_TEST) LAYER_OLD else LAYER_NEW
  for (f in c(SRC_MDD, SRC_IUCN, CK_LAND, CK_MARINE, CK_IUCN, CK_IUCN_DONE, file.path(RDS_DIR, files[use]))) if (!file.exists(f)) stop("Missing file: ", f)
  nci <- prep_layers(files, use)
  for (l in use) say("layer %-11s %5d polygons (%s)", l, nrow(nci[[l]]), if (SELF_TEST) "OLD, self test" else "NEW")
  if (!SELF_TEST) {
    old_codes <- unlist(lapply(LAYERS, function(l) readRDS(file.path(RDS_DIR, LAYER_OLD[[l]]))$area_code))
    new_codes <- unlist(lapply(nci, function(x) x$area_code))
    if (any(duplicated(new_codes))) stop("Duplicate area codes in the new layers")
    say("codes in the new layers also present in the 2510 backups: %d of %d (the rest are new codes)", sum(new_codes %in% old_codes), length(new_codes))
  }

  ck_land <- read.csv(CK_LAND, stringsAsFactors = FALSE); ck_mar <- read.csv(CK_MARINE, stringsAsFactors = FALSE)
  ck_iucn <- read.csv(CK_IUCN, stringsAsFactors = FALSE, encoding = "UTF-8"); done <- read.csv(CK_IUCN_DONE, stringsAsFactors = FALSE, encoding = "UTF-8")
  # species universe: every species that appears anywhere in the existing runs (the study region has not changed)
  names_land   <- unique(ck_land$name12); names_marine <- unique(ck_mar$name12)
  iucn_names   <- done$sci_name[!is.na(done$range_km2)]
  say("species to overlay: land %d | marine %d | IUCN names %d", length(names_land), length(names_marine), length(iucn_names))

  lays <- lapply(c("countries_sf.rds", "pa_sf.rds", "potenciales_sf.rds", "wdpa_sf.rds", "kba_sf.rds"),
                 function(f) sf::st_bbox(sf::st_transform(readRDS(file.path(RDS_DIR, f)), 4326)))
  crop_box <- sf::st_bbox(c(xmin = min(sapply(lays, `[`, 1)) - 1, ymin = min(sapply(lays, `[`, 2)) - 1,
                            xmax = max(sapply(lays, `[`, 3)) + 1, ymax = max(sapply(lays, `[`, 4)) + 1), crs = sf::st_crs(4326))

  hdr("1. Land maps (script 04 method)");   L <- overlay_land(nci, names_land)
  hdr("2. Marine maps (script 04b method)"); M <- overlay_marine(nci, names_marine, crop_box)
  hdr("3. IUCN ranges (script 19 method)");  I <- overlay_iucn(nci, iucn_names)
  if (is.null(L)) L <- ck_land[0, ]; if (is.null(M)) M <- ck_mar[0, ]; if (is.null(I)) I <- ck_iucn[0, ]

  if (SELF_TEST) {
    hdr("SELF TEST: recomputed OLD rows vs rows already in the progress files")
    for (l in use) {
      say("--- layer %s", l)
      compare("land",   ck_land[ck_land$layer == l, ], L[L$layer == l, ], c("name12", "area_code"))
      compare("marine", ck_mar[ck_mar$layer == l, ],   M[M$layer == l, ], c("name12", "area_code"))
      compare("IUCN",   ck_iucn[ck_iucn$layer == l, ], I[I$layer == l, ], c("sci_name", "area_code"))
      if (l %in% WEGE_LAYERS) { o <- ck_land[ck_land$layer == l, ]; m <- merge(o, L[L$layer == l, ], by = c("name12", "area_code"))
        say("land overlap km2: largest absolute difference %.4f km2 over %d pairs", max(abs(m$overlap_km2.x - m$overlap_km2.y), na.rm = TRUE), nrow(m)) }
    }
    say("\nIf these say IDENTICAL (or tiny differences): set SELF_TEST <- FALSE and Source again. Nothing was written.")
    return(invisible())
  }

  hdr("4. Backup + replace the rows of the three layers")
  for (f in c(CK_LAND, CK_MARINE, CK_IUCN)) {
    bk <- sub("\\.csv$", "_before_layers2611.csv", f)
    if (!file.exists(bk)) { file.copy(f, bk); say("backup: %s", basename(bk)) } else say("backup %s already exists, kept", basename(bk))
  }
  put <- function(ck, new, f, lbl, sp_col) {
    keep <- ck[!ck$layer %in% LAYERS, ]; new <- new[, names(ck)]
    out <- rbind(keep, new); write.csv(out, f, row.names = FALSE, fileEncoding = "UTF-8")
    for (l in LAYERS) say("%-7s %-12s: removed %6d old rows, added %6d new rows (%d species)", lbl, l, sum(ck$layer == l), sum(new$layer == l), length(unique(new[[sp_col]][new$layer == l])))
  }
  L$batch_start <- rep(-1L, nrow(L)); M$batch_start <- rep(-1L, nrow(M))   # rep(): safe also when a table is empty
  put(ck_land, L, CK_LAND, "land", "name12"); put(ck_mar, M, CK_MARINE, "marine", "name12"); put(ck_iucn, I, CK_IUCN, "IUCN", "sci_name")
  if (nrow(L) + nrow(M) > 0) { sp <- tapply(c(L$name12, M$name12), c(L$layer, M$layer), function(v) length(unique(v)))
    cat("\nMDD species per layer (before the sliver rule of script 09):\n"); print(sp) }
  say("\nDONE in %.0f min. Now run 09 -> 11 -> 15 -> build_mammal_occ_area_table -> 16 -> 17 -> 19 -> 21b (see the top of this script).", el())
}

sink(file.path(OUT, "mammal_v2_20b_layers_refresh_log.txt"), split = TRUE)
tryCatch(main(), error = function(e) cat("\nSTOPPED:", conditionMessage(e), "\n"), finally = sink())
