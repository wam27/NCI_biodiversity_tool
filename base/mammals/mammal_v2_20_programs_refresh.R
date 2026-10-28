# =============================================================================
# mammal_v2_20_programs_refresh.R    NEW PROGRAMS LAYER (Programas Regionales, Oct 2026)
#
# WHY: Report 03 counted mammals in the OLD 14 programs. The Programs layer is now the 10
#      Programas Regionales (prog_00_make_programs_regionales.R wrote the new
#      Data/RDS/programs_sf.rds). Re-running scripts 04 + 04b + 19 for ALL six layers would take
#      many hours. Only the "programs" rows change, so this script recomputes ONLY those rows -
#      with exactly the same code as scripts 04 (land maps, overlap km2), 04b (marine maps,
#      presence) and 19 (IUCN ranges) - and swaps them into the three progress files those
#      scripts left behind. Then the cheap scripts 09 -> 11 -> 15 -> 16 -> 17 -> 19 rebuild
#      every table and number from those files as usual.
#
# STEP 1 - SELF TEST (strongly recommended, ~20-60 min): leave SELF_TEST <- TRUE and Source.
#      It runs on the OLD 14 programs (the backup file) and compares with the rows already in
#      the progress files. It must print "IDENTICAL" (or a handful of differences explained by
#      tiny overlaps). It writes NOTHING.
# STEP 2 - REAL RUN: set SELF_TEST <- FALSE and Source again. It backs up the three progress
#      files (once) and replaces their programs rows. Then run, in this order (each as usual):
#         mammal_v2_09_backbone_v12.R      (rebuilds the long table, sliver rule)
#         mammal_v2_11_metrics.R           (area metrics)
#         mammal_v2_15_occ_clean_join.R    (records x layers: it reads programs_sf.rds itself)
#         mammal_v2_16_occ_effort_adequacy.R
#         mammal_v2_17_report_tables.R     (report tables + report_numbers.csv)
#         mammal_v2_19_iucn_richness.R     (finds every species done -> only rebuilds T01b/T01c)
#      Script 10 (IUCN link) does not depend on the layers and need not be re-run.
#
# Send me  mammal_v2_20_programs_refresh_log.txt  (v2 folder).
# R is not installed where I write the scripts... EXCEPT this time: the splice/compare logic was
# tested on copies of your real progress files; reading the 12.5 GB MDD file was tested on a
# small fake gpkg only.
# =============================================================================
suppressPackageStartupMessages({ library(sf) })

#### 0. SETTINGS ####
SELF_TEST <- FALSE                   # TRUE = check on the OLD programs, write nothing
if (!exists("ROOT")) ROOT <- "Z:/NCI_2026/Data"
OUT <- file.path(ROOT, "Lists/List of Mammals/v2"); RDS_DIR <- file.path(ROOT, "RDS")
SRC_MDD <- file.path(ROOT, "Ranges/MAMMALS_MDD/MDD_ALL_spatial.gpkg")
SRC_IUCN <- file.path(ROOT, "Ranges/MAMMALS_IUCN/IUCN_ALL_spatial.gpkg")
LAYER_NEW <- file.path(RDS_DIR, "programs_sf.rds")
LAYER_OLD <- file.path(RDS_DIR, "programs_sf_2025_mosaicos_BACKUP.rds")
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

prep_layer <- function(f) {
  x <- readRDS(f); if (!"area_code" %in% names(x)) stop(f, " has no area_code")
  x <- sf::st_make_valid(x); x <- x[!sf::st_is_empty(x), ]
  sf::st_make_valid(sf::st_transform(x, EQUAL_AREA_CRS))[, "area_code"]
}

# ---- land maps: identical to script 04 (per gpkg row, overlap km2 for the programs layer) ----
overlay_land <- function(prog, names_land) {
  lay <- sf::st_layers(SRC_MDD)$name[1]
  idx <- sf::st_read(SRC_MDD, quiet = TRUE, query = sprintf('SELECT CAST(fid AS INTEGER) AS row_id, sciname FROM "%s"', lay))
  idx$name12 <- norm(idx$sciname); idx <- idx[idx$name12 %in% names_land, ]
  say("land: %d map rows for %d species", nrow(idx), length(unique(idx$name12)))
  pu <- sf::st_union(sf::st_geometry(prog)); out <- list(); failed <- character(0)
  bs <- split(idx$row_id, ceiling(seq_along(idx$row_id) / BATCH))
  for (b in seq_along(bs)) {
    x <- sf::st_read(SRC_MDD, quiet = TRUE, query = sprintf('SELECT * FROM "%s" WHERE fid IN (%s)', lay, paste(bs[[b]], collapse = ",")))
    if (!nrow(x)) next
    x$name12 <- norm(x$sciname); g_all <- sf::st_geometry(sf::st_transform(x, EQUAL_AREA_CRS))
    for (i in seq_along(g_all)) {
      r <- tryCatch({
        g <- g_all[i]; if (!isTRUE(sf::st_is_valid(g))) g <- sf::st_make_valid(g)
        h <- sf::st_intersects(g, prog)[[1]]
        if (!length(h)) NULL else {
          gc <- suppressWarnings(sf::st_intersection(g, pu))
          ov <- vapply(h, function(k) {
            if (!length(gc) || all(sf::st_is_empty(gc))) return(0)
            it <- suppressWarnings(sf::st_intersection(gc, sf::st_geometry(prog)[k]))
            if (!length(it)) 0 else sum(as.numeric(sf::st_area(it))) / 1e6 }, numeric(1))
          data.frame(batch_start = NA_integer_, name12 = x$name12[i], layer = "programs",
                     area_code = prog$area_code[h], overlap_km2 = ov, stringsAsFactors = FALSE)
        }
      }, error = function(e) { failed <<- c(failed, x$name12[i]); NULL })
      if (!is.null(r)) out[[length(out) + 1]] <- r
    }
    if (b %% 10 == 0 || b == length(bs)) say("  land batch %d/%d  [%.1f min]", b, length(bs), el())
  }
  if (length(failed)) say("land maps that FAILED: %s", paste(unique(failed), collapse = "; "))
  do.call(rbind, out)
}

# ---- marine maps: identical to script 04b (crop to the study region, presence only) ----
overlay_marine <- function(prog, names_marine, crop_box) {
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
        h <- sf::st_intersects(g, prog)[[1]]
        if (!length(h)) NULL else data.frame(batch_start = NA_integer_, name12 = nm, layer = "programs",
                                             area_code = prog$area_code[h], overlap_km2 = NA_real_, stringsAsFactors = FALSE)
      }
    }, error = function(e) { failed <<- c(failed, nm); NULL })
    if (!is.null(r)) out[[length(out) + 1]] <- r
  }
  if (length(failed)) say("marine maps that FAILED: %s", paste(unique(failed), collapse = "; "))
  say("  marine done [%.1f min]", el())
  do.call(rbind, out)
}

# ---- IUCN ranges: identical to script 19 (native + extant, union, touches) ----
overlay_iucn <- function(prog, iucn_names) {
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
      h <- sf::st_intersects(u, prog)[[1]]
      if (length(h)) out[[length(out) + 1]] <- data.frame(sci_name = nm[k], layer = "programs", area_code = prog$area_code[h],
                                                          km2_in_area = NA_real_, stringsAsFactors = FALSE)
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
  say("SCRIPT mammal_v2_20 | SELF_TEST = %s | %s", SELF_TEST, format(Sys.time()))
  for (f in c(SRC_MDD, SRC_IUCN, CK_LAND, CK_MARINE, CK_IUCN, CK_IUCN_DONE, LAYER_NEW, LAYER_OLD))
    if (!file.exists(f)) stop("Missing file: ", f)
  prog <- prep_layer(if (SELF_TEST) LAYER_OLD else LAYER_NEW)
  say("programs layer used: %s (%d polygons: %s)", if (SELF_TEST) "OLD (self test)" else "NEW",
      nrow(prog), paste(prog$area_code, collapse = " "))
  if (!SELF_TEST && any(grepl("^PRO_", prog$area_code))) stop("programs_sf.rds still has the OLD codes. Run prog_00_make_programs_regionales.R first.")

  ck_land <- read.csv(CK_LAND, stringsAsFactors = FALSE); ck_mar <- read.csv(CK_MARINE, stringsAsFactors = FALSE)
  ck_iucn <- read.csv(CK_IUCN, stringsAsFactors = FALSE, encoding = "UTF-8"); done <- read.csv(CK_IUCN_DONE, stringsAsFactors = FALSE, encoding = "UTF-8")
  # species universe = species that touch the five countries in the existing runs (a program lies inside them)
  names_land   <- unique(ck_land$name12[ck_land$layer == "country"])
  names_marine <- unique(ck_mar$name12[ck_mar$layer == "country"])
  iucn_names   <- done$sci_name[!is.na(done$range_km2)]
  say("species to overlay: land %d | marine %d | IUCN names %d", length(names_land), length(names_marine), length(iucn_names))

  ctry <- sf::st_transform(readRDS(file.path(RDS_DIR, "countries_sf.rds")), 4326)
  lays <- lapply(c("countries_sf.rds", "pa_sf.rds", "potenciales_sf.rds", "wdpa_sf.rds", "kba_sf.rds"),
                 function(f) sf::st_bbox(sf::st_transform(readRDS(file.path(RDS_DIR, f)), 4326)))
  crop_box <- sf::st_bbox(c(xmin = min(sapply(lays, `[`, 1)) - 1, ymin = min(sapply(lays, `[`, 2)) - 1,
                            xmax = max(sapply(lays, `[`, 3)) + 1, ymax = max(sapply(lays, `[`, 4)) + 1), crs = sf::st_crs(4326))

  hdr("1. Land maps (script 04 method)");   L <- overlay_land(prog, names_land)
  hdr("2. Marine maps (script 04b method)"); M <- overlay_marine(prog, names_marine, crop_box)
  hdr("3. IUCN ranges (script 19 method)");  I <- overlay_iucn(prog, iucn_names)
  if (is.null(M)) M <- ck_mar[0, ]; if (is.null(I)) I <- ck_iucn[0, ]

  if (SELF_TEST) {
    hdr("SELF TEST: recomputed OLD programs rows vs rows already in the progress files")
    compare("land",   ck_land[ck_land$layer == "programs", ], L, c("name12", "area_code"))
    compare("marine", ck_mar[ck_mar$layer == "programs", ],   M, c("name12", "area_code"))
    compare("IUCN",   ck_iucn[ck_iucn$layer == "programs", ], I, c("sci_name", "area_code"))
    o <- ck_land[ck_land$layer == "programs", ]; m <- merge(o, L, by = c("name12", "area_code"))
    say("land overlap km2: largest absolute difference %.4f km2 over %d pairs", max(abs(m$overlap_km2.x - m$overlap_km2.y), na.rm = TRUE), nrow(m))
    say("\nIf all three say IDENTICAL: set SELF_TEST <- FALSE and Source again. Nothing was written.")
    return(invisible())
  }

  hdr("4. Backup + replace the programs rows")
  for (f in c(CK_LAND, CK_MARINE, CK_IUCN)) {
    bk <- sub("\\.csv$", "_before_programs2026.csv", f)
    if (!file.exists(bk)) { file.copy(f, bk); say("backup: %s", basename(bk)) }
  }
  put <- function(ck, new, f, lbl) {
    keep <- ck[ck$layer != "programs", ]; new <- new[, names(ck)]
    out <- rbind(keep, new); write.csv(out, f, row.names = FALSE, fileEncoding = "UTF-8")
    say("%-7s: removed %d old programs rows, added %d new rows (%d species) -> %s", lbl, sum(ck$layer == "programs"), nrow(new),
        length(unique(new[[2 - (lbl == "IUCN")]])), basename(f))
  }
  L$batch_start <- -1L; M$batch_start <- -1L
  put(ck_land, L, CK_LAND, "land"); put(ck_mar, M, CK_MARINE, "marine"); put(ck_iucn, I, CK_IUCN, "IUCN")
  sp <- tapply(c(L$name12, M$name12), c(L$area_code, M$area_code), function(v) length(unique(v)))
  cat("\nMDD species per new program (before the sliver rule of script 09):\n"); print(sp)
  say("\nDONE in %.0f min. Now run 09 -> 11 -> 15 -> 16 -> 17 -> 19 (see the top of this script).", el())
}

sink(file.path(OUT, "mammal_v2_20_programs_refresh_log.txt"), split = TRUE)
tryCatch(main(), error = function(e) cat("\nSTOPPED:", conditionMessage(e), "\n"), finally = sink())
