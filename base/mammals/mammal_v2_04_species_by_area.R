# =============================================================================
# mammal_v2_04_species_by_area.R     PHASE 3 of the mammal rebuild.
#
# WHAT IT DOES
#   0. Extra check that the MDD maps are whole-range maps, this time on LAND species.
#   1. Overlays every non-marine MDD map on the six NCI layers (country, pa,
#      programs, potenciales, wdpa, kba) and records which species touch which area.
#      For pa, programs and potenciales it also measures the overlap in km2
#      (needed for WEGE later). Resumable: Source it again if it stops.
#   2. Moves the table from v1.2 names to v2.3 species with the crosswalk and writes
#      ONE long table: layer, area_code, species, overlap_km2, range_fraction.
#   3. Compares the result with the old area lists (mammal_mdd_by_area.csv).
#
# Expect 1-5 hours. Keep the computer awake. Send me the file
#   mammal_v2_04_species_by_area_log.txt  from the "v2" folder at the end.
# =============================================================================

suppressPackageStartupMessages({ library(sf); library(arrow) })

ROOT    <- "Z:/NCI_2026/Data"
LST     <- file.path(ROOT, "Lists/List of Mammals")
SRC     <- file.path(ROOT, "Ranges/MAMMALS_MDD/MDD_ALL_spatial.gpkg")
RDS_DIR <- file.path(ROOT, "RDS")
OUT     <- file.path(LST, "v2")
OVCK    <- file.path(OUT, "overlay_checkpoint.csv")       # progress files: do not delete
PROG    <- file.path(OUT, "overlay_progress.txt")

BATCH          <- 10
EQUAL_AREA_CRS <- "+proj=eqearth +datum=WGS84 +units=m +no_defs"   # same as phase 2
WEGE_LAYERS    <- c("pa", "programs", "potenciales")                # overlap km2 only here
LAYER_FILES <- c(country = "countries_sf.rds", pa = "pa_sf.rds", programs = "programs_sf.rds",
                 potenciales = "potenciales_sf.rds", wdpa = "wdpa_sf.rds", kba = "kba_sf.rds")
sf::sf_use_s2(FALSE)

say  <- function(...) cat(sprintf(...), "\n", sep = "")
hdr  <- function(t) cat("\n=====", t, "=====\n")
norm <- function(x) trimws(gsub("_", " ", x))
rd   <- function(f) read.csv(f, check.names = FALSE, stringsAsFactors = FALSE, encoding = "UTF-8")

main <- function() {
  xw <- rd(file.path(OUT, "mammal_v2_crosswalk_v12_to_v23.csv"))
  bb <- rd(file.path(OUT, "mammal_v2_range_area_v23.csv"))
  ra <- rd(file.path(OUT, "mammal_v2_range_area_v12.csv"))

  # ---- 0. whole-range check on LAND species -----------------------------------
  hdr("0. Widest-ranging LAND species: MDD area vs IUCN area")
  ia <- as.data.frame(arrow::read_parquet(file.path(LST, "mam_spp_slim.parquet"),
                                          col_select = c("sci_name", "range_area_km2", "is_marine_only")))
  ia$name12 <- norm(ia$sci_name)
  land <- merge(ra[, c("name12", "area_km2")], ia[ia$is_marine_only %in% FALSE, c("name12", "range_area_km2")], by = "name12")
  land <- land[order(-land$range_area_km2), ][1:12, ]
  print(data.frame(species = land$name12, mdd_km2 = round(land$area_km2), iucn_km2 = round(land$range_area_km2),
                   ratio = round(land$area_km2 / land$range_area_km2, 2)), row.names = FALSE)
  say("median ratio of these 12: %.2f   (near 1 = whole-range maps; far below 1 = cut at borders)",
      median(land$area_km2 / land$range_area_km2))

  # ---- 1. OVERLAY (resumable) --------------------------------------------------
  hdr("1. Overlay the maps on the NCI layers")
  nci <- lapply(names(LAYER_FILES), function(lid) {
    x <- readRDS(file.path(RDS_DIR, LAYER_FILES[[lid]]))
    if (!"area_code" %in% names(x)) stop("Layer ", lid, " has no area_code column")
    x <- sf::st_make_valid(x); x <- x[!sf::st_is_empty(x), ]
    sf::st_make_valid(sf::st_transform(x, EQUAL_AREA_CRS))[, "area_code"]
  })
  names(nci) <- names(LAYER_FILES)
  for (lid in names(nci)) say("layer %-11s %5d polygons", lid, nrow(nci[[lid]]))
  if (nrow(nci$pa) != 185) warning("The pa layer has ", nrow(nci$pa), " polygons, not 185.")
  lay_union <- lapply(WEGE_LAYERS, function(l) sf::st_union(sf::st_geometry(nci[[l]])))
  names(lay_union) <- WEGE_LAYERS

  marine_ids <- bb$id23[bb$realm_class == "marine"]
  marine12   <- xw$name12[xw$id23 %in% marine_ids]
  say("marine maps skipped: %d", length(marine12))

  lay <- sf::st_layers(SRC); lyr <- lay$name[1]
  mx <- as.integer(as.data.frame(sf::st_read(SRC, quiet = TRUE,
          query = sprintf('SELECT MAX(fid) AS m FROM "%s"', lyr)))$m[1])
  batches <- seq(0L, mx, by = BATCH)
  start <- if (file.exists(PROG)) as.integer(readLines(PROG, 1)) + BATCH else 0L
  say("resuming at fid %d (last fid %d)", start, mx)
  t0 <- Sys.time(); failed <- character(0)
  for (off in batches[batches >= start]) {
    x <- sf::st_read(SRC, quiet = TRUE,
                     query = sprintf('SELECT * FROM "%s" WHERE fid >= %d AND fid < %d', lyr, off, off + BATCH))
    if (nrow(x)) {
      x$name12 <- norm(x$sciname)
      x <- x[!x$name12 %in% marine12, ]
    }
    rows <- list()
    if (nrow(x)) {
      g_all <- sf::st_geometry(sf::st_transform(x, EQUAL_AREA_CRS))
      for (i in seq_along(g_all)) {
        res <- tryCatch({
          g <- g_all[i]
          if (!isTRUE(sf::st_is_valid(g))) g <- sf::st_make_valid(g)
          out <- list()
          for (lid in names(nci)) {
            poly <- nci[[lid]]
            h <- sf::st_intersects(g, poly)[[1]]
            if (!length(h)) next
            ov <- rep(NA_real_, length(h))
            if (lid %in% WEGE_LAYERS) {
              gc <- suppressWarnings(sf::st_intersection(g, lay_union[[lid]]))
              ov <- vapply(h, function(k) {
                if (!length(gc) || all(sf::st_is_empty(gc))) return(0)
                it <- suppressWarnings(sf::st_intersection(gc, sf::st_geometry(poly)[k]))
                if (!length(it)) 0 else sum(as.numeric(sf::st_area(it))) / 1e6
              }, numeric(1))
            }
            out[[lid]] <- data.frame(batch_start = off, name12 = x$name12[i], layer = lid,
                                     area_code = poly$area_code[h], overlap_km2 = ov, stringsAsFactors = FALSE)
          }
          do.call(rbind, out)
        }, error = function(e) { failed <<- c(failed, x$name12[i]); NULL })
        rows[[length(rows) + 1]] <- res
      }
    }
    if (length(rows)) {
      r <- do.call(rbind, rows)
      if (!is.null(r) && nrow(r))
        write.table(r, OVCK, sep = ",", row.names = FALSE, col.names = !file.exists(OVCK),
                    append = file.exists(OVCK), qmethod = "double")
    }
    writeLines(as.character(off), PROG)
    say("fid %d-%d done | %.1f min this session", off, off + BATCH - 1,
        as.numeric(difftime(Sys.time(), t0, units = "mins")))
  }
  if (length(failed)) { say("maps that FAILED (send me this list): %s", paste(unique(failed), collapse = "; ")) }

  # ---- 2. LONG TABLE in v2.3 species -----------------------------------------------
  hdr("2. Long table: layer x area x species (v2.3)")
  ov <- read.csv(OVCK, stringsAsFactors = FALSE)
  say("v1.2 species-area pairs: %d", nrow(ov))
  ov$id23 <- xw$id23[match(ov$name12, xw$name12)]
  say("pairs whose v1.2 name has no v2.3 link (dropped): %d", sum(is.na(ov$id23)))
  ov <- ov[!is.na(ov$id23), ]
  key <- paste(ov$layer, ov$area_code, ov$id23)
  agg <- data.frame(layer = tapply(ov$layer, key, `[`, 1), area_code = tapply(ov$area_code, key, `[`, 1),
                    id23 = tapply(ov$id23, key, `[`, 1),
                    overlap_km2 = tapply(ov$overlap_km2, key, function(v) if (all(is.na(v))) NA_real_ else sum(v)),
                    n_v12_parts = tapply(ov$name12, key, length), row.names = NULL, stringsAsFactors = FALSE)
  i <- match(agg$id23, bb$id23)
  agg$sci_name <- bb$name[i]; agg$realm_class <- bb$realm_class[i]; agg$range_km2 <- bb$area_km2[i]
  agg$range_fraction <- ifelse(is.na(agg$overlap_km2), NA, pmin(1, agg$overlap_km2 / agg$range_km2))
  write.csv(agg, file.path(OUT, "mammal_v2_species_area_long.csv"), row.names = FALSE)
  say("long table rows: %d", nrow(agg))

  cat("\nSpecies per layer (distinct v2.3 species, union - never a sum):\n")
  tot <- tapply(agg$id23, agg$layer, function(v) length(unique(v))); print(tot)
  cat("\nRichness per area:\n")
  rich <- aggregate(id23 ~ layer + area_code, data = agg, FUN = function(v) length(unique(v)))
  names(rich)[3] <- "richness"
  write.csv(rich, file.path(OUT, "mammal_v2_richness_by_area.csv"), row.names = FALSE)
  for (l in names(nci)) {
    r <- rich$richness[rich$layer == l]
    say("  %-11s areas with species: %3d of %3d | min %d | median %d | max %d", l, length(r),
        nrow(nci[[l]]), min(r), as.integer(median(r)), max(r))
  }
  nz <- setdiff(nci$pa$area_code, rich$area_code[rich$layer == "pa"])
  if (length(nz)) { say("PAs with NO species: %d", length(nz)); print(nz) }

  # ---- 3. COMPARE WITH THE OLD LISTS -------------------------------------------------
  hdr("3. Comparison with the old area lists (v1.2 names, non-marine)")
  old <- rd(file.path(LST, "mammal_mdd_by_area.csv"))
  for (l in intersect(unique(old$layer), names(nci))) {
    o <- old[old$layer == l, ]
    op <- do.call(rbind, lapply(seq_len(nrow(o)), function(k) {
      s <- unique(norm(unlist(strsplit(o$spp_list[k], "; "))))
      s <- s[nzchar(s) & !is.na(s) & !s %in% marine12]
      if (length(s)) data.frame(area_code = o$area_code[k], name12 = s, stringsAsFactors = FALSE)
    }))
    np <- unique(ov[ov$layer == l, c("area_code", "name12")])
    a <- paste(op$area_code, op$name12); b <- paste(np$area_code, np$name12)
    say("%-11s old pairs %6d | new pairs %6d | in both %6d | old only %5d | new only %5d",
        l, length(a), length(b), length(intersect(a, b)), length(setdiff(a, b)), length(setdiff(b, a)))
    if (l == "pa") {
      d <- setdiff(a, b); cat("  examples old-only (pa):\n"); print(head(d, 8))
      d <- setdiff(b, a); cat("  examples new-only (pa):\n"); print(head(d, 8))
    }
  }
  hdr("DONE"); say("Files are in: %s", OUT)
}

sink(file.path(OUT, "mammal_v2_04_species_by_area_log.txt"), split = TRUE)
tryCatch(main(), error = function(e) cat("\nSTOPPED:", conditionMessage(e), "\n"), finally = sink())
