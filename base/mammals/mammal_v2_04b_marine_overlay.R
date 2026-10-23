# =============================================================================
# mammal_v2_04b_marine_overlay.R     Overlay of the 128 MARINE maps on the six NCI layers.
# (Script 04 skipped them.)  Presence only - no overlap areas.  Resumable.
# Expect 20-60 minutes. Send me mammal_v2_04b_marine_overlay_log.txt (v2 folder).
# =============================================================================
suppressPackageStartupMessages({ library(sf) })
ROOT <- "Z:/NCI_2026/Data"; LST <- file.path(ROOT, "Lists/List of Mammals"); OUT <- file.path(LST, "v2")
SRC  <- file.path(ROOT, "Ranges/MAMMALS_MDD/MDD_ALL_spatial.gpkg"); RDS_DIR <- file.path(ROOT, "RDS")
OVCK <- file.path(OUT, "overlay_marine_checkpoint.csv"); PROG <- file.path(OUT, "overlay_marine_progress.txt")
BATCH <- 10; EQUAL_AREA_CRS <- "+proj=eqearth +datum=WGS84 +units=m +no_defs"
LAYER_FILES <- c(country = "countries_sf.rds", pa = "pa_sf.rds", programs = "programs_sf.rds",
                 potenciales = "potenciales_sf.rds", wdpa = "wdpa_sf.rds", kba = "kba_sf.rds")
MARINE_FAMILIES <- tolower(c("Balaenidae", "Balaenopteridae", "Eschrichtiidae", "Neobalaenidae", "Physeteridae",
  "Kogiidae", "Ziphiidae", "Delphinidae", "Phocoenidae", "Monodontidae", "Iniidae", "Pontoporiidae",
  "Platanistidae", "Lipotidae", "Trichechidae", "Dugongidae", "Otariidae", "Phocidae", "Odobenidae"))
FRESHWATER_OVERRIDE <- c("Inia geoffrensis", "Inia boliviensis", "Inia araguaiaensis", "Sotalia fluviatilis", "Trichechus inunguis")
sf::sf_use_s2(FALSE)
say <- function(...) cat(sprintf(...), "\n", sep = ""); hdr <- function(t) cat("\n=====", t, "=====\n")
norm <- function(x) trimws(gsub("_", " ", x))

main <- function() {
  m12 <- read.csv(file.path(ROOT, "Ranges/MAMMALS_MDD/MDD_v1.2_all_6485species.csv"), check.names = FALSE, stringsAsFactors = FALSE)
  m12$name12 <- norm(m12$sciName)
  marine12 <- m12$name12[tolower(m12$family) %in% MARINE_FAMILIES & !m12$name12 %in% FRESHWATER_OVERRIDE]
  say("marine species in MDD v1.2 (by family): %d", length(marine12))
  nci <- lapply(names(LAYER_FILES), function(lid) {
    x <- readRDS(file.path(RDS_DIR, LAYER_FILES[[lid]])); x <- sf::st_make_valid(x); x <- x[!sf::st_is_empty(x), ]
    sf::st_make_valid(sf::st_transform(x, EQUAL_AREA_CRS))[, "area_code"] })
  names(nci) <- names(LAYER_FILES)
  # FIX (20 Oct): whale maps cover whole oceans (millions of vertices). Cut every map to the
  # study region (all layers + 1 degree) BEFORE any heavy work. Presence needs nothing more.
  bbs <- lapply(nci, function(l) sf::st_bbox(sf::st_transform(l, 4326)))
  CROP_BOX <- sf::st_bbox(c(xmin = min(sapply(bbs, `[`, 1)) - 1, ymin = min(sapply(bbs, `[`, 2)) - 1,
                            xmax = max(sapply(bbs, `[`, 3)) + 1, ymax = max(sapply(bbs, `[`, 4)) + 1), crs = sf::st_crs(4326))
  say("study region (lon/lat): %s", paste(round(CROP_BOX), collapse = ", "))
  lyr <- sf::st_layers(SRC)$name[1]
  mx <- as.integer(as.data.frame(sf::st_read(SRC, quiet = TRUE, query = sprintf('SELECT MAX(fid) AS m FROM "%s"', lyr)))$m[1])
  start <- if (file.exists(PROG)) as.integer(readLines(PROG, 1)) + BATCH else 0L
  t0 <- Sys.time(); failed <- character(0)
  for (off in seq(0L, mx, by = BATCH)[seq(0L, mx, by = BATCH) >= start]) {
    x <- sf::st_read(SRC, quiet = TRUE, query = sprintf('SELECT * FROM "%s" WHERE fid >= %d AND fid < %d', lyr, off, off + BATCH))
    rows <- list()
    if (nrow(x)) {
      x$name12 <- norm(x$sciname); x <- x[x$name12 %in% marine12, ]
      if (nrow(x)) {
        g_ll <- sf::st_geometry(x)
        for (i in seq_along(g_ll)) {
          say("   %s ...", x$name12[i])
          res <- tryCatch({
            g <- tryCatch(suppressWarnings(sf::st_crop(g_ll[i], CROP_BOX)),
                          error = function(e) suppressWarnings(sf::st_crop(sf::st_make_valid(g_ll[i]), CROP_BOX)))
            if (length(g) == 0 || all(sf::st_is_empty(g))) NULL else {
              g <- sf::st_transform(g, EQUAL_AREA_CRS)
              if (!isTRUE(sf::st_is_valid(g))) g <- sf::st_make_valid(g)
              do.call(rbind, lapply(names(nci), function(lid) {
                h <- sf::st_intersects(g, nci[[lid]])[[1]]
                if (!length(h)) return(NULL)
                data.frame(batch_start = off, name12 = x$name12[i], layer = lid, area_code = nci[[lid]]$area_code[h],
                           overlap_km2 = NA_real_, stringsAsFactors = FALSE) }))
            }
          }, error = function(e) { failed <<- c(failed, x$name12[i]); NULL })
          rows[[length(rows) + 1]] <- res
        }
      }
    }
    r <- do.call(rbind, rows)
    if (!is.null(r) && nrow(r)) write.table(r, OVCK, sep = ",", row.names = FALSE, col.names = !file.exists(OVCK),
                                           append = file.exists(OVCK), qmethod = "double")
    writeLines(as.character(off), PROG)
    say("fid %d-%d done | %.1f min", off, off + BATCH - 1, as.numeric(difftime(Sys.time(), t0, units = "mins")))
  }
  if (length(failed)) say("FAILED maps: %s", paste(unique(failed), collapse = "; "))
  hdr("Result")
  ov <- read.csv(OVCK, stringsAsFactors = FALSE)
  say("marine species touching each layer:"); print(tapply(ov$name12, ov$layer, function(v) length(unique(v))))
  pa <- sort(unique(ov$name12[ov$layer == "pa"]))
  say("marine species touching the 185 protected areas: %d", length(pa)); print(pa)
}
sink(file.path(OUT, "mammal_v2_04b_marine_overlay_log.txt"), split = TRUE)
tryCatch(main(), error = function(e) cat("\nSTOPPED:", conditionMessage(e), "\n"), finally = sink())
