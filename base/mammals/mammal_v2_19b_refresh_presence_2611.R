# =============================================================================
# mammal_v2_19b_refresh_presence_2611.R     (Nov 2026)   RUN BEFORE re-running mammal_v2_19
#
# WHY
#   mammal_v2_19_iucn_richness.R is "resumable": it keeps, for every IUCN species name, the list of
#   areas its range touches (iucn_presence_checkpoint.csv). On 12 Nov it said "already processed 1252,
#   to process 0" and re-used that file, which was built in October against the OLD layers
#   (185 NCI areas, 62 projected, 3,785 national). So the IUCN-basis table (T01b) and
#   iucn_richness_by_area.csv were NOT updated for the new layers.
#
# WHAT THIS SCRIPT DOES
#   Redoes ONLY the "areas touched" part for the three layers that changed (pa, potenciales, wdpa),
#   with exactly the same rules as script 19 (native + extant polygons, same projection, st_intersects).
#   Range sizes and country shares do not depend on these layers, so they are kept.
#   The rows of country, programs and kba (unchanged layers) are kept as they are.
#   Then you re-run mammal_v2_19_iucn_richness.R: it will say "to process 0" and rebuild every
#   table from the refreshed file.
#
# SAFE
#   - iucn_presence_checkpoint.csv is copied once to iucn_presence_checkpoint_before_layers2611.csv.
#   - The checkpoint is replaced only at the very end. If the script stops, Source it again: it resumes
#     (progress is kept in iucn_presence_refresh_2611.csv / iucn_presence_refresh_done_2611.csv).
#   - Expect 30-90 minutes (the big whale and dolphin ranges are slow, as in script 19).
#
# HOW:  restart R, then Source this file. Send me the end of the console.
# =============================================================================
suppressPackageStartupMessages({ library(sf) })

PROJECT_DIR   <- "Z:/NCI_2026/"
IN            <- "Data/Lists/List of Mammals/v2/"
RDS_DIR       <- "Data/RDS/"
SRC_IUCN      <- "Data/Ranges/MAMMALS_IUCN/IUCN_ALL_spatial.gpkg"
LAYER_FILES   <- c(pa = "pa_sf.rds", potenciales = "potenciales_sf.rds", wdpa = "wdpa_sf.rds")   # the layers that changed
PRESENCE_OK   <- 1; ORIGIN_OK <- 1; BATCH <- 25
EA            <- "+proj=eqearth +datum=WGS84 +units=m +no_defs"
if (exists("TEST_PROJECT_DIR")) PROJECT_DIR <- TEST_PROJECT_DIR      # (only used by my own test)
setwd(PROJECT_DIR); sf::sf_use_s2(FALSE)

CK_P   <- file.path(IN, "iucn_presence_checkpoint.csv")
CK_D   <- file.path(IN, "iucn_species_done.csv")
RF_P   <- file.path(IN, "iucn_presence_refresh_2611.csv")        # new rows, written batch by batch
RF_D   <- file.path(IN, "iucn_presence_refresh_done_2611.csv")   # names finished
for (p in c(CK_P, CK_D, SRC_IUCN)) if (!file.exists(p)) stop("Not found: ", p)

ckp <- read.csv(CK_P, stringsAsFactors = FALSE, encoding = "UTF-8")
ckd <- read.csv(CK_D, stringsAsFactors = FALSE, encoding = "UTF-8")
nm_all <- unique(ckd$sci_name[!is.na(ckd$range_km2)])       # names that have a native-extant polygon
cat(sprintf("IUCN names with a range: %d | old presence rows: %s (layers: %s)\n", length(nm_all),
            format(nrow(ckp), big.mark = ","), paste(names(table(ckp$layer)), table(ckp$layer), collapse = ", ")))

cat("\nReading the new layers ...\n")
nci <- lapply(names(LAYER_FILES), function(lid) {
  x <- readRDS(file.path(RDS_DIR, LAYER_FILES[[lid]]))
  if (!"area_code" %in% names(x)) stop("Layer ", lid, " has no area_code column")
  x <- sf::st_make_valid(x); x <- x[!sf::st_is_empty(x), ]
  sf::st_make_valid(sf::st_transform(x, EA))[, "area_code"]
})
names(nci) <- names(LAYER_FILES)
for (lid in names(nci)) cat(sprintf("  layer %-11s %5d polygons\n", lid, nrow(nci[[lid]])))

done <- if (file.exists(RF_D)) read.csv(RF_D, stringsAsFactors = FALSE, encoding = "UTF-8")$sci_name else character()
todo <- setdiff(nm_all, done)
cat(sprintf("already refreshed: %d | to do: %d\n\n", length(done), length(todo)))

lyr <- sf::st_layers(SRC_IUCN)$name[1]
t0  <- Sys.time()
for (i in seq(1, max(length(todo), 1), by = BATCH)) {
  if (!length(todo)) break
  nm <- todo[i:min(i + BATCH - 1, length(todo))]
  g <- tryCatch(sf::st_read(SRC_IUCN, quiet = TRUE, query = sprintf('SELECT * FROM "%s" WHERE sci_name IN (%s)', lyr,
          paste0("'", gsub("'", "''", nm), "'", collapse = ","))), error = function(e) { cat("  query failed:", conditionMessage(e), "\n"); NULL })
  if (is.null(g)) stop("Could not read a batch from the IUCN file; fix the problem and Source again (progress is kept).")
  if (nrow(g)) {
    names(g) <- ifelse(names(g) == attr(g, "sf_column"), names(g), tolower(names(g)))
    if ("presence" %in% names(g)) g <- g[g$presence %in% PRESENCE_OK, ]
    if ("origin"   %in% names(g)) g <- g[g$origin   %in% ORIGIN_OK, ]
  }
  prow <- list()
  for (k in seq_along(nm)) {
    gk <- if (nrow(g)) g[g$sci_name == nm[k], ] else NULL
    if (is.null(gk) || !nrow(gk)) next
    u <- tryCatch(sf::st_union(sf::st_make_valid(sf::st_transform(sf::st_geometry(gk), EA))), error = function(e) NULL)
    if (is.null(u)) { cat("  could not process:", nm[k], "\n"); next }
    for (lid in names(nci)) {
      h <- sf::st_intersects(u, nci[[lid]])[[1]]
      if (!length(h)) next
      prow[[length(prow) + 1]] <- data.frame(sci_name = nm[k], layer = lid, area_code = nci[[lid]]$area_code[h],
                                             km2_in_area = NA_real_, stringsAsFactors = FALSE)
    }
  }
  if (length(prow)) { p <- do.call(rbind, prow)
    write.table(p, RF_P, sep = ",", row.names = FALSE, col.names = !file.exists(RF_P), append = file.exists(RF_P), fileEncoding = "UTF-8") }
  write.table(data.frame(sci_name = nm), RF_D, sep = ",", row.names = FALSE, col.names = !file.exists(RF_D), append = file.exists(RF_D), fileEncoding = "UTF-8")
  cat(sprintf("  %d / %d names  (%.1f min)\n", min(i + BATCH - 1, length(todo)), length(todo), as.numeric(difftime(Sys.time(), t0, units = "mins"))))
}

# ---- replace the three layers in the checkpoint --------------------------------
rf <- read.csv(RF_P, stringsAsFactors = FALSE, encoding = "UTF-8")
rf <- unique(rf)
bk <- file.path(IN, "iucn_presence_checkpoint_before_layers2611.csv")
if (!file.exists(bk)) { file.copy(CK_P, bk); cat("\nbackup:", bk, "\n") }
new <- rbind(ckp[!ckp$layer %in% names(LAYER_FILES), c("sci_name", "layer", "area_code", "km2_in_area")],
             rf[, c("sci_name", "layer", "area_code", "km2_in_area")])
write.csv(new, CK_P, row.names = FALSE, fileEncoding = "UTF-8")

cat("\nOLD vs NEW (IUCN-basis presence)\n")
for (lid in names(LAYER_FILES)) {
  o <- ckp[ckp$layer == lid, ]; n <- rf[rf$layer == lid, ]
  cat(sprintf("  %-12s rows %7s -> %7s | IUCN names present %5d -> %5d | areas with a species %4d -> %4d | area codes not in the layer file: %d\n",
              lid, format(nrow(o), big.mark = ","), format(nrow(n), big.mark = ","), length(unique(o$sci_name)), length(unique(n$sci_name)),
              length(unique(o$area_code)), length(unique(n$area_code)), sum(!n$area_code %in% nci[[lid]]$area_code)))
}
cat("\nDONE. Now Source mammal_v2_19_iucn_richness.R again (it should say 'to process 0' and take a few minutes).\n")
