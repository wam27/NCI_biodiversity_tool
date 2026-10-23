#..............................................................................
#   NCI BIODIVERSITY — MDD v1.2 RANGE MAPS FOR ALL MAMMALS OF THE 5 COUNTRIES
#                  prog_03_build_mammal_mdd_ranges_all.R
#..............................................................................
#
# WHY: the polygon engine needs a light (simplified) range map for EVERY
#   mammal of the five countries. The existing light file
#   (mammal_species_ranges_simplified.rds) only has the 815 species of the
#   NCI protected areas - so a new area outside the PAs would miss up to
#   ~600 species. This script builds the complete one (1,430 species, the
#   same MDD v1.2 maps and species list as Report No. 03).
#
# WHAT IT DOES
#   1. Species list = the five-country MDD v1.2 species of the official long
#      table (mammal_v12_species_area_long.csv, layer "country").
#   2. Reads ONLY those maps from MDD_ALL_spatial.gpkg, by row id (fast,
#      because row ids are indexed), 25 rows at a time.
#   3. Cuts each map to the study region (the five countries + 2 degrees):
#      whale and bat maps can span whole oceans/continents; the engine only
#      needs the part near the NCI countries. (The GLOBAL range size used for
#      range rarity / WEGE is taken from the official table, not from this
#      cut map, so nothing is lost.)
#   4. Merges the pieces of each species, simplifies at 1 km (same as the
#      amphibian/reptile files), saves:
#        Data/RDS/assess/mammal_mdd_all_simplified.rds  (sci_name, geometry)
#   Resumable: progress is saved after every batch; if it stops, Source again.
#
# HOW TO RUN: RStudio on your own computer (not over a remote session),
#   click Source. Expect 30-90 minutes (it reads a 12.5 GB file).
#   Close other heavy programs; keep the computer awake.
# PACKAGES: sf, data.table
#..............................................................................

library(sf)
library(data.table)

#### 0. SETTINGS ####
if (!exists("PROJECT_DIR")) PROJECT_DIR <- "Z:/NCI_2026/"
setwd(PROJECT_DIR)
SRC        <- "Data/Ranges/MAMMALS_MDD/MDD_ALL_spatial.gpkg"
LONG_TABLE <- "Data/Lists/List of Mammals/v2/mammal_v12_species_area_long.csv"
OUT_RDS    <- "Data/RDS/assess/mammal_mdd_all_simplified.rds"
CKPT       <- "Data/RDS/assess/mammal_mdd_all_checkpoint.rds"     # progress file (deleted at the end)
BATCH      <- 25
SIMPLIFY_M <- 1000          # metres, same as the amphibian / reptile light files
MARGIN_DEG <- 2             # study region = five countries' bounding box + 2 degrees
EA         <- "+proj=eqearth +datum=WGS84 +units=m +no_defs"

sf::sf_use_s2(FALSE)
dir.create(dirname(OUT_RDS), recursive = TRUE, showWarnings = FALSE)
norm <- function(x) trimws(gsub("_", " ", x))
t0 <- Sys.time(); el <- function() as.numeric(difftime(Sys.time(), t0, units = "mins"))

#### 1. SPECIES LIST + ROW IDS ####
if (!file.exists(SRC)) stop("Cannot find ", SRC)
target <- unique(fread(LONG_TABLE, select = c("layer", "sci_name"))[layer == "country", sci_name])
message(sprintf("Five-country MDD v1.2 species: %d", length(target)))

lyr <- sf::st_layers(SRC)$name[1]
idx <- as.data.table(sf::st_read(SRC, quiet = TRUE, query = sprintf('SELECT CAST(fid AS INTEGER) AS row_id, sciname FROM "%s"', lyr)))
idx[, name := norm(sciname)]
idx <- idx[name %in% target]
message(sprintf("Map rows for these species: %d (species found: %d of %d)  [%.1f min]",
                nrow(idx), uniqueN(idx$name), length(target), el()))
missing <- setdiff(target, idx$name)
if (length(missing)) message("Species with no map row in the gpkg (", length(missing), "): ",
                             paste(head(missing, 20), collapse = "; "), if (length(missing) > 20) " ...")

ctry <- readRDS("Data/RDS/countries_sf.rds")
bb <- sf::st_bbox(sf::st_transform(ctry, 4326))
region <- sf::st_bbox(c(xmin = bb[["xmin"]] - MARGIN_DEG, ymin = bb[["ymin"]] - MARGIN_DEG,
                        xmax = bb[["xmax"]] + MARGIN_DEG, ymax = bb[["ymax"]] + MARGIN_DEG), crs = sf::st_crs(4326))

#### 2. READ, CUT, MERGE, SIMPLIFY (resumable) ####
done <- if (file.exists(CKPT)) readRDS(CKPT) else list()
species_done <- unlist(lapply(done, function(x) x$sci_name))
todo <- idx[!name %in% species_done]
# whole species per batch (a species never split across two batches)
sp_todo <- unique(todo$name)
batches <- split(sp_todo, ceiling(seq_along(sp_todo) / BATCH))
message(sprintf("Already done: %d species | to do: %d species in %d batches", length(species_done), length(sp_todo), length(batches)))

for (b in seq_along(batches)) {
  fids <- todo[name %in% batches[[b]], row_id]
  x <- tryCatch(sf::st_read(SRC, quiet = TRUE,
         query = sprintf('SELECT * FROM "%s" WHERE fid IN (%s)', lyr, paste(fids, collapse = ","))),
         error = function(e) { message("  read failed: ", conditionMessage(e)); NULL })
  if (is.null(x) || !nrow(x)) next
  x$sci_name <- norm(x$sciname)
  # cut to the study region FIRST (repairing a whole-ocean map is slow); repair only if the cut fails
  x <- tryCatch(suppressWarnings(sf::st_crop(x, region)), error = function(e) {
    sf::st_geometry(x) <- sf::st_make_valid(sf::st_geometry(x)); suppressWarnings(sf::st_crop(x, region)) })
  sf::st_geometry(x) <- sf::st_make_valid(sf::st_geometry(x))
  x <- x[!sf::st_is_empty(x), ]
  if (!nrow(x)) { done[[length(done) + 1]] <- data.frame(sci_name = character()); next }
  g <- lapply(split(seq_len(nrow(x)), x$sci_name), function(i) {
    u <- tryCatch(sf::st_union(sf::st_transform(sf::st_geometry(x)[i], EA)), error = function(e)
      sf::st_union(sf::st_make_valid(sf::st_transform(sf::st_geometry(x)[i], EA))))
    u <- sf::st_make_valid(sf::st_simplify(u, dTolerance = SIMPLIFY_M, preserveTopology = TRUE))
    sf::st_transform(u, 4326)
  })
  res <- sf::st_sf(sci_name = names(g), geometry = do.call(c, g))
  res <- res[!sf::st_is_empty(res), ]
  done[[length(done) + 1]] <- res
  saveRDS(done, CKPT)
  message(sprintf("  batch %d/%d: %d species  [%.1f min]", b, length(batches), nrow(res), el()))
}

#### 3. SAVE ####
out <- do.call(rbind, Filter(function(z) inherits(z, "sf") && nrow(z), done))
out <- out[!duplicated(out$sci_name), ]
sf::st_crs(out) <- 4326
saveRDS(out, OUT_RDS)
message(sprintf("\nSaved %d species to %s (%.1f MB) in %.0f min", nrow(out), OUT_RDS, file.size(OUT_RDS) / 1e6, el()))
nomap <- setdiff(target, out$sci_name)
message(sprintf("Five-country species WITHOUT a map in the study region: %d %s", length(nomap),
                if (length(nomap)) paste0("(", paste(head(nomap, 15), collapse = "; "), if (length(nomap) > 15) " ..." else "", ")") else ""))
if (nrow(out) >= 0.95 * length(target)) { file.remove(CKPT); message("Progress file removed.") }
message("Next: the engine picks this file up automatically (ASSESS_FILES$mammals$ranges).")
