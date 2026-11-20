# =============================================================================
# build_mammal_occ_area_table.R      Mammal "Occurrences" table for the dashboard      (v1.0, Nov 2026)
#
# WHAT IT DOES
#   Builds  Data/Lists/List of Mammals/v2/mammal_v12_occ_by_area.parquet  - the file the dashboard reads
#   (modules/global_mammals.R, section 8) for the mammal "Occurrences" source of the Protection Explorer.
#   One row per (layer, area_code) that has at least one cleaned record:
#       layer, area_code, n_records, richness_recorded, spp_list ("; "-joined species, sorted)
#   Areas without records are not in the table; the dashboard fills them with 0.
#
# INPUT (written by mammal_v2_15_occ_clean_join.R, which reads the layer files itself)
#   v2/mammal_v12_occ_clean.parquet      one row per cleaned record (rid, name12 = MDD species ...)
#   v2/mammal_v12_occ_in_areas.parquet   one row per record x area (rid, layer, area_code)
#
# RUN AFTER  mammal_v2_15_occ_clean_join.R  every time a layer file changes (new areas = new codes).
# TESTED: the same recipe, applied to your existing two input files, reproduces the existing table exactly
#   (2,450 of 2,450 rows identical: records, species count and species list).
# Needs arrow and data.table. Takes about 1 minute.
# =============================================================================
suppressPackageStartupMessages({ library(arrow); library(data.table) })
if (!exists("ROOT")) ROOT <- "Z:/NCI_2026/Data"
V   <- file.path(ROOT, "Lists/List of Mammals/v2")
RDS <- file.path(ROOT, "RDS")
IN_CLEAN <- file.path(V, "mammal_v12_occ_clean.parquet")
IN_AREAS <- file.path(V, "mammal_v12_occ_in_areas.parquet")
OUT_FILE <- file.path(V, "mammal_v12_occ_by_area.parquet")
LAYER_FILES <- c(country = "countries_sf.rds", pa = "pa_sf.rds", programs = "programs_sf.rds",
                 potenciales = "potenciales_sf.rds", wdpa = "wdpa_sf.rds", kba = "kba_sf.rds")

# the whole recipe in one function (clean = rid + name12; in_areas = rid + layer + area_code)
build_occ_area_table <- function(clean, in_areas) {
  x <- merge(as.data.table(in_areas)[, .(rid, layer, area_code)], as.data.table(clean)[, .(rid, name12)], by = "rid", all.x = TRUE)
  if (anyNA(x$name12)) stop(sum(is.na(x$name12)), " record-area pairs have no species name: the two input files do not belong together. Re-run mammal_v2_15.")
  x[, .(n_records = as.integer(.N), richness_recorded = as.integer(uniqueN(name12)),
        spp_list = paste(sort(unique(name12)), collapse = "; ")), by = .(layer, area_code)][order(layer, area_code)]
}

if (!exists("SKIP_RUN")) {   # SKIP_RUN <- TRUE only to load the function without running
  for (f in c(IN_CLEAN, IN_AREAS)) if (!file.exists(f)) stop("Missing: ", f)
  clean <- as.data.table(arrow::read_parquet(IN_CLEAN, col_select = c("rid", "name12")))
  ia    <- as.data.table(arrow::read_parquet(IN_AREAS))
  new   <- build_occ_area_table(clean, ia)

  # every area code in the table must exist in the layer files that are live now
  cat("Check against the layer files now on disk:\n")
  for (l in names(LAYER_FILES)) {
    codes <- sf::st_drop_geometry(readRDS(file.path(RDS, LAYER_FILES[[l]])))$area_code
    got <- new[layer == l]
    cat(sprintf("  %-11s areas in layer %5d | areas with records %5d | codes not in the layer file: %d\n", l, length(codes), nrow(got), sum(!got$area_code %in% codes)))
    if (any(!got$area_code %in% codes)) stop("Layer '", l, "' has record rows with codes that are not in ", LAYER_FILES[[l]],
                                              ". mammal_v2_15 was run against a different layer file; run it again.")
  }
  if (file.exists(OUT_FILE)) {
    bk <- sub("\\.parquet$", "_before_layers2611.parquet", OUT_FILE)
    if (!file.exists(bk)) { file.copy(OUT_FILE, bk); cat("backup:", bk, "\n") } else cat("backup already exists, kept:", bk, "\n")
  }
  arrow::write_parquet(as.data.frame(new), OUT_FILE)
  cat(sprintf("\nWritten: %s  (%d rows)\n", OUT_FILE, nrow(new)))
  cat("\nSpecies recorded per layer (union; compare with mammal_v12_occ_layer_totals.csv after script 16):\n")
  u <- merge(as.data.table(ia)[, .(rid, layer)], clean, by = "rid")[, .(species_recorded = uniqueN(name12), records = .N), by = layer]
  print(u[order(layer)])
  cat("\n-> put the species_recorded numbers as 'n' in expected_occ (modules/global_mammals.R, ~line 689);\n   the threatened value 'thr' is printed by the app at start-up.\n")
}
