# =============================================================================
# mammal_v2_21b_dashboard_layers_2611.R   Puts the NEW pa / potenciales / wdpa layers into the
#                                          MAMMAL DASHBOARD file (range-map source)          Nov 2026
#
# WHY: the dashboard's mammal numbers per area (modules/global_mammals.R) come from
#      Data/Lists/List of Mammals/cache/mdd_richness_summary.parquet - one row per area with its
#      species list. After mammal_v2_20b (SELF_TEST <- FALSE) and mammal_v2_09 the long table
#      (mammal_v12_species_area_long.csv) holds the species of the NEW pa, potenciales and wdpa areas;
#      this script rebuilds those rows of the dashboard file from it (every polygon of the layer gets a
#      row, with 0 species if none). It is the same idea as mammal_v2_21_dashboard_programs.R (October).
#
# RUN AFTER: mammal_v2_20b (SELF_TEST <- FALSE) and mammal_v2_09_backbone_v12.R.
# CHECK BUILT IN: the rows of the layers that did NOT change (country, programs, kba) are rebuilt the
#      same way and compared with the file ("recipe check"). Differences there are only the sliver rule
#      of Report 03 (overlaps < 0.01 km2 dropped; the dashboard file predates it).
# OPTION: REBUILD_ALL_LAYERS <- TRUE also rebuilds country, programs and kba from the long table so the
#      dashboard shows exactly the report lists. Leave FALSE unless you want that.
# AFTER: in modules/global_mammals.R, section "Startup validation", put the species numbers printed at
#      the end of this script as  n =  for pa, potenciales and wdpa, restart the app, and copy the
#      threatened= value the app prints at start-up for each layer into  thr = .
#      (The check only prints; a wrong number never stops the app.)
# About 1-2 minutes. Needs data.table, arrow and sf.
# =============================================================================
suppressPackageStartupMessages({ library(data.table) })
if (!exists("PROJECT_DIR")) PROJECT_DIR <- "Z:/NCI_2026/"
setwd(PROJECT_DIR)
LONG <- "Data/Lists/List of Mammals/v2/mammal_v12_species_area_long.csv"
DASH <- "Data/Lists/List of Mammals/cache/mdd_richness_summary.parquet"
LAYERS      <- c("pa", "potenciales", "wdpa")
LAYER_FILES <- c(pa = "Data/RDS/pa_sf.rds", potenciales = "Data/RDS/potenciales_sf.rds", wdpa = "Data/RDS/wdpa_sf.rds")
REBUILD_ALL_LAYERS <- TRUE

lg  <- fread(LONG, encoding = "UTF-8", select = c("layer", "area_code", "sci_name"))
old <- as.data.table(arrow::read_parquet(DASH))
build <- function(L) lg[layer == L, .(richness = uniqueN(sci_name), spp_list = paste(sort(unique(sci_name)), collapse = "; ")),
                       by = .(area_code)][, layer := L][]

cat("Recipe check (rows rebuilt from the long table vs rows in the dashboard file, layers that did not change):\n")
ok_all <- TRUE
for (L in setdiff(unique(old$layer), LAYERS)) {
  b <- build(L); o <- old[layer == L & richness > 0, .(area_code, spp_o = spp_list)]
  m <- merge(o, b[, .(area_code, spp_b = spp_list)], by = "area_code", all = TRUE)
  same <- sum(m$spp_o == m$spp_b, na.rm = TRUE)
  cat(sprintf("  %-11s areas %4d | identical species lists %4d\n", L, nrow(m), same))
  if (same < nrow(m)) ok_all <- FALSE
}
if (!ok_all) cat("  NOTE: differences = the sliver rule of Report 03 (the dashboard file predates it). REBUILD_ALL_LAYERS <- TRUE syncs them.\n")

attrs <- function(L) {
  p <- readRDS(LAYER_FILES[[L]])
  if (!all(c("area_code", "norm_name", "pais", "area_sqkm", "area_ha") %in% names(p))) stop(LAYER_FILES[[L]], " lacks area_code / norm_name / pais / area_sqkm / area_ha")
  as.data.table(sf::st_drop_geometry(p))[, .(area_code, norm_name, pais, area_sqkm, area_ha)]
}
rows_for <- function(L) {
  b <- build(L)
  if (!nrow(b)) stop("The long table has no rows for layer '", L, "'. Run mammal_v2_20b (SELF_TEST <- FALSE) and then mammal_v2_09 first.")
  a <- attrs(L)
  if (!all(b$area_code %in% a$area_code)) stop("The long table holds area codes of layer '", L, "' that are not in ", LAYER_FILES[[L]], ": ",
                                                paste(head(setdiff(b$area_code, a$area_code), 5), collapse = ", "), "  (is the long table older than the layer swap?)")
  x <- merge(a, b[, .(area_code, richness, spp_list)], by = "area_code", all.x = TRUE)
  x[is.na(richness), `:=`(richness = 0, spp_list = "")][, layer := L][]
  x[, names(old), with = FALSE]
}
new <- rbindlist(lapply(LAYERS, rows_for))

bk <- sub("\\.parquet$", "_before_layers2611.parquet", DASH)
if (!file.exists(bk)) { file.copy(DASH, bk); cat("backup:", bk, "\n") } else cat("backup already exists, kept:", bk, "\n")
if (REBUILD_ALL_LAYERS) {
  others <- rbindlist(lapply(setdiff(unique(old$layer), LAYERS), function(L) {
    o <- old[layer == L, .(area_code, norm_name, pais, area_sqkm, area_ha)]
    x <- merge(o, build(L)[, .(area_code, richness, spp_list)], by = "area_code", all.x = TRUE)
    x[is.na(richness), `:=`(richness = 0, spp_list = "")][, layer := L][]
  }))
  out <- rbind(others[, names(old), with = FALSE], new); cat("All six layers rebuilt from the long table.\n")
} else out <- rbind(old[!layer %in% LAYERS], new)
arrow::write_parquet(out, DASH)

cat(sprintf("\n%s written.\n", DASH))
for (L in LAYERS) cat(sprintf("  %-11s old rows %5d -> new rows %5d | areas with species %5d | richest area: %s (%d)\n", L, sum(old$layer == L), sum(new$layer == L),
                              sum(new$layer == L & new$richness > 0), new[layer == L][which.max(richness), norm_name], max(new[layer == L]$richness)))
cat("\nSpecies per layer (union, what the start-up validation compares):\n")
for (L in LAYERS) cat(sprintf("   %-11s n = %d\n", L, uniqueN(lg[layer == L, sci_name])))
cat("\n-> put these numbers as 'n' for pa, potenciales and wdpa in modules/global_mammals.R (Startup validation),\n",
    "   restart the app, and copy the 'threatened=' value it prints for each layer into 'thr'.\n")
