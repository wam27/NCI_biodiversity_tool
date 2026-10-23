# =============================================================================
# mammal_v2_21_dashboard_programs.R   Puts the NEW programs into the MAMMAL DASHBOARD file
#
# WHY: the dashboard's mammal numbers per area (modules/global_mammals.R) come from
#      Data/Lists/List of Mammals/cache/mdd_richness_summary.parquet - one row per area with its
#      species list. Its 14 "programs" rows are exactly the species lists of the v2 long table
#      (checked: all 14 identical). After mammal_v2_20 + mammal_v2_09 the long table holds the 10
#      NEW programs; this script rebuilds the programs rows of the dashboard file from it.
#
# RUN AFTER: mammal_v2_20_programs_refresh.R (SELF_TEST <- FALSE) and mammal_v2_09_backbone_v12.R.
# CHECK BUILT IN: it rebuilds the rows of the other five layers the same way and compares them with
#      the file. Tested on your files (22 Oct): country 5/5 identical, kba 881/889, pa 163/185,
#      wdpa 3427/3785. The differences are ONLY the sliver rule of Report 03 (overlaps < 0.01 km2
#      dropped, decision of 20 Oct): the dashboard file was built before it, so in a few areas it still
#      lists species that only touch the area by a sliver (e.g. Panthera onca in 2 PAs).
# OPTION: REBUILD_ALL_LAYERS <- TRUE rebuilds ALL six layers from the long table, so the dashboard
#      shows exactly Report 03's per-area lists. Layer totals should change little or not at all;
#      the start-up validation of global_mammals.R will show any layer whose total moved (update
#      those lines the same way as the programs line).
# THEN: in modules/global_mammals.R, section "Startup validation", replace the line
#         programs    = c(n = 776,  thr = 59),
#      with the numbers this script prints (species) and the app's start-up message (threatened).
# About 1 minute. Needs data.table and arrow.
# =============================================================================
suppressPackageStartupMessages({ library(data.table) })
if (!exists("PROJECT_DIR")) PROJECT_DIR <- "Z:/NCI_2026/"
setwd(PROJECT_DIR)
LONG <- "Data/Lists/List of Mammals/v2/mammal_v12_species_area_long.csv"
DASH <- "Data/Lists/List of Mammals/cache/mdd_richness_summary.parquet"
PROG <- "Data/RDS/programs_sf.rds"
REBUILD_ALL_LAYERS <- FALSE     # TRUE = also sync the other five layers with Report 03 (see above)

lg <- fread(LONG, encoding = "UTF-8", select = c("layer", "area_code", "sci_name"))
old <- as.data.table(arrow::read_parquet(DASH))
build <- function(L) lg[layer == L, .(richness = uniqueN(sci_name), spp_list = paste(sort(unique(sci_name)), collapse = "; ")),
                       by = .(area_code)][, layer := L][]

# ---- recipe check on the layers that did NOT change
cat("Recipe check (rows rebuilt from the long table vs rows in the dashboard file):\n")
ok_all <- TRUE
for (L in setdiff(unique(old$layer), "programs")) {
  b <- build(L); o <- old[layer == L & richness > 0, .(area_code, spp_o = spp_list)]
  m <- merge(o, b[, .(area_code, spp_b = spp_list)], by = "area_code", all = TRUE)
  same <- sum(m$spp_o == m$spp_b, na.rm = TRUE)
  cat(sprintf("  %-11s areas %4d | identical species lists %4d\n", L, nrow(m), same))
  if (same < nrow(m)) ok_all <- FALSE
}
if (!ok_all) cat("  NOTE: differences = the sliver rule of Report 03 (the dashboard file predates it). Set REBUILD_ALL_LAYERS <- TRUE to sync.\n")

# ---- new programs rows
p <- readRDS(PROG)
if (any(grepl("^PRO_", p$area_code))) stop("programs_sf.rds still has the OLD programs. Run prog_00 first.")
b <- build("programs")
if (!nrow(b) || !all(b$area_code %in% p$area_code)) stop("The long table has no rows for the NEW programs yet. Run mammal_v2_20 (SELF_TEST <- FALSE) and then mammal_v2_09 first.")
att <- as.data.table(sf::st_drop_geometry(p))[, .(area_code, norm_name, pais, area_sqkm, area_ha)]
new <- merge(att, b, by = "area_code", all.x = TRUE)
new[is.na(richness), `:=`(richness = 0, spp_list = "")]
new <- new[, names(old), with = FALSE]

bk <- sub("\\.parquet$", "_before_programs2026.parquet", DASH)
if (!file.exists(bk)) { file.copy(DASH, bk); cat("backup:", bk, "\n") }
if (REBUILD_ALL_LAYERS) {
  others <- rbindlist(lapply(setdiff(unique(old$layer), "programs"), function(L) {
    o <- old[layer == L, .(area_code, norm_name, pais, area_sqkm, area_ha)]
    b <- build(L)[, .(area_code, richness, spp_list)]
    x <- merge(o, b, by = "area_code", all.x = TRUE)
    x[is.na(richness), `:=`(richness = 0, spp_list = "")][, layer := L][]
  }))
  out <- rbind(others[, names(old), with = FALSE], new)
  cat("All six layers rebuilt from the long table (Report 03 lists).\n")
} else out <- rbind(old[layer != "programs"], new)
arrow::write_parquet(out, DASH)
cat(sprintf("\n%s: %d old programs rows replaced by %d new rows.\n", DASH, sum(old$layer == "programs"), nrow(new)))
print(new[, .(area_code, norm_name, pais, richness)], row.names = FALSE)
cat(sprintf("\nMammal species in ALL new programs together (union): %d\n", uniqueN(lg[layer == "programs", sci_name])))
cat("-> put this number as 'n' for programs in global_mammals.R (Startup validation), restart the app and copy\n",
    "   the 'threatened=' value it prints for programs as 'thr'.\n")
