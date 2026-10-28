# =============================================================================
# bird_programs_refresh.R          NEW PROGRAMS LAYER (Programas Regionales, Oct 2026)
#
# WHY: the dashboard's bird numbers per area come from two files built by
#      build_master_data_v2.R for all six layers:
#        ranges : Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473_v3.parquet
#        eBird  : Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_AOI_v2.parquet
#      Every metric in them is computed WITHIN a layer (richness, threatened, WEGE, the
#      species-area "surplus", % of the country...), so the programs rows can be recomputed on
#      their own. This script runs the SAME functions as build_master_data_v2.R
#      (RANGES_MULTI, enrich_richness_summary, compute_intersections, compute_metrics,
#      POINTS_MULTI) on the programs layer only, and swaps the rows into both files
#      (backups are made once).
#
# eBIRD: instead of re-reading the 17.5 GB csv it uses points_birds.parquet (prog_02), which
#      holds every species x location of the same file. POINTS_MULTI only counts species, so
#      the result is the same (locations are rounded to ~11 m).
#
# STEP 1 - SELF TEST: leave SELF_TEST <- TRUE. Runs on the OLD programs (Programas_clean.gpkg)
#      and compares richness per program with the rows already in the two files. Writes nothing.
# STEP 2 - SELF_TEST <- FALSE: writes. Then restart the app.
#
# Time: reading BOTW_2025.gpkg is the slow part (as in build_master_data_v2.R).
# Tested here on copies of the bird files with the simplified range maps standing in for BOTW.
# =============================================================================

SELF_TEST <- FALSE

if (!exists("PROJECT_DIR")) PROJECT_DIR <- "Z:/NCI_2026/"
setwd(PROJECT_DIR)
suppressPackageStartupMessages({ library(dplyr); library(data.table); library(terra); library(arrow) })

FUN_DIR      <- "Scripts/Git/NCI_biodiversity_tool/base/"
NEW_LAYER    <- "Data/Protected_Areas/Programas/Programas_Regionales_clean.gpkg"   # written by prog_00
OLD_LAYER    <- "Data/Protected_Areas/Programas/Programas_clean.gpkg"              # the layer of Report No. 02
BOTW         <- "Data/Ranges/BIRDS_HBW_Birdlife/species/BOTW_2025.gpkg"
BOTW_LAYER   <- "all_species"
SPP_SLIM     <- "Data/Lists/List of Birds/spp_slim.parquet"
OCC_SPP_SLIM <- "Data/Occurrences/eBird/eBird_AOI/occ_spp_slim.parquet"
EBIRD_PTS    <- "Data/RDS/assess/points_birds.parquet"                             # prog_02
RANGES_PQ    <- "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473_v3.parquet"
OCC_PQ       <- "Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_AOI_v2.parquet"
INTER_DIR    <- "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/intersections_programs2026"
LIST_COLS    <- c("sci_names_list", "comm_name_list", "category_list", "family_list", "family_eng_list", "order_list",
                  "migration_list", "trend_list", "range_km2_list", "endemic_list", "boreal_list", "endemic_ebird_list")

source(file.path(FUN_DIR, "complete_scripts/multi_ranges_fun6.R"))
source(file.path(FUN_DIR, "birds/compute_metrics_v3.R"))
source(file.path(FUN_DIR, "birds/enrich_richness_summary_v3.R"))
source(file.path(FUN_DIR, "birds/compute_intersections_v3.R"))
source(file.path(FUN_DIR, "birds/points_multi_V3.R"))

t0 <- Sys.time(); el <- function() as.numeric(difftime(Sys.time(), t0, units = "mins"))
log_file <- "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/bird_programs_refresh_log.txt"
sink(log_file, split = TRUE)
on.exit(sink(), add = TRUE)
cat(sprintf("bird_programs_refresh.R | SELF_TEST = %s | %s\n", SELF_TEST, format(Sys.time())))

#### 1. LAYER ####
lyr_file <- if (SELF_TEST) OLD_LAYER else NEW_LAYER
prog <- terra::vect(lyr_file)
need <- c("area_code", "norm_name", "pais", "area_sqkm", "area_ha")
if (length(setdiff(need, names(prog)))) stop(lyr_file, " lacks columns: ", paste(setdiff(need, names(prog)), collapse = ", "))
prog <- prog[, need]
cat(sprintf("programs layer: %s (%d polygons: %s)\n", lyr_file, nrow(prog), paste(prog$area_code, collapse = " ")))
if (!SELF_TEST && any(grepl("^PRO_", prog$area_code))) stop("The new layer still has old codes; run prog_00 first.")
layers <- list(programs = prog)

#### 2. RANGES ####
spp_slim <- as.data.frame(arrow::read_parquet(SPP_SLIM))
cat(sprintf("\n-- RANGES: reading %s ... [%.1f min]\n", BOTW, el()))
ranges   <- terra::vect(BOTW, layer = BOTW_LAYER)
ranges_n <- ranges[ranges$origin == 1 & ranges$presence == 1 & ranges$seasonal <= 3, ]     # Report No. 02 filter
rm(ranges); gc()
out  <- RANGES_MULTI(ranges = ranges_n, spp_name = ranges_n$sci_name, layers = layers)
rsum <- out$richness_summary
rsum_enriched <- enrich_richness_summary(rsum = rsum, spp_db = spp_slim)
dir.create(INTER_DIR, recursive = TRUE, showWarnings = FALSE)
compute_intersections(rsum_enriched = rsum_enriched, ranges = ranges_n, layers = layers,
                      out_dir = INTER_DIR, resume = FALSE)
rng_metrics <- compute_metrics(rsum_enriched, intersections_file = file.path(INTER_DIR, "intersections_all_layers.csv"))
rng_metrics <- rng_metrics |> dplyr::select(-any_of(LIST_COLS)) |> as.data.frame()
rm(ranges_n); gc()
cat(sprintf("ranges done [%.1f min]\n", el()))

#### 3. eBIRD ####
if (!file.exists(EBIRD_PTS)) stop("Run prog_02_build_bird_points.R first (it writes ", EBIRD_PTS, ").")
pts <- as.data.table(arrow::read_parquet(EBIRD_PTS, col_select = c("ebird_name", "lon", "lat")))
pts <- unique(pts)
occ_sv <- terra::vect(pts[, .(scientific_name = ebird_name, latitude = lat, longitude = lon)],
                      geom = c("longitude", "latitude"), crs = "EPSG:4326")
rm(pts); gc()
occ_results <- POINTS_MULTI(points = occ_sv, layers = layers)
occ_spp_slim <- as.data.frame(arrow::read_parquet(OCC_SPP_SLIM))
rsum_enriched_occ <- enrich_richness_summary(rsum = occ_results$richness_summary, spp_db = occ_spp_slim)
occ_metrics <- compute_metrics(rsum_enriched_occ) |> dplyr::select(-any_of(LIST_COLS)) |> as.data.frame()
cat(sprintf("eBird done [%.1f min]\n", el()))

#### 4. COMPARE (self test) OR SPLICE ####
old_r <- as.data.frame(arrow::read_parquet(RANGES_PQ)); old_o <- as.data.frame(arrow::read_parquet(OCC_PQ))
show_cmp <- function(lbl, old, new) {
  o <- old[old$layer == "programs", c("area_code", "richness")]
  m <- merge(o, new[, c("area_code", "richness")], by = "area_code", all = TRUE, suffixes = c("_existing", "_recomputed"))
  m$same <- m$richness_existing %in% m$richness_recomputed & m$richness_recomputed %in% m$richness_existing
  cat(sprintf("\n%s richness per program: %d of %d identical\n", lbl, sum(m$richness_existing == m$richness_recomputed, na.rm = TRUE), nrow(m)))
  print(m[, c("area_code", "richness_existing", "richness_recomputed")], row.names = FALSE)
}
if (SELF_TEST) {
  show_cmp("RANGES", old_r, rng_metrics)
  show_cmp("eBIRD ", old_o, occ_metrics)
  cat("\n(eBird: tiny differences can come from the ~11 m rounding of prog_02.)\nIf they match, set SELF_TEST <- FALSE and Source again. Nothing was written.\n")
} else {
  splice <- function(path, old, new) {
    bk <- sub("\\.parquet$", "_before_programs2026.parquet", path)
    if (!file.exists(bk)) { file.copy(path, bk); cat("backup:", bk, "\n") }
    new <- new[, intersect(names(new), names(old)), drop = FALSE]
    out <- dplyr::bind_rows(old[old$layer != "programs", ], new)
    arrow::write_parquet(out, path)
    cat(sprintf("%s: %d old programs rows replaced by %d new rows (total %d rows)\n", basename(path),
                sum(old$layer == "programs"), nrow(new), nrow(out)))
    miss <- setdiff(names(old), names(new)); if (length(miss)) cat("  columns not produced (left empty):", paste(miss, collapse = ", "), "\n")
  }
  splice(RANGES_PQ, old_r, rng_metrics)
  splice(OCC_PQ, old_o, occ_metrics)
  cat("\nNEW PROGRAMS (ranges):\n"); print(rng_metrics[, intersect(c("area_code", "norm_name", "pais", "richness", "n_threatened", "n_endemic", "n_range_restricted", "wege"), names(rng_metrics))], row.names = FALSE)
  cat("\nNEW PROGRAMS (eBird):\n");  print(occ_metrics[, intersect(c("area_code", "norm_name", "richness", "n_threatened"), names(occ_metrics))], row.names = FALSE)
}
cat(sprintf("\nDONE in %.0f min. Log: %s\n", el(), log_file))
