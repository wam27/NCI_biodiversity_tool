# =============================================================================
# bird_layers_refresh_2611.R     NEW NCI AREAS (pa), PROJECTED AREAS (potenciales) AND
#                                 NATIONAL PROTECTED AREAS (wdpa)                       Nov 2026
#
# WHY: in Nov 2026 three layers were replaced (update_nci_layers_2610.R and
#      update_national_pa_layer_2611.R). The dashboard's bird numbers per area come from two files
#      built by build_master_data_v2.R for all six layers:
#        ranges : Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473_v3.parquet
#        eBird  : Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_AOI_v2.parquet
#      Every metric in them is computed WITHIN a layer (richness, threatened, WEGE, species-area "surplus",
#      % of the country ...), so the rows of the three changed layers can be recomputed on their own.
#      This script runs the SAME functions as build_master_data_v2.R (RANGES_MULTI, enrich_richness_summary,
#      compute_intersections, compute_metrics, POINTS_MULTI) on the three new layers only and swaps their rows
#      into both files (backups are made once). It is bird_programs_refresh.R (October) extended to three
#      layers. The WHOLE layer is replaced, so no row of a retired area code stays behind.
#
# eBIRD: it uses points_birds.parquet (prog_02) - every species x location of the same eBird file, rounded
#      to ~11 m. POINTS_MULTI only counts species, so the result is the same as reading the 17.5 GB csv.
#
# STEP 1 - SELF TEST: leave SELF_TEST <- TRUE. Runs on the OLD pa and potenciales layers (the 2510 backups)
#      and compares richness per area with the rows already in the two files. Writes nothing.
#      (Add "wdpa" to TEST_LAYERS only if you want to wait for the 3,785 old areas too.)
# STEP 2 - SELF_TEST <- FALSE: writes. Then restart the app.
#
# Time: reading BOTW_2025.gpkg is the slow part (as in build_master_data_v2.R); the 3,605 national areas add
#      the most time to the overlay and to compute_intersections (WEGE). Plan on a few hours; keep the computer awake.
# =============================================================================

SELF_TEST   <- FALSE
TEST_LAYERS <- c("pa", "potenciales")          # layers used by the self test
LAYERS      <- c("pa", "potenciales", "wdpa")  # layers that are replaced

if (!exists("PROJECT_DIR")) PROJECT_DIR <- "Z:/NCI_2026/"
setwd(PROJECT_DIR)
suppressPackageStartupMessages({ library(dplyr); library(data.table); library(terra); library(arrow); library(sf) })
sf::sf_use_s2(FALSE)

FUN_DIR      <- "Scripts/Git/NCI_biodiversity_tool/base/"
LAYER_NEW    <- c(pa = "Data/RDS/pa_sf.rds", potenciales = "Data/RDS/potenciales_sf.rds", wdpa = "Data/RDS/wdpa_sf.rds")
LAYER_OLD    <- c(pa = "Data/RDS/pa_sf_2510_BACKUP.rds", potenciales = "Data/RDS/potenciales_sf_2510_BACKUP.rds", wdpa = "Data/RDS/wdpa_sf_2510_BACKUP.rds")
BOTW         <- "Data/Ranges/BIRDS_HBW_Birdlife/species/BOTW_2025.gpkg"
BOTW_LAYER   <- "all_species"
SPP_SLIM     <- "Data/Lists/List of Birds/spp_slim.parquet"
OCC_SPP_SLIM <- "Data/Occurrences/eBird/eBird_AOI/occ_spp_slim.parquet"
EBIRD_PTS    <- "Data/RDS/assess/points_birds.parquet"                             # prog_02
RANGES_PQ    <- "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473_v3.parquet"
OCC_PQ       <- "Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_AOI_v2.parquet"
INTER_DIR    <- "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/intersections_layers2611"
LIST_COLS    <- c("sci_names_list", "comm_name_list", "category_list", "family_list", "family_eng_list", "order_list",
                  "migration_list", "trend_list", "range_km2_list", "endemic_list", "boreal_list", "endemic_ebird_list")

source(file.path(FUN_DIR, "complete_scripts/multi_ranges_fun6.R"))
source(file.path(FUN_DIR, "birds/compute_metrics_v3.R"))
source(file.path(FUN_DIR, "birds/enrich_richness_summary_v3.R"))
source(file.path(FUN_DIR, "birds/compute_intersections_v3.R"))
source(file.path(FUN_DIR, "birds/points_multi_V3.R"))

t0 <- Sys.time(); el <- function() as.numeric(difftime(Sys.time(), t0, units = "mins"))
log_file <- "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/bird_layers_refresh_log.txt"
sink(log_file, split = TRUE)
on.exit(sink(), add = TRUE)
cat(sprintf("bird_layers_refresh_2611.R | SELF_TEST = %s | %s\n", SELF_TEST, format(Sys.time())))

#### 1. LAYERS ####
use   <- if (SELF_TEST) TEST_LAYERS else LAYERS
files <- if (SELF_TEST) LAYER_OLD else LAYER_NEW
need  <- c("area_code", "norm_name", "pais", "area_sqkm", "area_ha")
layers <- list()
for (l in use) {
  x <- readRDS(files[[l]])
  if (length(setdiff(need, names(x)))) stop(files[[l]], " lacks columns: ", paste(setdiff(need, names(x)), collapse = ", "))
  x <- sf::st_transform(x[, need], 4326)
  tmp <- tempfile(fileext = ".gpkg"); sf::st_write(x, tmp, quiet = TRUE)          # same route as the original gpkg layers
  layers[[l]] <- terra::vect(tmp)
  cat(sprintf("layer %-11s %5d polygons (%s)\n", l, nrow(layers[[l]]), if (SELF_TEST) "OLD, self test" else "NEW"))
}
if (!SELF_TEST) {
  new_codes <- unlist(lapply(layers, function(v) v$area_code))
  if (anyDuplicated(new_codes)) stop("Duplicate area codes in the new layers")
  old_codes <- unlist(lapply(LAYER_OLD[LAYERS], function(f) readRDS(f)$area_code))
  cat(sprintf("codes also present in the 2510 backups: %d of %d (the rest are new codes)\n", sum(new_codes %in% old_codes), length(new_codes)))
}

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
  for (l in use) {
    o <- old[old$layer == l, c("area_code", "richness")]; n <- new[new$layer == l, c("area_code", "richness")]
    m <- merge(o, n, by = "area_code", all = TRUE, suffixes = c("_existing", "_recomputed"))
    cat(sprintf("\n%s %-11s: %d areas | richness identical in %d | differs in %d | missing on one side %d\n", lbl, l, nrow(m),
                sum(m$richness_existing == m$richness_recomputed, na.rm = TRUE),
                sum(m$richness_existing != m$richness_recomputed, na.rm = TRUE),
                sum(is.na(m$richness_existing) | is.na(m$richness_recomputed))))
    d <- m[!is.na(m$richness_existing) & !is.na(m$richness_recomputed) & m$richness_existing != m$richness_recomputed, ]
    if (nrow(d)) { cat("  differences (first 10):\n"); print(head(d, 10), row.names = FALSE) }
  }
}
if (SELF_TEST) {
  show_cmp("RANGES", old_r, rng_metrics)
  show_cmp("eBIRD ", old_o, occ_metrics)
  cat("\n(eBird: tiny differences can come from the ~11 m rounding of prog_02.)\nIf they match, set SELF_TEST <- FALSE and Source again. Nothing was written.\n")
} else {
  splice <- function(path, old, new) {
    bk <- sub("\\.parquet$", "_before_layers2611.parquet", path)
    if (!file.exists(bk)) { file.copy(path, bk); cat("backup:", bk, "\n") } else cat("backup already exists, kept:", bk, "\n")
    new <- new[, intersect(names(new), names(old)), drop = FALSE]
    out <- dplyr::bind_rows(old[!old$layer %in% LAYERS, ], new)
    arrow::write_parquet(out, path)
    cat(sprintf("%s: %d old rows of the three layers replaced by %d new rows (total %d rows)\n", basename(path),
                sum(old$layer %in% LAYERS), nrow(new), nrow(out)))
    print(table(out$layer))
    miss <- setdiff(names(old), names(new)); if (length(miss)) cat("  columns not produced (left empty):", paste(miss, collapse = ", "), "\n")
  }
  splice(RANGES_PQ, old_r, rng_metrics)
  splice(OCC_PQ, old_o, occ_metrics)
  cat("\nNEW NCI AREAS (ranges), top 10 by richness:\n")
  print(head(rng_metrics[rng_metrics$layer == "pa", intersect(c("area_code", "norm_name", "pais", "richness", "n_threatened", "n_endemic", "n_range_restricted", "wege"), names(rng_metrics))] |> (\(d) d[order(-d$richness), ])(), 10), row.names = FALSE)
  cat("\nBird species per layer (union, for the report):\n")
  for (l in LAYERS) cat(sprintf("  %-11s areas %5d | richness range %d - %d\n", l, sum(rng_metrics$layer == l), min(rng_metrics$richness[rng_metrics$layer == l]), max(rng_metrics$richness[rng_metrics$layer == l])))
}
cat(sprintf("\nDONE in %.0f min. Log: %s\n", el(), log_file))
cat("\nNEXT (eBird records in BirdLife names, as the dashboard shows them):\n  1. source(\"bird_occ_birdlife_2611.R\")   (after setwd(\"Z:/NCI_2026\"))  -> writes occ_mcepb_3445_AOI_v5.parquet\n  2. restart the app; then run fig_birds_ranges_v1.R and fig_birds_occ_v1.R.\n")
