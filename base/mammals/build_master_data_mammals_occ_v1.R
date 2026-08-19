# =============================================================================
# build_master_data_mammals_occ_v1.R
# NCI Biodiversity Tool — MAMMAL OCCURRENCE PIPELINE (GBIF)
# =============================================================================
# INPUT   GBIF download from gbif_download_mammals_v1.R
#         DOI 10.15468/dl.hz4kum9 - 2,109,674 records, 1,053 datasets
#
# WHAT THIS DOES
#   1. Loads and cleans the GBIF records
#   2. Harmonises GBIF names to the IUCN backbone (same 5-pass crosswalk as the
#      range pipeline - GBIF diverges from IUCN in exactly the same ways MDD
#      does: Neogale vs Mustela, Dermanura vs Artibeus)
#   3. Assigns records to the 6 AOI layers
#   4. Builds a species x grid-cell incidence matrix per area
#   5. Rarefies (Chao2 + sample coverage) so areas with unequal survey effort
#      can be compared
#   6. Compares observed species against the range-based predictions and
#      classifies every discrepancy
#
# WHY RAREFACTION, NOT RAW COUNTS
#   Survey effort across NCI areas varies by orders of magnitude - roads,
#   rivers, research stations and historical expedition routes dominate GBIF
#   coverage in the Neotropics. Raw occurrence richness would largely measure
#   how often a place has been visited. Chao2 estimates what richness WOULD be
#   at equal effort, and sample coverage says how complete each area's
#   inventory is.
#
# WHY GRID CELLS AS SAMPLING UNITS
#   Thinning then rarefying distorts the abundance structure iNEXT needs.
#   Using cells as sampling units makes the thinning implicit: a species is
#   either detected in a cell or not, so 500 records from one camera-trap grid
#   count once. Incidence-based Chao2 is the right estimator for this shape.
#
# CACHING
#   The cleaned table is written to parquet. Re-runs skip straight to the
#   metrics unless CFG$force_clean = TRUE.
# =============================================================================

setwd("Z:/NCI_2026")

suppressPackageStartupMessages({
  require(data.table); require(dplyr); require(tidyr); require(stringr)
  require(stringi);    require(tibble); require(purrr)
  library(arrow);      library(terra);  library(tictoc)
})

# Shared helpers, reused unchanged from the range pipeline
source("Scripts/Git/NCI_biodiversity_tool/base/shared/compute_metrics_v4.R")
source("Scripts/Git/NCI_biodiversity_tool/base/shared/enrich_richness_summary_v4.R")

say <- function(...) cat(sprintf(...), "\n", sep = "")
hr  <- function(t) cat("\n", strrep("=", 76), "\n ", t, "\n", strrep("=", 76), "\n", sep = "")
`%||%` <- function(a, b) if (is.null(a)) b else a


# =============================================================================
# 0. CONFIGURATION
# =============================================================================
CFG <- list(
  gbif_dir    = "Data/Occurrences/MAMMALS_GBIF",
  spp_slim    = "Data/Lists/List of Mammals/mam_spp_slim.parquet",
  range_metr  = "Data/Ranges/MAMMALS_IUCN/output_ranges/master_mammal_ranges_iucn.parquet",
  out_dir     = "Data/Occurrences/MAMMALS_GBIF/output",
  cache_dir   = "Data/Occurrences/MAMMALS_GBIF/cache",

  # ---- cleaning thresholds (all reversible - change and re-run) ----
  max_uncertainty_m = 10000,   # NA is KEPT; most museum records have none
  min_year          = NA,      # NA = keep everything; recency is flagged instead
  recent_year       = 2000,    # threshold for the "recent" flag
  drop_basis        = c("FOSSIL_SPECIMEN", "LIVING_SPECIMEN"),

  # ---- spatial ----
  equal_area_crs = "ESRI:54009",  # World Mollweide, metres
  cell_size_m    = 1000,          # sampling unit for incidence / thinning

  # ---- rarefaction ----
  min_cells_rarefy = 5,        # below this, no estimate is attempted
  rarefy_layers    = c("country", "pa", "programs", "potenciales", "kba", "wdpa"),

  force_clean = FALSE
)
for (d in c(CFG$out_dir, CFG$cache_dir))
  dir.create(d, recursive = TRUE, showWarnings = FALSE)

hr("NCI MAMMAL OCCURRENCE PIPELINE")
say("Started %s", format(Sys.time(), "%Y-%m-%d %H:%M"))


# =============================================================================
# 1. LOAD THE IUCN BACKBONE AND RANGE PREDICTIONS
# =============================================================================
spp_slim  <- arrow::read_parquet(CFG$spp_slim)
range_met <- arrow::read_parquet(CFG$range_metr)

say("\n1. IUCN backbone: %s species | range metrics: %s area x layer rows",
    format(nrow(spp_slim), big.mark = ","), format(nrow(range_met), big.mark = ","))

iucn_names <- spp_slim$sci_name


# =============================================================================
# 2. AOI LAYERS
# =============================================================================
AOI1 <- vect("Data/CountryBoundaries/MCEPB_clean.gpkg")
AOI2 <- vect("Data/Protected_Areas/NCI_CA/202510_NCI_UdC_clean.gpkg")
AOI3 <- vect("Data/Protected_Areas/Programas/Programas_clean.gpkg")
AOI4 <- vect("Data/Protected_Areas/Potenciales/Potenciales_2026_2030_clean.gpkg")
AOI5 <- vect("Data/Protected_Areas/WDPA/WDPA_MCEPB_clean.gpkg")
AOI6 <- vect("Data/Protected_Areas/KBAsGlobal_2025_September_02/KBAsMCEPB_2025_clean.gpkg")

layers <- list(country = AOI1, pa = AOI2, programs = AOI3,
               potenciales = AOI4, wdpa = AOI5, kba = AOI6)
say("2. AOI layers loaded (%d)", length(layers))


# =============================================================================
# 3. NAME HARMONISATION — GBIF -> IUCN
# =============================================================================
# Same five-pass logic as section 4 of the range pipeline, generalised. GBIF's
# backbone diverges from IUCN's taxonomy in the same ways MDD does, and the
# same traps apply: Latin epithets are reused across unrelated genera, so
# uniqueness alone is NOT evidence of identity.
#
# TODO: extract to base/shared/name_crosswalk_v1.R and have the range pipeline
# use it too. Kept self-contained here to avoid another edit to a working file.
# -----------------------------------------------------------------------------
epithet_of <- function(x) sub("^\\S+\\s+", "", x)

harmonise_to_iucn <- function(src_names, src_family, backbone, label = "source") {

  stopifnot(length(src_names) == length(src_family))

  ep_base <- backbone |> mutate(epithet = epithet_of(sci_name))

  ep_fam <- ep_base |> add_count(family, epithet, name = "k") |>
    filter(k == 1) |> select(family, epithet, hit3 = sci_name)

  ep_glob <- ep_base |> add_count(epithet, name = "k") |>
    filter(k == 1) |> select(epithet, hit4_raw = sci_name, hit4_fam = family)

  # Genus -> family, inferred from names that already match exactly. Gives a
  # family even where the source has none.
  genus_fam <- tibble(sci_name = src_names) |>
    filter(sci_name %in% backbone$sci_name) |>
    left_join(backbone |> select(sci_name, family), by = "sci_name") |>
    transmute(genus = sub(" .*", "", sci_name), fam = family) |>
    filter(!is.na(fam)) |>
    count(genus, fam, name = "k") |>
    group_by(genus) |> slice_max(k, n = 1, with_ties = FALSE) |> ungroup() |>
    select(genus, genus_fam = fam)

  out <- tibble(src_name = src_names, src_family = str_to_title(src_family)) |>
    distinct() |>
    mutate(epithet = epithet_of(src_name),
           genus   = sub(" .*", "", src_name),
           hit1    = if_else(src_name %in% backbone$sci_name, src_name, NA_character_)) |>
    left_join(ep_fam,   by = c("src_family" = "family", "epithet")) |>
    left_join(ep_glob,  by = "epithet") |>
    left_join(genus_fam, by = "genus") |>
    mutate(
      fam_eff = coalesce(na_if(src_family, "Unknown"), genus_fam),

      # GUARD 1 - family must agree. Without it: Lasiurus villosissimus was
      # matched to Rattus villosissimus (a bat to a rat) in the range pipeline.
      hit4_fam_ok = !is.na(hit4_raw) & !is.na(fam_eff) & hit4_fam == fam_eff,

      # GUARD 2 - the target must not be a valid name in the SOURCE set. A name
      # that exists independently cannot also be a synonym of another name.
      # Without it: Peromyscus oaxacensis was matched to Microtus oaxacensis
      # (a deermouse to a vole) - both Cricetidae, so the family guard passed.
      hit3_claimed = !is.na(hit3)     & hit3     %in% src_names,
      hit4_claimed = !is.na(hit4_raw) & hit4_raw %in% src_names,

      hit3_final = if_else(hit3_claimed, NA_character_, hit3),
      hit4_final = if_else(hit4_fam_ok & !hit4_claimed, hit4_raw, NA_character_),

      sci_name_iucn = coalesce(hit1, hit3_final, hit4_final),
      match_type = case_when(
        !is.na(hit1)       ~ "exact_name",
        !is.na(hit3_final) ~ "rename_family_epithet",
        !is.na(hit4_final) ~ "rename_global_epithet",
        TRUE               ~ "unmatched"))

  say("\n   %s -> IUCN name matching:", label)
  print(as.data.frame(count(out, match_type, name = "n") |> arrange(desc(n))),
        row.names = FALSE)

  ren <- out |> filter(match_type %in% c("rename_family_epithet",
                                         "rename_global_epithet"))
  if (nrow(ren)) {
    say("   Renames accepted (READ THESE - a wrong one puts another species'")
    say("   Red List status on this taxon):")
    print(as.data.frame(head(ren |> select(src_name, sci_name_iucn, match_type), 20)),
          row.names = FALSE)
  }

  out |> select(src_name, sci_name_iucn, match_type)
}


# =============================================================================
# 4. LOAD AND CLEAN THE GBIF RECORDS  (cached)
# =============================================================================
clean_cache <- file.path(CFG$cache_dir, "gbif_mammals_clean.parquet")

if (file.exists(clean_cache) && !CFG$force_clean) {

  say("\n4. Cleaned occurrences from cache")
  occ <- arrow::read_parquet(clean_cache) |> as.data.table()

} else {

  hr("4. LOADING AND CLEANING GBIF RECORDS")

  # --- locate the archive ---------------------------------------------------
  # occ_download_get() does not always honour its `path` argument; rgbif's
  # default is the working directory. Search the likely places rather than
  # assuming, and fall back to re-fetching from the saved key (GBIF keeps a
  # prepared download available for six months).
  find_gbif_zip <- function() {
    dirs <- unique(c(CFG$gbif_dir, ".", getwd(), dirname(CFG$gbif_dir),
                     "Data/Occurrences"))
    dirs <- dirs[dir.exists(dirs)]
    z <- unique(unlist(lapply(dirs, function(d)
      list.files(d, pattern = "\\.zip$", full.names = TRUE, recursive = TRUE))))
    # A GBIF download is named <key>.zip, e.g. 0004183-260713100355414.zip
    gb <- grep("[0-9]{7}-[0-9]{12,}\\.zip$", basename(z))
    if (length(gb)) z[gb] else z
  }

  zips <- find_gbif_zip()

  if (!length(zips)) {
    keyfile <- file.path(CFG$gbif_dir, "gbif_download_key.txt")
    if (file.exists(keyfile)) {
      dl_key <- trimws(readLines(keyfile)[1])
      say("No archive on disk. Re-fetching from saved key: %s", dl_key)
      say("(GBIF keeps prepared downloads for six months - no new request needed.)")
      if (!requireNamespace("rgbif", quietly = TRUE))
        stop("Package 'rgbif' is needed to re-fetch the download.")
      zp_new <- rgbif::occ_download_get(dl_key, path = CFG$gbif_dir, overwrite = TRUE)
      zips <- as.character(zp_new)
    } else {
      stop("No GBIF zip found, and no key file at ", keyfile,
           "\nSearched: ", paste(unique(c(CFG$gbif_dir, ".", getwd())), collapse = ", "),
           "\nRun list.files(getwd(), pattern = '\\\\.zip$', recursive = TRUE) to locate it.")
    }
  }

  zp <- zips[which.max(file.info(zips)$mtime)]
  say("Archive: %s", normalizePath(zp, winslash = "/"))
  say("Size   : %s",
      format(structure(file.info(zp)$size, class = "object_size"), units = "auto"))

  # If it was found outside the intended folder, move it there so the next run
  # finds it immediately.
  target <- file.path(CFG$gbif_dir, basename(zp))
  if (normalizePath(zp, winslash = "/") != normalizePath(target, winslash = "/", mustWork = FALSE)) {
    if (file.copy(zp, target, overwrite = TRUE)) {
      say("Copied into %s for future runs.", CFG$gbif_dir)
      zp <- target
    }
  }

  inner <- unzip(zp, list = TRUE)
  csv_name <- inner$Name[grepl("\\.csv$", inner$Name)][1]
  say("Extracting %s ...", csv_name)
  unzip(zp, files = csv_name, exdir = CFG$cache_dir, overwrite = TRUE)
  csv_path <- file.path(CFG$cache_dir, csv_name)

  KEEP <- c("gbifID","datasetKey","occurrenceID","class","order","family","genus",
            "species","taxonRank","taxonomicStatus","scientificName",
            "verbatimScientificName","countryCode","decimalLatitude",
            "decimalLongitude","coordinateUncertaintyInMeters","elevation",
            "eventDate","day","month","year","basisOfRecord","institutionCode",
            "collectionCode","catalogNumber","establishmentMeans","issue","license")

  tic("fread")
  occ <- fread(csv_path, quote = "", select = KEEP, showProgress = TRUE)
  toc()
  n0 <- nrow(occ)
  say("\nLoaded %s records, %d columns", format(n0, big.mark = ","), ncol(occ))

  # --- integrity check: is this really Mammalia? --------------------------
  # The pre-download preview summed to 1,783,224 but the download returned
  # 2,109,674. The download is authoritative, but verify the class anyway -
  # a wrong taxonKey would produce a perfectly valid download of the wrong
  # animals, which is the kind of error that does not announce itself.
  cls <- occ[, .N, by = class][order(-N)]
  say("\nClass composition (must be Mammalia only):")
  print(head(cls, 5))
  if (nrow(cls) > 1 || !identical(cls$class[1], "Mammalia"))
    warning("Non-mammal records present - check the taxonKey used in the download.")

  audit <- list(loaded = n0)
  drop_n <- function(label, before) {
    audit[[label]] <<- before - nrow(occ)
    say("  %-38s -%s  (%s left)", label,
        format(before - nrow(occ), big.mark = ","),
        format(nrow(occ), big.mark = ","))
  }

  say("\nCLEANING")

  b <- nrow(occ); occ <- occ[taxonRank %in% c("SPECIES","SUBSPECIES","VARIETY","FORM")]
  drop_n("not identified to species", b)

  b <- nrow(occ); occ <- occ[!is.na(species) & species != ""]
  drop_n("no accepted species name", b)

  b <- nrow(occ); occ <- occ[!basisOfRecord %in% CFG$drop_basis]
  drop_n("fossil / living (zoo) specimens", b)

  b <- nrow(occ); occ <- occ[!is.na(decimalLatitude) & !is.na(decimalLongitude)]
  drop_n("missing coordinates", b)

  b <- nrow(occ); occ <- occ[!(decimalLatitude == 0 & decimalLongitude == 0)]
  drop_n("null island (0,0)", b)

  b <- nrow(occ)
  occ <- occ[is.na(coordinateUncertaintyInMeters) |
             coordinateUncertaintyInMeters <= CFG$max_uncertainty_m]
  drop_n(sprintf("uncertainty > %s m", format(CFG$max_uncertainty_m, big.mark = ",")), b)

  # Known georeferencing artefacts: these exact values are defaults written by
  # BioGeomancer / GEOLocate when a locality is matched to a grid or centroid.
  b <- nrow(occ); occ <- occ[!coordinateUncertaintyInMeters %in% c(301, 999, 3036)]
  drop_n("artefact uncertainty values (301/999/3036)", b)

  if (!is.na(CFG$min_year)) {
    b <- nrow(occ); occ <- occ[is.na(year) | year >= CFG$min_year]
    drop_n(sprintf("before %d", CFG$min_year), b)
  }

  # --- CoordinateCleaner ---------------------------------------------------
  # Country centroids, capitals, biodiversity institutions (zoo and museum
  # coordinates are a real problem for mammals) and the GBIF HQ point.
  if (requireNamespace("CoordinateCleaner", quietly = TRUE)) {
    say("\n  CoordinateCleaner (centroids, capitals, institutions, GBIF HQ)...")
    b <- nrow(occ)
    flags <- CoordinateCleaner::clean_coordinates(
      x = as.data.frame(occ),
      lon = "decimalLongitude", lat = "decimalLatitude",
      species = "species",
      tests = c("capitals","centroids","equal","gbif","institutions","zeros"),
      capitals_rad = 5000, centroids_rad = 1000,
      value = "flagged", verbose = FALSE)
    occ <- occ[flags]
    drop_n("CoordinateCleaner flags", b)
  } else {
    say("\n  [warn] CoordinateCleaner not installed - skipping those tests.")
    say("         install.packages('CoordinateCleaner') is strongly advised:")
    say("         zoo and museum coordinates are a real problem for mammals.")
  }

  # --- domestic and introduced taxa ----------------------------------------
  # FLAGGED, NOT DELETED. These pass every geographic filter, and because the
  # IUCN backbone only contains NATIVE ranges they will appear as "recorded but
  # not predicted" - which is correct and informative, not an error.
  DOMESTIC <- c("Bos taurus","Bos indicus","Bubalus bubalis","Ovis aries",
                "Capra hircus","Sus scrofa","Equus caballus","Equus asinus",
                "Canis lupus","Canis familiaris","Felis catus","Cavia porcellus",
                "Lama glama","Vicugna pacos","Oryctolagus cuniculus",
                "Mus musculus","Rattus rattus","Rattus norvegicus","Homo sapiens")
  occ[, is_domestic_introduced := species %in% DOMESTIC]
  say("\n  Domestic / introduced records FLAGGED (not removed): %s",
      format(sum(occ$is_domestic_introduced), big.mark = ","))
  print(occ[is_domestic_introduced == TRUE, .N, by = species][order(-N)][1:10])

  # --- harmonise names to the IUCN backbone --------------------------------
  hr("NAME HARMONISATION")
  sp_tbl <- unique(occ[, .(species, family)])
  xw <- harmonise_to_iucn(sp_tbl$species, sp_tbl$family, spp_slim, "GBIF")
  occ <- merge(occ, as.data.table(xw), by.x = "species", by.y = "src_name",
               all.x = TRUE)

  say("\n  Records with an IUCN name: %s of %s (%.1f%%)",
      format(sum(!is.na(occ$sci_name_iucn)), big.mark = ","),
      format(nrow(occ), big.mark = ","),
      100 * mean(!is.na(occ$sci_name_iucn)))

  # --- recency + date ------------------------------------------------------
  occ[, is_recent := !is.na(year) & year >= CFG$recent_year]
  say("  Records since %d: %s (%.1f%%)", CFG$recent_year,
      format(sum(occ$is_recent), big.mark = ","), 100 * mean(occ$is_recent))

  arrow::write_parquet(as_tibble(occ), clean_cache)
  say("\n  Cleaned table cached: %s", clean_cache)
  say("  Retained %s of %s records (%.1f%%)",
      format(nrow(occ), big.mark = ","), format(n0, big.mark = ","),
      100 * nrow(occ) / n0)

  write.csv(data.frame(step = names(audit), records_removed = unlist(audit)),
            file.path(CFG$out_dir, "gbif_cleaning_audit.csv"), row.names = FALSE)
}


# =============================================================================

# 5. SPATIAL ASSIGNMENT TO AOI LAYERS
# =============================================================================
hr("5. ASSIGNING RECORDS TO AREAS")

pts <- vect(as.data.frame(occ[, .(decimalLongitude, decimalLatitude)]),
            geom = c("decimalLongitude", "decimalLatitude"), crs = "EPSG:4326")
pts$row_id <- seq_len(nrow(occ))

# Clip to the study region first - this removes most Mexican records, which
# dominate the download but sit far outside MCEPB.
tic("clip to MCEPB")
in_region <- terra::relate(pts, AOI1, "intersects")
keep_rows <- which(apply(in_region, 1, any))
toc()
say("Records inside MCEPB: %s of %s (%.1f%%)",
    format(length(keep_rows), big.mark = ","), format(nrow(occ), big.mark = ","),
    100 * length(keep_rows) / nrow(occ))

occ <- occ[keep_rows]
pts <- pts[keep_rows]
pts$row_id <- seq_len(nrow(occ))

assign_layer <- function(pv, poly, lyr) {
  hit <- terra::intersect(pv, poly)
  if (nrow(hit) == 0) return(NULL)
  d <- as.data.frame(hit)
  cols <- intersect(c("area_code","norm_name","pais"), names(d))
  if (!"area_code" %in% cols) return(NULL)
  data.table(row_id = d$row_id, layer = lyr,
             area_code = d$area_code,
             norm_name = if ("norm_name" %in% cols) d$norm_name else NA_character_,
             pais      = if ("pais" %in% cols) d$pais else NA_character_)
}

tic("point-in-polygon")
assign_all <- rbindlist(lapply(names(layers),
                               function(l) assign_layer(pts, layers[[l]], l)),
                        fill = TRUE)
toc()

say("\nRecord-to-area assignments by layer:")
print(assign_all[, .(assignments = .N,
                     areas = uniqueN(area_code)), by = layer][order(-assignments)])


# =============================================================================
# 6. GRID CELLS  (the sampling unit for thinning and rarefaction)
# =============================================================================
hr("6. GRID CELLS")

pts_ea <- terra::project(pts, CFG$equal_area_crs)
xy <- terra::crds(pts_ea)
occ[, cell_x := floor(xy[, 1] / CFG$cell_size_m)]
occ[, cell_y := floor(xy[, 2] / CFG$cell_size_m)]
occ[, cell_id := paste0(cell_x, "_", cell_y)]

say("Cell size: %d m | distinct cells occupied: %s",
    CFG$cell_size_m, format(uniqueN(occ$cell_id), big.mark = ","))
say("Records per occupied cell: median %.0f, max %s",
    median(occ[, .N, by = cell_id]$N),
    format(max(occ[, .N, by = cell_id]$N), big.mark = ","))
say("  -> that maximum is why thinning matters: one intensively sampled")
say("     locality would otherwise dominate its area's richness.")

# Thinned: one row per species x cell
occ_thin <- unique(occ[!is.na(sci_name_iucn) & is_domestic_introduced == FALSE,
                       .(sci_name_iucn, cell_id, row_id, is_recent)],
                   by = c("sci_name_iucn", "cell_id"))
say("\nAfter thinning to one record per species per cell: %s (from %s)",
    format(nrow(occ_thin), big.mark = ","), format(nrow(occ), big.mark = ","))

say("\nNOTE: domestic/introduced taxa and records with no IUCN name are")
say("excluded from the metrics but retained in the cleaned table.")

say("\n=== STAGE 1 COMPLETE — cleaned, harmonised, assigned, thinned ===")
say("Stage 2 (incidence matrix, rarefaction, validation) follows in")
say("build_master_data_mammals_occ_v2.R once these counts are verified.")
say("Finished %s", format(Sys.time(), "%Y-%m-%d %H:%M"))
