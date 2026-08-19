# =============================================================================
# build_master_data_mammals_occ_v6.R
# NCI Biodiversity Tool — MAMMAL OCCURRENCE PIPELINE (GBIF)
# =============================================================================
# INPUT   GBIF download 0009883-260806074905277
#         DOI 10.15468/dl.hp7xxg  |  1,651,098 records  |  1,225 datasets
#
# WHAT THIS IS FOR
#   Range maps PREDICT presence; occurrences DOCUMENT it. This pipeline does
#   the two jobs the range pipeline cannot:
#     1 VALIDATION  - which of the 674 range-predicted species in NCI
#                     protected areas actually have a verified record
#     2 DISCREPANCY - species recorded where no range map predicts them
#                     (extension, misidentification, or bad georeference), and
#                     species predicted but never recorded despite good
#                     sampling (possible commission error in the range map)
#
# WHY RAW OCCURRENCE RICHNESS IS NOT REPORTED
#   Sampling effort differs by an order of magnitude between countries:
#     Colombia 662,591 records   ~1.7 sq km per record
#     Peru      62,033 records  ~20.7 sq km per record
#     Bolivia   35,091 records  ~31.3 sq km per record
#   Peru holds Tamshiyacu-Tahuayo, Alto Nanay and Maijuna Kichwa - three of the
#   richest reserves in the range analysis - on a tenth of Colombia's records.
#   Raw counts would rank reserves by how often people have visited them.
#   Richness is therefore estimated by COVERAGE-BASED RAREFACTION with grid
#   cells as sampling units, at TWO grain sizes so the choice stays visible.
#
# FIXES IN v6 (found by checking the coverage arithmetic against the species counts)
#   COVERAGE RETURNS 1.0 WHENEVER NO SPECIES IS A SINGLETON. The estimator is
#     C = 1 - (Q1/U) * ((T-1)Q1 / ((T-1)Q1 + 2*Q2))
#   so when Q1 = 0 the correction term vanishes and C = 1 regardless of how few
#   species were found. Median observed richness in a protected area is THREE.
#   An area where three opossums were each seen in four cells scores C = 1.0,
#   and every other predicted species there then counted as a commission-error
#   candidate. That is what produced 24 "well sampled" areas out of 109, and
#   115 surviving candidates.
#
#   v6 requires BOTH high coverage AND a minimum number of observed species,
#   because coverage measures detection consistency, not faunal completeness.
#   It also adds a LOCAL congener test: v5 asked whether a genus was ambiguous
#   anywhere in the dataset; v6 asks whether a congener was actually recorded
#   in the same areas where the missing species is predicted, which is what
#   recent splits like Alouatta juara and Mazama nemorivaga look like.
#
# FIXES IN v5 (found by reading the two discrepancy lists SIDE BY SIDE)
#   THE COMMISSION-ERROR COUNT WAS STILL A TAXONOMY ARTEFACT. v4 reported 175
#   of 327 species as candidate range-map errors after correcting for bat
#   detection bias. But the two lists hold the same animals under different
#   names:
#     PREDICTED, never recorded : Saimiri cassiquiarensis
#     RECORDED, never predicted : Saimiri sciureus (79 records)
#   IUCN's range maps use cassiquiarensis; GBIF's records say sciureus. Same
#   monkeys. The pattern repeats for Cebus, Alouatta, Mazama and Leopardus -
#   and Leopardus garleppi, GBIF's name for the pampas cat, sits in the
#   crosswalk REJECTION file, so those records never reached IUCN's name.
#
#   v5 adds the test that separates them: if a genus appears in BOTH lists, or
#   in the crosswalk rejections, the discrepancy is nomenclatural. Only species
#   surviving that filter are counted as commission-error candidates.
#
# FIXES IN v4 (found by reading the v3 species lists by name)
#   1. THE COMMISSION-ERROR COUNT WAS A DETECTION-BIAS ARTEFACT. v3 reported
#      216 of 327 "predicted but never recorded" species as candidate range-map
#      errors, using areas with overall coverage >= 0.8 as the test. But 14 of
#      the top 15 were BATS. Bats need mist-netting or acoustic survey and are
#      nearly invisible to the general collecting and citizen-science records
#      that dominate GBIF. An area reaches 0.8 coverage on its opossums,
#      rodents and carnivores while missing its entire bat fauna.
#      Coverage is now computed SEPARATELY for Chiroptera and non-volant
#      mammals, and a species is only a commission-error candidate when its OWN
#      group is well sampled in that area.
#   2. Hippopotamus amphibius was filed under "marine". It is neither marine
#      nor an error - it is Escobar's invasive population in the Magdalena.
#      An INTRODUCED category now separates those.
#   3. The Canis lupus note named the Mexican wolf, but the largest count is
#      COLOMBIA at 7,226, where wolves have never occurred. Mexico is 3,217.
#      Corrected, and drop_suspect now defaults to TRUE.
#
# FIXES IN v3 (found by reading the v2 output, not by a crash)
#   1. SCOPE MISMATCH. `surprise` took its species list from the pa layer but
#      its record counts from occ_area across ALL layers, so Megaptera
#      novaeangliae read 20,890 records when the pa figure is 487 - inflated
#      40x. Counts are now taken from the same layer as the list.
#   2. MARINE SPECIES CROWDED THE LIST. Five of the top fifteen "recorded but
#      not predicted" species were cetaceans. They are unpredicted BY DESIGN -
#      the range pipeline excludes marine-only taxa from spp_list - so they are
#      a known category, not a discovery. They are now separated out.
#   3. Canis lupus, 16,269 records in Mexico, where the wild population is
#      about 45 animals confined to Chihuahua and Sonora. These are domestic
#      dogs identified only to species level: GBIF maps Canis familiaris to
#      Canis lupus familiaris, but records left at Canis lupus pass a
#      subspecies-name filter untouched. Now flagged, and excludable.
#   4. The 327 "predicted but never recorded" species are now cross-referenced
#      against sample coverage, which is the only way to tell range-map
#      commission error from nobody having looked.
#
# FIXES IN v2 (all found by running v1 on the real data)
#   1. row_id was referenced but never created.
#   2. chao2() returned integer for some groups and double for others, because
#      S came from length() and the Q2 == 0 branch could evaluate to exactly 0.
#      data.table requires consistent column types across groups.
#   3. median() returns integer for odd-length vectors and double for
#      even-length ones. Two summary blocks flipped type between groups for
#      that reason alone. Every aggregate is now explicitly cast.
#   4. n_rec_only computed the same quantity as n_pred_only. The arguments AND
#      the setdiff were both swapped, which cancels out:
#        mapply(function(p, r) length(setdiff(r, p)), recorded, predicted)
#      binds p = recorded and r = predicted, so setdiff(r, p) is
#      setdiff(predicted, recorded). Both lines now pass (predicted, recorded)
#      and only the setdiff differs.
#   5. sprintf("%d", ...) on a median that lands on .5 throws "invalid format".
#      All such calls use %.0f.
#
# RULE LEARNED: anywhere a value crosses into data.table's grouped j or into
# sprintf("%d", ...), cast it explicitly. R's silent integer/double transitions
# work on the first two groups and break on the third.
#
# EXCLUSIONS, AND WHY
#   FOSSIL_SPECIMEN   Pleistocene records are not current occurrences
#   LIVING_SPECIMEN   zoo animals carrying the zoo's coordinates
#   domestic taxa     Bos taurus, Rattus rattus, Mus musculus and relatives
#   Every excluded record is written to disk. The domestic list is hand-written
#   and could over-catch: Lama glama (domestic) sits beside Lama guanicoe
#   (wild), Vicugna pacos beside Vicugna vicugna. Matching is on EXACT
#   binomials, never genus, and the audit file is how that gets checked.
# =============================================================================

setwd("Z:/NCI_2026")

suppressPackageStartupMessages({
  library(data.table); library(dplyr); library(tidyr); library(tibble)
  library(stringr);    library(stringi); library(arrow); library(sf)
})
sf_use_s2(FALSE)

source("Scripts/Git/NCI_biodiversity_tool/base/shared/crosswalk_names_v1.R")

say <- function(...) cat(sprintf(...), "\n", sep = "")
hr  <- function(t) cat("\n", strrep("=", 78), "\n ", t, "\n", strrep("=", 78), "\n", sep = "")
`%||%` <- function(a, b) if (is.null(a)) b else a


# =============================================================================
# 0. CONFIGURATION
# =============================================================================
CFG <- list(
  gbif_dir   = "Data/Occurrences/MAMMALS_GBIF",
  spp_slim   = "Data/Lists/List of Mammals/mam_spp_slim.parquet",
  range_met  = "Data/Ranges/MAMMALS_IUCN/output_ranges/master_mammal_ranges_iucn.parquet",
  out_dir    = "Data/Occurrences/MAMMALS_GBIF/output",
  syn_file   = "Data/Lists/List of Mammals/mammal_gbif_synonyms.csv",

  # ---- record quality ----
  max_uncertainty_m = 10000,      # as in the earlier project scripts
  drop_basis  = c("FOSSIL_SPECIMEN", "LIVING_SPECIMEN"),
  recent_year = 2000,

  # ---- rarefaction ----
  grid_km   = c(1, 5),
  min_cells = 3,                  # fewer sampled cells -> no estimate attempted
  equal_area_crs = "ESRI:54009",

  # Rarefying 3,767 WDPA polygons would take hours for little gain. NCI's own
  # layers are what matter; wdpa and kba still get observed richness.
  rarefy_layers = c("pa", "programs", "potenciales"),

  # Georeferencing QC. Offered earlier as a bias control; it is really a
  # record-quality check, so it only FLAGS records, never drops them.
  check_elevation  = TRUE,
  elev_tolerance_m = 500,

  # Taxa whose record counts are implausible for the wild population in this
  # region. Reported in full; set drop_suspect = TRUE to exclude them.
  #   Canis lupus  16,269 records, of which 7,226 are in COLOMBIA - where
  #                wolves have never occurred - and 3,217 in Mexico, whose wild
  #                Mexican wolf population is about 45 animals confined to
  #                Chihuahua and Sonora. These are domestic dogs identified
  #                only to species level: GBIF maps Canis familiaris to
  #                Canis lupus familiaris, but records left at Canis lupus
  #                pass a subspecies-name filter untouched.
  drop_suspect = TRUE,

  # Coverage threshold, applied WITHIN a taxonomic group (see section 8).
  well_sampled = 0.8,

  # MINIMUM OBSERVED SPECIES for an area to count as well sampled. Coverage
  # alone is not enough: it hits 1.0 whenever no species is a singleton, which
  # happens routinely in areas holding three or four species. Without this an
  # area with 3 opossums looks as informative as Pastaza with 128 species.
  # 20 leaves roughly a dozen areas - the ones where an absence means something.
  min_species_well = 20
)
SUSPECT <- c("Canis lupus")

# Established non-native populations. Recorded but never predicted, because no
# IUCN native-range polygon covers them - which is correct, and is a finding
# rather than an error.
INTRODUCED <- c("Hippopotamus amphibius")
dir.create(CFG$out_dir, recursive = TRUE, showWarnings = FALSE)

# EXACT binomials only. NEVER match on genus.
DOMESTIC <- c(
  "Bos taurus","Bos indicus","Bos primigenius","Bubalus bubalis",
  "Ovis aries","Ovis orientalis","Capra hircus","Capra aegagrus",
  "Sus scrofa","Sus domesticus","Equus caballus","Equus asinus","Equus ferus",
  "Canis familiaris","Canis lupus familiaris","Felis catus","Felis silvestris",
  "Oryctolagus cuniculus","Cavia porcellus",
  "Lama glama","Vicugna pacos",
  "Rattus rattus","Rattus norvegicus","Mus musculus",
  "Homo sapiens")

hr("NCI MAMMAL OCCURRENCE PIPELINE (GBIF)")
say("Started %s", format(Sys.time(), "%Y-%m-%d %H:%M"))


# =============================================================================
# 1. LOAD GBIF
# =============================================================================
hr("1. LOADING GBIF DOWNLOAD")

zips <- list.files(CFG$gbif_dir, pattern = "\\.zip$", full.names = TRUE)
if (!length(zips)) stop("No GBIF zip found in ", CFG$gbif_dir)
zp <- zips[which.max(file.info(zips)$mtime)]
say("Archive: %s", basename(zp))

csv_dir <- file.path(CFG$gbif_dir, "unzipped")
inner   <- unzip(zp, list = TRUE)$Name[1]
if (!file.exists(file.path(csv_dir, inner))) {
  say("Extracting (one-off, a few minutes)...")
  unzip(zp, exdir = csv_dir)
}

KEEP <- c("gbifID","datasetKey","family","genus","species","taxonRank",
          "countryCode","decimalLatitude","decimalLongitude",
          "coordinateUncertaintyInMeters","elevation","year",
          "basisOfRecord","institutionCode","issue")

occ <- fread(file.path(csv_dir, inner), select = KEEP, quote = "",
             showProgress = TRUE, encoding = "UTF-8")
occ[, row_id := .I]                      # v2: referenced downstream, never created in v1
n0 <- nrow(occ)
say("Loaded %s records, %d columns", format(n0, big.mark = ","), ncol(occ))

cit_file <- file.path(CFG$gbif_dir, "gbif_download_citation.csv")
if (file.exists(cit_file))
  say("DOI: %s   (cite this in the report methods)",
      read.csv(cit_file, stringsAsFactors = FALSE)$doi[1])


# =============================================================================
# 2. RECORD FILTERS
# =============================================================================
# Every step reports what it removed, so the funnel is auditable end to end.
hr("2. RECORD FILTERS")

funnel <- data.table(step = "loaded", n = n0, removed = 0L)
step <- function(f, label) {
  before <- nrow(occ)
  occ <<- f(occ)
  funnel <<- rbind(funnel, data.table(step = label, n = nrow(occ),
                                      removed = before - nrow(occ)))
  say("  %-36s %10s kept  (%s removed)", label,
      format(nrow(occ), big.mark = ","), format(before - nrow(occ), big.mark = ","))
}

step(function(d) d[taxonRank %in% c("SPECIES","SUBSPECIES","VARIETY","FORM")],
     "species-level identification")
step(function(d) d[!is.na(species) & species != ""], "has a binomial")
step(function(d) d[!basisOfRecord %in% CFG$drop_basis], "not fossil / living specimen")
step(function(d) d[is.na(coordinateUncertaintyInMeters) |
                     coordinateUncertaintyInMeters <= CFG$max_uncertainty_m],
     sprintf("uncertainty <= %d m or unknown", CFG$max_uncertainty_m))
step(function(d) d[!(decimalLatitude == 0 & decimalLongitude == 0)], "not at 0,0")

# --- domestic exclusion, with an audit trail ------------------------------
dom <- occ[species %in% DOMESTIC]
if (nrow(dom)) {
  fwrite(dom[, .N, by = .(species, family, countryCode)][order(-N)],
         file.path(CFG$out_dir, "occ_excluded_domestic.csv"))
  say("\n  Domestic / introduced species removed:")
  print(as.data.frame(dom[, .N, by = species][order(-N)][1:min(12, .N)]), row.names = FALSE)
  say("  >> CHECK occ_excluded_domestic.csv. No WILD congener should appear:")
  say("     Lama guanicoe and Vicugna vicugna must NOT be in that file.\n")
}
step(function(d) d[!species %in% DOMESTIC], "not domestic / introduced")

# --- implausible taxa: reported always, dropped only on request ------------
sus <- occ[species %in% SUSPECT]
if (nrow(sus)) {
  say("\n  IMPLAUSIBLE RECORD COUNTS - inspect before reporting:")
  print(as.data.frame(sus[, .N, by = .(species, countryCode)][order(-N)][1:min(8, .N)]),
        row.names = FALSE)
  say("  Canis lupus: the largest count is COLOMBIA, where wolves have never")
  say("  occurred. Mexico's wild population is about 45 animals in Chihuahua")
  say("  and Sonora. These are domestic dogs recorded at species level - GBIF")
  say("  maps Canis familiaris to Canis lupus familiaris, but records left at")
  say("  Canis lupus pass a subspecies-name filter untouched.")
  fwrite(sus[, .N, by = .(species, countryCode, basisOfRecord)][order(-N)],
         file.path(CFG$out_dir, "occ_suspect_taxa.csv"))
  if (CFG$drop_suspect) {
    step(function(d) d[!species %in% SUSPECT], "not implausible (SUSPECT list)")
  } else {
    say("  KEPT (CFG$drop_suspect = FALSE). Set TRUE to exclude them.\n")
  }
}

say("\nFunnel:")
print(as.data.frame(funnel[, pct_of_start := round(100 * n / n0, 1)]), row.names = FALSE)
fwrite(funnel, file.path(CFG$out_dir, "occ_filter_funnel.csv"))


# =============================================================================
# 3. COORDINATE CLEANING
# =============================================================================
# CoordinateCleaner flags country centroids, capitals, biodiversity
# institutions (zoo and museum coordinates are a genuine mammal problem) and
# GBIF headquarters. Optional dependency: if absent the run continues and says
# so, rather than failing.
hr("3. COORDINATE CLEANING")

if (requireNamespace("CoordinateCleaner", quietly = TRUE)) {
  before <- nrow(occ)
  keepcols <- names(occ)
  cc <- CoordinateCleaner::clean_coordinates(
    x = as.data.frame(occ), lon = "decimalLongitude", lat = "decimalLatitude",
    species = "species",
    tests = c("capitals","centroids","equal","gbif","institutions","zeros"),
    capitals_rad = 5000, centroids_rad = 1000,
    value = "spatialvalid", verbose = FALSE)

  bad <- as.data.table(cc)[cc$.summary == FALSE]
  if (nrow(bad))
    fwrite(bad[, .N, by = .(species, countryCode)][order(-N)],
           file.path(CFG$out_dir, "occ_flagged_coordinates.csv"))

  occ <- as.data.table(cc)[cc$.summary == TRUE, ..keepcols]
  say("  Removed %s records (%s kept) -> occ_flagged_coordinates.csv",
      format(before - nrow(occ), big.mark = ","), format(nrow(occ), big.mark = ","))
} else {
  say("  [SKIP] CoordinateCleaner not installed.")
  say("  install.packages('CoordinateCleaner') and rerun - without it, records")
  say("  at capitals, country centroids and museums are NOT removed.")
}


# =============================================================================
# 4. TAXONOMIC HARMONISATION TO IUCN
# =============================================================================
# GBIF's backbone diverges from IUCN in the same way MDD did - Neogale for
# Mustela, Dermanura for Artibeus - so the same five-pass crosswalk applies.
hr("4. HARMONISING GBIF NAMES TO IUCN")

spp <- read_parquet(CFG$spp_slim)
say("IUCN species table: %s species", format(nrow(spp), big.mark = ","))

gbif_taxa <- occ[, .(n_records = .N), by = .(species, family)] |> as_tibble() |>
  transmute(sci_name = stri_trans_general(trimws(species), "Latin-ASCII"),
            family   = str_to_title(trimws(family)), n_records) |>
  group_by(sci_name) |>
  summarise(family = first(family), n_records = sum(n_records), .groups = "drop")
say("Distinct GBIF species after filtering: %s", format(nrow(gbif_taxa), big.mark = ","))

manual <- if (file.exists(CFG$syn_file)) {
  read.csv(CFG$syn_file, stringsAsFactors = FALSE)
} else {
  s <- data.frame(sci_name_query = character(), sci_name_ref = character(),
                  note = character())
  write.csv(s, CFG$syn_file, row.names = FALSE, fileEncoding = "UTF-8")
  say("Seeded empty synonym file: %s", basename(CFG$syn_file)); s
}

xw <- crosswalk_names(query = gbif_taxa, ref = spp |> select(sci_name, family),
                      manual = manual, verbose = TRUE)

write.csv(xw, file.path(CFG$out_dir, "occ_taxonomy_crosswalk.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
rej <- attr(xw, "rejected")
if (nrow(rej)) {
  write.csv(rej, file.path(CFG$out_dir, "occ_crosswalk_rejected.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  say("\n   Rejected candidates -> occ_crosswalk_rejected.csv (READ THESE)")
}

name_map <- as.data.table(xw)[!is.na(matched_name), .(sci_gbif = sci_name,
                                                      iucn_name = matched_name)]
occ[, sci_gbif := stri_trans_general(trimws(species), "Latin-ASCII")]
occ <- merge(occ, name_map, by = "sci_gbif", all.x = TRUE, sort = FALSE)

n_un <- occ[is.na(iucn_name), .N]
say("\n   Records with no IUCN counterpart: %s (%.1f%%)",
    format(n_un, big.mark = ","), 100 * n_un / nrow(occ))
if (n_un) {
  fwrite(occ[is.na(iucn_name), .N, by = .(sci_gbif, family)][order(-N)],
         file.path(CFG$out_dir, "occ_unmatched_taxa.csv"))
  say("   -> occ_unmatched_taxa.csv")
}


# =============================================================================
# 5. SPATIAL ASSIGNMENT TO NCI LAYERS
# =============================================================================
hr("5. ASSIGNING RECORDS TO AREAS")

pts <- st_as_sf(occ[!is.na(iucn_name)],
                coords = c("decimalLongitude","decimalLatitude"),
                crs = 4326, remove = FALSE)
say("Name-matched, georeferenced records: %s", format(nrow(pts), big.mark = ","))

LAYERS <- list(
  country     = "Data/CountryBoundaries/MCEPB_clean.gpkg",
  pa          = "Data/Protected_Areas/NCI_CA/202510_NCI_UdC_clean.gpkg",
  programs    = "Data/Protected_Areas/Programas/Programas_clean.gpkg",
  potenciales = "Data/Protected_Areas/Potenciales/Potenciales_2026_2030_clean.gpkg",
  wdpa        = "Data/Protected_Areas/WDPA/WDPA_MCEPB_clean.gpkg",
  kba         = "Data/Protected_Areas/KBAsGlobal_2025_September_02/KBAsMCEPB_2025_clean.gpkg")

# The identifier must match whatever RANGES_MULTI used, or the two pipelines
# will not join. If this stops, print names(poly) and add the right field.
pick_id <- function(x) {
  cand <- c("area_code","AREA_CODE","id","ID","OBJECTID","WDPAID","SitRecID")
  hit  <- cand[cand %in% names(x)]
  if (!length(hit)) stop("No area identifier found. Columns: ",
                         paste(names(x), collapse = ", "))
  hit[1]
}

occ_list <- list()
for (lyr in names(LAYERS)) {
  poly <- st_make_valid(st_transform(st_read(LAYERS[[lyr]], quiet = TRUE), 4326))
  poly$.ac <- as.character(poly[[pick_id(poly)]])
  poly$.nn <- if ("norm_name" %in% names(poly)) as.character(poly$norm_name) else poly$.ac

  j <- st_join(pts, poly[, c(".ac", ".nn")], join = st_within, left = FALSE)
  d <- as.data.table(st_drop_geometry(j))[, layer := lyr]
  occ_list[[lyr]] <- d
  say("  %-12s %10s records in %d areas", lyr,
      format(nrow(d), big.mark = ","), uniqueN(d$.ac))
}
occ_area <- rbindlist(occ_list, fill = TRUE)
setnames(occ_area, c(".ac",".nn"), c("area_code","norm_name"))
rm(occ_list, pts); gc()


# =============================================================================
# 6. GRID CELLS — the sampling units
# =============================================================================
# Equal-area projection, then integer division. Using cells rather than raw
# records makes the spatial thinning implicit: 500 records from one camera-trap
# grid count as one detection in one cell.
hr("6. GRID CELLS")

xy <- st_coordinates(st_transform(
  st_as_sf(occ_area, coords = c("decimalLongitude","decimalLatitude"), crs = 4326),
  CFG$equal_area_crs))
occ_area[, `:=`(.x = xy[,1], .y = xy[,2])]
rm(xy); gc()

for (g in CFG$grid_km) {
  m <- g * 1000
  occ_area[, (paste0("cell_", g, "km")) := paste0(floor(.x / m), "_", floor(.y / m))]
  say("  %d km grid: %s cells occupied", g,
      format(uniqueN(occ_area[[paste0("cell_", g, "km")]]), big.mark = ","))
}

occ_area[, is_recent := !is.na(year) & year >= CFG$recent_year]
say("\n  Records since %d: %s of %s (%.1f%%)", CFG$recent_year,
    format(sum(occ_area$is_recent), big.mark = ","),
    format(nrow(occ_area), big.mark = ","), 100 * mean(occ_area$is_recent))

# --- elevation QC: flags only, never drops -------------------------------
if (CFG$check_elevation && "elevation" %in% names(occ_area)) {
  el <- as.data.table(spp)[!is.na(min_elev) | !is.na(max_elev),
                           .(iucn_name = sci_name, min_elev, max_elev)]
  occ_area <- merge(occ_area, el, by = "iucn_name", all.x = TRUE, sort = FALSE)
  occ_area[, elev_outlier := !is.na(elevation) &
             ((!is.na(min_elev) & elevation < min_elev - CFG$elev_tolerance_m) |
              (!is.na(max_elev) & elevation > max_elev + CFG$elev_tolerance_m))]
  n_out <- sum(occ_area$elev_outlier, na.rm = TRUE)
  say("\n  Elevation check: %s records >%d m outside the IUCN band (%.2f%%)",
      format(n_out, big.mark = ","), CFG$elev_tolerance_m,
      100 * n_out / nrow(occ_area))
  say("  Flagged, NOT removed - these are likely georeferencing errors.")
  if (n_out)
    fwrite(occ_area[elev_outlier == TRUE, .N,
                    by = .(iucn_name, min_elev, max_elev)][order(-N)],
           file.path(CFG$out_dir, "occ_elevation_outliers.csv"))
}


# =============================================================================
# 7. RAREFACTION — Chao2 and sample coverage, incidence-based
# =============================================================================
# Formulae implemented directly rather than via iNEXT: transparent, no extra
# dependency, and iNEXT across two grains and two time windows would take
# hours. Chao2 and coverage are the two quantities actually needed.
#
#   Q1 = species detected in exactly ONE cell
#   Q2 = species detected in exactly TWO cells
#   T  = cells sampled,  U = total detections
#
#   Chao2    = S_obs + ((T-1)/T) * Q1^2 / (2*Q2)        when Q2 > 0
#              S_obs + ((T-1)/T) * Q1*(Q1-1) / 2        when Q2 = 0
#   Coverage = 1 - (Q1/U) * ((T-1)*Q1 / ((T-1)*Q1 + 2*Q2))
#
# COVERAGE IS THE NUMBER THAT MATTERS. It states what fraction of the fauna
# the sampling has reached. An area at 0.95 with 40 species genuinely has
# about 40; an area at 0.40 with 40 species has barely been looked at, and its
# "richness" is a statement about effort rather than biodiversity.
hr("7. RAREFACTION")

# v2: every value cast to numeric. In v1 S came from length() (integer) and the
# Q2 == 0 branch could evaluate to exactly 0, so `est` was integer for some
# groups and double for others - which data.table rejects.
chao2 <- function(inc, Tt) {
  inc <- as.numeric(inc); Tt <- as.numeric(Tt)
  S   <- as.numeric(length(inc))
  Q1  <- as.numeric(sum(inc == 1)); Q2 <- as.numeric(sum(inc == 2))
  U   <- as.numeric(sum(inc))
  est <- if (Q2 > 0) S + ((Tt - 1)/Tt) * Q1^2 / (2*Q2)
         else        S + ((Tt - 1)/Tt) * Q1 * (Q1 - 1) / 2
  cov <- if (U > 0 && (Q1 + Q2) > 0)
           1 - (Q1/U) * (((Tt - 1)*Q1) / ((Tt - 1)*Q1 + 2*Q2))
         else if (U > 0) 1 else NA_real_
  list(S = S, est = as.numeric(est), cov = as.numeric(cov),
       Q1 = as.numeric(Q1), Q2 = as.numeric(Q2))
}

rare_one <- function(d, cell_col) {
  if (!nrow(d)) return(NULL)
  cells <- d[, .(n_cells = uniqueN(get(cell_col))), by = .(layer, area_code, norm_name)]
  inc   <- d[, .(inc = uniqueN(get(cell_col))),
             by = .(layer, area_code, norm_name, iucn_name)]
  merge(inc, cells, by = c("layer","area_code","norm_name"))[
    , { r <- chao2(inc, n_cells[1])
        .(n_species_obs = as.integer(r$S),
          n_species_est = if (n_cells[1] >= CFG$min_cells) as.numeric(round(r$est, 1)) else NA_real_,
          coverage      = if (n_cells[1] >= CFG$min_cells) as.numeric(round(r$cov, 3)) else NA_real_,
          n_cells       = as.integer(n_cells[1]),
          Q1            = as.integer(r$Q1),
          Q2            = as.integer(r$Q2)) },
    by = .(layer, area_code, norm_name)]
}

sub <- occ_area[layer %in% CFG$rarefy_layers]
rare_all <- list()
for (g in CFG$grid_km) for (rec in c(FALSE, TRUE)) {
  d <- if (rec) sub[is_recent == TRUE] else sub
  r <- rare_one(d, paste0("cell_", g, "km"))
  if (!is.null(r)) {
    r[, `:=`(grid_km = g,
             window  = if (rec) sprintf("since_%d", CFG$recent_year) else "all_years")]
    rare_all[[paste(g, rec)]] <- r
  }
  say("  %d km, %-12s -> %s areas", g, if (rec) "recent" else "all years",
      format(if (is.null(r)) 0 else nrow(r), big.mark = ","))
}
rare_all <- rbindlist(rare_all, fill = TRUE)

say("\nBy layer and grain (all years):")
# v2: median() returns integer for odd-length vectors and double for even-length
# ones, so these columns flipped type between groups. Cast everything.
print(as.data.frame(rare_all[window == "all_years",
  .(n_areas       = as.integer(.N),
    med_cells     = as.numeric(median(n_cells)),
    med_observed  = as.numeric(median(n_species_obs)),
    med_estimated = as.numeric(round(median(n_species_est, na.rm = TRUE), 1)),
    med_coverage  = as.numeric(round(median(coverage, na.rm = TRUE), 3))),
  by = .(layer, grid_km)][order(layer, grid_km)]), row.names = FALSE)

say("\nGRAIN COMPARISON - do 1 km and 5 km agree on the RANKING?")
w <- dcast(rare_all[window == "all_years" & layer == "pa"],
           area_code ~ grid_km, value.var = "n_species_est")
if (ncol(w) >= 3) {
  ok <- complete.cases(w)
  say("  Spearman rho (1 km vs 5 km estimates): %.3f over %d areas",
      suppressWarnings(cor(w[[2]][ok], w[[3]][ok], method = "spearman")), sum(ok))
  say("  High rho means the grain choice does not drive the ranking.")
}
fwrite(rare_all, file.path(CFG$out_dir, "occ_rarefaction.csv"))


# =============================================================================
# 8. RANGE PREDICTION vs OCCURRENCE RECORD
# =============================================================================
hr("8. PREDICTED vs RECORDED")

met <- read_parquet(CFG$range_met)
split_spp <- function(x) {
  s <- trimws(unlist(strsplit(paste(x, collapse = "; "), ";\\s*"))); s[nchar(s) > 0]
}

pred <- met |> select(layer, area_code, norm_name, pais, spp_list) |>
  mutate(area_code = as.character(area_code),
         predicted = lapply(spp_list, split_spp)) |> select(-spp_list)

rec <- occ_area[, .(recorded = list(unique(iucn_name))), by = .(layer, area_code)] |>
  as_tibble() |> mutate(area_code = as.character(area_code))

cmp <- pred |> left_join(rec, by = c("layer","area_code")) |>
  mutate(recorded    = lapply(recorded, function(x) if (is.null(x)) character(0) else x),
         n_predicted = lengths(predicted),
         n_recorded  = lengths(recorded),
         n_confirmed = mapply(function(p, r) length(intersect(p, r)), predicted, recorded),
         n_pred_only = mapply(function(p, r) length(setdiff(p, r)),   predicted, recorded),
         # v2: v1 passed (recorded, predicted) here AND used setdiff(r, p),
         # which cancels out to setdiff(predicted, recorded) - a duplicate of
         # n_pred_only. Both lines now pass (predicted, recorded); only the
         # setdiff differs.
         n_rec_only  = mapply(function(p, r) length(setdiff(r, p)),   predicted, recorded),
         pct_confirmed = round(100 * n_confirmed / pmax(n_predicted, 1), 1))

pa_cmp <- cmp |> filter(layer == "pa")
# v2: %.0f not %d - a median that lands on .5 makes sprintf("%d", ...) throw.
# Medians are also reported over the areas that HAVE data. Averaging over all
# 185 areas, 72 of which hold no record at all, drags the median confirmation
# to zero and says nothing about the fauna.
with_data <- pa_cmp |> filter(n_recorded > 0)
say("ACROSS %d NCI PROTECTED AREAS: %d have at least one record, %d have none.",
    nrow(pa_cmp), nrow(with_data), nrow(pa_cmp) - nrow(with_data))
say("\nMEDIANS OVER THE %d AREAS WITH DATA:", nrow(with_data))
say("  Predicted by range maps            : %.0f", median(with_data$n_predicted))
say("  Species recorded                   : %.0f", median(with_data$n_recorded))
say("  Confirmed (predicted AND recorded) : %.0f", median(with_data$n_confirmed))
say("  Percent of predicted confirmed     : %.1f%%", median(with_data$pct_confirmed))
say("  Recorded but NOT predicted         : %.0f", median(with_data$n_rec_only))

all_pred <- unique(unlist(pa_cmp$predicted))
all_rec  <- unique(unlist(pa_cmp$recorded))
say("\nNETWORK TOTALS (distinct species across all 185 areas):")
say("  Predicted : %d", length(all_pred))
say("  Recorded  : %d", length(all_rec))
say("  Confirmed : %d (%.1f%% of predicted)", length(intersect(all_pred, all_rec)),
    100 * length(intersect(all_pred, all_rec)) / max(length(all_pred), 1))
say("  Predicted, never recorded : %d", length(setdiff(all_pred, all_rec)))
say("  Recorded, never predicted : %d", length(setdiff(all_rec, all_pred)))

ghost <- tibble(sci_name = setdiff(all_pred, all_rec)) |>
  left_join(spp |> select(sci_name, comm_name, family, category, range_area_km2),
            by = "sci_name") |> arrange(family, sci_name)
write.csv(ghost, file.path(CFG$out_dir, "occ_predicted_never_recorded.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

# v3: counts come from the SAME layer as the species list. v2 took the list
# from pa and the counts from every layer, inflating Megaptera from 487 to
# 20,890. `marine_class` also splits the list, because marine-only taxa are
# absent from spp_list by design and are a known category, not a discovery.
# NOTE the braces. At top level R terminates the statement at the newline, so
# a bare `else` on the next line is a syntax error - it parses fine only inside
# {} or a function body. This is the second time it has bitten this project.
mc <- if ("marine_class" %in% names(spp)) {
  spp |> select(sci_name, marine_class)
} else {
  tibble(sci_name = spp$sci_name, marine_class = NA_character_)
}

surprise <- tibble(sci_name = setdiff(all_rec, all_pred)) |>
  left_join(spp |> select(sci_name, comm_name, family, category), by = "sci_name") |>
  left_join(mc, by = "sci_name") |>
  left_join(occ_area[layer == "pa", .(n_records = .N), by = .(sci_name = iucn_name)] |>
              as_tibble(), by = "sci_name") |>
  mutate(n_records = tidyr::replace_na(n_records, 0L),
         # v4: THREE categories. v3 filed Hippopotamus amphibius under "marine"
         # because marine_class fell through to the shapefile flag. It is
         # neither marine nor an error - it is an established invasive
         # population with no native-range polygon anywhere in the Americas.
         reason = case_when(
           sci_name %in% INTRODUCED        ~ "introduced - no native range polygon exists",
           marine_class %in% "marine_only" ~ "marine - excluded from range predictions by design",
           TRUE                            ~ "extension, misidentification, or georeference error")) |>
  arrange(desc(n_records))
write.csv(surprise, file.path(CFG$out_dir, "occ_recorded_never_predicted.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

say("\nBEST-SAMPLED AREAS - the only ones where %% confirmed is interpretable:")
print(as.data.frame(with_data |> arrange(desc(n_recorded)) |>
  select(norm_name, pais, n_predicted, n_recorded, n_confirmed, pct_confirmed) |>
  head(12)), row.names = FALSE)

say("\nRECORDED BUT NOT PREDICTED: %d species. Counts are pa-layer only,",
    nrow(surprise))
say("matching the species list.")
print(as.data.frame(count(surprise, reason, name = "n")), row.names = FALSE)

say("\n  MARINE - absent from range predictions by design, not a discovery:")
print(as.data.frame(head(surprise |> filter(grepl("^marine", reason)) |>
  select(sci_name, comm_name, family, n_records), 8)), row.names = FALSE)

if (any(grepl("^introduced", surprise$reason))) {
  say("\n  INTRODUCED - established non-native populations. A real finding:")
  print(as.data.frame(surprise |> filter(grepl("^introduced", reason)) |>
    select(sci_name, comm_name, family, n_records)), row.names = FALSE)
}

say("\n  NON-MARINE - each is an extension, a misidentification, or a bad")
say("  georeference. These are the ones worth checking:")
print(as.data.frame(head(surprise |> filter(!grepl("^marine", reason)) |>
  select(sci_name, comm_name, family, category, n_records), 15)), row.names = FALSE)

# =============================================================================
# 8b. COMMISSION ERROR vs DETECTION BIAS  (rewritten in v4)
# =============================================================================
# v3 asked "is this area well sampled?" using coverage across ALL mammals, and
# reported 216 of 327 species as candidate range-map errors. But 14 of the top
# 15 were BATS. Bats need mist-netting or acoustic survey; they are nearly
# invisible to the general collecting and citizen-science records that dominate
# GBIF. An area reaches 0.8 coverage on its opossums, rodents and carnivores
# while missing its entire bat fauna, so the test was answering the wrong
# question.
#
# v4 computes coverage SEPARATELY for Chiroptera and non-volant mammals, and
# asks whether the species' OWN group is well sampled in that area. A bat
# unrecorded where bats are barely surveyed says nothing; a bat unrecorded
# where 40 other bats were caught is real evidence.
# -----------------------------------------------------------------------------
# bat_of <- function(sci) {
#   fam <- spp$family[match(sci, spp$sci_name)]
#   !is.na(fam) & fam %in% c("Phyllostomidae","Vespertilionidae","Molossidae",
#                            "Emballonuridae","Mormoopidae","Noctilionidae",
#                            "Natalidae","Thyropteridae","Furipteridae")
# }
# 
# occ_pa <- occ_area[layer == "pa" & !is.na(iucn_name)]
# occ_pa[, grp := ifelse(bat_of(iucn_name), "bats", "non_volant")]
# 
# cov_grp <- rbindlist(lapply(c("bats","non_volant"), function(gp) {
#   d <- occ_pa[grp == gp]
#   if (!nrow(d)) return(NULL)
#   r <- rare_one(d, paste0("cell_", min(CFG$grid_km), "km"))
#   if (is.null(r)) return(NULL)
#   r[, grp := gp][]
# }), fill = TRUE)
# 
# say("\nCOVERAGE BY TAXONOMIC GROUP (protected areas, %d km grid):",
#     min(CFG$grid_km))
# print(as.data.frame(cov_grp[, .(n_areas = as.integer(.N),
#     med_species  = as.numeric(median(n_species_obs)),
#     med_coverage = as.numeric(round(median(coverage, na.rm = TRUE), 3)),
#     n_well       = as.integer(sum(coverage >= CFG$well_sampled, na.rm = TRUE))),
#   by = grp]), row.names = FALSE)
# say("  If bat coverage is far below non-volant coverage, that gap IS the")
# say("  detection bias, and it is why v3's commission-error count was wrong.")

# v6: BOTH criteria. See the header - coverage alone is satisfied by any area
# where every species happened to be seen more than once.
well_rows <- cov_grp[!is.na(coverage) &
                     coverage      >= CFG$well_sampled &
                     n_species_obs >= CFG$min_species_well]
well_by_grp <- split(as.character(well_rows$area_code), well_rows$grp)

say("\n  Areas passing BOTH tests (coverage >= %.2f AND >= %d species observed):",
    CFG$well_sampled, CFG$min_species_well)
cov_cmp <- cov_grp[!is.na(coverage), .(
    n_areas          = as.integer(.N),
    pass_coverage    = as.integer(sum(coverage >= CFG$well_sampled)),
    pass_both        = as.integer(sum(coverage >= CFG$well_sampled &
                                      n_species_obs >= CFG$min_species_well))),
  by = grp]
print(as.data.frame(cov_cmp), row.names = FALSE)
say("  The gap between those two columns is the artefact v6 removes.")
if (nrow(well_rows))
  print(as.data.frame(well_rows[order(-n_species_obs),
    .(grp, norm_name, n_species_obs, coverage, n_cells)][1:min(15, .N)]),
    row.names = FALSE)

# ---------------------------------------------------------------------------
# v5: GENUS CROSS-REFERENCE. A genus present in BOTH discrepancy lists means
# the two taxonomies disagree on species limits within it, so neither entry is
# evidence about the range map. The crosswalk rejection file carries the same
# signal: Leopardus garleppi was refused there, which is why GBIF's pampas cat
# records never reached IUCN's Leopardus colocolo.
# ---------------------------------------------------------------------------
gen_of <- function(x) sub(" .*", "", x)

genera_ghost    <- unique(gen_of(ghost$sci_name))
genera_surprise <- unique(gen_of(surprise$sci_name))
genera_rejected <- if (!is.null(rej) && nrow(rej)) unique(gen_of(rej$sci_name)) else character(0)

genera_ambiguous <- union(intersect(genera_ghost, genera_surprise),
                          intersect(genera_ghost, genera_rejected))

say("\nGENERA WHERE THE TWO TAXONOMIES DISAGREE: %d", length(genera_ambiguous))
if (length(genera_ambiguous)) {
  amb_tbl <- tibble(genus = sort(genera_ambiguous)) |>
    mutate(predicted_not_recorded = vapply(genus, function(g)
             paste(ghost$sci_name[gen_of(ghost$sci_name) == g], collapse = "; "), character(1)),
           recorded_not_predicted = vapply(genus, function(g)
             paste(surprise$sci_name[gen_of(surprise$sci_name) == g], collapse = "; "), character(1)))
  print(as.data.frame(head(amb_tbl, 12)), row.names = FALSE)
  write.csv(amb_tbl, file.path(CFG$out_dir, "occ_ambiguous_genera.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  say("  -> occ_ambiguous_genera.csv. NOMENCLATURAL, not ecological.")
}

# The same test applies to the other list: Saimiri sciureus sits here while
# Saimiri cassiquiarensis sits in `ghost`.
surprise <- surprise |>
  mutate(reason = if_else(
    gen_of(sci_name) %in% genera_ambiguous &
      reason == "extension, misidentification, or georeference error",
    "taxonomic - a congener is predicted here under a different name", reason))
write.csv(surprise, file.path(CFG$out_dir, "occ_recorded_never_predicted.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
say("\nRecorded-but-not-predicted, reclassified:")
print(as.data.frame(count(surprise, reason, name = "n") |> arrange(desc(n))),
      row.names = FALSE)

pa_ac <- as.character(pa_cmp$area_code)

# v6 LOCAL CONGENER TEST. v5's genus test was global: a genus counted as
# ambiguous if it appeared in both lists ANYWHERE. This asks the sharper
# question - in the very areas where this species is predicted, was a congener
# actually recorded? That is the signature of a recent split (Alouatta juara
# from A. seniculus, Mazama nemorivaga from M. americana): the animal is there,
# under its old name.
rec_by_area <- setNames(pa_cmp$recorded, pa_ac)

has_local_congener <- function(sn) {
  g   <- gen_of(sn)
  idx <- vapply(pa_cmp$predicted, function(p) sn %in% p, logical(1))
  if (!any(idx)) return(FALSE)
  any(vapply(pa_ac[idx], function(ac) {
    r <- rec_by_area[[ac]]
    !is.null(r) && any(gen_of(r) == g & r != sn)
  }, logical(1)))
}

ghost_scored <- ghost |>
  mutate(
    group = ifelse(bat_of(sci_name), "bats", "non_volant"),
    n_areas_own_group_well_sampled = mapply(function(sn, gp) {
      idx <- vapply(pa_cmp$predicted, function(p) sn %in% p, logical(1))
      sum(pa_ac[idx] %in% (well_by_grp[[gp]] %||% character(0)))
    }, sci_name, group),
    genus_ambiguous  = gen_of(sci_name) %in% genera_ambiguous,
    congener_present = vapply(sci_name, has_local_congener, logical(1)),
    verdict = case_when(
      genus_ambiguous                    ~ "taxonomic - genus limits differ between GBIF and IUCN",
      congener_present                   ~ "taxonomic - a congener IS recorded where this is predicted",
      n_areas_own_group_well_sampled > 0 ~ "CANDIDATE range-map commission error",
      TRUE                               ~ "under-sampled - its group has not been surveyed there")) |>
  arrange(desc(n_areas_own_group_well_sampled), family, sci_name)

write.csv(ghost_scored, file.path(CFG$out_dir, "occ_predicted_never_recorded.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

say("\nPREDICTED BUT NEVER RECORDED: %d species, by verdict:", nrow(ghost))
print(as.data.frame(count(ghost_scored, verdict, name = "n") |> arrange(desc(n))),
      row.names = FALSE)

n_raw  <- sum(ghost_scored$n_areas_own_group_well_sampled > 0)
n_susp <- sum(ghost_scored$verdict == "CANDIDATE range-map commission error")
say("\n  FOUR filters now stand between a raw absence and a claimed map error:")
say("    1 the species' OWN group (bats vs non-volant) must be well sampled")
say("    2 that area must have >= %d species observed, not just high coverage",
    CFG$min_species_well)
say("    3 its genus must not be one where GBIF and IUCN disagree globally")
say("    4 no congener may be recorded in the areas where it is predicted")
say("  Raw absences meeting filter 1+2: %d  ->  surviving all four: %d",
    n_raw, n_susp)

if (n_susp) {
  say("\n  Surviving candidates - worth checking against the Red List account:")
  print(as.data.frame(head(ghost_scored |>
    filter(verdict == "CANDIDATE range-map commission error") |>
    select(sci_name, comm_name, family, category, group,
           n_areas = n_areas_own_group_well_sampled), 20)), row.names = FALSE)
  say("\n  Each still needs checking against its Red List account. Rarity is")
  say("  not commission error: Dinomys branickii and Lagothrix flavicauda are")
  say("  genuinely scarce and nocturnal, and Trichechus inunguis is aquatic.")
}

say("\n  Split by group - this is the detection-bias signature:")
print(as.data.frame(ghost_scored |> count(group, name = "n_predicted_never_recorded")),
      row.names = FALSE)
say("\n  By family (all %d):", nrow(ghost))
print(as.data.frame(head(count(ghost, family, sort = TRUE), 10)), row.names = FALSE)


# =============================================================================
# 9. SAVE
# =============================================================================
hr("9. OUTPUTS")

wide <- rare_all[window == "all_years"] |> as_tibble() |>
  select(layer, area_code, grid_km, n_species_obs, n_species_est, coverage, n_cells) |>
  mutate(area_code = as.character(area_code)) |>
  pivot_wider(names_from = grid_km,
              values_from = c(n_species_obs, n_species_est, coverage, n_cells),
              names_glue = "{.value}_{grid_km}km")

occ_metrics <- cmp |>
  select(layer, area_code, norm_name, pais, n_predicted, n_recorded,
         n_confirmed, n_pred_only, n_rec_only, pct_confirmed) |>
  left_join(wide, by = c("layer","area_code"))

write_parquet(occ_metrics, file.path(CFG$out_dir, "master_mammal_occurrences.parquet"))
say("master_mammal_occurrences.parquet   %d rows, %d cols",
    nrow(occ_metrics), ncol(occ_metrics))

fwrite(occ_area[, .(gbifID, iucn_name, sci_gbif, family, layer, area_code, year,
                    basisOfRecord, datasetKey, decimalLatitude, decimalLongitude)],
       file.path(CFG$out_dir, "occ_records_in_areas.csv.gz"))
say("occ_records_in_areas.csv.gz         %s records", format(nrow(occ_area), big.mark = ","))

say("\nRead these before quoting any number:")
say("  occ_excluded_domestic.csv         no WILD congener should be listed")
say("  occ_crosswalk_rejected.csv        refused name matches")
say("  occ_unmatched_taxa.csv            GBIF names with no IUCN counterpart")
say("  occ_recorded_never_predicted.csv  extensions, or errors")
say("  occ_predicted_never_recorded.csv  commission error, or under-sampling")

say("\n=== OCCURRENCE PIPELINE COMPLETE ===")
say("Finished %s", format(Sys.time(), "%Y-%m-%d %H:%M"))
