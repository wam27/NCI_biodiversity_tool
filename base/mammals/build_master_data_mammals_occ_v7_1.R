# =============================================================================
# build_master_data_mammals_occ_v7_1.R
# NCI Biodiversity Tool — MAMMAL OCCURRENCE PIPELINE (GBIF)
# =============================================================================
# INPUT   GBIF download 0009883-260806074905277
#         DOI 10.15468/dl.hp7xxg  |  1,651,098 records  |  1,225 datasets
#
# WHAT THIS IS FOR
#   v1-v6 treated occurrences as a TEST of the IUCN range maps: a species
#   predicted somewhere but never recorded there was scored as a candidate
#   "commission error". v7 abandoned that framing because the test is not valid
#   at this spatial scale.
#
#   IUCN range maps are extent-of-occurrence hulls. Hurlbert & Jetz (2007 PNAS
#   104:13384) showed they are reliable only at grains of roughly 1-2 degrees
#   (1e4-1e5 km2); Herkt et al. (2017 Global Ecol Biogeogr 26:930) reached the
#   same conclusion for bats, under the title "Macroecological conclusions based
#   on IUCN expert maps: a call for caution". IUCN's own mapping standards state
#   the maps overestimate at fine resolution, and Rondinini et al. (2006 Ecol
#   Lett 9:1136) show this is deliberate: EOO maps accept commission error in
#   order to avoid omission error.
#
#   NCI's reserves are three to five orders of magnitude smaller than the grain
#   at which those maps are valid. Overprediction inside a reserve is the
#   DESIGNED BEHAVIOUR of the data product, not a defect occurrence records can
#   discover.
#
#   This pipeline therefore asks what the records CAN answer:
#       what do the occurrences say on their own, and where are the holes?
#
#   Sections 1-8 are the validated v6 pipeline. Section 8b is a SURVEY-ADEQUACY
#   ASSESSMENT whose headline outputs use no range data at all. Ranges re-enter
#   only in 8b.9, explicitly as triage - "of the species a map says could be
#   here, which have no record, and why can we not say more" - never as a
#   verdict about the map.
#
# =============================================================================
# CHANGES IN v7.1  (folds in v7_1_adequacy_guard_patch.R)
# =============================================================================
#   A. THE SMALL-SAMPLE ADEQUACY ARTEFACT IS CLOSED.
#      v7 reported arboreal_cryptic with med_coverage 0.917 and med_completeness
#      0.909 - higher than every other guild. Arboreal nocturnal mammals cannot
#      be better inventoried than everything else. The cause: coverage is
#          C = 1 - (Q1/U) * ((T-1)Q1 / ((T-1)Q1 + 2*Q2))
#      so when Q1 = 0 - no species seen in exactly one cell - the correction
#      term is zero and C = 1 EXACTLY, whatever U is. Chao2 simultaneously
#      collapses to S_obs, so completeness = S_obs/S_Chao2 = 1 as well. Pairing
#      the two measures does not help: they agree because they are the same
#      quantity in disguise. v7 classified Mata de Palma - 21 records in total -
#      as adequately surveyed on that basis.
#      v7.1 adds a minimum number of DETECTIONS (species x cell incidences, U),
#      raises the cell minimum from 3 to 5, and adds an explicit "degenerate
#      estimate" class for Q1 = 0 on a small sample, so those areas are visible
#      rather than silently promoted. Coverage is derived under an assumption of
#      a reasonably sized reference sample (Chao & Jost 2012 Ecology 93:2533),
#      and very small numbers of sampling units are uninformative for incidence
#      estimators (Colwell & Coddington 1994 Phil Trans R Soc B 345:101; Chao et
#      al. 2014 Ecol Monogr 84:45). The thresholds are floors, not optima, and
#      are printed at run time.
#
#      EFFECT: bats fall from 1 adequately surveyed area to ZERO. Seven areas
#      are demoted; the demotion table is printed and is the best available
#      illustration of why coverage must never be quoted alone.
#
#   B. THE GUILD CATCH-ALL IS NO LONGER SILENT.
#      v7 ended its guild rules with "anything unmatched becomes
#      conspicuous_terrestrial" - the WRONG default, because that is the only
#      guild in which an absence is treated as informative. Fixed assignments:
#        Choloepodidae   two-toed sloths; IUCN split them from Megalonychidae,
#                        which v7 listed, so the current name matched nothing
#        Eschrichtiidae  gray whale -> aquatic
#        Myocastoridae   coypu, semi-aquatic -> aquatic
#        Lutreolina      nocturnal semi-aquatic opossum; reached v7's
#                        field-verification shortlist purely via this default
#      Every remaining catch-all species recorded in an NCI area is now printed
#      for audit, and detection_guild_lookup.csv carries an assigned_by_rule
#      column. Guild composition must be quoted from the by-rule counts: of
#      5,881 species in spp, roughly 1,700 reach conspicuous_terrestrial only by
#      default and are almost all Old World families irrelevant here.
#
#   C. NEW DATA-QUALITY CHECK: RECORDS PILED ON ONE POINT.
#      CERRO PLATEADO ext held 2,681 records - the largest count in the network
#      - in ONE 1 km cell, on 3 species, from 1 dataset, all in 2018. That is a
#      bulk upload sharing a coordinate, not survey effort. Section 8b.7 ranks
#      areas by records-per-cell so this cannot be mistaken for sampling.
#      Never report a per-area record count without cells and datasets beside it.
#
#   D. Observed-fauna-by-guild is computed AFTER the guild fixes, so
#      records_per_species reflects the corrected assignments.
#
# =============================================================================
# CHANGES INTRODUCED IN v7 (retained)
# =============================================================================
#   1. Section 8b rewritten as survey adequacy; "commission error" appears in no
#      output.
#   2. DETECTION GUILDS replace taxonomic groups. v4 split bats from non-volant
#      because bats need mist nets - correct but incomplete: the non-volant
#      bucket still mixed animals general collecting detects well with animals
#      it cannot detect at all. The v6/v7-patch survivor list contained
#      Sciurillus pusillus (a 40 g canopy squirrel), Bassaricyon medius
#      (nocturnal, arboreal), Dinomys branickii (nocturnal, semi-fossorial) and
#      Neogale africana (among the least-recorded carnivores in South America),
#      all filed as "large_mammal" because their families were not on a
#      small-mammal list. Body size was standing in for detectability.
#      Rationale for guilds: Voss & Emmons (1996 Bull AMNH 230), the standard
#      demonstration that no single method inventories a Neotropical mammal
#      fauna and that arboreal, nocturnal and fossorial taxa are systematically
#      missed regardless of body size.
#   3. Two completeness measures: sample coverage (Chao & Jost 2012) and
#      inventory completeness S_obs/S_Chao2 (Soberon & Llorente 1993; Yang, Ma
#      & Kreft 2013 Ecography 36:1210). Areas classified, not passed/failed.
#   4. LOCAL EXTIRPATION is no longer silently called map error. Hunted,
#      range-collapsing taxa get one honest verdict, because presence-only data
#      cannot separate the two - the empty forest of Redford (1992 BioScience
#      42:412), Peres (2000 Cons Biol 14:240), Benitez-Lopez et al. (2017
#      Science 356:180).
#   5. DATA DEFICIENT species excluded from absence reasoning: a species is DD
#      because records are lacking, so using that absence as evidence is
#      circular (Butchart & Bird 2010 Biol Cons 143:239; Roberts, Taylor &
#      Joppa 2016 Cons Biol 30:1344).
#   6. AQUATIC taxa excluded from absence reasoning.
#   7. STALE-OBJECT GUARD at the top of 8b. A v6 run against objects left from a
#      v7-patch session reported "Raw absences meeting filter 1+2: 0" - a name
#      collision, not a result. This project's expensive bugs have all been of
#      that kind: plausible numbers, never crashes.
#   8. Record-filter fix: the 0,0 test did not drop records with MISSING
#      coordinates. Elevation join de-duplicated so a repeated sci_name cannot
#      multiply occ_area rows.
#
# =============================================================================
# WHY RAW OCCURRENCE RICHNESS IS NOT REPORTED
#   Sampling effort differs by an order of magnitude between countries:
#     Colombia 662,591 records   ~1.7 sq km per record
#     Peru      62,033 records  ~20.7 sq km per record
#     Bolivia   35,091 records  ~31.3 sq km per record
#   Raw counts would rank reserves by how often people have visited them.
#   Richness is estimated by COVERAGE-BASED RAREFACTION with grid cells as
#   sampling units, at TWO grain sizes so the choice stays visible. The uneven
#   distribution is not an NCI problem; it is the normal signature of aggregated
#   occurrence data (Meyer et al. 2015 Nat Commun 6:8221; Meyer, Weigelt & Kreft
#   2016 Ecol Lett 19:992; Hortal et al. 2015 Annu Rev Ecol Evol Syst 46:523 on
#   the Wallacean shortfall).
#
# FIXES CARRIED FORWARD FROM v2-v6
#   v6  Coverage returns 1.0 whenever no species is a singleton, so it must be
#       paired with a minimum observed species count. Local congener test.
#   v5  Genus cross-reference. Saimiri cassiquiarensis (IUCN, predicted) and
#       Saimiri sciureus (GBIF, recorded) are the same monkeys.
#   v4  Bats separated from non-volant mammals. Hippopotamus amphibius is
#       introduced, not marine. Canis lupus: largest count is COLOMBIA (7,226),
#       where wolves have never occurred - domestic dogs at species level.
#   v3  Scope mismatch inflated Megaptera 40x. Marine taxa unpredicted by design.
#   v2  row_id never created; chao2() type inconsistency across data.table
#       groups; median() integer/double flipping; n_rec_only duplicated
#       n_pred_only; sprintf("%d") on fractional medians.
#
# RULE LEARNED: anywhere a value crosses into data.table's grouped j or into
# sprintf("%d", ...), cast it explicitly.
#
# EXCLUSIONS, AND WHY
#   FOSSIL_SPECIMEN   Pleistocene records are not current occurrences
#   LIVING_SPECIMEN   zoo animals carrying the zoo's coordinates
#   domestic taxa     Bos taurus, Rattus rattus, Mus musculus and relatives
#   Every excluded record is written to disk. The domestic list is hand-written
#   and could over-catch: Lama glama (domestic) sits beside Lama guanicoe
#   (wild). Matching is on EXACT binomials, never genus.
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
  max_uncertainty_m = 10000,
  drop_basis  = c("FOSSIL_SPECIMEN", "LIVING_SPECIMEN"),
  recent_year = 2000,

  # ---- rarefaction ----
  grid_km   = c(1, 5),
  min_cells = 3,
  equal_area_crs = "ESRI:54009",
  rarefy_layers = c("pa", "programs", "potenciales"),

  check_elevation  = TRUE,
  elev_tolerance_m = 500,
  drop_suspect = TRUE,

  # -------------------------------------------------------------------------
  # ADEQUACY THRESHOLDS (v7.1). All five printed at run time. They are
  # conventional floors, not optima - report them, do not defend them as ideal.
  # -------------------------------------------------------------------------
  cov_adequate            = 0.80, # sample coverage, Chao & Jost 2012
  cov_partial             = 0.50, # below this the area has barely been looked at
  comp_adequate           = 0.75, # inventory completeness S_obs / S_Chao2
  min_spp_adequate        = 5,    # coverage of 1.0 on two species means nothing
  min_cells_adequate      = 5,    # v7.1: was 3. Incidence estimators need
                                  #       replicate sampling units.
  min_detections_adequate = 20,   # v7.1: NEW. Species x cell incidences (U).
                                  #       Coverage is unstable at small U and is
                                  #       exactly 1 whenever Q1 = 0.

  # kept only so older diagnostics remain comparable
  well_sampled     = 0.8,
  min_species_well = 20
)
SUSPECT    <- c("Canis lupus")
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

hr("NCI MAMMAL OCCURRENCE PIPELINE (GBIF) - v7.1")
say("Started %s", format(Sys.time(), "%Y-%m-%d %H:%M"))
say("This pipeline reports SURVEY ADEQUACY. It does not test range-map accuracy.")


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
occ[, row_id := .I]
n0 <- nrow(occ)
say("Loaded %s records, %d columns", format(n0, big.mark = ","), ncol(occ))

cit_file <- file.path(CFG$gbif_dir, "gbif_download_citation.csv")
if (file.exists(cit_file))
  say("DOI: %s   (cite this in the report methods)",
      read.csv(cit_file, stringsAsFactors = FALSE)$doi[1])


# =============================================================================
# 2. RECORD FILTERS
# =============================================================================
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
step(function(d) d[!is.na(decimalLatitude) & !is.na(decimalLongitude)],
     "has coordinates")
step(function(d) d[!(decimalLatitude == 0 & decimalLongitude == 0)], "not at 0,0")

# --- domestic exclusion, with an audit trail ---------------------------------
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

# --- implausible taxa: reported always, dropped only on request ---------------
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
if (!is.null(rej) && nrow(rej)) {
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

pick_id <- function(x) {
  cand <- c("area_code","AREA_CODE","id","ID","OBJECTID","WDPAID","SitRecID")
  hit  <- cand[cand %in% names(x)]
  if (!length(hit)) stop("No area identifier found. Columns: ",
                         paste(names(x), collapse = ", "))
  hit[1]
}

area_km2_tbl <- list()
occ_list     <- list()
for (lyr in names(LAYERS)) {
  poly <- st_make_valid(st_transform(st_read(LAYERS[[lyr]], quiet = TRUE), 4326))
  poly$.ac <- as.character(poly[[pick_id(poly)]])
  poly$.nn <- if ("norm_name" %in% names(poly)) as.character(poly$norm_name) else poly$.ac

  if (lyr %in% CFG$rarefy_layers) {
    a <- as.numeric(st_area(st_transform(poly, CFG$equal_area_crs))) / 1e6
    area_km2_tbl[[lyr]] <- data.table(layer = lyr, area_code = poly$.ac,
                                      area_km2 = as.numeric(a))
  }

  j <- st_join(pts, poly[, c(".ac", ".nn")], join = st_within, left = FALSE)
  d <- as.data.table(st_drop_geometry(j))[, layer := lyr]
  occ_list[[lyr]] <- d
  say("  %-12s %10s records in %d areas", lyr,
      format(nrow(d), big.mark = ","), uniqueN(d$.ac))
}
occ_area <- rbindlist(occ_list, fill = TRUE)
setnames(occ_area, c(".ac",".nn"), c("area_code","norm_name"))
area_km2_tbl <- unique(rbindlist(area_km2_tbl, fill = TRUE),
                       by = c("layer","area_code"))
rm(occ_list, pts); gc()


# =============================================================================
# 6. GRID CELLS — the sampling units
# =============================================================================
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

if (CFG$check_elevation && "elevation" %in% names(occ_area)) {
  el <- as.data.table(spp)[!is.na(min_elev) | !is.na(max_elev),
                           .(iucn_name = sci_name, min_elev, max_elev)]
  el <- unique(el, by = "iucn_name")
  nb <- nrow(occ_area)
  occ_area <- merge(occ_area, el, by = "iucn_name", all.x = TRUE, sort = FALSE)
  if (nrow(occ_area) != nb)
    warning("Elevation join changed the row count: ", nb, " -> ", nrow(occ_area))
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
#   Q1 = species detected in exactly ONE cell
#   Q2 = species detected in exactly TWO cells
#   T  = cells sampled,  U = total detections (species x cell incidences)
#
#   Chao2    = S_obs + ((T-1)/T) * Q1^2 / (2*Q2)        when Q2 > 0
#              S_obs + ((T-1)/T) * Q1*(Q1-1) / 2        when Q2 = 0
#   Coverage = 1 - (Q1/U) * ((T-1)*Q1 / ((T-1)*Q1 + 2*Q2))
#
# NEVER QUOTE COVERAGE ALONE. When Q1 = 0 the correction term vanishes and
# coverage is 1 EXACTLY, while Chao2 collapses to S_obs so completeness is 1
# too. Section 8b therefore requires minimum species, cells AND detections, and
# flags the Q1 = 0 cases explicitly.
hr("7. RAREFACTION")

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
       Q1 = as.numeric(Q1), Q2 = as.numeric(Q2), U = as.numeric(U))
}

# v7.1: n_detections (U) is now returned, so adequacy can guard on sample size.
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
          n_detections  = as.integer(r$U),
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
         n_rec_only  = mapply(function(p, r) length(setdiff(r, p)),   predicted, recorded),
         pct_confirmed = round(100 * n_confirmed / pmax(n_predicted, 1), 1))

pa_cmp <- cmp |> filter(layer == "pa")
pa_ac  <- as.character(pa_cmp$area_code)

with_data <- pa_cmp |> filter(n_recorded > 0)
say("ACROSS %d NCI PROTECTED AREAS: %d have at least one record, %d have none.",
    nrow(pa_cmp), nrow(with_data), nrow(pa_cmp) - nrow(with_data))
say("\nMEDIANS OVER THE %d AREAS WITH DATA:", nrow(with_data))
say("  Predicted by range maps            : %.0f", median(with_data$n_predicted))
say("  Species recorded                   : %.0f", median(with_data$n_recorded))
say("  Confirmed (predicted AND recorded) : %.0f", median(with_data$n_confirmed))
say("  Percent of predicted confirmed     : %.1f%%", median(with_data$pct_confirmed))
say("  Recorded but NOT predicted         : %.0f", median(with_data$n_rec_only))
say("")
say("  That median confirmation figure is a statement about SAMPLING EFFORT,")
say("  not about the range maps. Section 8b quantifies the effort directly.")

all_pred <- unique(unlist(pa_cmp$predicted))
all_rec  <- unique(unlist(pa_cmp$recorded))
say("\nNETWORK TOTALS (distinct species across all %d areas):", nrow(pa_cmp))
say("  Predicted : %d", length(all_pred))
say("  Recorded  : %d", length(all_rec))
say("  Confirmed : %d (%.1f%% of predicted)", length(intersect(all_pred, all_rec)),
    100 * length(intersect(all_pred, all_rec)) / max(length(all_pred), 1))
say("  Predicted, never recorded : %d", length(setdiff(all_pred, all_rec)))
say("  Recorded, never predicted : %d", length(setdiff(all_rec, all_pred)))

ghost <- tibble(sci_name = setdiff(all_pred, all_rec)) |>
  left_join(spp |> select(sci_name, comm_name, family, category, range_area_km2),
            by = "sci_name") |> arrange(family, sci_name)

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
         reason = case_when(
           sci_name %in% INTRODUCED        ~ "introduced - no native range polygon exists",
           marine_class %in% "marine_only" ~ "marine - excluded from range predictions by design",
           TRUE                            ~ "extension, misidentification, or georeference error")) |>
  arrange(desc(n_records))

say("\nBEST-SAMPLED AREAS - the only ones where %% confirmed is interpretable:")
print(as.data.frame(with_data |> arrange(desc(n_recorded)) |>
  select(norm_name, pais, n_predicted, n_recorded, n_confirmed, pct_confirmed) |>
  head(12)), row.names = FALSE)

say("\nRECORDED BUT NOT PREDICTED: %d species. Counts are pa-layer only.",
    nrow(surprise))
print(as.data.frame(count(surprise, reason, name = "n")), row.names = FALSE)

say("\n  MARINE - absent from range predictions by design, not a discovery:")
print(as.data.frame(head(surprise |> filter(grepl("^marine", reason)) |>
  select(sci_name, comm_name, family, n_records), 8)), row.names = FALSE)

if (any(grepl("^introduced", surprise$reason))) {
  say("\n  INTRODUCED - established non-native populations. A real finding:")
  print(as.data.frame(surprise |> filter(grepl("^introduced", reason)) |>
    select(sci_name, comm_name, family, n_records)), row.names = FALSE)
}


# #############################################################################
##
##  8b. SURVEY ADEQUACY  (v7.1)
##
##  8b.0  stale-object guard and thresholds
##  8b.1  detection guilds, with the catch-all made visible
##  8b.2  sampling effort per area           <- no range data
##  8b.3  completeness and adequacy          <- no range data
##  8b.4  the survey gap                     <- no range data  ** HEADLINE **
##  8b.5  where to survey next               <- no range data
##  8b.6  what the occurrences say alone     <- no range data
##  8b.7  data quality: records piled on one point
##  8b.8  taxonomic cross-reference (from v5/v6)
##  8b.9  triage of predicted-but-unrecorded <- ranges enter here only
##
# #############################################################################

hr("8b. SURVEY ADEQUACY (occurrence-only)")

# -----------------------------------------------------------------------------
# 8b.0  STALE-OBJECT GUARD AND THRESHOLDS
# -----------------------------------------------------------------------------
.stale <- c("cov_grp","well_by_grp","well_rows","cov_cmp","bat_of","group_of",
            "is_aquatic","gen_of2","GROUPS","SMALL_FAM","SMALL_GEN","BAT_FAM",
            "AQUATIC_FAM","AQUATIC_GEN","ghost_scored","occ_pa","grp",
            "cov_guild","adeq","gap","well_by_guild","obs_guild",
            # HUNTED_SPP is deliberately NOT cleared here - if you set it by
            # hand before sourcing, that must survive. 8b.9 instead reports
            # explicitly when it finds a pre-existing one.
            "hunt_source")
.found <- .stale[vapply(.stale, exists, logical(1), where = globalenv(),
                        inherits = FALSE)]
if (length(.found)) {
  rm(list = .found, envir = globalenv())
  say("Removed %d stale object(s) from an earlier 8b: %s",
      length(.found), paste(.found, collapse = ", "))
}

CELL <- paste0("cell_", min(CFG$grid_km), "km")
say("Grain for adequacy: %s", CELL)
say("ADEQUACY THRESHOLDS (all are conventional floors, not optima):")
say("  sample coverage        >= %.2f   (partial >= %.2f)",
    CFG$cov_adequate, CFG$cov_partial)
say("  inventory completeness >= %.2f", CFG$comp_adequate)
say("  observed species       >= %d", CFG$min_spp_adequate)
say("  sampled cells          >= %d", CFG$min_cells_adequate)
say("  detections (U)         >= %d", CFG$min_detections_adequate)


# -----------------------------------------------------------------------------
# 8b.1  DETECTION GUILDS
# -----------------------------------------------------------------------------
# Five guilds plus aquatic, defined by the survey method each taxon requires.
# Only in `conspicuous_terrestrial` does a non-detection by general collecting
# carry information at all.
#
#   volant                  mist nets AND acoustic detectors. MacSwiney, Clarke
#                           & Racey (2008 J Appl Ecol 45:1364): detectors
#                           recover species nets never catch, so a net-only
#                           inventory is incomplete by construction.
#   small_terrestrial       trap grids. Umetsu, Naxara & Pardini (2006 J Mammal
#                           87:757) on method-dependent capture.
#   arboreal_cryptic        canopy or spotlight work; arboreal and/or strictly
#                           nocturnal, at ANY body size.
#   fossorial               targeted excavation or specialised trapping.
#   conspicuous_terrestrial general collecting, transects, camera traps,
#                           citizen science. Tobler et al. (2008 Anim Conserv
#                           11:169).
#   aquatic                 not detectable by terrestrial sampling at all.
#
# THIS IS EXPERT JUDGEMENT ENCODED BY HAND, deliberately explicit rather than
# derived, so every call is inspectable in detection_guild_lookup.csv. EDIT IT
# FREELY. For a data-driven version, join body mass, activity cycle and vertical
# stratum from COMBINE (Soria et al. 2021 Ecology 102:e03344) or EltonTraits
# (Wilman et al. 2014 Ecology 95:2027) on sci_name and replace the rules.

FAM_VOLANT <- c("Phyllostomidae","Vespertilionidae","Molossidae","Emballonuridae",
                "Mormoopidae","Noctilionidae","Natalidae","Thyropteridae",
                "Furipteridae","Rhinophyllidae")

FAM_SMALL_TERRESTRIAL <- c("Cricetidae","Muridae","Heteromyidae","Soricidae",
                           "Caenolestidae","Abrocomidae","Octodontidae")

FAM_FOSSORIAL <- c("Ctenomyidae","Geomyidae","Talpidae")

# v7.1: Myocastoridae (coypu, semi-aquatic) and Eschrichtiidae (gray whale)
# added - both reached v7's catch-all.
FAM_AQUATIC <- c("Trichechidae","Iniidae","Pontoporiidae","Delphinidae",
                 "Phocoenidae","Balaenopteridae","Balaenidae","Physeteridae",
                 "Kogiidae","Ziphiidae","Otariidae","Phocidae",
                 "Eschrichtiidae","Myocastoridae")

# v7.1: Choloepodidae added - IUCN separates two-toed sloths from
# Megalonychidae, so the current family name matched nothing in v7.
FAM_ARBOREAL_CRYPTIC <- c("Bradypodidae","Megalonychidae","Choloepodidae",
                          "Cyclopedidae","Aotidae","Erethizontidae",
                          "Chinchillidae","Dinomyidae")

GEN_AQUATIC <- c("Chironectes","Ichthyomys","Amphinectomys","Neusticomys",
                 "Rheomys","Anotomys","Lontra","Pteronura","Myocastor")

GEN_SMALL_TERRESTRIAL <- c(
  "Marmosa","Marmosops","Monodelphis","Gracilinanus","Hyladelphys","Thylamys",
  "Cryptonanus","Chacodelphys","Lestodelphys","Monodelphopsis",
  "Cavia","Galea","Microcavia","Kerodon",
  "Proechimys","Hoplomys","Trinomys","Euryzygomatomys","Clyomys","Carterodon",
  "Thrichomys")

# v7.1: Lutreolina added - nocturnal, semi-aquatic, marsh and grassland. In v7
# it fell through Didelphidae -> conspicuous_terrestrial and on that basis alone
# reached the field-verification shortlist.
GEN_ARBOREAL_CRYPTIC <- c(
  "Dactylomys","Echimys","Phyllomys","Makalata","Isothrix","Mesomys","Toromys",
  "Pattonomys","Santamartamys","Diplomys","Callistomys","Lonchothrix",
  "Kannabateomys","Olallamys",
  "Caluromys","Caluromysiops","Glironia","Lutreolina",
  "Potos","Bassaricyon","Bassariscus",
  "Neogale","Mustela",
  "Sciurillus","Microsciurus","Syntheosciurus",
  "Cyclopes","Tamandua",
  "Aotus")

FAM_CONSPICUOUS <- c("Atelidae","Cebidae","Callitrichidae","Pitheciidae",
                     "Tapiridae","Tayassuidae","Cervidae","Camelidae",
                     "Felidae","Canidae","Ursidae","Myrmecophagidae",
                     "Dasypodidae","Chlamyphoridae","Procyonidae",
                     "Mephitidae","Mustelidae","Leporidae","Sciuridae",
                     "Cuniculidae","Dasyproctidae","Caviidae","Didelphidae",
                     "Echimyidae")

.gen <- function(x) sub(" .*", "", x)

# v7.1: mark_unassigned exposes the catch-all instead of hiding it.
guild_of <- function(sci, mark_unassigned = FALSE) {
  fam <- spp$family[match(sci, spp$sci_name)]
  gen <- .gen(sci)
  out <- rep(NA_character_, length(sci))
  out[is.na(out) & (fam %in% FAM_AQUATIC           | gen %in% GEN_AQUATIC)]           <- "aquatic"
  out[is.na(out) &  fam %in% FAM_VOLANT]                                              <- "volant"
  out[is.na(out) &  fam %in% FAM_FOSSORIAL]                                           <- "fossorial"
  out[is.na(out) & (gen %in% GEN_ARBOREAL_CRYPTIC  | fam %in% FAM_ARBOREAL_CRYPTIC)]  <- "arboreal_cryptic"
  out[is.na(out) & (gen %in% GEN_SMALL_TERRESTRIAL | fam %in% FAM_SMALL_TERRESTRIAL)] <- "small_terrestrial"
  out[is.na(out) &  fam %in% FAM_CONSPICUOUS]                                         <- "conspicuous_terrestrial"
  out[is.na(out)] <- if (mark_unassigned) "UNASSIGNED" else "conspicuous_terrestrial"
  out
}

GUILDS <- c("volant","small_terrestrial","arboreal_cryptic","fossorial",
            "conspicuous_terrestrial","aquatic")

occ_nci <- occ_area[layer %in% CFG$rarefy_layers & !is.na(iucn_name)]
occ_nci[, guild := guild_of(iucn_name)]

# AUDIT: which species recorded in NCI areas reached the catch-all?
ua <- unique(occ_nci[, .(iucn_name)])[, guild_raw := guild_of(iucn_name, TRUE)]
ua <- ua[guild_raw == "UNASSIGNED"]
if (nrow(ua)) {
  ua[, family := spp$family[match(iucn_name, spp$sci_name)]]
  ua <- merge(ua, occ_nci[, .(n_records = .N), by = .(iucn_name)],
              by = "iucn_name", all.x = TRUE)
  say("\nSPECIES REACHING THE GUILD CATCH-ALL, recorded in NCI areas.")
  say("Each is treated as conspicuous_terrestrial by default - CHECK EVERY ROW.")
  say("A species here that is NOT a Neotropical terrestrial mammal is a data")
  say("error (captive record, misidentification, or a bad georeference):")
  print(as.data.frame(ua[order(-n_records), .(iucn_name, family, n_records)]),
        row.names = FALSE)
  fwrite(ua, file.path(CFG$out_dir, "occ_guild_unassigned_recorded.csv"))
} else {
  say("\nNo recorded species reaches the catch-all; every guild is set by rule.")
}

guild_lookup <- data.frame(
  sci_name         = spp$sci_name,
  family           = spp$family,
  guild            = guild_of(spp$sci_name),
  assigned_by_rule = guild_of(spp$sci_name, TRUE) != "UNASSIGNED",
  stringsAsFactors = FALSE)
write.csv(guild_lookup[order(guild_lookup$guild, guild_lookup$family,
                             guild_lookup$sci_name), ],
          file.path(CFG$out_dir, "detection_guild_lookup.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

say("\nDETECTION GUILDS across all %d species in spp:", nrow(guild_lookup))
say("QUOTE THE by_rule = TRUE COLUMN. The FALSE column is the catch-all and is")
say("almost entirely Old World families irrelevant to this region.")
print(as.data.frame(with(guild_lookup, table(guild = guild, by_rule = assigned_by_rule))),
      row.names = FALSE)
say("  -> detection_guild_lookup.csv. OPEN IT AND CHECK THE EDGE CASES.")


# -----------------------------------------------------------------------------
# 8b.2  SAMPLING EFFORT PER AREA   (no range data)
# -----------------------------------------------------------------------------
has_year <- "year" %in% names(occ_nci)
has_ds   <- "datasetKey" %in% names(occ_nci)

effort_all <- occ_nci[, {
  r <- list(n_records    = as.integer(.N),
            n_species    = as.integer(uniqueN(iucn_name)),
            n_cells      = as.integer(uniqueN(get(CELL))),
            n_guilds_rec = as.integer(uniqueN(guild)))
  if (has_year) {
    yy <- suppressWarnings(as.integer(year)); yy <- yy[!is.na(yy)]
    r$first_year <- if (length(yy)) as.integer(min(yy)) else NA_integer_
    r$last_year  <- if (length(yy)) as.integer(max(yy)) else NA_integer_
  }
  if (has_ds) r$n_datasets <- as.integer(uniqueN(datasetKey))
  r
}, by = .(layer, area_code, norm_name)]

# Merge on area_code ONLY, never on norm_name: pa_cmp$norm_name comes from the
# range parquet and occ_area$norm_name from the gpkg, and a trailing space would
# silently return all-NA. area_code is the contract between the two pipelines.
pa_all <- data.table(layer = "pa", area_code = pa_ac,
                     norm_name = as.character(pa_cmp$norm_name))
effort <- merge(pa_all, effort_all[layer == "pa", !"norm_name"],
                by = c("layer","area_code"), all.x = TRUE)

matched <- sum(!is.na(effort$n_records))
say("\nEffort join: %d of %d protected areas matched an occurrence record.",
    matched, nrow(effort))
if (matched == 0)
  stop("The effort join matched nothing. area_code disagrees between pa_cmp (",
       basename(CFG$range_met), ") and the pa gpkg. Compare head(pa_ac) with ",
       "head(unique(occ_area[layer=='pa']$area_code)).")

for (cc in c("n_records","n_species","n_cells","n_guilds_rec"))
  set(effort, which(is.na(effort[[cc]])), cc, 0L)
if (nrow(area_km2_tbl))
  effort <- merge(effort, area_km2_tbl, by = c("layer","area_code"), all.x = TRUE)

say("\n--- SAMPLING EFFORT ACROSS THE PROTECTED-AREA NETWORK ---")
say("Protected areas in the network              : %d", nrow(effort))
say("With zero mammal records                    : %d (%.0f%%)",
    sum(effort$n_records == 0), 100 * mean(effort$n_records == 0))
say("With fewer than 10 records                  : %d (%.0f%%)",
    sum(effort$n_records < 10), 100 * mean(effort$n_records < 10))
say("With fewer than 50 records                  : %d (%.0f%%)",
    sum(effort$n_records < 50), 100 * mean(effort$n_records < 50))
say("Median records per area (all areas)         : %.0f", median(effort$n_records))
say("Median records per area (sampled areas)     : %.0f",
    median(effort$n_records[effort$n_records > 0]))
say("Share of all regional records inside a PA   : %.2f%%",
    100 * sum(occ_area$layer == "pa") / uniqueN(occ_area$gbifID))
if (has_year)
  say("Sampled areas with no record since 2005     : %d",
      sum(effort$n_records > 0 & !is.na(effort$last_year) & effort$last_year < 2005))
say("")
say("Uneven distribution is the normal signature of aggregated occurrence data")
say("(Meyer et al. 2015 Nat Commun 6:8221; Hortal et al. 2015 AREES 46:523).")

say("\nTop 15 protected areas by record count:")
print(as.data.frame(head(effort[order(-n_records)], 15)), row.names = FALSE)


# -----------------------------------------------------------------------------
# 8b.3  COMPLETENESS AND ADEQUACY, PER AREA x GUILD   (no range data)
# -----------------------------------------------------------------------------
cov_guild <- rbindlist(lapply(GUILDS, function(gp) {
  d <- occ_nci[guild == gp]
  if (!nrow(d)) return(NULL)
  r <- rare_one(d, CELL)
  if (is.null(r)) return(NULL)
  r[, guild := gp][]
}), fill = TRUE)

cov_guild[, completeness := round(pmin(as.numeric(n_species_obs) /
                                       pmax(as.numeric(n_species_est), 1), 1), 3)]

# DEGENERATE: no singletons AND a small sample, so coverage and completeness are
# both 1 by construction rather than by evidence. Made visible, not promoted.
cov_guild[, degenerate := (Q1 == 0L) & (n_detections < CFG$min_detections_adequate)]

cov_guild[, adequacy := fifelse(
  is.na(coverage) | n_cells < CFG$min_cells_adequate |
    n_detections < CFG$min_detections_adequate,     "insufficient",
  fifelse(degenerate,                               "degenerate estimate",
  fifelse(coverage      >= CFG$cov_adequate &
          n_species_obs >= CFG$min_spp_adequate &
          completeness  >= CFG$comp_adequate,       "adequate",
  fifelse(coverage >= CFG$cov_partial,              "partial",
                                                    "insufficient"))))]

say("\n--- COMPLETENESS BY DETECTION GUILD (protected areas, %s) ---", CELL)
print(as.data.frame(cov_guild[layer == "pa", .(
    areas_with_records = as.integer(.N),
    med_species        = as.numeric(median(n_species_obs)),
    med_detections     = as.numeric(median(n_detections)),
    med_coverage       = as.numeric(round(median(coverage, na.rm = TRUE), 3)),
    med_completeness   = as.numeric(round(median(completeness, na.rm = TRUE), 3)),
    n_zero_singletons  = as.integer(sum(Q1 == 0L)),
    n_adequate         = as.integer(sum(adequacy == "adequate"))),
  by = guild][order(-n_adequate)]), row.names = FALSE)
say("  n_zero_singletons counts areas where Q1 = 0, i.e. where BOTH coverage and")
say("  completeness are 1 by construction. Compare it against areas_with_records")
say("  to see how much apparent signal is arithmetic rather than evidence.")

ADQ <- c("adequate","partial","degenerate estimate","insufficient","no_records")

adeq <- merge(CJ(area_code = pa_ac, guild = GUILDS, unique = TRUE),
              cov_guild[layer == "pa", .(area_code = as.character(area_code),
                        guild, n_species_obs, n_species_est, n_cells,
                        n_detections, Q1, Q2, coverage, completeness,
                        degenerate, adequacy)],
              by = c("area_code","guild"), all.x = TRUE)
adeq[is.na(adequacy), adequacy := "no_records"]
adeq <- merge(adeq, effort[, .(area_code, norm_name)], by = "area_code", all.x = TRUE)
setcolorder(adeq, c("area_code","norm_name","guild"))


# -----------------------------------------------------------------------------
# 8b.4  THE SURVEY GAP   ** THIS IS THE HEADLINE RESULT OF THE PIPELINE **
# -----------------------------------------------------------------------------
n_area_tot <- length(pa_ac)

gap <- dcast(adeq, guild ~ adequacy, value.var = "area_code", fun.aggregate = length)
for (cc in ADQ) if (!cc %in% names(gap)) gap[[cc]] <- 0L
gap <- gap[, c("guild", ADQ), with = FALSE]
gap[, pct_adequate := round(100 * adequate / n_area_tot, 1)]
setorder(gap, -adequate)

say("\n=============================================================")
say("THE SURVEY GAP: detection guild x all %d protected areas", n_area_tot)
say("=============================================================")
print(as.data.frame(gap), row.names = FALSE)
say("")
say("READ THIS AS THE MAIN RESULT OF THE OCCURRENCE PIPELINE.")
say("It states where NCI can currently make ANY defensible claim about which")
say("mammals are present, and for which functional groups. It uses no range")
say("data whatsoever, so it stands independently of the IUCN analysis.")
say("")
for (gp in GUILDS) {
  g <- gap[guild == gp]
  if (!nrow(g)) next
  say("  %-24s adequate in %2d / %d areas (%.1f%%)",
      gp, g$adequate, n_area_tot, g$pct_adequate)
}

well_by_guild <- split(as.character(adeq[adequacy == "adequate"]$area_code),
                       adeq[adequacy == "adequate"]$guild)

ad_any <- adeq[adequacy == "adequate",
               .(guilds_adequate = paste(sort(guild), collapse = "; "),
                 n_guilds = as.integer(.N)), by = area_code]
if (nrow(ad_any)) {
  ad_any <- merge(ad_any, effort[, .(area_code, norm_name, n_records)],
                  by = "area_code", all.x = TRUE)
  setorder(ad_any, -n_guilds, -n_records)
  say("\nAreas adequate for at least one guild: %d of %d (%.1f%%)",
      nrow(ad_any), n_area_tot, 100 * nrow(ad_any) / n_area_tot)
  print(as.data.frame(ad_any[, .(norm_name, n_records, n_guilds, guilds_adequate)]),
        row.names = FALSE)
  say("\nAreas adequate for ALL %d non-aquatic guilds: %d",
      length(setdiff(GUILDS, "aquatic")),
      sum(ad_any$n_guilds >= length(setdiff(GUILDS, "aquatic"))))
} else {
  say("\nNO protected area is adequately surveyed for any guild.")
}

# The demotion table: areas that pass coverage and species but fail the sample
# guards. This is the clearest illustration of why coverage must not be quoted
# alone, and belongs in the methods section of the report.
say("\nAREAS THAT PASS COVERAGE AND SPECIES BUT FAIL THE SAMPLE-SIZE GUARDS:")
demoted <- adeq[adequacy %in% c("insufficient","degenerate estimate") &
                !is.na(coverage) &
                n_species_obs >= CFG$min_spp_adequate &
                coverage      >= CFG$cov_adequate]
if (nrow(demoted)) {
  print(as.data.frame(demoted[order(guild, -n_detections),
    .(norm_name, guild, n_species_obs, n_cells, n_detections, Q1,
      coverage, completeness, adequacy)]), row.names = FALSE)
  say("  Every one of these would read 'adequate' on coverage alone. Where Q1 = 0,")
  say("  coverage and completeness are both exactly 1 by construction.")
  fwrite(demoted, file.path(CFG$out_dir, "occ_adequacy_demoted.csv"))
} else {
  say("  None.")
}


# -----------------------------------------------------------------------------
# 8b.5  WHERE TO SURVEY NEXT   (no range data)
# -----------------------------------------------------------------------------
# Purely occurrence-based: a reserve is a priority if it is large - so a survey
# buys a lot of habitat - and currently holds little or no evidence.
if ("area_km2" %in% names(effort) && any(!is.na(effort$area_km2))) {
  prio <- copy(effort)
  prio[, rec_per_100km2 := round(n_records / pmax(area_km2, 0.01) * 100, 2)]
  prio[, survey_priority := frank(-area_km2, ties.method = "min", na.last = "keep") +
                            frank(n_records, ties.method = "min")]
  setorder(prio, survey_priority)
  say("\n--- SURVEY PRIORITY: largest reserves with the least evidence ---")
  print(as.data.frame(head(prio[, .(norm_name, area_km2 = round(area_km2, 1),
        n_records, n_species, rec_per_100km2)], 20)), row.names = FALSE)
  fwrite(prio, file.path(CFG$out_dir, "occ_survey_priority.csv"))
} else {
  prio <- effort
  say("\n(No polygon areas available - survey-priority ranking skipped.)")
}


# -----------------------------------------------------------------------------
# 8b.6  WHAT THE OCCURRENCES SAY ON THEIR OWN   (no range data)
# -----------------------------------------------------------------------------
occ_pa_only <- occ_nci[layer == "pa"]
say("\n--- OBSERVED FAUNA, FROM RECORDS ALONE ---")
say("Species with at least one record inside a protected area : %d",
    uniqueN(occ_pa_only$iucn_name))
say("Records falling inside a protected area                  : %s",
    format(nrow(occ_pa_only), big.mark = ","))

obs_guild <- occ_pa_only[, .(n_species = as.integer(uniqueN(iucn_name)),
                             n_records = as.integer(.N),
                             n_areas   = as.integer(uniqueN(area_code))),
                         by = guild]
obs_guild[, records_per_species := round(n_records / pmax(n_species, 1), 1)]
setorder(obs_guild, -n_species)
say("\nObserved species per guild inside protected areas:")
print(as.data.frame(obs_guild[, .(guild, n_species, n_records, n_areas)]),
      row.names = FALSE)

say("\nRECORDS PER OBSERVED SPECIES - a direct measure of how readily each guild")
say("enters an aggregated occurrence database. This is the detection-bias")
say("argument measured from NCI's own data, with no estimator and no range map:")
print(as.data.frame(obs_guild[order(-records_per_species),
      .(guild, n_species, n_records, records_per_species)]), row.names = FALSE)


# -----------------------------------------------------------------------------
# 8b.7  DATA QUALITY: RECORDS PILED ONTO VERY FEW CELLS
# -----------------------------------------------------------------------------
# A high records-per-cell with few species and few datasets is one bulk upload
# sharing a coordinate, not survey effort. Report cells and datasets alongside
# record counts, never record counts alone.
say("\n--- RECORDS PILED ONTO VERY FEW CELLS (data-quality check) ---")
pile <- effort[n_records >= 100][, rec_per_cell := round(n_records / pmax(n_cells, 1), 1)]
setorder(pile, -rec_per_cell)
if (nrow(pile)) {
  print(as.data.frame(head(pile[, .(norm_name, n_records, n_cells, n_species,
        n_datasets, rec_per_cell)], 10)), row.names = FALSE)
  fwrite(pile, file.path(CFG$out_dir, "occ_record_pileup_check.csv"))
}

fwrite(effort,     file.path(CFG$out_dir, "occ_effort_by_area.csv"))
fwrite(effort_all, file.path(CFG$out_dir, "occ_effort_by_area_all_layers.csv"))
fwrite(adeq,       file.path(CFG$out_dir, "occ_adequacy_area_by_guild.csv"))
fwrite(gap,        file.path(CFG$out_dir, "occ_survey_gap_by_guild.csv"))
fwrite(obs_guild,  file.path(CFG$out_dir, "occ_observed_fauna_by_guild.csv"))
fwrite(cov_guild,  file.path(CFG$out_dir, "occ_completeness_by_guild_all_layers.csv"))


# -----------------------------------------------------------------------------
# 8b.8  TAXONOMIC CROSS-REFERENCE   (from v5 and v6, unchanged in substance)
# -----------------------------------------------------------------------------
# A genus present in BOTH discrepancy lists means the two taxonomies disagree on
# species limits within it, so neither entry is evidence about anything
# ecological. The crosswalk rejection file carries the same signal: Leopardus
# garleppi was refused there, which is why GBIF's pampas cat records never
# reached IUCN's Leopardus colocolo.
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

# LOCAL congener test: in the very areas where this species is predicted, was a
# congener actually recorded? That is the signature of a recent split (Alouatta
# juara from A. seniculus, Mazama nemorivaga from M. americana).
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


# -----------------------------------------------------------------------------
# 8b.9  TRIAGE OF PREDICTED-BUT-UNRECORDED SPECIES
#       ** ranges enter here for the first and only time **
# -----------------------------------------------------------------------------
# NOT a test of range-map accuracy. It answers: of the species a range map
# suggests could be present, which have no record, and WHY can we not say more?
# Every verdict is a statement about the EVIDENCE, never about the map.

# Hunting flag. Nothing to set by hand: four sources are tried in order and the
# one used is printed.
FAM_HUNTED <- c("Atelidae","Pitheciidae","Cebidae","Tapiridae","Tayassuidae",
                "Cervidae","Cuniculidae","Dasyproctidae","Myrmecophagidae",
                "Chlamyphoridae","Dasypodidae","Felidae","Ursidae","Caviidae")
hunt_source <- "fallback (threatened category OR bushmeat family)"

# If HUNTED_SPP already exists - because you set it, or because a previous run
# in this session created it - both discovery blocks below are skipped and
# hunt_source would otherwise keep its initialised value and REPORT THE WRONG
# SOURCE while is_hunted() quietly used the real vector. That happened on the
# 2026-08-13 23:50 run: the log said "fallback" while the species flags came
# from spp$thr_hunting. The computation was right and the log was wrong, which
# is worse than an error. Name the source before anything can skip past it.
if (exists("HUNTED_SPP") && length(HUNTED_SPP))
  hunt_source <- sprintf("pre-existing HUNTED_SPP (%d species) - set by you, or by an earlier run in this session",
                         length(HUNTED_SPP))

if (!exists("HUNTED_SPP")) {
  hcol <- grep("hunt", names(spp), ignore.case = TRUE, value = TRUE)
  if (length(hcol)) {
    v <- spp[[hcol[1]]]
    HUNTED_SPP <- spp$sci_name[if (is.logical(v)) which(v)
                               else which(!is.na(v) & v != "" & v != "0")]
    hunt_source <- sprintf("spp$%s (%d species)", hcol[1], length(HUNTED_SPP))
  }
}
if (!exists("HUNTED_SPP")) {
  cand <- list.files(dirname(CFG$range_met), pattern = "threat",
                     ignore.case = TRUE, full.names = TRUE)
  cand <- cand[grepl("\\.(csv|parquet)$", cand, ignore.case = TRUE)]
  for (f in cand) {
    th <- try(if (grepl("parquet$", f, TRUE)) as.data.frame(read_parquet(f))
              else read.csv(f, stringsAsFactors = FALSE), silent = TRUE)
    if (inherits(th, "try-error")) next
    say("  threat file %s columns: %s", basename(f), paste(names(th), collapse = ", "))
    sn <- intersect(c("sci_name","scientific_name","species"), names(th))
    if (!length(sn)) next
    hit <- rep(FALSE, nrow(th))
    for (k in grep("code", names(th), ignore.case = TRUE, value = TRUE))
      hit <- hit | grepl("^5\\.1", as.character(th[[k]]))
    for (k in grep("threat|title|descr|name", names(th), ignore.case = TRUE, value = TRUE))
      hit <- hit | grepl("hunting|trapping", as.character(th[[k]]), ignore.case = TRUE)
    if (any(hit)) {
      HUNTED_SPP  <- unique(as.character(th[[sn[1]]][hit]))
      hunt_source <- sprintf("%s, IUCN threat 5.1 (%d species)",
                             basename(f), length(HUNTED_SPP))
      break
    }
  }
}

is_hunted <- function(sci, cat) {
  if (exists("HUNTED_SPP") && length(HUNTED_SPP)) return(sci %in% HUNTED_SPP)
  fam <- spp$family[match(sci, spp$sci_name)]
  (!is.na(fam) & fam %in% FAM_HUNTED) | cat %in% c("CR","EN","VU","NT")
}
say("\nHunting flag source: %s", hunt_source)

ghost_scored <- ghost |>
  mutate(
    guild  = guild_of(sci_name),
    hunted = is_hunted(sci_name, category),
    n_areas_guild_adequate = mapply(function(sn, gp) {
      idx <- vapply(pa_cmp$predicted, function(p) sn %in% p, logical(1))
      sum(pa_ac[idx] %in% (well_by_guild[[gp]] %||% character(0)))
    }, sci_name, guild),
    genus_ambiguous  = gen_of(sci_name) %in% genera_ambiguous,
    congener_present = vapply(sci_name, has_local_congener, logical(1)),

    # ORDER MATTERS. Each test disqualifies the species from the ones below it.
    verdict = case_when(
      genus_ambiguous ~
        "taxonomic - genus limits differ between GBIF and IUCN",
      congener_present ~
        "taxonomic - a congener IS recorded where this is predicted",
      guild == "aquatic" ~
        "not sampled by this method - aquatic",
      category %in% "DD" ~
        "Data Deficient - the absence of records is the reason it is DD",
      guild != "conspicuous_terrestrial" ~
        "low-detectability guild - general collecting cannot detect it",
      n_areas_guild_adequate == 0 ~
        "no adequately surveyed area overlaps its range - untestable",
      hunted ~
        "absent from a surveyed area - local extirpation OR map error (not separable)",
      TRUE ~
        "absent from a surveyed area - unexplained, needs field verification"),

    evidence_class = case_when(
      grepl("^taxonomic", verdict)     ~ "nomenclature, not biology",
      grepl("Data Deficient", verdict) ~ "circular - no evidence either way",
      grepl("aquatic|low-detectability|untestable", verdict) ~
                                         "no evidence - method or effort gap",
      TRUE                             ~ "evidence exists - follow up in the field")) |>
  arrange(desc(n_areas_guild_adequate), family, sci_name)

write.csv(ghost_scored,
          file.path(CFG$out_dir, "occ_range_predicted_no_records.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

say("\nRANGE-PREDICTED SPECIES WITH NO OCCURRENCE RECORD: %d", nrow(ghost_scored))
say("\nWhy we have no record - by evidence class:")
print(as.data.frame(count(ghost_scored, evidence_class, name = "n") |>
      arrange(desc(n))), row.names = FALSE)

say("\nWhy we have no record - detailed verdict:")
print(as.data.frame(count(ghost_scored, verdict, name = "n") |> arrange(desc(n))),
      row.names = FALSE)

say("\nDetection guild against evidence class:")
print(as.data.frame(dcast(as.data.table(ghost_scored), guild ~ evidence_class,
      value.var = "sci_name", fun.aggregate = length)), row.names = FALSE)

say("\nBy family (top 10 of %d species):", nrow(ghost_scored))
print(as.data.frame(head(count(ghost_scored, family, sort = TRUE), 10)),
      row.names = FALSE)

fu <- ghost_scored |> filter(evidence_class == "evidence exists - follow up in the field")
if (nrow(fu)) {
  say("\nFIELD-VERIFICATION SHORTLIST (%d species), resting on %d adequately",
      nrow(fu), length(well_by_guild[["conspicuous_terrestrial"]] %||% character(0)))
  say("surveyed area(s):")
  print(as.data.frame(fu |> select(sci_name, comm_name, family, category,
        hunted, n_areas = n_areas_guild_adequate)), row.names = FALSE)
  say("  Where `hunted` is TRUE, local extirpation and map error are not")
  say("  separable with presence-only data. Treat this as a defaunation")
  say("  monitoring list, not as a list of map errors.")
} else {
  say("\nNo species reaches the field-verification shortlist.")
}

say("\n--- THE HONEST BOTTOM LINE ---")
say("Adequately surveyed protected areas, by guild:")
for (gp in GUILDS)
  say("  %-24s : %d", gp, length(well_by_guild[[gp]] %||% character(0)))
say("")
say("With this many adequately surveyed sites, these data cannot estimate a")
say("range-map error rate for the network, and this pipeline does not attempt")
say("to. What they CAN do - and what section 8b delivers - is state precisely")
say("where NCI has evidence, where it does not, and which survey method is")
say("missing in each place. That is a monitoring plan, and it stands on its own.")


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

adeq_wide <- dcast(adeq, area_code ~ guild, value.var = "adequacy")
.gcols <- setdiff(names(adeq_wide), "area_code")
setnames(adeq_wide, .gcols, paste0("adequacy_", .gcols))
.acols <- paste0("adequacy_", .gcols)
adeq_wide[, n_guilds_adequate :=
  as.integer(rowSums(as.matrix(.SD) == "adequate", na.rm = TRUE)), .SDcols = .acols]
adeq_wide[, layer := "pa"]

eff_join <- effort[, c("layer","area_code","n_records","n_species","n_guilds_rec",
                       intersect(c("first_year","last_year","n_datasets","area_km2"),
                                 names(effort))), with = FALSE]
setnames(eff_join, "n_records", "n_records_occ")
setnames(eff_join, "n_species", "n_species_occ")

occ_metrics <- cmp |>
  select(layer, area_code, norm_name, pais, n_predicted, n_recorded,
         n_confirmed, n_pred_only, n_rec_only, pct_confirmed) |>
  left_join(wide,                 by = c("layer","area_code")) |>
  left_join(as_tibble(eff_join),  by = c("layer","area_code")) |>
  left_join(as_tibble(adeq_wide), by = c("layer","area_code"))

write_parquet(occ_metrics, file.path(CFG$out_dir, "master_mammal_occurrences.parquet"))
say("master_mammal_occurrences.parquet   %d rows, %d cols",
    nrow(occ_metrics), ncol(occ_metrics))

fwrite(occ_area[, .(gbifID, iucn_name, sci_gbif, family, layer, area_code, year,
                    basisOfRecord, datasetKey, decimalLatitude, decimalLongitude)],
       file.path(CFG$out_dir, "occ_records_in_areas.csv.gz"))
say("occ_records_in_areas.csv.gz         %s records", format(nrow(occ_area), big.mark = ","))

say("\nHEADLINE OUTPUTS (no range data in any of these):")
say("  occ_survey_gap_by_guild.csv       ** the main result **")
say("  occ_adequacy_area_by_guild.csv    area x guild, coverage and completeness")
say("  occ_effort_by_area.csv            records, species, cells, years, datasets")
say("  occ_survey_priority.csv           largest reserves with least evidence")
say("  occ_observed_fauna_by_guild.csv   what the records document, by guild")
say("  occ_adequacy_demoted.csv          why coverage alone is not enough")

say("\nAUDIT FILES - read these before quoting any number:")
say("  detection_guild_lookup.csv        CHECK THE GUILD ASSIGNMENTS")
say("  occ_guild_unassigned_recorded.csv species that hit the guild catch-all")
say("  occ_record_pileup_check.csv       bulk uploads masquerading as effort")
say("  occ_excluded_domestic.csv         no WILD congener should be listed")
say("  occ_crosswalk_rejected.csv        refused name matches")
say("  occ_unmatched_taxa.csv            GBIF names with no IUCN counterpart")
say("  occ_ambiguous_genera.csv          nomenclatural, not ecological")
say("  occ_recorded_never_predicted.csv  extensions, or errors")
say("  occ_range_predicted_no_records.csv triage list - NOT a map-error list")

say("\n=== OCCURRENCE PIPELINE v7.1 COMPLETE ===")
say("Finished %s", format(Sys.time(), "%Y-%m-%d %H:%M"))
