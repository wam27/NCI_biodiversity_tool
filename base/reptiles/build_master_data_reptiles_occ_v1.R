#..............................................................................
#            NCI BIODIVERSITY DASHBOARD — REPTILE OCCURRENCES (GBIF)
#                 build_master_data_reptiles_occ_v1.R   (v1.6)
#..............................................................................
#
# WHAT THIS DOES (plain language)
#   Takes the GBIF download (reptile_gbif_download_v1.R) and answers:
#   "which reptile species have actually been RECORDED in each NCI area, how
#   well-surveyed is each area, and how does that compare with what the GARD
#   range maps PREDICT?"  Same logic as the mammal occurrence pipeline
#   (build_master_data_mammals_occ_v6.R + patch v7), with reptile changes.
#
#   1  read the GBIF file                    6  join records to the 6 NCI layers
#   2  filter (fossils, captives, absences)  7  effort per area (records, cells,
#   3  coordinate-uncertainty AUDIT, then       datasets, years)
#      filter (<= 10 km)                     8  survey completeness by detection
#   4  CoordinateCleaner (capitals,             group (sample coverage, Chao &
#      centroids, institutions, zeros)          Jost 2012) — "documentation status"
#   5  names -> Reptile Database 2026        9  predicted (GARD) vs recorded:
#      (IDENTICAL rules as the master),         precision and recovery
#      introduced species removed           10  outputs for the dashboard & figures
#
# VERSION 1.1 (8 Oct 2026) — after the first real run:
#   5a  only names VALID in RDB 2026 are counted (fossil species and
#       unresolved names had slipped in: 41 names);
#   5b  4 more introduced species (Hemidactylus angulatus, H. parvimaculatus,
#       Anolis cristatellus, Anolis sagrei outside Mexico);
#   5c  NEW country-plausibility check (pets entered as wild, old broad names,
#       mislabelled countries -> occ_out_of_country_review.csv);
#   one spelling fix (Erythrolamprus epinephalus -> epinephelus);
#   year columns can no longer crash the effort table.
# VERSION 1.2 (8 Oct 2026): museum specimens classed trusted / untrusted
#   (section 0 + 5d); SPECIMEN_MODE chooses which count; 6b prints the cost
#   of each mode. Phrynonax polylepis -> P. sexcarinatus. No new download needed.
# VERSION 1.3 (8 Oct 2026): SPECIMEN_MODE option 'observations'; institution
#   list matched to the real file.
# VERSION 1.4 (8 Oct 2026): out-of-country records: specimens never counted,
#   human observations counted unless rejected in the decisions file (5c).
#   SPECIMEN_MODE back to 'all'.
# VERSION 1.5 (8 Oct 2026): cache rebuilds itself when the range master is
#   re-run (new taxonomy backbone).
# VERSION 1.6 (27 Oct 2026) — SURVEY COVERAGE WITH iNEXT (same fix as the
#   mammal and amphibian reports). The hand-made coverage formula in section 8
#   used a "+ 1e-12" shortcut, so when a group had species seen in only one
#   cell (Q1 > 0) but none in exactly two (Q2 = 0) coverage came out too LOW.
#   Coverage and the Chao2 estimate now come from the published iNEXT package
#   (DataInfo + ChaoRichness, incidence_freq), so Methods can cite it.
#   Checked on the 24 Oct outputs: identical T, U, S, Q1, Q2 in all 241
#   reserve x group combinations; the same 22 adequate inventories; only
#   visible change ACMUS Pinas lizards 0.87 -> 0.88. New outputs: chao2 and
#   completeness columns in occ_adequacy_area_by_group, the records' stated
#   coordinate uncertainty (coord_unc_m) in occ_records_in_areas,
#   occ_adequacy_sensitivity.csv (8b) and n_records_since_2000 in
#   occ_species_by_layer. NEEDS install.packages("iNEXT") once.
#   No cache rebuild: sections 1-5 are untouched.
#   The previous file is kept as build_master_data_reptiles_occ_v1_before_inext.R
# VERSION 1.7 (27 Oct 2026) — same Phrynonax rule as the range master v3.4:
#   GBIF records of "Phrynonax poecilonotus" from Colombia, Ecuador, Peru and
#   Bolivia are P. sexcarinatus in the Reptile Database 2026 (181 records).
#   Applied in section 5 before the country check, and again after the cache
#   (5e) so an older cache gets the same names.
#
# RUN: after build_master_data_reptiles_v3.R (needs its output_v3 files).
# Edit only SECTION 0. Slow steps are cached like in the master.
#
# PACKAGES: sf, dplyr, data.table, stringr, stringi, stringdist, arrow (opt.),
#           CoordinateCleaner (optional but recommended)
#..............................................................................

library(sf)
library(dplyr)
library(data.table)
if (!requireNamespace("iNEXT", quietly = TRUE))
  stop("v1.6 needs the iNEXT package: run  install.packages(\"iNEXT\")  once, then Source again.")

t_start <- proc.time()
tmsg <- function(...) message(sprintf("[%6.1fs] ", (proc.time() - t_start)[["elapsed"]]), sprintf(...))

#### 0. SETTINGS ####
# use Z:/NCI_2026 unless PROJECT_DIR already points to a project folder (only my test copies do that);
# a PROJECT_DIR left over from another script can no longer send the run to the wrong folder
if (!exists("PROJECT_DIR") || !file.exists(file.path(PROJECT_DIR, "Data/RDS/pa_sf.rds"))) PROJECT_DIR <- "Z:/NCI_2026/"
setwd(PROJECT_DIR)

GBIF_DIR    <- "Data/Occurrences/REPTILES_GBIF/raw/"         # where the download .zip is
MASTER_OUT  <- "Data/Lists/List of Reptiles/output_v3/"      # outputs of the range master
RDS_DIR     <- "Data/RDS/"
HELPERS     <- "Scripts/Git/NCI_biodiversity_tool/base/reptiles/reptile_taxonomy_helpers.R"  # shared name-matching rules
OUT_DIR     <- "Data/Occurrences/REPTILES_GBIF/output/"

MAX_UNCERTAINTY_M <- 10000     # same as mammals; audited first (section 3)
YEAR_MIN          <- NA        # e.g. 1970 to drop old records; NA = keep all years
GRID_KM           <- 1         # cell size for survey-completeness (mammals: 1 km)
PREDICTED_BASIS   <- "gard"    # predicted list = GARD ranges (as the infographic)

# Adequate survey for a detection group in an area (mammal rule, handoff §7)
ADEQ_COVERAGE   <- 0.80
ADEQ_MIN_DETECT <- 20
ADEQ_MIN_CELLS  <- 5
# v1.6 sensitivity tests of the adequacy rule (reported in 8b, NEVER applied):
ADEQ_SENS_MAX_UNC_M        <- 1000   # (a) use only records located to <= 1 km (records with no value are left out)
ADEQ_SENS_MIN_COMPLETENESS <- 0.70   # (b) also require observed species >= 70% of the Chao2 estimate

# iNaturalist research-grade dataset (blurs threatened species ~20 km)
INAT_KEY <- "50c9509d-22c7-4a22-a47d-8c48425ef4a7"

# Introduced reptiles of the region. Removed from all counts (the mammal
# pipeline's "hippo" case). GBIF's establishmentMeans is also used.
INTRODUCED <- c("Hemidactylus frenatus", "Hemidactylus mabouia", "Hemidactylus brookii",
                "Hemidactylus turcicus", "Hemidactylus garnotii", "Lepidodactylus lugubris",
                "Gehyra mutilata", "Indotyphlops braminus", "Trachemys scripta",
                # v1.1: found in the first real run (Old-World / Caribbean species)
                "Hemidactylus angulatus", "Hemidactylus parvimaculatus",
                "Anolis cristatellus", "Anolis sagrei")
# Native exceptions: Trachemys scripta is native in NE Mexico; Anolis sagrei
# is treated as native on Mexico's Caribbean coast (GARD maps it there) but
# introduced in Ecuador (Guayaquil).
NATIVE_EXCEPTIONS <- data.frame(sci_name    = c("Trachemys scripta", "Anolis sagrei"),
                                countryCode = c("MX", "MX"))

# v1.1 — GBIF spellings the name-matcher cannot resolve on its own.
# (RDB 2026 corrected the spelling of this species' name.)
OCC_NAME_FIXES <- c("Erythrolamprus epinephalus" = "Erythrolamprus epinephelus",
                    # v1.2: P. polylepis is a junior synonym of P. sexcarinatus
                    # (Lopes & Passos 2023, Zootaxa 5244: Natrix sexcarinata
                    # Wagler 1824 has priority). RDB 2026 and the RD country
                    # lists use P. sexcarinatus; bioweb still uses polylepis.
                    "Phrynonax polylepis"        = "Phrynonax sexcarinatus")

# v1.3 — WHICH KINDS OF RECORD COUNT (SPECIMEN_MODE)
#   "observations" = ONLY the record types in OBS_BASIS (human observations:
#                    iNaturalist, field surveys, etc.)
#   "trusted"      = observations + trusted museum specimens (see below)
#   "all"          = every record that passed sections 2-5 (DEFAULT)
# Whatever you choose, section 6b prints and saves what ALL THREE modes give,
# so the cost of the choice is always on record (occ_specimen_sensitivity.csv).
#
# MEASURED COST of "observations" (v1.1 run, NCI areas): species recorded
# 449 -> 316, THREATENED species recorded 38 -> 3, endemic 108 -> 59, areas
# with any record 116 -> 93. Threatened species collapse because iNaturalist
# blurs their locations ~20 km, so their observations are already removed by
# the 10-km filter (section 3); specimens are almost their only evidence.
# 75 of the 133 species lost are documented by QCAZ (PUCE, Ecuador).
SPECIMEN_MODE <- "all"         # v1.4: specimens are only excluded in the
#                                 out-of-country check (section 5c)
OBS_BASIS     <- c("HUMAN_OBSERVATION")   # add "MACHINE_OBSERVATION" to keep camera traps
#                                             (+4 species in NCI areas)
# A specimen is TRUSTED if it is held by a national reference collection
# below, OR it passes all three checks: (1) collected in or after
# SPECIMEN_YEAR_MIN, (2) its georeference states its precision, (3) GBIF flags
# no coordinate problem. (Latin American collections rarely publish the
# precision, which is why they need the list.)
SPECIMEN_BASIS       <- c("PRESERVED_SPECIMEN", "MATERIAL_CITATION", "MATERIAL_SAMPLE")
SPECIMEN_YEAR_MIN    <- 1950
SPECIMEN_BAD_ISSUES  <- c("COUNTRY_COORDINATE_MISMATCH", "PRESUMED_SWAPPED_COORDINATE",
                          "PRESUMED_NEGATED_LATITUDE", "PRESUMED_NEGATED_LONGITUDE",
                          "COORDINATE_REPROJECTION_SUSPICIOUS", "COORDINATE_INVALID",
                          "COORDINATE_OUT_OF_RANGE")
# Codes as they appear in YOUR GBIF file (checked 8 Oct 2026). For long names
# like "Universidad de Antioquia (UdeA)" the acronym in brackets is used.
# Upper/lower case is ignored.
TRUSTED_INSTITUTIONS <- c(
  "UNAL", "UdeA", "IAvH", "La Salle", "UIS", "SINCHI", "UTCH", "PUJ",
  "UCaldas", "UniQuindio", "Universidad del Valle", "ICN", "MHUA",        # Colombia
  "QCAZ", "MHNGOV", "MUTPL", "Museo MZUTI", "MZUTI", "ZSFQ", "MZUA",
  "FHGO", "INABIO", "DHMECN", "CDF",                                    # Ecuador
  "MUSM", "CORBIDI", "MUBI",                                            # Peru
  "CBF", "MNK", "MNKM",                                                 # Bolivia
  "IBUNAM", "FESI-UNAM", "MZFC-FC-UNAM", "ENCB-IPN", "FC-UNAM",
  "FCB-UANL", "FC-UABC", "ECOSUR", "SEMAHN")                            # Mexico

# v1.1 — COUNTRY PLAUSIBILITY CHECK.
# A record only counts if the species is EXPECTED in the record's country:
# listed for that country by the Reptile Database (RD_<Country>.csv files)
# OR predicted there by a GARD/IUCN range map. Everything else (pets and zoo
# animals entered as wild, old names used in their old broad sense such as
# "Mabuya mabouya" for any mainland skink, mislabelled countries) goes to
# occ_out_of_country_review.csv instead of the counts.
#
# v1.4 — WHAT HAPPENS TO THOSE RECORDS (decision of 8 Oct 2026):
#   * MUSEUM SPECIMENS outside the expected countries are NEVER counted. The
#     review of the GBIF pages showed they are mostly wrong: old names
#     (Mabuya mabouya), European specimens placed in Sonora, 1860s German
#     specimens placed at the centre of Mexico, zoo and pet animals.
#   * HUMAN OBSERVATIONS outside the expected countries ARE counted (new
#     country records, recently described species), UNLESS the species x
#     country pair is marked "reject" in the decisions file below.
#   Decisions file (one row per species x country; edit in Excel, save as CSV):
#     decision = keep      human observations counted (default)
#                check     counted for now; look at example_url and decide
#                reject    nothing counted (pets, impossible IDs, old names)
#                keep_all  everything counted, specimens too (use for a verified
#                          recent specimen from a national collection)
#   Pairs not yet in the file are treated as "keep" and listed as "not reviewed"
#   in occ_out_of_country_review.csv.
RESCUE_BASIS         <- c("HUMAN_OBSERVATION")
RDB_COUNTRY_LIST_DIR <- "Data/Lists/List of Reptiles/"
COUNTRY_DECISIONS    <- "Data/Lists/List of Reptiles/reptile_occ_country_review_decisions.csv"

# Detection groups. Nov 2026 (Simon's review): THREE groups by habitat and survey
# method:  terrestrial = lizards, snakes and tortoises (visual encounter search);
#          fossorial   = burrowing species (lists below);
#          aquatic     = freshwater and sea turtles, and crocodilians.
# (Earlier version: lizards | snakes | fossorial | turtles & crocodilians.)
# Fossorial = live underground, almost never seen by casual observers.
FOSSORIAL_FAMILIES <- c("Amphisbaenidae", "Typhlopidae", "Leptotyphlopidae", "Anomalepididae",
                        "Aniliidae", "Rhineuridae")
FOSSORIAL_GENERA   <- c("Atractus", "Geophis", "Adelphicos", "Bachia", "Calyptommatus",
                        "Ninia", "Tantilla", "Stenorrhina")

# v1.7 — old names whose modern species depends on the COUNTRY of the record
# (must match GARD_COUNTRY_RENAMES in the range master)
COUNTRY_RENAMES <- data.frame(from = "Phrynonax poecilonotus", to = "Phrynonax sexcarinatus",
                              iso2 = c("CO", "EC", "PE", "BO"), stringsAsFactors = FALSE)

USE_COORD_CLEANER <- TRUE
FORCE_REREAD      <- FALSE     # TRUE = ignore the cleaned-records cache

dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
sf::sf_use_s2(FALSE)

# min/max year that is ALWAYS an integer (NA when no record has a year).
# Plain min() returns Inf (a decimal) for all-NA groups, and data.table
# refuses a column that is integer in one area and decimal in another.
yr_min <- function(y) if (all(is.na(y))) NA_integer_ else as.integer(min(y, na.rm = TRUE))
yr_max <- function(y) if (all(is.na(y))) NA_integer_ else as.integer(max(y, na.rm = TRUE))

save_table <- function(df, name) {
  df <- as.data.frame(df)
  if (requireNamespace("arrow", quietly = TRUE))
    arrow::write_parquet(df, file.path(OUT_DIR, paste0(name, ".parquet")))
  data.table::fwrite(df, file.path(OUT_DIR, paste0(name, ".csv")))
  tmsg("  wrote %s (%d rows)", name, nrow(df))
}
read_master <- function(name) {
  pq <- file.path(MASTER_OUT, paste0(name, ".parquet"))
  if (requireNamespace("arrow", quietly = TRUE) && file.exists(pq)) return(as.data.frame(arrow::read_parquet(pq)))
  as.data.frame(data.table::fread(file.path(MASTER_OUT, paste0(name, ".csv"))))
}
funnel <- list()
step <- function(label, n) { funnel[[length(funnel) + 1]] <<- data.frame(step = label, records = n); tmsg("%-55s %s", label, format(n, big.mark = ",")) }

#..............................................................................
#### 1-5. READ, FILTER, CLEAN, TAXONOMY (cached) ####
#..............................................................................
# Cache name changes when the cleaning rules change (v4 = v1.4), so the first run rebuilds it (~2 min)
CLEAN_CACHE <- file.path(OUT_DIR, "cache_clean_records_v4.rds")

# taxonomy rules + species table are needed with or without the cache
if (!file.exists(HELPERS)) stop("Helper file not found: ", file.path(getwd(), HELPERS),
                                "\nCopy reptile_taxonomy_helpers.R there, or fix HELPERS in section 0.")
source(HELPERS)
load_taxonomy_backbone(file.path(MASTER_OUT, "taxonomy_backbone.rds"))
spp_master <- read_master("rept_spp_master")

# The cache is rebuilt automatically when the range master has been re-run
# since the cache was made (new taxonomy, e.g. new manual synonyms).
BACKBONE_FILE <- file.path(MASTER_OUT, "taxonomy_backbone.rds")
cache_stale <- file.exists(CLEAN_CACHE) && file.mtime(BACKBONE_FILE) > file.mtime(CLEAN_CACHE)
if (cache_stale) message("Taxonomy backbone is newer than the cleaned-records cache: rebuilding the cache.")
if (!FORCE_REREAD && !cache_stale && file.exists(CLEAN_CACHE)) {
  cc <- readRDS(CLEAN_CACHE); occ <- cc$occ; funnel <- cc$funnel; unc_audit <- cc$unc_audit
  name_xw <- cc$name_xw
  tmsg("CLEAN CACHE loaded: %s records (delete %s to rebuild)", format(nrow(occ), big.mark = ","), CLEAN_CACHE)
} else {

# ---- 1. read ---------------------------------------------------------------
zip <- list.files(GBIF_DIR, pattern = "\\.zip$", full.names = TRUE)
if (!length(zip)) stop("No GBIF .zip found in ", GBIF_DIR)
zip <- zip[which.max(file.mtime(zip))]   # file.mtime: no "owner" warning on network drives
csv_name <- utils::unzip(zip, list = TRUE)$Name[1]
tmsg("Reading %s (%s)", basename(zip), csv_name)
keep_cols <- c("gbifID", "datasetKey", "family", "genus", "species", "taxonRank", "countryCode",
               "occurrenceStatus", "decimalLatitude", "decimalLongitude", "coordinateUncertaintyInMeters",
               "year", "basisOfRecord", "institutionCode", "establishmentMeans", "issue")
# SIMPLE_CSV = tab-separated, no quoting (quote = "" is essential)
occ <- data.table::fread(file = utils::unzip(zip, csv_name, exdir = tempdir()),
                         sep = "\t", quote = "", select = keep_cols, encoding = "UTF-8",
                         colClasses = list(character = "gbifID"),   # IDs stay exact text
                         showProgress = FALSE)
step("1 records in the GBIF download", nrow(occ))

# ---- 2. basic filters -------------------------------------------------------
# Only fossils and captive animals are excluded. MATERIAL_CITATION (specimen
# cited in literature) is a real wild record (mammal handoff §4.8).
occ <- occ[!basisOfRecord %in% c("FOSSIL_SPECIMEN", "LIVING_SPECIMEN")]
step("2a no fossil / captive records", nrow(occ))
occ <- occ[is.na(occurrenceStatus) | occurrenceStatus == "PRESENT"]
occ <- occ[!is.na(decimalLatitude) & !is.na(decimalLongitude)]
occ <- occ[taxonRank %in% c("SPECIES", "SUBSPECIES", "VARIETY", "FORM") & nzchar(species)]
step("2b present, with coordinates, identified to species", nrow(occ))
if (!is.na(YEAR_MIN)) { occ <- occ[!is.na(year) & year >= YEAR_MIN]; step(paste("2c year >=", YEAR_MIN), nrow(occ)) }

# ---- 5 (early). taxonomy — needed by the audit in section 3 ----------------
fix_name <- function(x) { i <- !is.na(x) & x %in% names(OCC_NAME_FIXES); x[i] <- unname(OCC_NAME_FIXES[x[i]]); x }
gn <- unique(occ[, .(species, family)])
gn$bn <- fix_name(to_binomial(gn$species, allow_trinomial = TRUE))
name_xw <- crosswalk_names(gn$bn[!is.na(gn$bn)], gn$family[!is.na(gn$bn)])
occ[, sci_name := name_xw$sci_name[match(fix_name(to_binomial(species, TRUE)), name_xw$source_name)]]
# v1.7: country-dependent names BEFORE the country check of 5c (see section 0)
for (k in seq_len(nrow(COUNTRY_RENAMES)))
  occ[sci_name == COUNTRY_RENAMES$from[k] & countryCode == COUNTRY_RENAMES$iso2[k], sci_name := COUNTRY_RENAMES$to[k]]
occ[, category := spp_master$category[match(sci_name, spp_master$sci_name)]]

# ---- 3. uncertainty audit, then filter --------------------------------------
# A blanket 10-km filter removes iNaturalist records of threatened species
# preferentially (they are blurred ~20 km on purpose). Measured here BEFORE
# filtering, so the report can say how big that bias is.
occ[, unc_ok := is.na(coordinateUncertaintyInMeters) | coordinateUncertaintyInMeters <= MAX_UNCERTAINTY_M]
occ[, cat_grp := fifelse(category %in% c("CR", "EN", "VU"), "threatened",
                 fifelse(category %in% c("NT", "LC"), "not threatened", "DD / NE / unknown"))]
unc_audit <- occ[, .(records = .N, removed_by_10km = sum(!unc_ok),
                     pct_removed = round(100 * mean(!unc_ok), 1),
                     inat_removed = sum(!unc_ok & datasetKey == INAT_KEY)), by = cat_grp]
message("\nUncertainty filter — share of records removed, by threat status:")
print(unc_audit)
occ <- occ[unc_ok == TRUE]
step(sprintf("3 coordinate uncertainty <= %s m (or not given)", format(MAX_UNCERTAINTY_M, big.mark = ",")), nrow(occ))

# ---- 4. CoordinateCleaner ---------------------------------------------------
if (USE_COORD_CLEANER && requireNamespace("CoordinateCleaner", quietly = TRUE)) {
  flags <- CoordinateCleaner::clean_coordinates(
    as.data.frame(occ[, .(decimalLongitude, decimalLatitude, countryCode, species)]),
    lon = "decimalLongitude", lat = "decimalLatitude", species = "species",
    tests = c("capitals", "centroids", "equal", "gbif", "institutions", "zeros"),
    value = "flagged", verbose = FALSE)
  occ <- occ[flags]
  step("4 CoordinateCleaner (capitals, centroids, institutions, zeros)", nrow(occ))
} else message("CoordinateCleaner not installed — step 4 skipped (install.packages('CoordinateCleaner'))")

# ---- 5a. keep only names that are VALID species in RDB 2026 -----------------
# v1.1 FIX. The name-matcher keeps an unresolved name "as is" (useful for the
# range master's review lists) — but here that let 41 invalid names into the
# counts, among them ~20 FOSSIL species published as specimens or literature
# citations (e.g. Titanoboa cerrejonensis, Gavialis colombianus), which GBIF's
# FOSSIL_SPECIMEN filter does not catch. Now: no valid RDB 2026 name, no count.
occ[, name_valid := !is.na(sci_name) & sci_name %in% rdb$sci_name]
invalid_tab <- occ[name_valid == FALSE,
                   .(records = .N, n_datasets = uniqueN(datasetKey),
                     basis = paste(sort(unique(basisOfRecord)), collapse = "; "),
                     countries = paste(sort(unique(countryCode)), collapse = "; "),
                     example_gbifID = paste(head(gbifID, 3), collapse = "; ")),
                   by = .(gbif_name = species)][order(-records)]
invalid_tab[, match_type := name_xw$match_type[match(fix_name(to_binomial(gbif_name, TRUE)), name_xw$source_name)]]
occ <- occ[name_valid == TRUE]
step("5a name is a valid species in RDB 2026 (no fossils, no unresolved names)", nrow(occ))

# ---- 5b. introduced species --------------------------------------------------
occ[, introduced := toupper(establishmentMeans) %in% c("INTRODUCED", "INVASIVE", "NATURALISED", "MANAGED") |
                    (sci_name %in% INTRODUCED &
                     !paste(sci_name, countryCode) %in% paste(NATIVE_EXCEPTIONS$sci_name, NATIVE_EXCEPTIONS$countryCode))]
intro_tab <- occ[introduced == TRUE, .N, by = sci_name][order(-N)]
occ <- occ[introduced == FALSE]
step("5b introduced species removed", nrow(occ))

# ---- 5c. country plausibility (see section 0) ---------------------------------
# Expected pairs (species x country) come from three sources:
#   (1) the Reptile Database country lists, (2) the GARD/IUCN range maps
#   (master output, any basis), (3) your whitelist of confirmed new records.
iso_of <- c(bolivia = "BO", colombia = "CO", ecuador = "EC", mexico = "MX", peru = "PE")
rd_files <- list.files(RDB_COUNTRY_LIST_DIR, pattern = "^RD_.*\\.csv$", full.names = TRUE)
rd_pairs <- rbindlist(lapply(rd_files, function(f) {
  x  <- data.table::fread(f, encoding = "UTF-8")
  nm <- x[[intersect(c("sci_name", "species", "Species"), names(x))[1]]]
  cc <- iso_of[tolower(stringi::stri_trans_general(sub("^RD_(.*)\\.csv$", "\\1", basename(f)), "Latin-ASCII"))]
  data.table(name = fix_name(to_binomial(nm)), iso2 = unname(cc))
}))[!is.na(name) & !is.na(iso2)]
if (nrow(rd_pairs)) {
  rd_xw <- crosswalk_names(unique(rd_pairs$name), unname(fam_of_genus[genus_of(unique(rd_pairs$name))]))
  rd_pairs[, sci_name := rd_xw$sci_name[match(name, rd_xw$source_name)]]
  tmsg("Reptile Database country lists: %d species x country pairs (%s)",
       uniqueN(rd_pairs[, .(sci_name, iso2)]), paste(sort(unique(rd_pairs$iso2)), collapse = ", "))
} else message("WARNING: no RD_<Country>.csv files in ", RDB_COUNTRY_LIST_DIR, " — only range maps used for 5c.")
map_pairs <- as.data.table(read_master("reptile_species_by_area_long"))[layer == "country",
                                                                        .(sci_name, iso2 = area_country)]
dec <- if (file.exists(COUNTRY_DECISIONS)) data.table::fread(COUNTRY_DECISIONS, encoding = "UTF-8") else
  data.table(sci_name = character(), iso2 = character(), decision = character())
dec[, decision := tolower(trimws(decision))]
bad_dec <- setdiff(unique(dec$decision), c("keep", "check", "reject", "keep_all"))
if (length(bad_dec)) stop("Unknown decision(s) in ", COUNTRY_DECISIONS, ": ", paste(bad_dec, collapse = ", "),
                          " — use keep, check, reject or keep_all")
tmsg("Country review decisions: %d pairs (%s)", nrow(dec),
     paste(names(table(dec$decision)), table(dec$decision), sep = " ", collapse = ", "))
ok_pairs <- unique(rbind(rd_pairs[, .(sci_name, iso2)], map_pairs,
                         dec[decision == "keep_all", .(sci_name, iso2)]))

occ[, expected := paste(sci_name, countryCode) %in% paste(ok_pairs$sci_name, ok_pairs$iso2)]
occ[, pair_decision := dec$decision[match(paste(sci_name, countryCode), paste(dec$sci_name, dec$iso2))]]
occ[, rescued := !expected & basisOfRecord %in% RESCUE_BASIS & !(pair_decision %in% "reject")]
ooc_tab <- occ[expected == FALSE,
               .(records = .N, records_counted = sum(rescued),
                 n_human_obs = sum(basisOfRecord == "HUMAN_OBSERVATION"),
                 n_specimens = sum(basisOfRecord %in% c("PRESERVED_SPECIMEN", "MATERIAL_CITATION", "MATERIAL_SAMPLE")),
                 decision = fcoalesce(pair_decision[1], fifelse(any(basisOfRecord %in% RESCUE_BASIS), "not reviewed", "specimens only")),
                 n_datasets = uniqueN(datasetKey),
                 pct_inaturalist = round(100 * mean(datasetKey == INAT_KEY), 1),
                 pct_specimens = round(100 * mean(basisOfRecord %in% c("PRESERVED_SPECIMEN", "MATERIAL_CITATION")), 1),
                 year_first = yr_min(year), year_last = yr_max(year),
                 example_gbifID = paste(head(gbifID, 5), collapse = "; ")),
               by = .(sci_name, iso2 = countryCode)][order(-records)]
ooc_tab[, expected_in := vapply(sci_name, function(s)
  paste(sort(unique(ok_pairs$iso2[ok_pairs$sci_name == s])), collapse = "; "), "")]
ooc_tab[, check_url := paste0("https://www.gbif.org/occurrence/", sub(";.*", "", example_gbifID))]
occ <- occ[expected == TRUE | rescued == TRUE]
step("5c expected in the record's country, or a human observation not rejected", nrow(occ))

saveRDS(list(occ = occ, funnel = funnel, unc_audit = unc_audit, name_xw = name_xw), CLEAN_CACHE)
save_table(intro_tab, "occ_introduced_removed")
save_table(invalid_tab, "occ_names_not_valid_removed")
save_table(ooc_tab, "occ_out_of_country_review")
message(sprintf(paste0("\nRemoved: %s records under %d invalid names. Out-of-country: %d species x country pairs, ",
                       "%s records, of which %s human observations are counted."),
                format(sum(invalid_tab$records), big.mark = ","), nrow(invalid_tab), nrow(ooc_tab),
                format(sum(ooc_tab$records), big.mark = ","), format(sum(ooc_tab$records_counted), big.mark = ",")))
print(ooc_tab[, .(pairs = .N, records = sum(records), counted = sum(records_counted)), by = decision][order(-pairs)])
if (any(ooc_tab$decision == "not reviewed")) {
  message("Human observations NOT YET REVIEWED (counted for now) — add them to the decisions file:")
  print(ooc_tab[decision == "not reviewed", .(sci_name, iso2, n_human_obs, check_url)])
}
}   # end of cache branch

# ---- 5e. names that depend on the record's country (v1.7) ----------------------
# (already applied inside section 5 when the cache is rebuilt; repeated here so
#  a cache made before v1.7 gets the same names — running it twice is harmless)
for (k in seq_len(nrow(COUNTRY_RENAMES))) {
  i <- which(occ$sci_name == COUNTRY_RENAMES$from[k] & occ$countryCode == COUNTRY_RENAMES$iso2[k])
  if (length(i)) {
    occ[i, sci_name := COUNTRY_RENAMES$to[k]]
    tmsg("  5e %s -> %s in %s: %d records", COUNTRY_RENAMES$from[k], COUNTRY_RENAMES$to[k], COUNTRY_RENAMES$iso2[k], length(i))
  }
}

#..............................................................................
#### 5d. MUSEUM SPECIMENS: trusted / not trusted (v1.2, see section 0) ####
#..............................................................................
# Computed after the cache, so changing the settings needs no rebuild.
if (!SPECIMEN_MODE %in% c("observations", "trusted", "all")) stop("SPECIMEN_MODE must be 'observations', 'trusted' or 'all'")
inst_key <- function(x) { x <- trimws(fcoalesce(x, ""))
  toupper(ifelse(grepl("\\(([^()]+)\\)$", x), sub(".*\\(([^()]+)\\)$", "\\1", x), x)) }
occ[, is_specimen    := basisOfRecord %in% SPECIMEN_BASIS]
occ[, inst_trusted   := inst_key(institutionCode) %in% inst_key(TRUSTED_INSTITUTIONS)]
occ[, spec_year_ok   := !is.na(year) & year >= SPECIMEN_YEAR_MIN]
occ[, spec_georef_ok := !is.na(coordinateUncertaintyInMeters)]
occ[, spec_issue_ok  := !grepl(paste(SPECIMEN_BAD_ISSUES, collapse = "|"), fcoalesce(issue, ""))]
occ[, rec_class := fifelse(basisOfRecord %in% OBS_BASIS, "observation",
                   fifelse(!is_specimen, "other (camera trap, unspecified)",
                   fifelse(spec_issue_ok & (inst_trusted | (spec_year_ok & spec_georef_ok)),
                           "specimen_trusted", "specimen_untrusted")))]
message("\nRecords by class (all 5 countries):")
print(occ[, .N, by = rec_class][, pct := round(100 * N / sum(N), 1)][])
message("Why specimens fail (a specimen can fail several checks):")
print(occ[is_specimen == TRUE & rec_class == "specimen_untrusted",
          .(specimens_untrusted = .N, year_missing_or_old = sum(!spec_year_ok),
            no_georef_precision = sum(!spec_georef_ok), gbif_coordinate_flag = sum(!spec_issue_ok))])
inst_tab <- occ[is_specimen == TRUE, .(specimens = .N, pct_trusted = round(100 * mean(rec_class == "specimen_trusted"), 1),
                                        in_trusted_list = inst_trusted[1],
                                        countries = paste(sort(unique(countryCode)), collapse = "; ")),
                by = institutionCode][order(-specimens)]
message("Institutions with most specimens (edit TRUSTED_INSTITUTIONS in section 0 if a national collection is missing):")
print(head(inst_tab, 30))
save_table(inst_tab, "occ_specimen_institutions")
occ[, keep_mode := switch(SPECIMEN_MODE,
                          all          = rep(TRUE, .N),
                          trusted      = rec_class != "specimen_untrusted",
                          observations = rec_class == "observation")]
step(sprintf("5d record types: mode '%s'", SPECIMEN_MODE), sum(occ$keep_mode))

message("\nName matching (GBIF names -> Reptile Database 2026):")
print(table(name_xw$match_type))
save_table(name_xw, "occ_taxonomy_crosswalk")
save_table(bind_rows(funnel), "occ_filter_funnel")
save_table(unc_audit, "occ_uncertainty_audit")

#..............................................................................
#### 6. JOIN RECORDS TO THE 6 NCI LAYERS ####
#..............................................................................
LAYER_FILES <- c(country = "countries_sf.rds", pa = "pa_sf.rds", programs = "programs_sf.rds",
                 potenciales = "potenciales_sf.rds", wdpa = "wdpa_sf.rds", kba = "kba_sf.rds")
pts <- sf::st_as_sf(as.data.frame(occ), coords = c("decimalLongitude", "decimalLatitude"),
                    crs = 4326, remove = FALSE)
rec_area <- rbindlist(lapply(names(LAYER_FILES), function(lid) {
  poly <- sf::st_make_valid(sf::st_transform(readRDS(file.path(RDS_DIR, LAYER_FILES[[lid]])), 4326))
  hits <- suppressMessages(sf::st_intersects(pts, poly))   # planar test is fine for points-in-polygons
  idx  <- rep(seq_along(hits), lengths(hits))
  tmsg("  layer %-11s %s record-area pairs", lid, format(length(idx), big.mark = ","))
  if (!length(idx)) return(NULL)                            # no record in this layer
  data.table(layer = lid, area_code = poly$area_code[unlist(hits)], row = idx)
}))
rec_area <- cbind(rec_area, occ[rec_area$row, .(gbifID, sci_name, family, year, basisOfRecord, rec_class,
                                                 datasetKey, decimalLatitude, decimalLongitude,
                                                 coord_unc_m = suppressWarnings(as.numeric(coordinateUncertaintyInMeters)))])  # v1.6
rec_area[, row := NULL]

# ---- 6b. what each specimen mode costs (v1.2) ----------------------------------
# Same records, three rules. Read this before trusting SPECIMEN_MODE.
mode_keep <- list(all = rep(TRUE, nrow(rec_area)),
                  trusted = rec_area$rec_class != "specimen_untrusted",
                  observations = rec_area$rec_class == "observation")
sm_tmp <- as.data.table(spp_master)
thr_set <- sm_tmp[category %in% c("CR", "EN", "VU")]$sci_name
end_set <- sm_tmp[endemic %in% TRUE]$sci_name
sens <- rbindlist(lapply(names(mode_keep), function(md) {
  ra <- rec_area[mode_keep[[md]]]
  ra[, .(records = .N, species_recorded = uniqueN(sci_name),
         threatened_recorded = uniqueN(sci_name[sci_name %in% thr_set]),
         endemic_recorded = uniqueN(sci_name[sci_name %in% end_set]),
         areas_with_records = uniqueN(area_code)),
     by = layer][, mode := md]
}))
setcolorder(sens, c("layer", "mode"))
message("\nRecord-type sensitivity (distinct species per layer = union, not a sum):")
print(sens[layer %in% c("pa", "country")][order(layer, mode)])
save_table(sens, "occ_specimen_sensitivity")
# species in NCI areas that would DISAPPEAR under each stricter mode
sp_lost <- rec_area[layer == "pa", .(records = .N, n_areas = uniqueN(area_code),
                                      n_observation = sum(rec_class == "observation"),
                                      n_specimen_trusted = sum(rec_class == "specimen_trusted"),
                                      n_specimen_untrusted = sum(rec_class == "specimen_untrusted"),
                                      n_other = sum(grepl("^other", rec_class)),
                                      year_last = yr_max(year)), by = sci_name]
sp_lost[, lost_if := fifelse(n_observation == 0 & n_specimen_trusted == 0 & n_other == 0, "trusted and observations",
                     fifelse(n_observation == 0, "observations only", ""))]
sp_lost <- sp_lost[lost_if != ""][order(lost_if, -records)]
sp_lost[, `:=`(category = sm_tmp$category[match(sci_name, sm_tmp$sci_name)],
               endemic  = sm_tmp$endemic[match(sci_name, sm_tmp$sci_name)])]
save_table(sp_lost, "occ_specimen_sensitivity_species")
message(sprintf(paste0("NCI areas: %d species have NO human observation (they disappear in mode 'observations'; ",
                       "%d of them threatened). %d of these also disappear in mode 'trusted'. List: occ_specimen_sensitivity_species.csv"),
                nrow(sp_lost), sum(sp_lost$category %in% c("CR", "EN", "VU")),
                sum(sp_lost$lost_if == "trusted and observations")))

rec_area <- rec_area[mode_keep[[SPECIMEN_MODE]]]
tmsg("Applied SPECIMEN_MODE = '%s': %s record-area pairs kept", SPECIMEN_MODE, format(nrow(rec_area), big.mark = ","))
save_table(rec_area, "occ_records_in_areas")

#..............................................................................
#### 7. EFFORT PER AREA ####
#..............................................................................
# 1-km grid cell id (equal-area, Equal Earth) for "how many places surveyed"
xy <- sf::st_coordinates(sf::st_transform(sf::st_as_sf(rec_area, coords = c("decimalLongitude", "decimalLatitude"),
                                                       crs = 4326), "+proj=eqearth +datum=WGS84 +units=m"))
rec_area[, cell := paste(floor(xy[, 1] / (GRID_KM * 1000)), floor(xy[, 2] / (GRID_KM * 1000)))]

effort <- rec_area[, .(n_records = .N, n_species_recorded = uniqueN(sci_name), n_cells = uniqueN(cell),
                       n_datasets = uniqueN(datasetKey),
                       year_first = yr_min(year),
                       year_last = yr_max(year),
                       pct_inaturalist = round(100 * mean(datasetKey == INAT_KEY), 1),
                       pct_specimens = round(100 * mean(basisOfRecord %in% c("PRESERVED_SPECIMEN", "MATERIAL_CITATION")), 1)),
                   by = .(layer, area_code)]

#..............................................................................
#### 8. SURVEY COMPLETENESS BY DETECTION GROUP ("documentation status") ####
#..............................................................................
# Sample coverage from incidence data (Chao & Jost 2012): each 1-km cell is a
# sampling unit. Read: "probability that the next record belongs to a species
# already seen". 0.8+ with enough detections = the area's fauna for that group
# is well documented. It is a statement about DOCUMENTATION, not the animals.
grp_of <- function(sci, fam) {
  ord <- rdb$rdb_order[match(sci, rdb$sci_name)]
  genus <- sub(" .*", "", sci)
  dplyr::case_when(fam %in% FOSSORIAL_FAMILIES | genus %in% FOSSORIAL_GENERA ~ "fossorial",
                   fam %in% "Testudinidae"                                   ~ "terrestrial",   # tortoises
                   ord %in% c("Testudines", "Crocodylia")                    ~ "aquatic",
                   TRUE                                                      ~ "terrestrial")   # lizards & snakes
}
rec_area[, fam26 := rdb$rdb_family[match(sci_name, rdb$sci_name)]]
rec_area[, group := grp_of(sci_name, fam26)]

# v1.6: coverage (sample completeness) and Chao2 from iNEXT, incidence data.
# For one reserve and one group:
#   T = number of occupied 1-km cells; f = for EACH species, the number of
#   cells where it was recorded; iNEXT receives c(T, f).
#   U = sum(f) detections; Q1 / Q2 = species found in exactly 1 / 2 cells
#   (kept in the table for the report).
# Coverage is not defined for a single cell (T = 1): NA -> "insufficient".
coverage_fn <- function(sp, cell) {
  inc <- unique(data.table(sp, cell)); Tn <- uniqueN(inc$cell); U <- nrow(inc)
  f <- inc[, .N, by = sp]$N; Q1 <- sum(f == 1); Q2 <- sum(f == 2); S <- length(f)
  cov <- NA_real_; chao2 <- NA_real_
  if (U > 0 && Tn >= 2) {
    x <- c(Tn, f)
    cov   <- as.numeric(suppressWarnings(iNEXT::DataInfo(x, datatype = "incidence_freq"))$SC[1])
    chao2 <- as.numeric(suppressWarnings(iNEXT::ChaoRichness(x, datatype = "incidence_freq"))$Estimator[1])
  }
  list(n_species_obs = S, n_cells = Tn, n_detections = U, Q1 = Q1, Q2 = Q2, coverage = cov,
       chao2 = round(chao2, 2), completeness = if (is.na(chao2) || chao2 <= 0) NA_real_ else round(S / chao2, 3))
}
adeq_rule <- function(coverage, n_detections, n_cells)
  fifelse(n_detections == 0, "no_records",
  fifelse(!is.na(coverage) & coverage >= ADEQ_COVERAGE & n_detections >= ADEQ_MIN_DETECT & n_cells >= ADEQ_MIN_CELLS,
          "adequate", fifelse(n_detections >= ADEQ_MIN_DETECT, "partial", "insufficient")))
tmsg("Survey coverage with iNEXT %s: %s reserve x group combinations ...", as.character(packageVersion("iNEXT")),
     format(nrow(unique(rec_area[, .(layer, area_code, group)])), big.mark = ","))
adequacy <- rec_area[, coverage_fn(sci_name, cell), by = .(layer, area_code, group)]
adequacy[, adequacy := adeq_rule(coverage, n_detections, n_cells)]
save_table(adequacy, "occ_adequacy_area_by_group")

# ---- 8b. sensitivity of the adequacy rule (v1.6; reported, NOT applied) -------
# (a) Records may lie up to 10 km from the true spot but are placed in 1-km
#     cells. Re-run with only records located to <= ADEQ_SENS_MAX_UNC_M.
# (b) Coverage says how likely the NEXT record is a known species; it can be
#     high while many species are still missing. Also require observed >=
#     ADEQ_SENS_MIN_COMPLETENESS x Chao2.
strict <- rec_area[layer == "pa" & !is.na(coord_unc_m) & coord_unc_m <= ADEQ_SENS_MAX_UNC_M]
adq_strict <- if (nrow(strict)) strict[, coverage_fn(sci_name, cell), by = .(layer, area_code, group)] else
  data.table(layer = character(), area_code = character(), group = character(), coverage = numeric(),
             n_detections = integer(), n_cells = integer())
adq_strict[, adequacy_strict := adeq_rule(coverage, n_detections, n_cells)]
sens_adq <- merge(adequacy[layer == "pa", .(area_code, group, n_species_obs, chao2, completeness, coverage, n_detections, n_cells,
                                            adequate = adequacy == "adequate")],
                  adq_strict[, .(area_code, group, coverage_strict = coverage, n_detections_strict = n_detections,
                                 n_cells_strict = n_cells, adequate_strict_coords = adequacy_strict == "adequate")],
                  by = c("area_code", "group"), all.x = TRUE)
sens_adq[is.na(adequate_strict_coords), adequate_strict_coords := FALSE]
sens_adq[, adequate_and_complete := adequate & !is.na(completeness) & completeness >= ADEQ_SENS_MIN_COMPLETENESS]
save_table(sens_adq, "occ_adequacy_sensitivity")
pa_rec <- rec_area[layer == "pa"]
message(sprintf(paste0("\nAdequacy sensitivity (NCI areas): %d adequate as published; %d if only records located to <= %s m are used ",
                       "(%.0f%% of records; %.0f%% have no uncertainty value); %d if observed >= %.0f%% of Chao2 is also required."),
                sum(sens_adq$adequate), sum(sens_adq$adequate_strict_coords), format(ADEQ_SENS_MAX_UNC_M, big.mark = ","),
                100 * mean(!is.na(pa_rec$coord_unc_m) & pa_rec$coord_unc_m <= ADEQ_SENS_MAX_UNC_M), 100 * mean(is.na(pa_rec$coord_unc_m)),
                sum(sens_adq$adequate_and_complete), 100 * ADEQ_SENS_MIN_COMPLETENESS))
adeq_area <- adequacy[adequacy == "adequate", .(n_groups_adequate = .N), by = .(layer, area_code)]

#..............................................................................
#### 9. PREDICTED (GARD ranges) vs RECORDED (GBIF) ####
#..............................................................................
# precision = of species RECORDED in an area, share the maps predicted there
#             (a property of the MAPS);
# recovery  = of species PREDICTED, share already recorded
#             (a property of FIELDWORK, still climbing). Mammal handoff §11:
#             show both, never only recovery.
pres <- read_master("reptile_species_by_area_long")
pred <- as.data.table(pres)[basis == PREDICTED_BASIS, .(layer, area_code, sci_name)]
reco <- unique(rec_area[, .(layer, area_code, sci_name)])
pr <- merge(pred[, .(n_predicted = uniqueN(sci_name)), by = .(layer, area_code)],
            reco[, .(n_recorded = uniqueN(sci_name)), by = .(layer, area_code)], all = TRUE)
both <- merge(pred, reco, by = c("layer", "area_code", "sci_name"))[, .(n_both = .N), by = .(layer, area_code)]
pr <- merge(pr, both, all.x = TRUE)
pr[is.na(pr)] <- 0
pr[, `:=`(precision = fifelse(n_recorded > 0, round(n_both / n_recorded, 3), NA_real_),
          recovery  = fifelse(n_predicted > 0, round(n_both / n_predicted, 3), NA_real_))]

rec_not_pred <- fsetdiff(reco, pred)
rec_not_pred <- rec_not_pred[, .(n_areas = .N, areas = paste(head(area_code, 10), collapse = "; ")),
                             by = .(layer, sci_name)][order(layer, -n_areas)]
save_table(rec_not_pred, "occ_recorded_not_predicted")

#..............................................................................
#### 10. OUTPUTS ####
#..............................................................................
sm <- as.data.table(spp_master)
area_spp <- reco[, .(spp = list(sci_name)), by = .(layer, area_code)]
area_spp[, `:=`(
  richness_recorded   = lengths(spp),
  n_threatened_rec    = vapply(spp, function(s) sum(sm[sci_name %in% s]$category %in% c("CR", "EN", "VU")), 0L),
  n_endemic_rec       = vapply(spp, function(s) sum(sm[sci_name %in% s]$endemic %in% TRUE), 0L),
  n_range_restr_rec   = vapply(spp, function(s) sum(sm[sci_name %in% s]$range_restricted %in% TRUE), 0L),
  spp_list            = vapply(spp, function(s) paste(sort(s), collapse = "; "), ""))]
area_spp[, spp := NULL]

occ_metrics <- Reduce(function(a, b) merge(a, b, by = c("layer", "area_code"), all = TRUE),
                      list(pr, area_spp, effort, adeq_area))
occ_metrics[is.na(n_groups_adequate), n_groups_adequate := 0L]
save_table(occ_metrics, "occ_metrics_by_area")

# species level: confirmed in which layers, how many records
spp_rec <- rec_area[, .(n_records = .N, n_areas = uniqueN(area_code), year_last = yr_max(year),
                        n_records_since_2000 = sum(year >= 2000, na.rm = TRUE)),        # v1.6
                    by = .(layer, sci_name)]
save_table(spp_rec, "occ_species_by_layer")

# layer totals (UNION of species, never a sum — mammal handoff §4.1)
tot <- merge(pred[, .(predicted = uniqueN(sci_name)), by = layer],
             reco[, .(recorded = uniqueN(sci_name)), by = layer], all = TRUE)
tot <- merge(tot, merge(pred, reco)[, .(predicted_and_recorded = uniqueN(sci_name)), by = layer], all = TRUE)
tot <- merge(tot, rec_area[, .(records = .N), by = layer], all = TRUE)
tot[, `:=`(precision = round(predicted_and_recorded / recorded, 3),
           recovery = round(predicted_and_recorded / predicted, 3))]
rec_thr <- reco[sci_name %in% sm[category %in% c("CR", "EN", "VU")]$sci_name, .(threatened_recorded = uniqueN(sci_name)), by = layer]
tot <- merge(tot, rec_thr, all.x = TRUE)
message("\n=== OCCURRENCE LAYER TOTALS (distinct species) ===")
print(tot)
save_table(tot, "occ_table_layer_totals")

pa_eff <- effort[layer == "pa"]
n_pa <- nrow(readRDS(file.path(RDS_DIR, "pa_sf.rds")))
message(sprintf(paste0("\nNCI areas: %d of %d have at least one reptile record; median records per area = %s ",
                       "(areas without records count as 0)."),
                nrow(pa_eff), n_pa, median(c(pa_eff$n_records, rep(0, n_pa - nrow(pa_eff))))))
message("Adequately documented (area x group), NCI areas:")
print(adequacy[layer == "pa", .N, by = .(group, adequacy)][order(group, adequacy)])

tmsg("=== REPTILE OCCURRENCE PIPELINE DONE ===")
