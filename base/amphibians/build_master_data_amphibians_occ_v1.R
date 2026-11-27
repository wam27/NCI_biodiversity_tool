#..............................................................................
#           NCI BIODIVERSITY DASHBOARD — AMPHIBIAN OCCURRENCES (GBIF)
#                    build_master_data_amphibians_occ_v1.R   (v1.3)
#..............................................................................
#
# v1.3 (26 Oct 2026) — SURVEY COVERAGE WITH iNEXT. Same lesson as the mammal
#   report: the hand-made coverage formula (section 8) used a "+ 1e-12"
#   shortcut, so when a group had singletons (Q1 > 0) but no doubletons
#   (Q2 = 0) coverage came out too LOW (e.g. 0.90 instead of 0.92). Coverage
#   and the Chao2 estimate now come from the published iNEXT package
#   (DataInfo + ChaoRichness, incidence_freq), so Methods can cite it.
#   Checked on the 15 Oct outputs: the same 44 adequate inventories; 53
#   coverage values rise slightly. New outputs: chao2 and completeness
#   columns in occ_adequacy_area_by_group, and occ_adequacy_sensitivity.csv
#   (adequacy if only records with <= 1 km uncertainty are used, and if
#   observed >= 70% of Chao2 is also required). Needs install.packages("iNEXT").
#   The pre-iNEXT file is kept as build_master_data_amphibians_occ_v1_before_inext.R
#
# v1.2 (16 Oct 2026) — NAMES AS THE RECORD GIVES THEM. GBIF re-matches every
#   name to its own backbone and, for names it does not know, sometimes picks
#   a DIFFERENT species: Pristimantis tamia -> P. tamsitti (178 Ecuadorian
#   records), Hyloscirtus arcanus -> H. armatus, Eleutherodactylus rhodopis ->
#   E. rhodesi (1,673 Mexican records), "Eleutherodactylus sp. A" -> Craugastor
#   rhodopis. Section 5 now reads verbatimScientificName and:
#     1. drops uncertain identifications (sp., aff., cf., "?");
#     2. uses the written name when it is itself a valid AmphibiaWeb species
#        and GBIF changed it (subspecies keep GBIF's answer: Rana aurora
#        draytonii -> Amerana draytonii is right);
#     3. VERBATIM_NAME_FIXES: misapplied old names (L. labialis = L. fragilis);
#     4. COUNTRY_RENAMES: old broad names whose modern species is clear in
#        that country (Mexican "Rhinella marina" = R. horribilis);
#     5. SPLIT_BY_RANGE: old broad names split into several species; each
#        record goes to the candidate whose IUCN map is nearest.
#   Every change is listed in occ_name_changes.csv. The cache is rebuilt
#   automatically when the decisions file is edited (it was not before).
#
# WHAT THIS DOES (plain language)
#   Takes the GBIF download (amphibian_gbif_download_v1.R) and answers:
#   "which amphibian species have actually been RECORDED in each NCI area,
#   how well-surveyed is each area, and how does that compare with what the
#   IUCN range maps PREDICT?"
#
#   It is the reptile occurrence script (v1.5, the version that produced
#   Report No. 04) with every decision you took for reptiles carried over:
#     * fossils and captive animals out; MATERIAL_CITATION kept;
#     * 10-km uncertainty filter, measured first (audit by threat status);
#     * CoordinateCleaner (capitals, centroids, institutions, zeros);
#     * only names that are VALID species in the backbone are counted
#       (reptiles: fossil species and unresolved names had slipped in);
#     * out-of-country records: museum specimens NEVER counted, human
#       observations counted unless you mark the pair "reject" (v1.4 rule);
#     * SPECIMEN_MODE "all" with a sensitivity table for the other modes;
#     * survey adequacy = coverage >= 0.80, >= 20 detections, >= 5 1-km cells.
#
#   AMPHIBIAN CHANGES
#     5b introduced species — four independent tests (any one is enough):
#        (1) GBIF establishmentMeans says introduced;
#        (2) AmphibiaWeb lists the record's country as INTRODUCED for the
#            species (intro_isocc) and not as native;
#        (3) Galapagos: the islands have NO native amphibians, so every
#            record there is introduced (Scinax quinquefasciatus, bullfrogs);
#        (4) for species native in part of a country (American bullfrog:
#            native in NE Mexico, farmed and feral elsewhere), a record must
#            lie within NATIVE_BUFFER_KM of the species' native IUCN range.
#     5c country lists come from AmphibiaWeb (isocc) instead of the Reptile
#        Database RD_<country>.csv files.
#     8  detection groups for amphibians (see DETECTION GROUPS below).
#
# RUN: after build_master_data_amphibians_v1.R. Edit only SECTION 0.
# PACKAGES: sf, dplyr, data.table, stringr, stringi, stringdist, arrow (opt.),
#           CoordinateCleaner (optional but recommended)
#..............................................................................

library(sf)
library(dplyr)
library(data.table)
if (!requireNamespace("iNEXT", quietly = TRUE)) stop("v1.3 needs the iNEXT package: run install.packages(\"iNEXT\") once.")

t_start <- proc.time()
tmsg <- function(...) message(sprintf("[%6.1fs] ", (proc.time() - t_start)[["elapsed"]]), sprintf(...))

#### 0. SETTINGS ####
if (!exists("PROJECT_DIR") || !file.exists(file.path(PROJECT_DIR, "Data/RDS/pa_sf.rds"))) PROJECT_DIR <- "Z:/NCI_2026/"   # ignore a PROJECT_DIR left over from another script
setwd(PROJECT_DIR)

GBIF_DIR   <- "Data/Occurrences/AMPHIBIANS_GBIF/raw/"
MASTER_OUT <- "Data/Lists/List of Amphibians/output_v1/"
RDS_DIR    <- "Data/RDS/"
HELPERS    <- "Scripts/Git/NCI_biodiversity_tool/base/amphibians/amphibian_taxonomy_helpers.R"
OUT_DIR    <- "Data/Occurrences/AMPHIBIANS_GBIF/output/"

MAX_UNCERTAINTY_M <- 10000
YEAR_MIN          <- NA        # e.g. 1970; NA = keep all years. Amphibian note:
                               # many Andean frogs (Atelopus!) have NOT been seen
                               # since the 1980s-90s chytrid crash. An old record
                               # is evidence of what an area HELD; the report
                               # should show "last seen" (occ_species_by_layer).
GRID_KM           <- 1
PREDICTED_BASIS   <- "iucn"

ADEQ_COVERAGE   <- 0.80
ADEQ_MIN_DETECT <- 20
ADEQ_MIN_CELLS  <- 5
# v1.3 sensitivity tests of the adequacy rule (reported, never applied):
ADEQ_SENS_MAX_UNC_M        <- 1000   # (a) use only records located to <= 1 km (records without a value excluded)
ADEQ_SENS_MIN_COMPLETENESS <- 0.70   # (b) also require observed species >= 70% of the Chao2 estimate

INAT_KEY <- "50c9509d-22c7-4a22-a47d-8c48425ef4a7"

# ---- introduced species (section 5b) -----------------------------------------
# Hard list, in addition to GBIF's establishmentMeans and AmphibiaWeb's
# intro_isocc (which already know most cases). Removed in EVERY country
# unless listed in NATIVE_EXCEPTIONS.
# Names are translated to backbone names before use, so either spelling works
# (IUCN 2025 calls the bullfrog Aquarana catesbeianus; others Lithobates).
INTRODUCED <- c("Aquarana catesbeianus", "Lithobates catesbeianus",   # American bullfrog (farms, feral)
                "Eleutherodactylus johnstonei", # Lesser Antillean frog (Colombian cities)
                "Eleutherodactylus planirostris", # greenhouse frog (Mexico)
                "Eleutherodactylus coqui",
                "Xenopus laevis",               # African clawed frog (lab/pet escapes)
                "Osteopilus septentrionalis",   # Cuban tree frog
                "Hymenochirus boettgeri")       # pet trade
NATIVE_EXCEPTIONS <- data.frame(sci_name = c("Aquarana catesbeianus", "Lithobates catesbeianus"), countryCode = c("MX", "MX"))
# Species native in only PART of a country: a record counts as native only if
# it lies within NATIVE_BUFFER_KM of the species' native IUCN map (simplified
# ranges written by the master). Bullfrog: native in NE Mexico (Coahuila,
# Nuevo Leon, Tamaulipas), introduced across central and southern Mexico.
SPATIAL_NATIVE_CHECK <- c("Aquarana catesbeianus", "Lithobates catesbeianus")
NATIVE_BUFFER_KM     <- 25
SIMPLIFIED_RANGES    <- "Data/RDS/amphibian_species_ranges_simplified.rds"
# Galapagos: no native amphibians. Records in Ecuador west of this longitude
# are treated as introduced.
GALAPAGOS_RULE   <- TRUE
GALAPAGOS_MAXLON <- -88.0

# Spellings the name-matcher cannot resolve on its own (fill after the first
# run, from occ_names_not_valid_removed.csv). Example format:
#   OCC_NAME_FIXES <- c("Hypsiboas pellucens" = "Boana pellucens")
OCC_NAME_FIXES <- c()

# ---- v1.2: names as written on the record (section 5) -----------------------
# Sources for every line below: Amphibian Species of the World 6.2 (Frost,
# accessed 16 Oct 2026); details in amphibian_occ_country_review_decisions.csv.
USE_VERBATIM_NAMES <- TRUE
DROP_UNCERTAIN_IDS <- TRUE      # "sp.", "spp.", "aff.", "cf.", "?" in the written name -> not counted
VERBATIM_NAME_FIXES <- c(
  "Leptodactylus labialis"     = "Leptodactylus fragilis",  # misapplied: the type of L. labialis is an L. mystacinus,
                                                            # but the name was used for the Mexican white-lipped frog
  "Eleutherodactylus rhodopis" = "Craugastor rhodopis",     # old combination; GBIF fuzzy-matched it to E. rhodesi (Haiti)
  "Leptodactylus ocellatus"    = "Leptodactylus latrans")   # old name; GBIF matched it to Osteopilus ocellatus (Jamaica)
COUNTRY_RENAMES <- data.frame(                              # old name in that country = this modern species
  from = c("Rhinella marina",     "Anaxyrus microscaphus", "Hyalinobatrachium fleischmanni"),
  iso2 = c("MX",                  "MX",                    "CO"),
  to   = c("Rhinella horribilis", "Anaxyrus mexicanus",    "Hyalinobatrachium tatayoi"))
# Acevedo et al. 2016: Mexico-to-W-Colombia cane toads = R. horribilis.
# Mexican "Bufo microscaphus" (Sonora, Chihuahua, Durango) = A. mexicanus.
# Mendoza-Henao et al. 2020: South American "H. fleischmanni" = H. tatayoi.
SPLIT_BY_RANGE <- data.frame(                               # one old name, several modern species
  from = c("Rhinella granulosa", "Leptodactylus latrans", rep("Rhinella marina", 3)),
  iso2 = c("CO", "CO", "CO", "EC", "PE"),
  candidates = c("Rhinella humboldti; Rhinella beebei",               # Murphy et al. 2017
                 "Leptodactylus macrosternum; Leptodactylus insularum",# northern L. latrans group
                 rep("Rhinella marina; Rhinella horribilis", 3)))      # east vs west of the Andes
SPLIT_MAX_KM <- 100             # a record farther than this from every candidate map is not counted

# ---- which record types count (same switch as reptiles) ----------------------
SPECIMEN_MODE <- "all"         # "all" (default), "trusted" or "observations"
OBS_BASIS     <- c("HUMAN_OBSERVATION")
SPECIMEN_BASIS       <- c("PRESERVED_SPECIMEN", "MATERIAL_CITATION", "MATERIAL_SAMPLE")
SPECIMEN_YEAR_MIN    <- 1950
SPECIMEN_BAD_ISSUES  <- c("COUNTRY_COORDINATE_MISMATCH", "PRESUMED_SWAPPED_COORDINATE",
                          "PRESUMED_NEGATED_LATITUDE", "PRESUMED_NEGATED_LONGITUDE",
                          "COORDINATE_REPROJECTION_SUSPICIOUS", "COORDINATE_INVALID", "COORDINATE_OUT_OF_RANGE")
# National reference collections (reptile list + herpetology-specific codes).
# CHECK AFTER THE FIRST RUN against occ_specimen_institutions.csv: codes must
# match YOUR file (for "Name (ACRONYM)" the bracketed acronym is used).
TRUSTED_INSTITUTIONS <- c(
  "UNAL", "ICN", "UdeA", "MHUA", "IAvH", "La Salle", "MLS", "UIS", "SINCHI", "UTCH", "PUJ", "MPUJ",
  "UCaldas", "MHNUC", "UniQuindio", "Universidad del Valle", "UV-C", "UVC",
  "Instituto Amazónico de Investigaciones Científicas - SINCHI",                              # Colombia
  "QCAZ", "MHNGOV", "MUTPL", "MZUTI", "Museo MZUTI", "ZSFQ", "MZUA", "FHGO", "INABIO", "DHMECN",
  "MECN", "MEPN", "CDF", "CJ", "Fundación Jambatu - CJ",                                     # Ecuador
  "MUSM", "CORBIDI", "MUBI", "MHNC", "MUSA", "UNSAAC",                                      # Peru
  "CBF", "MNK", "MNKM", "MNKA", "MHNC-B",                                                   # Bolivia
  "IBUNAM", "IBH", "CNAR", "FESI-UNAM", "MZFC", "MZFC-FC-UNAM", "ENCB-IPN", "ENCB", "FC-UNAM",
  "FCB-UANL", "UANL", "FC-UABC", "ECOSUR", "SEMAHN", "CIB")                                 # Mexico

# ---- country plausibility (section 5c) ---------------------------------------
RESCUE_BASIS      <- c("HUMAN_OBSERVATION")
COUNTRY_DECISIONS <- "Data/Lists/List of Amphibians/amphibian_occ_country_review_decisions.csv"

# ---- DETECTION GROUPS (section 8) ----------------------------------------------
# Nov 2026 (Simon's review): THREE groups, by the survey method used in the field.
# All frogs and toads are inventoried the same way (visual encounter search plus
# calls), so they form ONE group:  frogs & toads | salamanders | caecilians.
# The five-group split below (by family) is kept only as documentation of the
# earlier version (Report 05 first draft: 44 adequate inventories).
# Amphibian equivalent of the mammal guilds (bats vs others) and the reptile
# groups. Each group needs a different survey method, so "well documented" is
# judged separately for each:
#   direct-developing frogs  rain frogs Pristimantis & relatives: lay eggs on
#                            land, no tadpoles; leaf litter & night calls; the
#                            biggest group in the Andes and the least known
#   tree & glass frogs       arboreal; found by night searches and calls
#   other frogs & toads      toads, poison frogs, leaf-litter and pond frogs,
#                            mostly found on visual/aquatic searches
#   salamanders              mostly lungless Bolitoglossa (S. America) and the
#                            Mexican plethodontids/ambystomatids: cryptic
#   caecilians               legless, burrowing: almost never recorded
DIRECT_DEVELOPER_FAMILIES <- c("Strabomantidae", "Craugastoridae", "Eleutherodactylidae", "Brachycephalidae",
                               "Ceuthomantidae")
ARBOREAL_FAMILIES         <- c("Hylidae", "Phyllomedusidae", "Centrolenidae", "Hemiphractidae", "Allophrynidae")

USE_COORD_CLEANER <- TRUE
FORCE_REREAD      <- FALSE

dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
sf::sf_use_s2(FALSE)

yr_min <- function(y) if (all(is.na(y))) NA_integer_ else as.integer(min(y, na.rm = TRUE))
yr_max <- function(y) if (all(is.na(y))) NA_integer_ else as.integer(max(y, na.rm = TRUE))
save_table <- function(df, name) {
  df <- as.data.frame(df)
  if (requireNamespace("arrow", quietly = TRUE)) arrow::write_parquet(df, file.path(OUT_DIR, paste0(name, ".parquet")))
  data.table::fwrite(df, file.path(OUT_DIR, paste0(name, ".csv")))
  tmsg("  wrote %s (%d rows)", name, nrow(df))
}
read_master <- function(name) {
  pq <- file.path(MASTER_OUT, paste0(name, ".parquet"))
  if (requireNamespace("arrow", quietly = TRUE) && file.exists(pq)) return(as.data.frame(arrow::read_parquet(pq)))
  as.data.frame(data.table::fread(file.path(MASTER_OUT, paste0(name, ".csv")), encoding = "UTF-8"))
}
funnel <- list()
step <- function(label, n) { funnel[[length(funnel) + 1]] <<- data.frame(step = label, records = n)
  tmsg("%-60s %s", label, format(n, big.mark = ",")) }
split_iso <- function(x) strsplit(ifelse(is.na(x), "", x), ";\\s*")

#..............................................................................
#### 1-5. READ, FILTER, CLEAN, TAXONOMY (cached) ####
#..............................................................................
CLEAN_CACHE <- file.path(OUT_DIR, "cache_clean_records_v3.rds")   # v1.2 rules (verbatim names)
if (!file.exists(HELPERS)) stop("Helper file not found: ", file.path(getwd(), HELPERS))
source(HELPERS)
BACKBONE_FILE <- file.path(MASTER_OUT, "taxonomy_backbone_amphibians.rds")
load_taxonomy_backbone(BACKBONE_FILE)
spp_master <- read_master("amph_spp_master")
# translate the hand-made species lists to backbone names (spelling-proof)
to_bb <- function(v) { if (!length(v)) return(v); x <- crosswalk_names(v); unique(c(v, x$sci_name)) }
INTRODUCED           <- to_bb(INTRODUCED)
SPATIAL_NATIVE_CHECK <- to_bb(SPATIAL_NATIVE_CHECK)
if (nrow(NATIVE_EXCEPTIONS)) NATIVE_EXCEPTIONS <- unique(rbind(NATIVE_EXCEPTIONS,
  data.frame(sci_name = crosswalk_names(NATIVE_EXCEPTIONS$sci_name)$sci_name[match(NATIVE_EXCEPTIONS$sci_name,
                          crosswalk_names(NATIVE_EXCEPTIONS$sci_name)$source_name)], countryCode = NATIVE_EXCEPTIONS$countryCode)))

cache_stale <- file.exists(CLEAN_CACHE) && (file.mtime(BACKBONE_FILE) > file.mtime(CLEAN_CACHE) ||
  (file.exists(COUNTRY_DECISIONS) && file.mtime(COUNTRY_DECISIONS) > file.mtime(CLEAN_CACHE)))   # v1.2
if (cache_stale) message("Backbone or decisions file is newer than the cleaned-records cache: rebuilding the cache.")
if (!FORCE_REREAD && !cache_stale && file.exists(CLEAN_CACHE)) {
  cc <- readRDS(CLEAN_CACHE); occ <- cc$occ; funnel <- cc$funnel; unc_audit <- cc$unc_audit; name_xw <- cc$name_xw
  tmsg("CLEAN CACHE loaded: %s records (delete %s to rebuild)", format(nrow(occ), big.mark = ","), CLEAN_CACHE)
} else {

# ---- 1. read ---------------------------------------------------------------
zip <- list.files(GBIF_DIR, pattern = "\\.zip$", full.names = TRUE)
if (!length(zip)) stop("No GBIF .zip found in ", GBIF_DIR)
zip <- zip[which.max(file.mtime(zip))]
csv_name <- utils::unzip(zip, list = TRUE)$Name[1]
tmsg("Reading %s (%s)", basename(zip), csv_name)
keep_cols <- c("gbifID", "datasetKey", "order", "family", "genus", "species", "taxonRank", "countryCode",
               "occurrenceStatus", "decimalLatitude", "decimalLongitude", "coordinateUncertaintyInMeters",
               "year", "basisOfRecord", "institutionCode", "establishmentMeans", "issue",
               "verbatimScientificName")                                    # v1.2
hdr <- names(data.table::fread(file = utils::unzip(zip, csv_name, exdir = tempdir()), sep = "\t", quote = "", nrows = 0))
occ <- data.table::fread(file = file.path(tempdir(), csv_name), sep = "\t", quote = "",
                         select = intersect(keep_cols, hdr), encoding = "UTF-8",
                         colClasses = list(character = "gbifID"), showProgress = FALSE)
for (cl in setdiff(keep_cols, names(occ))) occ[, (cl) := NA_character_]
# text columns stay text even when a column is empty in the whole file
for (cl in c("institutionCode", "establishmentMeans", "issue", "species", "family", "countryCode", "basisOfRecord",
            "verbatimScientificName"))
  occ[, (cl) := as.character(get(cl))]
step("1 records in the GBIF download", nrow(occ))

# ---- 2. basic filters -------------------------------------------------------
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
gn <- gn[!is.na(bn)]
name_xw <- crosswalk_names(gn$bn, gn$family)
occ[, sci_name := name_xw$sci_name[match(fix_name(to_binomial(species, TRUE)), name_xw$source_name)]]

# ---- 5 (v1.2). the name AS WRITTEN on the record ---------------------------
occ[, `:=`(gbif_sci_name = sci_name, name_source = "gbif")]
if (USE_VERBATIM_NAMES) {
  vtxt <- fcoalesce(occ$verbatimScientificName, "")
  # 1. uncertain identifications
  if (DROP_UNCERTAIN_IDS) {
    unc <- grepl("(^|[ (])(sp|spp|aff|cf|nr|indet)\\.?( |$|\\))|\\?", vtxt, ignore.case = TRUE)
    occ[unc, `:=`(sci_name = NA_character_, name_source = "uncertain identification (sp./aff./cf.)")]
  }
  # 2-3. written binomial (subspecies names return NA here and keep GBIF's answer)
  vb0    <- to_binomial(vtxt, allow_trinomial = FALSE)
  is_fix <- !is.na(vb0) & vb0 %in% names(VERBATIM_NAME_FIXES)
  vb     <- ifelse(is_fix, unname(VERBATIM_NAME_FIXES[vb0]), vb0)
  uv     <- unique(vb[!is.na(vb)])
  vx     <- if (length(uv)) crosswalk_names(uv) else data.frame(source_name = character(), sci_name = character(), match_type = character())
  v_sci  <- vx$sci_name[match(vb, vx$source_name)]
  v_type <- vx$match_type[match(vb, vx$source_name)]
  # species x country pairs known from AmphibiaWeb (native), your country
  # lists and the IUCN maps: when only GBIF's name is known from the record's
  # country, GBIF's name is kept (e.g. 2 Ecuadorian "Boana gracilis", a
  # Colombian species, stay B. cinerascens as GBIF says).
  ek <- local({
    nat <- data.table(sci_name = rep(bb$sci_name, lengths(split_iso(bb$aw_iso2))), iso2 = unlist(split_iso(bb$aw_iso2)))
    lp  <- readRDS(BACKBONE_FILE)$list_pairs
    mp  <- as.data.table(read_master("amphibian_species_by_area_long"))[layer == "country", .(sci_name, iso2 = area_country)]
    x   <- rbind(nat, if (!is.null(lp)) as.data.table(lp)[, .(sci_name, iso2)], mp)
    unique(paste(x$sci_name, x$iso2)) })
  v_exp  <- paste(v_sci, occ$countryCode) %in% ek
  g_exp  <- paste(occ$sci_name, occ$countryCode) %in% ek
  use_v  <- occ$name_source == "gbif" & !is.na(v_sci) & v_sci %in% bb$sci_name &
            (is_fix | v_type %in% c("exact", "manual", "spelling_variant")) &
            (is.na(occ$sci_name) | v_sci != occ$sci_name) &
            (is_fix | v_exp | !g_exp)
  occ[use_v, `:=`(sci_name = v_sci[use_v],
                  name_source = ifelse(is_fix[use_v], "VERBATIM_NAME_FIXES", "written name (GBIF changed it)"))]
  rm(vtxt, vb0, vb, v_sci, v_type, use_v, is_fix, v_exp, g_exp)
}
# 4. old broad names whose modern species is clear in that country
for (k in seq_len(nrow(COUNTRY_RENAMES))) {
  i <- which(occ$sci_name == COUNTRY_RENAMES$from[k] & occ$countryCode == COUNTRY_RENAMES$iso2[k])
  if (length(i)) occ[i, `:=`(sci_name = COUNTRY_RENAMES$to[k], name_source = "COUNTRY_RENAMES")]
}
# 5. old broad names split into several species: nearest candidate IUCN map
if (nrow(SPLIT_BY_RANGE)) {
  if (!file.exists(SIMPLIFIED_RANGES)) stop("SPLIT_BY_RANGE needs ", SIMPLIFIED_RANGES, " (written by the master script).")
  rng_split <- readRDS(SIMPLIFIED_RANGES)
  for (k in seq_len(nrow(SPLIT_BY_RANGE))) {
    i <- which(occ$sci_name == SPLIT_BY_RANGE$from[k] & occ$countryCode == SPLIT_BY_RANGE$iso2[k])
    if (!length(i)) next
    cands <- trimws(strsplit(SPLIT_BY_RANGE$candidates[k], ";")[[1]])
    cands <- intersect(cands, rng_split$sci_name)
    if (!length(cands)) { warning("SPLIT_BY_RANGE: no map for ", SPLIT_BY_RANGE$candidates[k]); next }
    pts <- sf::st_transform(sf::st_as_sf(occ[i, .(decimalLongitude, decimalLatitude)],
                                         coords = c("decimalLongitude", "decimalLatitude"), crs = 4326), 3857)
    d <- sapply(cands, function(cn) as.numeric(sf::st_distance(pts,
                  sf::st_transform(sf::st_union(rng_split[rng_split$sci_name == cn, ]), 3857)))) / 1000
    d <- matrix(d, nrow = length(i))
    best <- cands[max.col(-d, ties.method = "first")]
    best[apply(d, 1, min) > SPLIT_MAX_KM] <- NA_character_
    occ[i, `:=`(sci_name = best, name_source = ifelse(is.na(best), "SPLIT_BY_RANGE: no candidate map nearby",
                                                      "SPLIT_BY_RANGE"))]
    tmsg("  split %s (%s): %s", SPLIT_BY_RANGE$from[k], SPLIT_BY_RANGE$iso2[k],
         paste(names(table(best, useNA = "ifany")), table(best, useNA = "ifany"), collapse = ", "))
  }
}
name_changes <- occ[name_source != "gbif", .(records = .N, countries = paste(sort(unique(countryCode)), collapse = "; "),
                                             example_gbifID = paste(head(gbifID, 3), collapse = "; ")),
                    by = .(rule = name_source, gbif_name = species, written_name = verbatimScientificName,
                           counted_as = sci_name)][order(-records)]
tmsg("v1.2 name rules changed %s records (%s set aside as uncertain identifications)",
     format(sum(name_changes$records), big.mark = ","),
     format(sum(name_changes$records[grepl("^uncertain", name_changes$rule)]), big.mark = ","))
occ[, category := spp_master$category[match(sci_name, spp_master$sci_name)]]

# ---- 3. uncertainty audit, then filter --------------------------------------
occ[, unc_ok := is.na(coordinateUncertaintyInMeters) | coordinateUncertaintyInMeters <= MAX_UNCERTAINTY_M]
occ[, cat_grp := fifelse(category %in% c("CR", "EN", "VU"), "threatened",
                 fifelse(category %in% c("NT", "LC"), "not threatened", "DD / NE / no map"))]
unc_audit <- occ[, .(records = .N, removed_by_10km = sum(!unc_ok), pct_removed = round(100 * mean(!unc_ok), 1),
                     inat_removed = sum(!unc_ok & datasetKey == INAT_KEY)), by = cat_grp]
message("\nUncertainty filter — share of records removed, by threat status:"); print(unc_audit)
occ <- occ[unc_ok == TRUE]
step(sprintf("3 coordinate uncertainty <= %s m (or not given)", format(MAX_UNCERTAINTY_M, big.mark = ",")), nrow(occ))

# ---- 4. CoordinateCleaner ---------------------------------------------------
if (USE_COORD_CLEANER && requireNamespace("CoordinateCleaner", quietly = TRUE)) {
  flags <- CoordinateCleaner::clean_coordinates(
    as.data.frame(occ[, .(decimalLongitude, decimalLatitude, countryCode, species)]),
    lon = "decimalLongitude", lat = "decimalLatitude", species = "species",
    tests = c("capitals", "centroids", "equal", "gbif", "institutions", "zeros"), value = "flagged", verbose = FALSE)
  occ <- occ[flags]
  step("4 CoordinateCleaner (capitals, centroids, institutions, zeros)", nrow(occ))
} else message("CoordinateCleaner not installed — step 4 skipped (install.packages('CoordinateCleaner'))")

# ---- 5a. only VALID backbone species ----------------------------------------
occ[, name_valid := !is.na(sci_name) & sci_name %in% bb$sci_name]
invalid_tab <- occ[name_valid == FALSE, .(records = .N, n_datasets = uniqueN(datasetKey),
                                          basis = paste(sort(unique(basisOfRecord)), collapse = "; "),
                                          countries = paste(sort(unique(countryCode)), collapse = "; "),
                                          example_gbifID = paste(head(gbifID, 3), collapse = "; ")),
                   by = .(gbif_name = species, name_rule = name_source)][order(-records)]
invalid_tab[, match_type := name_xw$match_type[match(fix_name(to_binomial(gbif_name, TRUE)), name_xw$source_name)]]
invalid_tab[, candidates := name_xw$candidates[match(fix_name(to_binomial(gbif_name, TRUE)), name_xw$source_name)]]
occ <- occ[name_valid == TRUE]
step("5a name is a valid species in the AmphibiaWeb backbone", nrow(occ))

# ---- 5b. introduced -----------------------------------------------------------
aw_nat   <- setNames(bb$aw_iso2, bb$sci_name)
aw_intro <- setNames(bb$aw_intro_iso2, bb$sci_name)
# v1.1: AmphibiaWeb's country field (isocc) ALSO lists the countries where a
# species was introduced (checked 15 Oct 2026: the bullfrog's isocc includes
# CO, EC and PE). So "native" = isocc minus intro_isocc; before this fix the
# test never fired (0 records in every row of the first run).
occ[, intro_aw := mapply(function(s, cc) { i <- split_iso(aw_intro[s])[[1]]; n <- setdiff(split_iso(aw_nat[s])[[1]], i)
                                           cc %in% i && !(cc %in% n) }, sci_name, countryCode)]
occ[, intro_list := sci_name %in% INTRODUCED &
                    !paste(sci_name, countryCode) %in% paste(NATIVE_EXCEPTIONS$sci_name, NATIVE_EXCEPTIONS$countryCode)]
occ[, intro_galapagos := GALAPAGOS_RULE & countryCode == "EC" & decimalLongitude < GALAPAGOS_MAXLON]
occ[, intro_outside_native := FALSE]
if (length(SPATIAL_NATIVE_CHECK) && file.exists(SIMPLIFIED_RANGES)) {
  rng <- readRDS(SIMPLIFIED_RANGES)
  for (s in intersect(SPATIAL_NATIVE_CHECK, rng$sci_name)) {
    i <- which(occ$sci_name == s & !occ$intro_list)
    if (!length(i)) next
    p <- sf::st_as_sf(occ[i, .(decimalLongitude, decimalLatitude)], coords = c("decimalLongitude", "decimalLatitude"), crs = 4326)
    near <- lengths(sf::st_is_within_distance(p, sf::st_union(rng[rng$sci_name == s, ]), dist = NATIVE_BUFFER_KM / 111)) > 0
    occ$intro_outside_native[i[!near]] <- TRUE
    tmsg("  native-range test %s: %d of %d records outside the native map (+%d km) -> introduced",
         s, sum(!near), length(i), NATIVE_BUFFER_KM)
  }
} else if (length(SPATIAL_NATIVE_CHECK)) message("No simplified range file — native-range test (5b-4) skipped.")
occ[, introduced := toupper(fcoalesce(establishmentMeans, "")) %in% c("INTRODUCED", "INVASIVE", "NATURALISED", "MANAGED") |
                    intro_aw | intro_list | intro_galapagos | intro_outside_native]
intro_tab <- occ[introduced == TRUE, .(records = .N, by_gbif_flag = sum(toupper(fcoalesce(establishmentMeans, "")) %in%
                                         c("INTRODUCED", "INVASIVE", "NATURALISED", "MANAGED")),
                                       by_amphibiaweb = sum(intro_aw), by_list = sum(intro_list),
                                       galapagos = sum(intro_galapagos), outside_native_map = sum(intro_outside_native),
                                       countries = paste(sort(unique(countryCode)), collapse = "; ")), by = sci_name][order(-records)]
message("\nIntroduced records removed (first 15):"); print(head(intro_tab, 15))
occ <- occ[introduced == FALSE]
step("5b introduced species / records removed", nrow(occ))

# ---- 5c. country plausibility ------------------------------------------------
aw_pairs <- data.table(sci_name = rep(bb$sci_name, lengths(split_iso(bb$aw_iso2))),
                       iso2 = unlist(split_iso(bb$aw_iso2)))[nzchar(iso2)]
# introduced countries are not "expected" countries (v1.1)
ai <- data.table(sci_name = rep(bb$sci_name, lengths(split_iso(bb$aw_intro_iso2))), iso2 = unlist(split_iso(bb$aw_intro_iso2)))[nzchar(iso2)]
aw_pairs <- fsetdiff(aw_pairs, ai)
# + your ASW / AmphibiaWeb country lists (saved in the backbone by the master)
lp <- readRDS(BACKBONE_FILE)$list_pairs
if (!is.null(lp) && nrow(lp)) aw_pairs <- unique(rbind(aw_pairs, as.data.table(lp)[!is.na(sci_name), .(sci_name, iso2)]))
map_pairs <- as.data.table(read_master("amphibian_species_by_area_long"))[layer == "country", .(sci_name, iso2 = area_country)]
dec <- if (file.exists(COUNTRY_DECISIONS)) data.table::fread(COUNTRY_DECISIONS, encoding = "UTF-8") else
  data.table(sci_name = character(), iso2 = character(), decision = character())
dec[, decision := tolower(trimws(decision))]
bad_dec <- setdiff(unique(dec$decision), c("keep", "check", "reject", "keep_all"))
if (length(bad_dec)) stop("Unknown decision(s) in ", COUNTRY_DECISIONS, ": ", paste(bad_dec, collapse = ", "))
ok_pairs <- unique(rbind(aw_pairs, map_pairs, dec[decision == "keep_all", .(sci_name, iso2)]))
tmsg("Expected species x country pairs: %d from AmphibiaWeb, %d from IUCN maps, %d decisions",
     nrow(aw_pairs), nrow(unique(map_pairs)), nrow(dec))

occ[, expected := paste(sci_name, countryCode) %in% paste(ok_pairs$sci_name, ok_pairs$iso2)]
occ[, pair_decision := dec$decision[match(paste(sci_name, countryCode), paste(dec$sci_name, dec$iso2))]]
occ[, rescued := !expected & basisOfRecord %in% RESCUE_BASIS & !(pair_decision %in% "reject")]
ooc_tab <- occ[expected == FALSE,
               .(records = .N, records_counted = sum(rescued),
                 n_human_obs = sum(basisOfRecord == "HUMAN_OBSERVATION"),
                 n_specimens = sum(basisOfRecord %in% SPECIMEN_BASIS),
                 decision = fcoalesce(pair_decision[1], fifelse(any(basisOfRecord %in% RESCUE_BASIS), "not reviewed", "specimens only")),
                 n_datasets = uniqueN(datasetKey), pct_inaturalist = round(100 * mean(datasetKey == INAT_KEY), 1),
                 year_first = yr_min(year), year_last = yr_max(year),
                 example_gbifID = paste(head(gbifID, 5), collapse = "; ")),
               by = .(sci_name, iso2 = countryCode)][order(-records)]
ooc_tab[, expected_in := vapply(sci_name, function(s) paste(sort(unique(ok_pairs$iso2[ok_pairs$sci_name == s])), collapse = "; "), "")]
ooc_tab[, check_url := paste0("https://www.gbif.org/occurrence/", sub(";.*", "", example_gbifID))]
occ <- occ[expected == TRUE | rescued == TRUE]
step("5c expected in the record's country, or a human observation not rejected", nrow(occ))

saveRDS(list(occ = occ, funnel = funnel, unc_audit = unc_audit, name_xw = name_xw), CLEAN_CACHE)
save_table(intro_tab, "occ_introduced_removed")
save_table(invalid_tab, "occ_names_not_valid_removed")
save_table(ooc_tab, "occ_out_of_country_review")
save_table(name_changes, "occ_name_changes")                                   # v1.2
# Starter decisions file (only written if you don't have one yet): every
# human-observation pair, decision = "check". Edit in Excel: keep / reject /
# keep_all, save as CSV with the name in COUNTRY_DECISIONS.
if (!file.exists(COUNTRY_DECISIONS) && nrow(ooc_tab[n_human_obs > 0])) {
  data.table::fwrite(ooc_tab[n_human_obs > 0, .(sci_name, iso2, decision = "check", reason = "", n_human_obs,
                                                expected_in, example_url = check_url)],
                     sub("\\.csv$", "_TEMPLATE.csv", COUNTRY_DECISIONS))
  message("Wrote a decisions TEMPLATE next to COUNTRY_DECISIONS: review it, rename it, re-run.")
}
message(sprintf("\nRemoved: %s records under %d invalid names. Out-of-country: %d species x country pairs, %s records, %s human observations counted.",
                format(sum(invalid_tab$records), big.mark = ","), nrow(invalid_tab), nrow(ooc_tab),
                format(sum(ooc_tab$records), big.mark = ","), format(sum(ooc_tab$records_counted), big.mark = ",")))
}   # end of cache branch

#..............................................................................
#### 5d. RECORD CLASSES: observation / trusted specimen / untrusted ####
#..............................................................................
if (!SPECIMEN_MODE %in% c("observations", "trusted", "all")) stop("SPECIMEN_MODE must be 'observations', 'trusted' or 'all'")
inst_key <- function(x) { x <- trimws(fcoalesce(x, ""))
  toupper(ifelse(grepl("\\(([^()]+)\\)$", x), sub(".*\\(([^()]+)\\)$", "\\1", x), x)) }
occ[, is_specimen := basisOfRecord %in% SPECIMEN_BASIS]
occ[, inst_trusted := inst_key(institutionCode) %in% inst_key(TRUSTED_INSTITUTIONS)]
occ[, spec_year_ok := !is.na(year) & year >= SPECIMEN_YEAR_MIN]
occ[, spec_georef_ok := !is.na(coordinateUncertaintyInMeters)]
occ[, spec_issue_ok := !grepl(paste(SPECIMEN_BAD_ISSUES, collapse = "|"), fcoalesce(issue, ""))]
occ[, rec_class := fifelse(basisOfRecord %in% OBS_BASIS, "observation",
                   fifelse(!is_specimen, "other (machine obs., unspecified)",
                   fifelse(spec_issue_ok & (inst_trusted | (spec_year_ok & spec_georef_ok)), "specimen_trusted", "specimen_untrusted")))]
message("\nRecords by class (all 5 countries):"); print(occ[, .N, by = rec_class][, pct := round(100 * N / sum(N), 1)][])
inst_tab <- occ[is_specimen == TRUE, .(specimens = .N, pct_trusted = round(100 * mean(rec_class == "specimen_trusted"), 1),
                                        in_trusted_list = inst_trusted[1], countries = paste(sort(unique(countryCode)), collapse = "; ")),
                by = institutionCode][order(-specimens)]
message("Institutions with most specimens (add missing national collections to TRUSTED_INSTITUTIONS):"); print(head(inst_tab, 30))
save_table(inst_tab, "occ_specimen_institutions")
occ[, keep_mode := switch(SPECIMEN_MODE, all = rep(TRUE, .N), trusted = rec_class != "specimen_untrusted",
                          observations = rec_class == "observation")]
step(sprintf("5d record types: mode '%s'", SPECIMEN_MODE), sum(occ$keep_mode))
message("\nName matching (GBIF names -> AmphibiaWeb):"); print(table(name_xw$match_type))
save_table(name_xw, "occ_taxonomy_crosswalk"); save_table(bind_rows(funnel), "occ_filter_funnel"); save_table(unc_audit, "occ_uncertainty_audit")

#..............................................................................
#### 6. JOIN RECORDS TO THE 6 NCI LAYERS ####
#..............................................................................
LAYER_FILES <- c(country = "countries_sf.rds", pa = "pa_sf.rds", programs = "programs_sf.rds",
                 potenciales = "potenciales_sf.rds", wdpa = "wdpa_sf.rds", kba = "kba_sf.rds")
pts <- sf::st_as_sf(as.data.frame(occ), coords = c("decimalLongitude", "decimalLatitude"), crs = 4326, remove = FALSE)
rec_area <- rbindlist(lapply(names(LAYER_FILES), function(lid) {
  poly <- sf::st_make_valid(sf::st_transform(readRDS(file.path(RDS_DIR, LAYER_FILES[[lid]])), 4326))
  hits <- suppressMessages(sf::st_intersects(pts, poly)); idx <- rep(seq_along(hits), lengths(hits))
  tmsg("  layer %-11s %s record-area pairs", lid, format(length(idx), big.mark = ","))
  if (!length(idx)) return(NULL)
  data.table(layer = lid, area_code = poly$area_code[unlist(hits)], row = idx)
}))
rec_area <- cbind(rec_area, occ[rec_area$row, .(gbifID, sci_name, family, year, basisOfRecord, rec_class,
                                                 datasetKey, decimalLatitude, decimalLongitude,
                                                 coord_unc_m = suppressWarnings(as.numeric(coordinateUncertaintyInMeters)))])   # v1.3
rec_area[, row := NULL]

# ---- 6b. what each record-type mode costs -----------------------------------
mode_keep <- list(all = rep(TRUE, nrow(rec_area)), trusted = rec_area$rec_class != "specimen_untrusted",
                  observations = rec_area$rec_class == "observation")
sm_tmp <- as.data.table(spp_master)
thr_set <- sm_tmp[category %in% c("CR", "EN", "VU")]$sci_name
end_set <- sm_tmp[endemic %in% TRUE]$sci_name
sens <- rbindlist(lapply(names(mode_keep), function(md) {
  ra <- rec_area[mode_keep[[md]]]
  ra[, .(records = .N, species_recorded = uniqueN(sci_name), threatened_recorded = uniqueN(sci_name[sci_name %in% thr_set]),
         endemic_recorded = uniqueN(sci_name[sci_name %in% end_set]), areas_with_records = uniqueN(area_code)), by = layer][, mode := md]
}))
setcolorder(sens, c("layer", "mode"))
message("\nRecord-type sensitivity (distinct species per layer):"); print(sens[layer %in% c("pa", "country")][order(layer, mode)])
save_table(sens, "occ_specimen_sensitivity")
sp_lost <- rec_area[layer == "pa", .(records = .N, n_areas = uniqueN(area_code), n_observation = sum(rec_class == "observation"),
                                      n_specimen_trusted = sum(rec_class == "specimen_trusted"),
                                      n_specimen_untrusted = sum(rec_class == "specimen_untrusted"),
                                      n_other = sum(grepl("^other", rec_class)), year_last = yr_max(year)), by = sci_name]
sp_lost[, lost_if := fifelse(n_observation == 0 & n_specimen_trusted == 0 & n_other == 0, "trusted and observations",
                     fifelse(n_observation == 0, "observations only", ""))]
sp_lost <- sp_lost[lost_if != ""][order(lost_if, -records)]
sp_lost[, `:=`(category = sm_tmp$category[match(sci_name, sm_tmp$sci_name)], endemic = sm_tmp$endemic[match(sci_name, sm_tmp$sci_name)])]
save_table(sp_lost, "occ_specimen_sensitivity_species")

rec_area <- rec_area[mode_keep[[SPECIMEN_MODE]]]
save_table(rec_area, "occ_records_in_areas")

#..............................................................................
#### 7. EFFORT PER AREA ####
#..............................................................................
xy <- sf::st_coordinates(sf::st_transform(sf::st_as_sf(rec_area, coords = c("decimalLongitude", "decimalLatitude"), crs = 4326),
                                          "+proj=eqearth +datum=WGS84 +units=m"))
rec_area[, cell := paste(floor(xy[, 1] / (GRID_KM * 1000)), floor(xy[, 2] / (GRID_KM * 1000)))]
effort <- rec_area[, .(n_records = .N, n_species_recorded = uniqueN(sci_name), n_cells = uniqueN(cell),
                       n_datasets = uniqueN(datasetKey), year_first = yr_min(year), year_last = yr_max(year),
                       pct_inaturalist = round(100 * mean(datasetKey == INAT_KEY), 1),
                       pct_specimens = round(100 * mean(basisOfRecord %in% SPECIMEN_BASIS), 1)),
                   by = .(layer, area_code)]

#..............................................................................
#### 8. SURVEY COMPLETENESS BY DETECTION GROUP ####
#..............................................................................
grp_of <- function(sci) {
  ord <- bb$order[match(sci, bb$sci_name)]; fam <- bb$family[match(sci, bb$sci_name)]
  dplyr::case_when(ord %in% "Gymnophiona"               ~ "caecilians",
                   ord %in% "Caudata"                   ~ "salamanders",
                   TRUE                                 ~ "frogs & toads")      # Nov 2026: one frog group
}
rec_area[, group := grp_of(sci_name)]
# v1.3: coverage (sample completeness) and Chao2 from iNEXT, incidence data.
# Sampling unit = an occupied 1-km cell. For one reserve and one group:
#   T  = number of occupied cells; f = for EACH species, the number of cells
#   where it was recorded; iNEXT gets c(T, f). U = sum(f) detections,
#   Q1/Q2 = species found in exactly 1/2 cells (kept for the report).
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

# ---- 8b. sensitivity of the adequacy rule (v1.3; reported, NOT applied) -------
# (a) Records may lie up to 10 km from the true spot but are placed in 1-km
#     cells. Re-run with only records located to <= ADEQ_SENS_MAX_UNC_M.
# (b) Coverage says how likely the NEXT record is a known species; it can be
#     high while many species are still missing. Also require observed >=
#     ADEQ_SENS_MIN_COMPLETENESS x Chao2.
strict <- rec_area[layer == "pa" & !is.na(coord_unc_m) & coord_unc_m <= ADEQ_SENS_MAX_UNC_M]
adq_strict <- if (nrow(strict)) strict[, coverage_fn(sci_name, cell), by = .(layer, area_code, group)] else
  data.table(layer = character(), area_code = character(), group = character(), coverage = numeric(), n_detections = integer(), n_cells = integer())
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
#### 9. PREDICTED (IUCN ranges) vs RECORDED (GBIF) ####
#..............................................................................
pred <- as.data.table(read_master("amphibian_species_by_area_long"))[basis == PREDICTED_BASIS, .(layer, area_code, sci_name)]
reco <- unique(rec_area[, .(layer, area_code, sci_name)])
pr <- merge(pred[, .(n_predicted = uniqueN(sci_name)), by = .(layer, area_code)],
            reco[, .(n_recorded = uniqueN(sci_name)), by = .(layer, area_code)], all = TRUE)
both <- merge(pred, reco, by = c("layer", "area_code", "sci_name"))[, .(n_both = .N), by = .(layer, area_code)]
pr <- merge(pr, both, all.x = TRUE); pr[is.na(pr)] <- 0
pr[, `:=`(precision = fifelse(n_recorded > 0, round(n_both / n_recorded, 3), NA_real_),
          recovery  = fifelse(n_predicted > 0, round(n_both / n_predicted, 3), NA_real_))]
rec_not_pred <- fsetdiff(reco, pred)[, .(n_areas = .N, areas = paste(head(area_code, 10), collapse = "; ")),
                                     by = .(layer, sci_name)][order(layer, -n_areas)]
rec_not_pred[, has_iucn_map := sci_name %in% spp_master$sci_name]

save_table(rec_not_pred, "occ_recorded_not_predicted")

#..............................................................................
#### 10. OUTPUTS ####
#..............................................................................
sm <- as.data.table(spp_master)
area_spp <- reco[, .(spp = list(sci_name)), by = .(layer, area_code)]
area_spp[, `:=`(richness_recorded = lengths(spp),
                n_threatened_rec  = vapply(spp, function(s) sum(sm[sci_name %in% s]$category %in% c("CR", "EN", "VU")), 0L),
                n_possibly_extinct_rec = vapply(spp, function(s) sum(sm[sci_name %in% s]$possibly_extinct %in% TRUE), 0L),
                n_endemic_rec     = vapply(spp, function(s) sum(sm[sci_name %in% s]$endemic %in% TRUE), 0L),
                n_range_restr_rec = vapply(spp, function(s) sum(sm[sci_name %in% s]$range_restricted %in% TRUE), 0L),
                spp_list = vapply(spp, function(s) paste(sort(s), collapse = "; "), ""))]
area_spp[, spp := NULL]
occ_metrics <- Reduce(function(a, b) merge(a, b, by = c("layer", "area_code"), all = TRUE), list(pr, area_spp, effort, adeq_area))
occ_metrics[is.na(n_groups_adequate), n_groups_adequate := 0L]
save_table(occ_metrics, "occ_metrics_by_area")

# species level, with "last seen" — the key amphibian number (chytrid declines)
spp_rec <- rec_area[, .(n_records = .N, n_areas = uniqueN(area_code), year_last = yr_max(year),
                        n_records_since_2000 = sum(year >= 2000, na.rm = TRUE)), by = .(layer, sci_name)]
spp_rec[, `:=`(category = sm$category[match(sci_name, sm$sci_name)],
               possibly_extinct = sm$possibly_extinct[match(sci_name, sm$sci_name)])]
save_table(spp_rec, "occ_species_by_layer")
not_seen <- spp_rec[layer == "pa" & category %in% c("CR", "EN", "VU") & (is.na(year_last) | year_last < 2000)][order(year_last)]
if (nrow(not_seen)) { message(sprintf("\nThreatened species recorded in NCI areas but NOT since 2000 (%d):", nrow(not_seen)))
  print(not_seen[, .(sci_name, category, possibly_extinct, year_last, n_records)]) }

tot <- merge(pred[, .(predicted = uniqueN(sci_name)), by = layer], reco[, .(recorded = uniqueN(sci_name)), by = layer], all = TRUE)
tot <- merge(tot, merge(pred, reco)[, .(predicted_and_recorded = uniqueN(sci_name)), by = layer], all = TRUE)
tot <- merge(tot, rec_area[, .(records = .N), by = layer], all = TRUE)
for (cl in c("predicted", "recorded", "predicted_and_recorded", "records")) tot[is.na(get(cl)), (cl) := 0L]
tot[, `:=`(precision = round(predicted_and_recorded / recorded, 3), recovery = round(predicted_and_recorded / predicted, 3))]
tot <- merge(tot, reco[sci_name %in% sm[category %in% c("CR", "EN", "VU")]$sci_name, .(threatened_recorded = uniqueN(sci_name)), by = layer], all.x = TRUE)
message("\n=== OCCURRENCE LAYER TOTALS (distinct species) ==="); print(tot)
save_table(tot, "occ_table_layer_totals")

pa_eff <- effort[layer == "pa"]; n_pa <- nrow(readRDS(file.path(RDS_DIR, "pa_sf.rds")))
message(sprintf("\nNCI areas: %d of %d have at least one amphibian record; median records per area = %s (0 for areas without records).",
                nrow(pa_eff), n_pa, median(c(pa_eff$n_records, rep(0, n_pa - nrow(pa_eff))))))
message("Adequately documented (area x group), NCI areas:")
print(adequacy[layer == "pa", .N, by = .(group, adequacy)][order(group, adequacy)])
tmsg("=== AMPHIBIAN OCCURRENCE PIPELINE DONE ===")
