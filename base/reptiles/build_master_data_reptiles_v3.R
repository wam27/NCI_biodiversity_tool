#..............................................................................
#                 NCI BIODIVERSITY DASHBOARD — REPTILE PIPELINE
#                     build_master_data_reptiles_v3.R
#..............................................................................
#
# WHAT THIS SCRIPT DOES (plain language)
#   It answers "which reptile species live in each NCI area, and how many of
#   them are threatened, endemic or range-restricted?" for the same 6 spatial
#   layers the dashboard already uses for birds and mammals (country, pa,
#   programs, potenciales, wdpa, kba).
#
#   Reptile equivalent of the mammal pipeline (build_master_data_mammals_v15.R):
#
#     MAMMALS                         REPTILES (this script)
#     -------------------------------  -----------------------------------------
#     MDD v2.3 = taxonomy backbone      Reptile Database (RDB) = taxonomy backbone
#     MDD + IUCN range polygons         GARD 1.7 + IUCN range polygons
#     IUCN API v4 = status/threats      IUCN API v4 = status/threats (same)
#     AOH (Lumbierres) for range size   NO global reptile AOH -> GARD range area
#     Range-restricted: 20,000 km2 =    Range-restricted: MEASURED here as the
#       lowest quartile of AOH of         lowest quartile of range size of the
#       the 5-country mammals             5-country reptiles (KBA rule, §7b)
#     Endemism only from IUCN           IUCN + a range-based fallback (closes the
#                                       gap mammals could not close, see §6)
#
# v3.4 (27 Oct 2026) — three corrections found while checking Report No. 04:
#   * GARD map error: GARD 1.7 draws the American crocodile (Crocodylus
#     acutus) over 2.47 million km2, including Amazonian and high-Andean
#     Ecuador where it does not live (103 NCI areas). GARD_KEEP_ONLY_WHERE_IUCN
#     keeps a GARD presence of the listed species only where the species'
#     IUCN map also reaches the area (35 NCI areas for C. acutus).
#   * GARD concept split: GARD's "Phrynonax poecilonotus" covers Mexico to
#     Bolivia; in the Reptile Database 2026 the South American populations
#     are P. sexcarinatus (Lopes & Passos 2023). GARD_COUNTRY_RENAMES renames
#     the presences in CO, EC, PE and BO.
#   * Taxonomy: new pass 3b matches Latin gender endings in the same genus
#     (IUCN "Dipsas vaga" = RDB "Dipsas vagus"). Same change in
#     reptile_taxonomy_helpers.R, so the GBIF script stays identical (checked:
#     no GBIF name changes).
#   Both overrides act on the presence table (section 7), so richness,
#   threatened, endemic, range-restricted and WEGE all follow. Re-run this
#   script, then the occurrence and report-table scripts.
#
# v3.3 (for the report figures and the GBIF step, Oct 2026):
#   * spp_master keeps BOTH family concepts: 'family' (Reptile Database 2026,
#     e.g. Colubridae incl. the former Dipsadidae) and 'family_report' (the
#     family as GARD/IUCN give it, e.g. Dipsadidae) — Report No. 1 used the
#     latter ("39 families; Dipsadidae 200 spp").
#   * presence table keeps the area's country ('area_country') for the
#     "species per country" figure.
#   * the taxonomy reference (checklist, synonyms, manual names) is saved to
#     taxonomy_backbone.rds so the GBIF script translates names identically.
#
# v3.2 (after your first COMPLETE real run, Oct 2026):
#   * BUG FIX — IUCN endemism: IUCN location lists mix country codes (CO)
#     with sub-national region codes (CLM = Colombia mainland, ECU, GAL,
#     MXN, MXE...). v3 counted "CLM; CO" as two countries, so true endemics
#     were marked non-endemic (the same trap as mammal bug #3). Only the
#     2-letter country codes are used now. Effect on your data: endemic
#     species in NCI areas 125 -> ~234; IUCN vs range-test agreement 79% -> 92%.
#   * ENDEMIC_RANGE_SHARE 0.95 -> 0.98, calibrated on your data (best balance
#     of false yes / false no against IUCN); the script prints the calibration.
#   * Species whose only polygons in the region are INTRODUCED (house geckos,
#     flowerpot snake) are no longer listed as present (they had no native
#     range in any area anyway).
#   * Mapping gap split into "no map anywhere" vs "map exists but misses the
#     5 countries"; species lumped from 3+ GARD names are listed (e.g. the 14
#     Galapagos tortoises are ONE species in RDB 2026).
#
# v3.1 (after your first real run crashed in section 4 with
#   "TopologyException: unable to assign free hole to a shell"):
#   * geometries are repaired AFTER projecting too (ranges crossing the 180°
#     meridian, e.g. Pacific species, break when projected);
#   * species are merged one at a time with fallbacks (safe_union), so one
#     broken range can never stop the run again — it is named in the console;
#   * RANGE CACHE: the regional GARD+IUCN ranges are saved after the first
#     successful read (your run spent 24 min reading them from Z:);
#   * the global quartile uses GARD's 'area' column from the small .dbf
#     table instead of re-reading the 850 MB shapefile.
#
# WHAT CHANGED IN v3 (after testing on YOUR real GARD/IUCN/RDB files, Oct 2026)
#   * Genus mergers (Morunasaurus -> Enyalioides, Trachyboa -> Tropidophis,
#     Varzea -> Mabuya) resolved through the source's own family.
#   * Family-alias table built from the real GARD/IUCN vs RDB-2026 mismatches.
#   * Marine status from the IUCN shapefile's own marine/terrestrial flags.
#   * Extinct species (EX/EW, e.g. Galapagos tortoises in GARD) kept in the
#     species table but EXCLUDED from all richness counts.
#   * Country-consistency check against the Reptile Database country lists
#     (RD_<country>.csv): flags GARD polygons spilling over borders.
#   * Mapping-gap table: RDB species of the 5 countries with NO range map.
#   * Sanity checks vs GARD's own 'area' field and vs Reptiles_in_CA.csv.
#   * CSV inputs read with a forgiving reader (mixed Latin-1/UTF-8 files).
#
# WHAT CHANGED FROM v1 (v1 was never run on real data; v2 replaced it)
#   * Taxonomy backbone = Reptile Database CHECKLIST June 2026 (12,650 spp,
#     with family for every species). The 2023 synonym file is only used to
#     translate old names, and its targets are re-checked against 2026.
#   * Family guard understands different family concepts
#     (IUCN "Dactyloidae" = RDB "Anolidae", etc.).
#   * Range-restricted threshold MEASURED from the data (§7b), replacing the
#     borrowed bird tiers; robustness check like mammals' 20k-vs-30k test.
#   * Lessons from summary_mammals_for_dashboard.md:
#       - "NE" never means "lookup failed" (handoff §4.2): failed IUCN
#         lookups are counted separately and block a "final" run;
#       - stop() if no name resolves through a synonym (handoff §4.2);
#       - WEGE: since Nov 2026 the exact Farooq version (see section 8);
#       - marine flag not derived from IUCN 'systems' alone (handoff §4.6);
#       - every layer total is a UNION of species, never a sum (§4.1).
#
# RUN ORDER: top to bottom, in RStudio, on your own machine. Every slow step
# (IUCN downloads) is cached on disk, so if R crashes or you stop it you can
# just re-run the whole script and it continues where it stopped.
#
# YOU ONLY NEED TO EDIT SECTION 0 (paths and settings).
#
# REQUIRED PACKAGES (install once with install.packages(c(...))):
#   sf, dplyr, tidyr, data.table, stringr, stringi, stringdist, readxl, arrow,
#   rredlist (>= 1.0.0)
#   Check your rredlist version with packageVersion("rredlist"). Versions
#   below 1.0.0 talk to the OLD IUCN API (v3), which IUCN has switched off.
#..............................................................................

library(sf)
library(dplyr)
library(data.table)
library(stringr)
library(stringi)

t_start <- proc.time()
tmsg <- function(...) message(sprintf("[%6.1fs] ", (proc.time() - t_start)[["elapsed"]]), sprintf(...))

#..............................................................................
#### 0. SETTINGS — the only section you should need to edit ####
#..............................................................................

# (this exists() check only lets me test the script on fake data; leave it)
# use Z:/NCI_2026 unless PROJECT_DIR already points to a project folder (only my test copies do that);
# a PROJECT_DIR left over from another script can no longer send the run to the wrong folder
if (!exists("PROJECT_DIR") || !file.exists(file.path(PROJECT_DIR, "Data/RDS/pa_sf.rds"))) PROJECT_DIR <- "Z:/NCI_2026/"
setwd(PROJECT_DIR)

# --- Inputs -------------------------------------------------------------------
GARD_PATH        <- "Data/Ranges/REPTILES_GARD1.7/Gard_1_7_ranges.shp"
                     # TIP: Z: is a network drive. Reading an 858 MB shapefile
                     # over the network is slow; copying the REPTILES_GARD1.7
                     # folder to a local disk (e.g. C:/temp/) and pointing this
                     # path there can make the run several times faster.
IUCN_RANGE_DIR   <- "Data/Ranges/REPTILES_IUCN/"     # folder holding REPTILES*.shp
                                                     # (set to NA to skip IUCN ranges)
# Reptile Database files (.xlsx or .csv both work)
RDB_CHECKLIST_PATH <- "Data/Lists/List of Reptiles/The Reptile Database/reptile_checklist_2026_06.xlsx"
RDB_SYNONYM_PATH   <- "Data/Lists/List of Reptiles/reptile_synonyms_2023_04.csv"
# Reptile Database COUNTRY lists (one CSV per country, column 'sci_name').
# Used for (a) the border-spillover check and (b) the mapping-gap table.
# Names must be "RD_<Country>.csv"; set to NA to skip.
RDB_COUNTRY_LIST_DIR <- "Data/Lists/List of Reptiles/"
# Your earlier per-area GARD species lists for the 185 NCI areas (old
# script). Only used for a comparison printout; set to NA to skip.
OLD_PA_REFERENCE <- "Data/Lists/List of Reptiles/Reptiles_in_CA.csv"
# YOUR manual decisions for names no rule can resolve (species lumped after
# 2023, etc.) — same idea as mammal_manual_synonyms.csv. Columns:
#   source_name, sci_name_2026, note.  Rows with an empty sci_name_2026 are
#   ignored. Applied BEFORE every automatic pass. Missing file = skipped.
MANUAL_SYNONYMS_PATH <- "Data/Lists/List of Reptiles/reptile_manual_synonyms.csv"
RDB_SYN_ENCODING   <- "latin1"                       # only used if you give a .csv
RDS_DIR          <- "Data/RDS/"                      # same RDS layers global.R loads

# --- Outputs ------------------------------------------------------------------
OUT_DIR   <- "Data/Lists/List of Reptiles/output_v3/"
# IUCN download cache. Deliberately REPTILE-ONLY — the mammal summary records
# a bug where a shared helper silently reused BIRD files from a shared folder.
CACHE_DIR <- "Data/Lists/List of Reptiles/cache/iucn_api_v4/"

# --- Analysis settings --------------------------------------------------------
NCI_ISO2 <- c("CO", "EC", "PE", "BO", "MX")

# Equal Earth (EPSG:8857): an equal-area projection valid for the whole globe.
# Needed because range AREAS must be right everywhere (some species, e.g. the
# Common House Gecko, have ranges spanning several continents).
EQUAL_AREA_CRS <- "+proj=eqearth +datum=WGS84 +units=m +no_defs"

# RANGE-RESTRICTED THRESHOLD — measured, not borrowed (section 7b).
# External rule (KBA Guidelines, IUCN 2019, §2.5.1): restricted range =
# range <= the 25th percentile (lowest quartile) of the group's range sizes,
# never below 10,000 km2 and never above 50,000 km2.
# As for mammals, the quartile is taken over the species of the FIVE NCI
# COUNTRIES (each species' WHOLE global range size), not over the world.
THRESHOLD_POPULATION <- "country"   # "country" = the 5 countries (recommended,
                                    #  same as mammals); "pa" = NCI areas only
THRESHOLD_QUANTILE   <- 0.25
KBA_FLOOR_KM2        <- 10000
KBA_CAP_KM2          <- 50000
# Also measure the GLOBAL quartile over all ~10,900 GARD species (the strict
# KBA reading). Slow-ish (reads the whole GARD file in chunks), shown for
# context only. Set FALSE to skip.
COMPUTE_GLOBAL_GARD_Q1 <- TRUE

# RANGE CACHE: sections 2-3 (reading GARD + IUCN, ~25 min over Z:) are saved
# to this file the first time they succeed; later runs load it in seconds.
# DELETE the file (or set USE_RANGE_CACHE <- FALSE) if you change GARD_PATH,
# IUCN_RANGE_DIR, the NCI layers, or the IUCN presence/origin filters.
USE_RANGE_CACHE <- TRUE
RANGE_CACHE     <- "Data/Lists/List of Reptiles/cache/ranges_read_v4_extant_native.rds"   # new name = new filter (19 Nov); the v3 cache is left untouched

# Range-based endemism fallback: a species counts as endemic to one country
# if at least this share of its GARD range falls inside that country.
# (95%, not 100%, because coastlines in two different datasets never match
# perfectly — a coastal endemic would otherwise "leak" 0.3% into the sea.)
ENDEMIC_RANGE_SHARE <- 0.98   # calibrated on your data, Oct 2026 (see section 6 printout)

# IUCN range polygon filters (codes from the IUCN spatial-data standard)
#   presence: 1 Extant, 2 Probably Extant, 3 Possibly Extant, 4 Possibly Extinct
#   origin: 1 Native, 2 Reintroduced
# 19 Nov 2026: SAME RULE AS THE MAMMAL REPORT (scripts 18f/19): only extant (1)
# and native (1) parts of each IUCN range count, so every report has one Methods
# sentence. (Was c(1,2,3,4) / c(1,2).) A species whose map has no extant native
# part drops out of the IUCN set (it still counts in GARD richness).
IUCN_PRESENCE_KEEP <- c(1)
IUCN_ORIGIN_KEEP   <- c(1)

# WEGE (Weighted Endemism including Global Endangerment, Farooq et al. 2020).
# Computed for these layers (same choice as mammals).
WEGE_LAYERS <- c("pa", "programs", "potenciales")
# Extinction-probability weights (Farooq et al. 2020). Nov 2026 (Simon's review):
# exact Farooq version = every assessed species counts, sqrt(1/global range) x weight;
# Data Deficient = VU weight (as in the authors' package); NE species are left out.
EP_WEGE <- c(LC = 0.0009, NT = 0.0071, VU = 0.0513, EN = 0.4276, CR = 0.9688, DD = 0.0513)
WEGE_CATEGORIES <- c("CR", "EN", "VU", "NT", "LC", "DD")
WEGE_THREATENED <- c("CR", "EN", "VU")     # for the threatened-only comparison column

# v3.4 — GARD map corrections (see the header). Applied in section 7.
# (1) GARD presences of these species are kept only where the species' IUCN
#     map also touches the area (same layer, same area).
GARD_KEEP_ONLY_WHERE_IUCN <- c("Crocodylus acutus")
# (2) a GARD species whose concept was split by country: presences in the
#     listed countries are given the new name.
GARD_COUNTRY_RENAMES <- data.frame(
  from = "Phrynonax poecilonotus", to = "Phrynonax sexcarinatus",
  iso2 = c("CO", "EC", "PE", "BO"), stringsAsFactors = FALSE)

# IUCN considers an assessment due for update after 10 years.
ASSESSMENT_OUTDATED_YEARS <- 10
CURRENT_YEAR <- as.integer(format(Sys.Date(), "%Y"))

# IUCN API
RUN_IUCN_FETCH <- TRUE    # FALSE = only use what is already in the cache
# TRUE = stop at the end if any species could not be checked against IUCN
# (network errors). Leave FALSE while testing; set TRUE for the final run.
FINAL_RUN      <- FALSE
IUCN_SLEEP_SEC <- 0.5     # pause between API calls (be polite to IUCN)

# Also write a simplified range file for the future species-explorer tab
# (same idea as preprocess_mammal_species_ranges.R, but for free: the
# reptile ranges are already in memory here).
WRITE_SIMPLIFIED_RANGES <- TRUE
SIMPLIFY_TOL_M          <- 1000   # metres (~0.01 degrees, the mammal starting value).
                                  # Raise if the file is too big, lower if shapes look blocky.

sf::sf_use_s2(FALSE)   # same setting global.R uses
dir.create(OUT_DIR,   recursive = TRUE, showWarnings = FALSE)
dir.create(CACHE_DIR, recursive = TRUE, showWarnings = FALSE)

#..............................................................................
#### HELPERS (no need to edit) ####
#..............................................................................

# Writes a table as .parquet (what the dashboard reads) AND .csv (what you
# open in Excel to check by eye).
save_table <- function(df, name) {
  df <- as.data.frame(df)
  if (inherits(df, "sf")) df <- sf::st_drop_geometry(df)
  # list-columns can't go into a CSV — collapse them to "a; b; c" text
  for (col in names(df)) if (is.list(df[[col]]))
    df[[col]] <- vapply(df[[col]], function(v) paste(unlist(v), collapse = "; "), "")
  if (requireNamespace("arrow", quietly = TRUE))
    arrow::write_parquet(df, file.path(OUT_DIR, paste0(name, ".parquet")))
  data.table::fwrite(df, file.path(OUT_DIR, paste0(name, ".csv")))   # UTF-8
  tmsg("  wrote %s (%d rows)", name, nrow(df))
}

# Case-insensitive column finder: returns the real column name, or NA.
find_col <- function(df, candidates) {
  hit <- names(df)[tolower(names(df)) %in% tolower(candidates)]
  if (length(hit)) hit[1] else NA_character_
}

# Turns any name string into a clean "Genus species" binomial, or NA.
#   "ANOLIS (Dactyloa) aequatorialis WERNER 1894" -> "Anolis aequatorialis"
# Returns NA for trinomials ("Bothrops atrox asper"): cutting those to two
# words would make "Bothrops atrox" look like a synonym of Bothrops asper
# and silently rename a perfectly valid species.
SMALL_AUTHOR_WORDS <- c("de", "da", "del", "der", "van", "von", "du", "la", "le",
                        "in", "et", "and", "y", "e", "ex")
to_binomial <- function(x, allow_trinomial = FALSE) {
  x <- stringi::stri_trans_general(as.character(x), "Latin-ASCII")
  x <- gsub("\\([^)]*\\)", " ", x)          # drop (Subgenus) / (Author)
  x <- gsub("[^A-Za-z ]", " ", x)
  w <- strsplit(stringr::str_squish(x), " ", fixed = TRUE)
  vapply(w, function(v) {
    # "Ablabes Enicognathus flaviceps": a capitalised 2nd word is a subgenus
    # written without parentheses -> drop it (else "Ablabes enicognathus")
    if (length(v) >= 3 && grepl("^[A-Z][a-z]+$", v[2]) && grepl("^[a-z]", v[3])) v <- v[-2]
    if (length(v) < 2) return(NA_character_)
    if (!allow_trinomial && length(v) >= 3 &&
        grepl("^[a-z]{3,}$", v[3]) && !(v[3] %in% SMALL_AUTHOR_WORDS))
      return(NA_character_)                 # trinomial -> not usable
    paste0(toupper(substr(v[1], 1, 1)), tolower(substring(v[1], 2)), " ", tolower(v[2]))
  }, character(1))
}

title_family <- function(x) {
  x <- stringr::str_squish(as.character(x))
  ifelse(is.na(x) | x == "", NA_character_,
         paste0(toupper(substr(x, 1, 1)), tolower(substring(x, 2))))
}

paste_sorted <- function(x) paste(sort(unique(x[!is.na(x)])), collapse = "; ")
`%||%` <- function(a, b) if (is.null(a)) b else a

# Reads .xlsx (first sheet) or .csv
read_any <- function(path) {
  if (grepl("\\.xlsx?$", path, ignore.case = TRUE))
    as.data.frame(readxl::read_excel(path, sheet = 1))
  else as.data.frame(suppressWarnings(data.table::fread(path, encoding = "Latin-1")))   # copes with mixed encodings
}

# Different sources split some families differently. The family guard
# compares families AFTER translating these to Reptile Database usage.
# Built from the real mismatches between GARD/IUCN and RDB 2026 (Oct 2026).
# Only ONE-TO-ONE renamings are listed; families that RDB split into several
# (e.g. Lamprophiidae, Gymnophthalmidae/Alopoglossidae) are handled by genus.
FAMILY_ALIASES <- c(Dactyloidae = "Anolidae",
                    Dipsadidae = "Colubridae", Dipsadinae = "Colubridae", Natricidae = "Colubridae",
                    Pseudoxenodontidae = "Colubridae", Sibynophiidae = "Colubridae",
                    Calamariidae = "Colubridae", Grayiidae = "Colubridae", Colubroidae = "Colubridae",
                    Pareatidae = "Pareidae", Xenodermatidae = "Xenodermidae",
                    Trogonophiidae = "Trogonophidae", Bolyeridae = "Bolyeriidae",
                    Anniellidae = "Anguidae", Mabuyidae = "Scincidae",
                    Erycidae = "Boidae", Charinaidae = "Boidae", Sanziniidae = "Boidae",
                    Ungaliophiidae = "Boidae", Candoiidae = "Boidae", Calabariidae = "Boidae")
fam_std <- function(x) { x <- title_family(x); ifelse(x %in% names(FAMILY_ALIASES), FAMILY_ALIASES[x], x) }

# Same columns + same geometry column name, so pieces can be rbind()-ed
# (GeoPackages call the geometry column "geom", shapefiles "geometry").
std_sf <- function(x, cols = "sci_name") {
  out <- sf::st_sf(sf::st_drop_geometry(x)[, cols, drop = FALSE],
                   geometry = sf::st_geometry(x))
  out
}

# Reads EVERY row of the species in `raw_names` from a file — including the
# pieces of their ranges that lie far outside the study area. Without this,
# a species stored as several rows (very common in IUCN files, possible in
# GARD) would have its global range area underestimated, and could be
# wrongly labelled range-restricted or endemic. Batches keep the SQL short.
read_species_rows <- function(path, layer, name_col, raw_names, batch = 200) {
  raw_names <- unique(raw_names)
  chunks <- split(raw_names, ceiling(seq_along(raw_names) / batch))
  bind_rows(lapply(chunks, function(ch) {
    inlist <- paste0("'", gsub("'", "''", ch, fixed = TRUE), "'", collapse = ", ")
    sf::st_read(path, quiet = TRUE,
                query = sprintf('SELECT * FROM "%s" WHERE "%s" IN (%s)', layer, name_col, inlist))
  }))
}

#..............................................................................
#### 1. NCI SPATIAL LAYERS (the same objects global.R uses) ####
#..............................................................................
# Reusing the dashboard's own RDS layers guarantees the reptile area_codes
# match bird and mammal area_codes exactly (the fact that made the mammal
# integration easy — design doc §1).

LAYER_FILES <- c(country     = "countries_sf.rds",
                 pa          = "pa_sf.rds",
                 programs    = "programs_sf.rds",
                 potenciales = "potenciales_sf.rds",
                 wdpa        = "wdpa_sf.rds",
                 kba         = "kba_sf.rds")

nci <- lapply(names(LAYER_FILES), function(lid) {
  x <- readRDS(file.path(RDS_DIR, LAYER_FILES[[lid]]))
  if (!"area_code" %in% names(x)) stop("Layer ", lid, " has no area_code column")
  x <- sf::st_make_valid(x)
  x <- x[!sf::st_is_empty(x), ]
  sf::st_make_valid(sf::st_transform(x, EQUAL_AREA_CRS))   # repair AFTER projecting too
})
names(nci) <- names(LAYER_FILES)

for (lid in names(nci)) tmsg("layer %-11s %5d polygons", lid, nrow(nci[[lid]]))

# Country polygons -> ISO2 code (needed for the range-based endemism test).
# countries_sf stores names in Spanish in 'pais' (or 'norm_name'); match them
# without accents/case so "Perú"/"Peru"/"PERU" all work.
ctry <- nci$country
name_col <- if ("pais" %in% names(ctry)) "pais" else "norm_name"
ctry_key <- tolower(stringi::stri_trans_general(ctry[[name_col]], "Latin-ASCII"))
ISO2_BY_NAME <- c(colombia = "CO", ecuador = "EC", peru = "PE",
                  bolivia = "BO", mexico = "MX")
ctry$iso2 <- unname(ISO2_BY_NAME[ctry_key])
if (any(is.na(ctry$iso2))) {
  print(unique(ctry[[name_col]][is.na(ctry$iso2)]))
  stop("Could not map the country names above to ISO2 codes. ",
       "Add them to ISO2_BY_NAME in section 1.")
}
ctry_union <- ctry |> group_by(iso2) |> summarise(.groups = "drop")   # 1 row per country

# Study region = everything ANY layer covers, not just the 5 countries' land.
# WDPA/KBA include MARINE protected areas (e.g. Galapagos Marine Reserve,
# Malpelo); a pelagic sea snake whose range never touches land would be
# silently dropped by a land-only filter.
study_region <- sf::st_union(do.call(c, lapply(nci, function(x) sf::st_geometry(sf::st_union(x)))))

# Coarse rectangle in lat/lon, used to read ONLY the GARD/IUCN polygons near
# the study region straight from disk (instead of all ~11,000 species).
study_bbox_wkt <- sf::st_as_text(sf::st_as_sfc(sf::st_bbox(sf::st_transform(study_region, 4326))))

#..............................................................................
#### 2. GARD 1.7 RANGES (primary range layer) ####
#..............................................................................
# GARD = Global Assessment of Reptile Distributions. v1.7 (Caetano et al.
# 2022, Dryad doi:10.5061/dryad.9cnp5hqmb) is still the newest public release
# as of Oct 2026: 10,914 TERRESTRIAL species. Two consequences:
#   * sea turtles and sea snakes are NOT in GARD (they come from IUCN, §3);
#   * its taxonomy is the Reptile Database of ~2021, so every species split
#     or described since then is missing or sits under an older name (§4).

gard_layer <- sf::st_layers(GARD_PATH)$name[1]

if (USE_RANGE_CACHE && file.exists(RANGE_CACHE)) {
  rc <- readRDS(RANGE_CACHE)
  gard <- rc$gard; iucn_rng <- rc$iucn_rng; g_name <- rc$g_name
  tmsg("RANGE CACHE loaded (%s): %d GARD features, %d IUCN features — sections 2-3 skipped",
       RANGE_CACHE, nrow(gard), if (is.null(iucn_rng)) 0L else nrow(iucn_rng))
} else {

gard_raw <- sf::st_read(GARD_PATH, layer = gard_layer, wkt_filter = study_bbox_wkt, quiet = TRUE)
tmsg("GARD: %d features read inside the study bounding box", nrow(gard_raw))

g_name <- find_col(gard_raw, c("binomial", "Binomial", "sci_name"))
g_fam  <- find_col(gard_raw, c("family", "Family"))
g_grp  <- find_col(gard_raw, c("group", "Group"))
g_area <- find_col(gard_raw, c("area", "Area"))   # GARD's own range area (km2), for a sanity check
if (is.na(g_name)) stop("No species-name column found in GARD. Columns are: ",
                        paste(names(gard_raw), collapse = ", "))

# Exact test on the raw rows, then re-read ALL rows of those species (see
# read_species_rows() for why)
gard_raw <- sf::st_make_valid(gard_raw)
in_region <- lengths(sf::st_intersects(sf::st_transform(gard_raw, EQUAL_AREA_CRS), study_region)) > 0
gard_raw <- read_species_rows(GARD_PATH, gard_layer, g_name, gard_raw[[g_name]][in_region])

gard <- gard_raw |>
  transmute(gard_name  = to_binomial(.data[[g_name]], allow_trinomial = TRUE),
            gard_family = if (!is.na(g_fam)) title_family(.data[[g_fam]]) else NA_character_,
            gard_group  = if (!is.na(g_grp)) as.character(.data[[g_grp]]) else NA_character_,
            gard_area_field = if (!is.na(g_area)) as.numeric(.data[[g_area]]) else NA_real_) |>
  filter(!is.na(gard_name)) |>
  sf::st_make_valid() |>
  sf::st_transform(EQUAL_AREA_CRS) |>
  sf::st_make_valid()                     # repair AFTER projecting (dateline-crossing ranges)
rm(gard_raw)

tmsg("GARD: %d features / %d species intersect the NCI study region (all rows re-read)",
     nrow(gard), n_distinct(gard$gard_name))

#..............................................................................
#### 3. IUCN RANGES (parallel layer + the marine species GARD lacks) ####
#..............................................................................
# IUCN distributes reptiles as REPTILES.shp or REPTILES_PART1/2.shp.
# Only ASSESSED species have IUCN maps, so this layer is always smaller than
# GARD for the Neotropics — it is used (a) as a second, parallel richness
# number, like the mammal "both bases" table, and (b) to add species GARD
# cannot have (marine, and species assessed after GARD's taxonomy).

iucn_rng <- NULL
if (!is.na(IUCN_RANGE_DIR) && dir.exists(IUCN_RANGE_DIR)) {
  shp_files <- list.files(IUCN_RANGE_DIR, pattern = "\\.shp$", full.names = TRUE)
  tmsg("IUCN ranges: reading %d shapefile(s)", length(shp_files))
  iucn_rng <- lapply(shp_files, function(f) {
    lyr <- sf::st_layers(f)$name[1]
    x <- sf::st_read(f, wkt_filter = study_bbox_wkt, quiet = TRUE)
    nm <- find_col(x, c("sci_name", "binomial"))
    pr <- find_col(x, "presence"); og <- find_col(x, "origin")
    fm <- find_col(x, c("family", "family_nam"))
    mr <- find_col(x, "marine"); te <- find_col(x, c("terrestria", "terrestrial")); fw <- find_col(x, "freshwater")
    # only NATIVE/REINTRODUCED, extant polygons may qualify a species as
    # "in the region" (an introduced house-gecko polygon must not)
    x <- x[x[[pr]] %in% IUCN_PRESENCE_KEEP & x[[og]] %in% IUCN_ORIGIN_KEEP, ]
    hit <- lengths(sf::st_intersects(sf::st_transform(sf::st_make_valid(x), EQUAL_AREA_CRS),
                                     study_region)) > 0
    if (!any(hit)) return(NULL)
    x <- read_species_rows(f, lyr, nm, x[[nm]][hit])     # all rows, worldwide
    x |>
      filter(.data[[pr]] %in% IUCN_PRESENCE_KEEP, .data[[og]] %in% IUCN_ORIGIN_KEEP) |>
      transmute(iucn_name   = to_binomial(.data[[nm]]),
                iucn_family = if (!is.na(fm)) title_family(.data[[fm]]) else NA_character_,
                # IUCN's own habitat flags ("true"/"false" text in the shapefile)
                shp_marine     = if (!is.na(mr)) tolower(as.character(.data[[mr]])) == "true" else NA,
                shp_terrestrial = if (!is.na(te)) tolower(as.character(.data[[te]])) == "true" else NA,
                shp_freshwater = if (!is.na(fw)) tolower(as.character(.data[[fw]])) == "true" else NA)
  }) |> bind_rows() |>
    filter(!is.na(iucn_name)) |>
    sf::st_make_valid() |>
    sf::st_transform(EQUAL_AREA_CRS) |>
    sf::st_make_valid()                   # repair AFTER projecting (dateline-crossing ranges)
  tmsg("IUCN ranges: %d features / %d species intersect the NCI study region",
       nrow(iucn_rng), n_distinct(iucn_rng$iucn_name))
} else {
  message("IUCN range folder not found — continuing with GARD only. ",
          "Marine species (sea turtles, sea snakes) will be missing.")
}

dir.create(dirname(RANGE_CACHE), recursive = TRUE, showWarnings = FALSE)
saveRDS(list(gard = gard, iucn_rng = iucn_rng, g_name = g_name), RANGE_CACHE)
tmsg("RANGE CACHE saved to %s (next runs skip sections 2-3)", RANGE_CACHE)
}   # end of the "no cache" branch opened in section 2

#..............................................................................
#### 4. TAXONOMY: map every GARD and IUCN name to the Reptile Database 2026 ####
#..............................................................................
# Backbone = Reptile Database CHECKLIST (June 2026 release, 12,650 species).
# It plays the role MDD plays for mammals, and gives every species a family.
#
# The SYNONYM file you have is from April 2023. Its "current name" column is
# what RDB considered valid in 2023: 265 of those are no longer valid in the
# 2026 checklist (lumped, moved to another genus, re-spelled). So every 2023
# target is re-checked against 2026 ("chained"); targets that cannot be
# re-checked are flagged, never silently used.
#
# Matching passes (same design as the mammal crosswalk_names_v1.R):
#   1 exact           : name is a valid 2026 species -> keep. Runs FIRST, so a
#                       valid species can never be renamed as someone else's
#                       synonym (the "already-claimed" guard).
#   2 synonym         : 2023 synonym -> exactly one valid 2026 species.
#   3 synonym+family  : several possible species -> keep the one in the same
#                       family (the "same-family" guard). Still several ->
#                       "ambiguous", kept under its own name, for you.
#   4 epithet+family  : same species epithet, different genus, same family,
#                       unique, not already claimed (typical genus transfer
#                       after 2023, which the 2023 file cannot know).
#   else "unmatched"  : kept under its own name, listed for review.
#
# FAMILY GUARD DETAIL: "same family" means the candidate's 2026 family equals
# EITHER the family the source (GARD/IUCN) gives, OR the 2026 family of the
# source name's genus. Needed because sources split families differently:
# IUCN puts Anolis in Dactyloidae, RDB 2026 in Anolidae (see FAMILY_ALIASES).

ck_raw <- read_any(RDB_CHECKLIST_PATH)
c_sp  <- find_col(ck_raw, c("Species", "species"))
c_fam <- find_col(ck_raw, c("Family", "family"))
c_ord <- find_col(ck_raw, c("order", "Order"))
c_aut <- find_col(ck_raw, c("Author", "author"))
if (any(is.na(c(c_sp, c_fam)))) stop("Checklist needs 'Species' and 'Family' columns. Found: ",
                                     paste(names(ck_raw), collapse = ", "))

rdb <- data.frame(sci_name   = to_binomial(ck_raw[[c_sp]], allow_trinomial = TRUE),
                  rdb_family = title_family(ck_raw[[c_fam]]),
                  rdb_order  = if (!is.na(c_ord)) as.character(ck_raw[[c_ord]]) else NA_character_,
                  rdb_author = if (!is.na(c_aut)) as.character(ck_raw[[c_aut]]) else NA_character_,
                  stringsAsFactors = FALSE) |>
  filter(!is.na(sci_name)) |>
  distinct(sci_name, .keep_all = TRUE)
# Year the species was described = last 4-digit year in the author string
rdb$year_described <- vapply(stringr::str_extract_all(rdb$rdb_author, "\\b(17|18|19|20)\\d{2}\\b"),
                             function(v) if (length(v)) as.integer(tail(v, 1)) else NA_integer_, 1L)

rdb_accepted <- rdb$sci_name
fam_of_acc   <- setNames(rdb$rdb_family, rdb$sci_name)
genus_of     <- function(x) sub(" .*$", "", x)
epithet_of   <- function(x) sub("^\\S+ ", "", x)
genus_fam    <- rdb |> mutate(g = genus_of(sci_name)) |> distinct(g, .keep_all = TRUE)
fam_of_genus <- setNames(genus_fam$rdb_family, genus_fam$g)
acc_by_epi   <- split(rdb_accepted, epithet_of(rdb_accepted))
acc_by_fam   <- split(rdb_accepted, unname(fam_of_acc[rdb_accepted]))

# Two epithets that are the SAME name spelled differently: Latin gender
# changes when a species moves genus (Pelamis platura -> Hydrophis platurus)
# and spelling corrections (epinephalus -> epinephelus). Rule: same first 4
# letters and at most 2 letters different. This is the ONE place where
# spelling similarity is appropriate — it is never used to choose between
# two different species (the problem with the old v2 Jaro-Winkler step).
epi_close <- function(a, b) {
  substr(a, 1, 4) == substr(b, 1, 4) & stringdist::stringdist(a, b, method = "osa") <= 2
}
# Among candidate species, keep those whose epithet continues the source's
# (identical or a spelling/gender variant). Nomenclature rule: a name moves
# with its type specimen, so when an old name is now spread over several
# species, the one that kept the epithet is the name's continuation.
epithet_continuers <- function(src_name, cands) {
  if (!length(cands)) return(character(0))
  e <- epithet_of(src_name); ce <- epithet_of(cands)
  same <- cands[ce == e]
  if (length(same)) return(same)
  cands[epi_close(e, ce)]
}

tmsg("Reptile Database checklist: %d valid species, %d families; %d described 2021 or later",
     nrow(rdb), n_distinct(rdb$rdb_family), sum(rdb$year_described >= 2021, na.rm = TRUE))

# ---- 2023 synonyms, re-checked against 2026 ---------------------------------
syn_raw <- read_any(RDB_SYNONYM_PATH)
s_syn <- find_col(syn_raw, c("synonym", "Synonym"))
s_cur <- find_col(syn_raw, c("current name", "current.name", "current_name", "Current name"))
if (is.na(s_syn) || is.na(s_cur)) stop("Synonym file needs 'synonym' and 'current name' columns. Found: ",
                                       paste(names(syn_raw), collapse = ", "))

syn_tbl <- data.frame(syn_bin   = to_binomial(syn_raw[[s_syn]]),                       # trinomials -> NA (dropped)
                      current23 = to_binomial(syn_raw[[s_cur]], allow_trinomial = TRUE), # subspecies -> its species
                      stringsAsFactors = FALSE) |>
  filter(!is.na(syn_bin), !is.na(current23),
         # drop malformed entries (e.g. a stray "From l...") — real names have
         # a genus and an epithet of 3+ letters each
         grepl("^[A-Z][a-z]{2,} [a-z]{3,}$", syn_bin), grepl("^[A-Z][a-z]{2,} [a-z]{3,}$", current23)) |>
  distinct()

# Re-check each 2023 target in 2026: valid as is, or a unique genus transfer
# within the same family (epithet search), else NA = "target outdated".
targets23 <- unique(syn_tbl$current23)
chain_target <- function(t) {
  if (t %in% rdb_accepted) return(t)
  fam <- unname(fam_of_genus[genus_of(t)])
  if (is.na(fam)) return(NA_character_)
  pool <- acc_by_fam[[fam]]
  cand <- epithet_continuers(t, pool)                      # same family, same/close epithet
  if (length(cand) > 1) {                                  # prefer the same genus
    same_g <- cand[genus_of(cand) == genus_of(t)]
    if (length(same_g) == 1) cand <- same_g
  }
  if (length(cand) == 1) cand else NA_character_
}
target26 <- setNames(vapply(targets23, chain_target, ""), targets23)
syn_tbl$current26 <- unname(target26[syn_tbl$current23])
tmsg("2023 synonym file: %d rows; %d of %d target species still valid in 2026, %d re-mapped, %d outdated",
     nrow(syn_tbl), sum(targets23 %in% rdb_accepted), length(targets23),
     sum(!(targets23 %in% rdb_accepted) & !is.na(target26)), sum(is.na(target26)))

syn_split <- split(syn_tbl, syn_tbl$syn_bin)

# ---- manual synonyms (optional) ---------------------------------------------
manual_map <- character(0)
if (!is.na(MANUAL_SYNONYMS_PATH) && file.exists(MANUAL_SYNONYMS_PATH)) {
  ms <- read_any(MANUAL_SYNONYMS_PATH)
  ms <- ms[!is.na(ms$sci_name_2026) & nzchar(trimws(ms$sci_name_2026)), ]
  bad <- setdiff(trimws(ms$sci_name_2026), rdb_accepted)
  if (length(bad)) stop("These sci_name_2026 values in the manual synonyms file are not valid ",
                        "species in the 2026 checklist (typo?): ", paste(bad, collapse = ", "))
  manual_map <- setNames(trimws(ms$sci_name_2026), to_binomial(ms$source_name, allow_trinomial = TRUE))
  tmsg("Manual synonyms applied: %d", length(manual_map))
}

# v3.4: stem of a Latin epithet without its gender ending, for pass 3b.
# "vagus"/"vaga" -> "vag"; "niger"/"nigra"/"nigrum" -> "nig"; "brevis"/"breve" -> "brev"
gender_key <- function(e) sub("(rum|ra|er|us|um|a|is|e|os|on)$", "", e)

# ---- the crosswalk ----------------------------------------------------------
crosswalk_names <- function(src_names, src_families) {
  src <- data.frame(source_name = src_names, src_family = fam_std(src_families),
                    stringsAsFactors = FALSE) |>
    filter(!is.na(source_name), nzchar(source_name)) |>     # blank/unparseable names (e.g.
    distinct(source_name, .keep_all = TRUE)                 # subspecies) can't be matched
  exact_claimed <- src$source_name[src$source_name %in% rdb_accepted]

  res <- lapply(seq_len(nrow(src)), function(i) {
    nm <- src$source_name[i]
    ok_fams <- unique(na.omit(c(src$src_family[i], unname(fam_of_genus[genus_of(nm)]))))
    out <- function(sci, type, cands = character(0))
      data.frame(source_name = nm, sci_name = sci, match_type = type,
                 n_candidates = length(cands), candidates = paste(cands, collapse = " | "),
                 source_family = src$src_family[i],
                 rdb_family = unname(fam_of_acc[sci]), stringsAsFactors = FALSE)

    # pass 0 — your manual decisions win over everything
    if (nm %in% names(manual_map)) return(out(manual_map[[nm]], "manual"))

    # pass 1 — exact
    if (nm %in% rdb_accepted) return(out(nm, "exact"))

    # pass 2 / 3 — synonyms (2023), with targets re-checked in 2026
    rows <- syn_split[[nm]]; gone <- character(0)
    if (!is.null(rows)) {
      cands    <- unique(na.omit(rows$current26))
      outdated <- unique(rows$current23[is.na(rows$current26)])
      gone     <- if (length(outdated)) paste0(outdated, " [2023, gone]") else character(0)
      if (length(cands) == 1 && !length(outdated)) {
        type <- if (cands %in% exact_claimed) "synonym_merge" else "synonym"
        if (!(cands %in% rows$current23)) type <- paste0(type, "_chained")   # re-mapped 2023 -> 2026
        return(out(cands, type, cands))
      }
      if (length(cands) >= 1) {
        same_fam <- cands[unname(fam_of_acc[cands]) %in% ok_fams]
        if (length(same_fam) == 1)
          return(out(same_fam, if (same_fam %in% exact_claimed) "synonym_merge" else "synonym_family_guard",
                     c(cands, gone)))
        # tie-break: the candidate that keeps the epithet (see epithet_continuers)
        pool <- if (length(same_fam)) same_fam else cands
        cont <- epithet_continuers(nm, pool)
        if (length(cont) > 1 && sum(genus_of(cont) == genus_of(nm), na.rm = TRUE) == 1)   # several keep the epithet:
          cont <- cont[genus_of(cont) == genus_of(nm)]                    # prefer the same genus
        if (length(cont) == 1)
          return(out(cont, if (cont %in% exact_claimed) "synonym_merge" else "synonym_epithet_tiebreak",
                     c(cands, gone)))
        return(out(nm, "ambiguous", c(cands, gone)))
      }
      # Target gone in 2026 and no valid candidate: DON'T stop here — the
      # genus may have been merged into another (Morunasaurus -> Enyalioides).
      # Pass 4 below searches the source's own family for the same epithet.
    }
    genus_gone <- !is.null(rows) && length(gone) > 0

    # pass 3b (v3.4) — Latin gender ending, SAME genus. "Dipsas vaga" (IUCN)
    # and "Dipsas vagus" (Reptile Database) are one name: an adjective agrees
    # with the genus' gender (-us/-a/-um, -is/-e, -er/-ra/-rum). The spelling
    # rule of pass 4 misses these when the change touches the 4th letter.
    # Only used when exactly ONE valid species of the same genus differs from
    # the source by its ending alone.
    gk <- gender_key(epithet_of(nm))
    if (nchar(gk) >= 3) {
      same_g <- setdiff(rdb_accepted[genus_of(rdb_accepted) == genus_of(nm)], nm)
      gv <- same_g[gender_key(epithet_of(same_g)) == gk]
      if (length(gv) == 1)
        return(out(gv, if (gv %in% exact_claimed) "gender_variant_merge" else "gender_variant", gv))
    }

    # pass 4 — epithet within family (genus transfer), exact epithet first,
    # then a spelling/gender variant (e.g. Leposoma parietale -> ...parietalis)
    if (length(ok_fams)) {
      pool  <- setdiff(unlist(acc_by_fam[ok_fams], use.names = FALSE), nm)
      exact_e <- pool[epithet_of(pool) == epithet_of(nm)]
      fuzzy_e <- if (length(exact_e)) character(0) else pool[epi_close(epithet_of(nm), epithet_of(pool))]
      for (cs in list(list(exact_e, "epithet_in_family"), list(fuzzy_e, "epithet_in_family_fuzzy"))) {
        c1 <- cs[[1]]
        if (length(c1) > 1 && sum(genus_of(c1) == genus_of(nm), na.rm = TRUE) == 1)   # prefer the same genus
          c1 <- c1[genus_of(c1) == genus_of(nm)]                        # (typo in a GARD name)
        if (length(c1) == 1) {
          if (c1 %in% exact_claimed) return(out(nm, "epithet_rejected_claimed", c1))
          return(out(c1, if (genus_gone) paste0("genus_merged_", cs[[2]]) else cs[[2]], c1))
        }
        if (length(c1) > 1) return(out(nm, "ambiguous", c1))
      }
    }
    if (genus_gone) return(out(nm, "synonym_target_outdated", gone))   # probably lumped: check by hand
    out(nm, "unmatched")
  })
  bind_rows(res)
}

gard_names_df <- sf::st_drop_geometry(gard) |> distinct(gard_name, .keep_all = TRUE)
xw_gard <- crosswalk_names(gard_names_df$gard_name, gard_names_df$gard_family) |>
  mutate(source = "GARD")

xw_iucn <- if (!is.null(iucn_rng)) {
  iucn_names_df <- sf::st_drop_geometry(iucn_rng) |> distinct(iucn_name, .keep_all = TRUE)
  crosswalk_names(iucn_names_df$iucn_name, iucn_names_df$iucn_family) |> mutate(source = "IUCN_range")
} else NULL

xw_all <- bind_rows(xw_gard, xw_iucn)
message("\nCrosswalk result (READ the ambiguous / unmatched / merge / outdated rows in the CSV):")
print(table(xw_all$match_type, xw_all$source))

# Guard from the mammal handoff §4.2: if NOTHING resolved through a synonym,
# the synonym file was not read correctly (e.g. a renamed column) and every
# old name silently stayed old. That must stop the run, not pass quietly.
if (!any(grepl("^synonym", xw_all$match_type)))
  stop("Zero names resolved through the synonym file — check RDB_SYNONYM_PATH and its columns.")

# Possible SPLITS since GARD: a GARD name that is still valid, but for which
# the synonym file sends (part of) that old concept to OTHER valid species.
# GARD's polygon then probably also covers those daughter species, so its
# range is too big. Listed as "check", because the synonym file also contains
# misidentifications that look the same.
split_daughters <- syn_tbl |>
  filter(syn_bin %in% xw_gard$source_name[xw_gard$match_type == "exact"],
         !is.na(current26), current26 != syn_bin) |>
  group_by(sci_name = syn_bin) |>
  summarise(possible_split_daughters = paste_sorted(current26), .groups = "drop")
tmsg("GARD species with possible later splits (check): %d", nrow(split_daughters))

save_table(xw_all, "reptile_taxonomy_reconciliation")

# Taxonomy reference for the GBIF occurrence script: it must translate GBIF
# names with EXACTLY the same rules and files, or "predicted" (ranges) and
# "recorded" (GBIF) species lists would disagree just because of naming.
saveRDS(list(rdb = rdb, syn_tbl = syn_tbl, manual_map = manual_map,
             family_aliases = FAMILY_ALIASES, checklist = RDB_CHECKLIST_PATH,
             synonyms = RDB_SYNONYM_PATH, created = Sys.time()),
        file.path(OUT_DIR, "taxonomy_backbone.rds"))

# Attach accepted names to the polygons
gard$sci_name <- xw_gard$sci_name[match(gard$gard_name, xw_gard$source_name)]
if (!is.null(iucn_rng))
  iucn_rng$sci_name <- xw_iucn$sci_name[match(iucn_rng$iucn_name, xw_iucn$source_name)]

# ONE geometry per accepted species. Doing this BEFORE any intersection is
# what prevents mammal bug #8 (WEGE inflated by species split over several
# polygons, or by two GARD names merged into one species).
# Merges the pieces of ONE species, trying progressively stronger repairs.
# Last resort keeps the pieces as one multi-part shape without dissolving
# (overlaps between pieces are then counted twice in the area — rare, and
# named in the console so you know which species).
safe_union <- function(g, label = "") {
  tryCatch(sf::st_union(g), error = function(e1)
    tryCatch(sf::st_union(sf::st_make_valid(g)), error = function(e2)
      tryCatch(sf::st_union(sf::st_buffer(sf::st_make_valid(g), 0)), error = function(e3) {
        message("   [union fallback] ", label, ": pieces kept unmerged (", conditionMessage(e1), ")")
        sf::st_make_valid(sf::st_combine(g))
      })))
}

# Keep polygon parts only (repairs can leave stray lines/points) and make
# every geometry MULTIPOLYGON so pieces can be stacked with rbind().
to_mpoly <- function(g) {
  g <- suppressWarnings(tryCatch(sf::st_collection_extract(g, "POLYGON"), error = function(e) g))
  sf::st_cast(g, "MULTIPOLYGON")
}

# Area (km2) of the overlap between two shapes, with the same repair ladder
# as safe_union. Returns NA (and says which species) if nothing works, so a
# single broken range costs one value, not the whole run.
safe_inter_km2 <- function(a, b, label = "") {
  f <- function(a, b) sum(as.numeric(sf::st_area(suppressWarnings(sf::st_intersection(a, b))))) / 1e6
  tryCatch(f(a, b), error = function(e1)
    tryCatch(f(sf::st_make_valid(a), sf::st_make_valid(b)), error = function(e2)
      tryCatch(f(sf::st_buffer(sf::st_make_valid(a), 0), sf::st_buffer(sf::st_make_valid(b), 0)),
               error = function(e3) { message("   [overlap skipped] ", label, ": ", conditionMessage(e1)); NA_real_ })))
}

union_by_species <- function(x) {
  x <- std_sf(x)
  sf::st_geometry(x) <- to_mpoly(sf::st_geometry(x))
  multi <- x$sci_name %in% x$sci_name[duplicated(x$sci_name)]
  out <- x[!multi, ]
  if (any(multi)) {
    groups <- split(sf::st_geometry(x)[multi], x$sci_name[multi])
    merged <- sf::st_sf(sci_name = names(groups),
                        geometry = do.call(c, lapply(names(groups), function(nm)
                          to_mpoly(safe_union(groups[[nm]], nm)))),
                        crs = sf::st_crs(x))
    out <- rbind(out, merged)
  }
  out
}

gard_spp <- union_by_species(gard)
gard_spp$range_area_gard_km2 <- as.numeric(sf::st_area(gard_spp)) / 1e6
tmsg("GARD: %d accepted species after taxonomy", nrow(gard_spp))

# Sanity check: our Equal-Earth areas vs the 'area' field GARD ships with.
# They should agree closely (ratio ~1). A ratio near 1e6 or 1e-6 would mean
# a units mistake (m2 vs km2) somewhere — stop and tell Claude.
if (any(!is.na(gard$gard_area_field))) {
  chk <- sf::st_drop_geometry(gard) |> filter(gard_name == sci_name) |>
    group_by(sci_name) |> summarise(field = sum(gard_area_field), .groups = "drop") |>
    inner_join(sf::st_drop_geometry(gard_spp), by = "sci_name") |>
    filter(field > 0)
  message(sprintf("  [check] our range area / GARD 'area' field: median ratio %.3f (n=%d species; ~1.0 expected)",
                  median(chk$range_area_gard_km2 / chk$field), nrow(chk)))
}

iucn_spp <- NULL
if (!is.null(iucn_rng)) {
  iucn_spp <- union_by_species(iucn_rng)
  iucn_spp$range_area_iucn_km2 <- as.numeric(sf::st_area(iucn_spp)) / 1e6
  tmsg("IUCN ranges: %d accepted species after taxonomy", nrow(iucn_spp))
}
#..............................................................................
#### 5. IUCN RED LIST ATTRIBUTES (API v4 via rredlist >= 1.0.0) ####
#..............................................................................
# Replaces the old get_elevation_iucn_v1.R loop. Differences:
#   * only species in the 5 countries are queried (~2-3 thousand), not all
#     10,914 GARD species worldwide (the old loop, at 2 s/species, needed
#     6+ hours and mostly fetched species from other continents);
#   * every raw API answer is saved to CACHE_DIR, so re-runs are instant
#     and a parsing bug can be fixed WITHOUT downloading again;
#   * "not on the Red List" (HTTP 404) is cached; network errors are NOT, so
#     they get retried automatically next run;
#   * up to 3 spellings per species are tried: the IUCN-map spelling, the
#     current RDB name, then the GARD name.
#
# Needs your key in .Renviron as IUCN_REDLIST_KEY=xxxx (you already have it
# if the old script worked).

if (!exists("rl_species_fn"))
  rl_species_fn    <- function(genus, species) rredlist::rl_species(genus, species)
if (!exists("rl_assessment_fn"))
  rl_assessment_fn <- function(id) rredlist::rl_assessment(id)

cache_file_for <- function(name) file.path(CACHE_DIR, paste0(gsub(" ", "_", name), ".rds"))

# Gets one value out of the nested API answer whatever the parser did with
# it (x$description$en, x[["description.en"]], or a plain string).
get_en <- function(df, field = "description") {
  if (is.null(df) || length(df) == 0) return(character(0))
  if (is.data.frame(df)) {
    if (paste0(field, ".en") %in% names(df)) return(as.character(df[[paste0(field, ".en")]]))
    v <- df[[field]]
    if (is.data.frame(v) && "en" %in% names(v)) return(as.character(v$en))
    if (is.list(v)) return(vapply(v, function(z) if (is.list(z) && !is.null(z$en)) as.character(z$en) else as.character(z)[1], ""))
    return(as.character(v))
  }
  if (is.list(df) && !is.null(df[[field]])) {
    v <- df[[field]]
    return(as.character(if (is.list(v) && !is.null(v$en)) v$en else v))
  }
  character(0)
}
nz <- function(x, default = NA) if (is.null(x) || length(x) == 0) default else x[[1]]
# For single objects like population_trend = {description: {en: "Stable"}, code: "0"}
en_text <- function(v) {
  if (is.null(v) || length(v) == 0) return(NA_character_)
  if (is.list(v) && !is.null(v$description)) v <- v$description
  if (is.list(v) && !is.null(v$en)) v <- v$en
  if (is.list(v)) v <- unlist(v)
  if (!length(v)) NA_character_ else as.character(v[[1]])
}

fetch_iucn_raw <- function(name) {
  f <- cache_file_for(name)
  if (file.exists(f)) return(readRDS(f))
  if (!RUN_IUCN_FETCH) return(NULL)
  gs <- strsplit(name, " ", fixed = TRUE)[[1]]
  Sys.sleep(IUCN_SLEEP_SEC)
  sp <- tryCatch(rl_species_fn(gs[1], gs[2]), error = function(e) e)
  if (inherits(sp, "error")) {
    if (grepl("404|not found", conditionMessage(sp), ignore.case = TRUE)) {
      res <- list(query = name, found = FALSE)
      saveRDS(res, f); return(res)
    }
    message("   network/API error for ", name, " (will retry next run): ", conditionMessage(sp))
    return(NULL)
  }
  # choose the latest GLOBAL assessment (regional ones exist for some species)
  a_tbl <- sp$assessments
  if (is.null(a_tbl) || NROW(a_tbl) == 0) {
    res <- list(query = name, found = FALSE); saveRDS(res, f); return(res)
  }
  a_tbl <- as.data.frame(a_tbl)
  is_global <- if ("scopes" %in% names(a_tbl))
    vapply(a_tbl$scopes, function(s) any(get_en(s) == "Global") ||
             any(as.character(if (is.data.frame(s)) s$code else NA) == "1"), logical(1))
  else rep(TRUE, nrow(a_tbl))
  is_latest <- if ("latest" %in% names(a_tbl)) as.logical(a_tbl$latest) else rep(TRUE, nrow(a_tbl))
  pick <- which(is_global & is_latest)
  if (!length(pick)) pick <- which(is_latest)
  if (!length(pick)) pick <- 1
  a_id <- a_tbl$assessment_id[pick[1]]
  Sys.sleep(IUCN_SLEEP_SEC)
  a <- tryCatch(rl_assessment_fn(a_id), error = function(e) e)
  if (inherits(a, "error")) {
    message("   assessment download failed for ", name, " (will retry next run)")
    return(NULL)
  }
  res <- list(query = name, found = TRUE, species = sp, assessment = a)
  saveRDS(res, f)
  res
}

parse_iucn <- function(raw) {
  empty <- data.frame(iucn_found = FALSE, iucn_sci_name = NA_character_, category = NA_character_,
                      year_published = NA_integer_, possibly_extinct = NA, population_trend = NA_character_,
                      elev_min = NA_real_, elev_max = NA_real_, eoo_km2 = NA_real_, aoo_km2 = NA_real_,
                      systems = NA_character_, habitats = NA_character_, threats = NA_character_,
                      threat_codes = NA_character_, conservation_actions = NA_character_,
                      countries = NA_character_, n_countries = NA_integer_, iucn_family = NA_character_,
                      stringsAsFactors = FALSE)
  if (is.null(raw) || !isTRUE(raw$found)) return(empty)
  a <- raw$assessment; tx <- raw$species$taxon
  si <- a$supplementary_info

  # Countries: native, extant (incl. possibly extinct, see §0) locations.
  # Sub-national codes ("EC-W" = Galapagos) are cut back to the country
  # (mammal bug #3: counting them as extra countries hid ~103 endemics).
  loc <- a$locations
  ctry_codes <- character(0); region_codes <- character(0)
  if (!is.null(loc) && NROW(loc) > 0) {
    loc <- as.data.frame(loc)
    pres <- tolower(as.character(loc$presence)); orig <- tolower(as.character(loc$origin))
    ok <- (is.na(pres) | pres %in% c("extant", "probably extant", "possibly extant", "possibly extinct")) &
          (is.na(orig) | orig %in% c("native", "reintroduced"))
    codes <- toupper(sub("-.*$", "", as.character(loc$code[ok])))
    # IUCN v4 mixes ISO country codes (2 letters: CO, EC, MX) with regional
    # codes (3 letters: CLM = Colombia mainland, ECU, GAL = Galapagos, MXN,
    # MXE, VEN, BZN...). The regions repeat countries already listed, so
    # counting them made "CLM; CO" look like 2 countries and hid real
    # endemics (checked on your data: every assessed species has at least one
    # 2-letter code). Countries = 2-letter codes only; regions kept apart.
    ctry_codes <- sort(unique(codes[nchar(codes) == 2]))
    region_codes <- sort(unique(codes[nchar(codes) != 2]))
  }
  num <- function(x) suppressWarnings(as.numeric(nz(x)))

  data.frame(
    iucn_found        = TRUE,
    iucn_sci_name     = as.character(nz(tx$scientific_name, raw$query)),
    category          = as.character(nz(a$red_list_category$code)),
    year_published    = suppressWarnings(as.integer(nz(a$year_published))),
    possibly_extinct  = as.logical(nz(a$possibly_extinct)),
    population_trend  = en_text(a$population_trend),
    elev_min          = num(si$lower_elevation_limit),
    elev_max          = num(si$upper_elevation_limit),
    eoo_km2           = num(si$estimated_extent_of_occurence),   # IUCN spells it with one 'r' (mammal bug #2)
    aoo_km2           = num(si$estimated_area_of_occupancy),
    systems           = paste(get_en(a$systems), collapse = "; "),
    habitats          = paste(unique(get_en(a$habitats)), collapse = "; "),
    threats           = paste(unique(get_en(a$threats)), collapse = "; "),
    threat_codes      = paste(unique(as.character(if (is.data.frame(a$threats)) a$threats$code else NULL)), collapse = "; "),
    conservation_actions = paste(unique(get_en(a$conservation_actions)), collapse = "; "),
    countries         = paste(ctry_codes, collapse = "; "),
    iucn_regions      = paste(region_codes, collapse = "; "),
    n_countries       = length(ctry_codes),
    iucn_family       = title_family(nz(tx$family_name, NA)),
    stringsAsFactors  = FALSE
  )
}

# Which spellings to try for each accepted species
all_species <- sort(unique(c(gard_spp$sci_name, if (!is.null(iucn_spp)) iucn_spp$sci_name)))
alt_names <- bind_rows(
  if (!is.null(iucn_rng)) data.frame(sci_name = iucn_rng$sci_name, q = iucn_rng$iucn_name, prio = 1),
  data.frame(sci_name = all_species, q = all_species, prio = 2),
  data.frame(sci_name = gard$sci_name, q = gard$gard_name, prio = 3)
) |> distinct(sci_name, q, .keep_all = TRUE) |> arrange(sci_name, prio)

tmsg("IUCN: querying up to %d spellings for %d species (cached ones are instant)",
     nrow(alt_names), length(all_species))
iucn_rows <- vector("list", length(all_species)); names(iucn_rows) <- all_species
n_done <- 0
for (sp in all_species) {
  qs <- alt_names$q[alt_names$sci_name == sp]
  got <- NULL; used <- NA_character_; failed <- FALSE
  for (q in qs) {
    raw <- fetch_iucn_raw(q)
    if (is.null(raw)) failed <- TRUE                 # network error, not cached
    if (!is.null(raw) && isTRUE(raw$found)) { got <- raw; used <- q; break }
  }
  row <- parse_iucn(got); row$iucn_query_used <- used; row$sci_name <- sp
  # "not_on_red_list" only when IUCN positively answered "not found" for
  # EVERY spelling; one failed request makes it "lookup_failed" instead.
  row$iucn_status <- if (!is.null(got)) "assessed" else if (failed) "lookup_failed" else "not_on_red_list"
  iucn_rows[[sp]] <- row
  n_done <- n_done + 1
  if (n_done %% 100 == 0) tmsg("  IUCN %d / %d", n_done, length(all_species))
}
iucn_attr <- bind_rows(iucn_rows)

# Field-population audit AT FULL SCALE (mammal lesson: a 3-6 species probe
# wrongly suggested movement_patterns was empty). Read these percentages.
message("\nIUCN fields — % of FOUND species with a value:")
found <- iucn_attr[iucn_attr$iucn_found, ]
for (f in c("category", "year_published", "population_trend", "elev_min", "elev_max",
            "eoo_km2", "aoo_km2", "systems", "habitats", "threats", "countries"))
  message(sprintf("   %-18s %5.1f%%", f,
                  100 * mean(!is.na(found[[f]]) & found[[f]] != "")))
message(sprintf("   (%d of %d species found on the Red List)", nrow(found), nrow(iucn_attr)))

#..............................................................................
#### 6. SPECIES MASTER TABLE (one row per accepted species) ####
#..............................................................................

# --- 6a. Range-based endemism (the reptile improvement over mammals) -------
# For mammals, ~100-300 never-assessed species had NO endemic flag at all
# (design doc §4). For reptiles we can compute one from the GARD polygon:
# share of the species' WHOLE range lying inside each NCI country.
tmsg("Range-based endemism: intersecting %d GARD ranges with 5 countries", nrow(gard_spp))
pairs <- sf::st_intersects(gard_spp, ctry_union)
share_rows <- lapply(seq_len(nrow(gard_spp)), function(i) {
  js <- pairs[[i]]
  if (!length(js)) return(NULL)
  a_tot <- gard_spp$range_area_gard_km2[i]
  shares <- vapply(js, function(j)
    safe_inter_km2(sf::st_geometry(gard_spp)[i], sf::st_geometry(ctry_union)[j], gard_spp$sci_name[i]), numeric(1))
  data.frame(sci_name = gard_spp$sci_name[i], iso2 = ctry_union$iso2[js], share = shares / a_tot)
})
range_share <- bind_rows(share_rows) |> filter(!is.na(share))   # NA = overlap could not be computed
endemic_range_tbl <- if (nrow(range_share)) range_share |>
  group_by(sci_name) |>
  summarise(max_share = max(share), top_iso2 = iso2[which.max(share)], .groups = "drop") |>
  mutate(endemic_range = max_share >= ENDEMIC_RANGE_SHARE,
         endemic_range_country = ifelse(endemic_range, top_iso2, NA_character_)) else
  data.frame(sci_name = character(0), max_share = numeric(0), endemic_range = logical(0),
             endemic_range_country = character(0))

# --- 6b. Marine classification (classify, never delete — mammal bug #6) ----
# Handoff §4.6: for mammals, IUCN 'systems' was empty for most species and
# found 1 marine species where there were 28. So 'systems' is used LAST here:
#   1. explicit marine reptiles of the region (short, known list);
#   2. anything with a GARD map is non-marine BY DEFINITION (GARD = terrestrial
#      reptiles, incl. freshwater turtles and crocodiles);
#   3. only then IUCN 'systems' (for IUCN-only species);
#   4. otherwise NA = unknown (shown as unknown, never as "not marine").
# Sea turtles are "marine_coastal", not "marine_only": they NEST on beaches,
# so a coastal NCI reserve with a nesting beach genuinely protects them.
MARINE_COASTAL_FAMILIES <- c("Cheloniidae", "Dermochelyidae")
MARINE_COASTAL_SPECIES  <- c("Amblyrhynchus cristatus")   # Galapagos marine iguana
MARINE_ONLY_GENERA      <- c("Hydrophis")                 # pelagic sea snakes

classify_marine <- function(systems, family, sci_name, in_gard) {
  s <- tolower(ifelse(is.na(systems), "", systems))
  has_m <- grepl("marine", s); has_t <- grepl("terrestrial", s); has_f <- grepl("freshwater", s)
  dplyr::case_when(
    family %in% MARINE_COASTAL_FAMILIES | sci_name %in% MARINE_COASTAL_SPECIES ~ "marine_coastal",
    genus_of(sci_name) %in% MARINE_ONLY_GENERA                                ~ "marine_only",
    in_gard & has_f & !has_t                                                  ~ "freshwater",
    in_gard                                                                   ~ "terrestrial",
    has_m & !has_t & !has_f                                                   ~ "marine_only",
    has_m                                                                     ~ "marine_coastal",
    has_f & !has_t                                                            ~ "freshwater",
    has_t                                                                     ~ "terrestrial",
    TRUE                                                                      ~ NA_character_
  )
}

gard_info <- xw_all |> filter(source == "GARD") |>
  group_by(sci_name) |>
  summarise(gard_names = paste_sorted(source_name), gard_match = paste_sorted(match_type), .groups = "drop") |>
  # when several GARD names merge into one species, take group/family from
  # the GARD row whose name IS the accepted name (else the most common one),
  # not an arbitrary first row (it mislabelled Atractus roulei as Colubridae)
  left_join(sf::st_drop_geometry(gard) |>
              group_by(sci_name) |>
              arrange(desc(gard_name == sci_name), .by_group = TRUE) |>
              mutate(gard_family = if (any(gard_name == sci_name)) first(gard_family)
                                   else names(sort(table(gard_family), decreasing = TRUE))[1]) |>
              slice(1) |> ungroup() |>
              select(sci_name, group = gard_group, gard_family), by = "sci_name")

spp_master <- data.frame(sci_name = all_species, stringsAsFactors = FALSE) |>
  left_join(sf::st_drop_geometry(gard_spp), by = "sci_name") |>
  left_join(if (!is.null(iucn_spp)) sf::st_drop_geometry(iucn_spp)
            else data.frame(sci_name = character(0), range_area_iucn_km2 = numeric(0)),
            by = "sci_name") |>
  left_join(iucn_attr, by = "sci_name") |>
  left_join(endemic_range_tbl |> select(sci_name, endemic_range, endemic_range_country,
                                        max_country_share = max_share), by = "sci_name") |>
  left_join(gard_info, by = "sci_name") |>
  left_join(rdb |> select(sci_name, rdb_family, rdb_order, year_described), by = "sci_name") |>
  left_join(split_daughters, by = "sci_name") |>
  left_join(if (!is.null(iucn_rng)) sf::st_drop_geometry(iucn_rng) |> group_by(sci_name) |>
              summarise(shp_systems = paste(c(if (any(shp_marine %in% TRUE)) "Marine",
                                              if (any(shp_terrestrial %in% TRUE)) "Terrestrial",
                                              if (any(shp_freshwater %in% TRUE)) "Freshwater"), collapse = "; "),
                        .groups = "drop")
            else data.frame(sci_name = character(0), shp_systems = character(0)), by = "sci_name") |>
  mutate(
    in_rdb_2026  = sci_name %in% rdb_accepted,
    in_gard      = !is.na(range_area_gard_km2),
    in_iucn_map  = !is.na(range_area_iucn_km2),
    range_source = case_when(in_gard ~ "GARD", in_iucn_map ~ "IUCN_only", TRUE ~ NA_character_),
    family       = coalesce(rdb_family, fam_std(gard_family), fam_std(iucn_family)),
    # family as the range source names it (NOT translated to RDB 2026), for
    # figures that must stay comparable with Report No. 1 (Dipsadidae etc.)
    family_report = coalesce(gard_family, iucn_family, family),
    order        = rdb_order,

    # IUCN status — three different situations, never mixed (handoff §4.2):
    #   assessed          -> its real category (LR/* old codes translated)
    #   not_on_red_list   -> "NE" (IUCN answered "not found" for every spelling)
    #   lookup_failed     -> NA (network error; NOT evidence of anything)
    category = case_when(iucn_status == "assessed" ~ category,
                         iucn_status == "not_on_red_list" ~ "NE",
                         TRUE ~ NA_character_),
    category = recode(category, "LR/lc" = "LC", "LR/nt" = "NT", "LR/cd" = "NT"),
    threatened = category %in% c("CR", "EN", "VU"),
    assessment_age_yr   = CURRENT_YEAR - year_published,
    assessment_outdated = !is.na(assessment_age_yr) & assessment_age_yr > ASSESSMENT_OUTDATED_YEARS,

    # Endemism: IUCN country list first (exactly one country, and it is an
    # NCI country); if not assessed, the GARD range test (§6a).
    endemic_iucn = ifelse(iucn_status %in% "assessed" & !is.na(n_countries) & n_countries > 0,
                          n_countries == 1 & countries %in% NCI_ISO2, NA),
    endemic        = coalesce(endemic_iucn, endemic_range),
    endemic_source = case_when(!is.na(endemic_iucn)  ~ "IUCN countries",
                               !is.na(endemic_range) ~ "GARD range >= 95% in one country",
                               TRUE                  ~ "unknown"),
    endemic_country = case_when(endemic_iucn %in% TRUE ~ countries,
                                is.na(endemic_iucn) & endemic_range %in% TRUE ~ endemic_range_country,
                                TRUE ~ NA_character_),

    # habitat systems: IUCN shapefile flags first (complete for mapped
    # species), the API text only where the shapefile has nothing
    systems_used   = coalesce(na_if(shp_systems, ""), na_if(systems, "")),
    marine_class   = classify_marine(systems_used, family, sci_name, in_gard),
    # Extinct species (e.g. Galapagos tortoises Chelonoidis abingdonii and
    # C. niger are still drawn in GARD) stay in this table but are removed
    # from every richness count (section 7).
    extinct        = category %in% c("EX", "EW"),
    is_marine_only = marine_class == "marine_only",

    range_area_km2 = coalesce(range_area_gard_km2, range_area_iucn_km2),
    ep_wege = ifelse(category %in% WEGE_CATEGORIES, unname(EP_WEGE[category]), NA_real_)
  ) |>
  select(-rdb_family, -rdb_order, -gard_family)
message(sprintf("Families: %d (Reptile Database 2026) vs %d (as named by GARD/IUCN, Report No. 1 style)",
                n_distinct(spp_master$family, na.rm = TRUE), n_distinct(spp_master$family_report, na.rm = TRUE)))

# Cross-check: where BOTH endemism methods exist, how often do they agree?
# High agreement = the range fallback is trustworthy for unassessed species.
both <- spp_master |> filter(!is.na(endemic_iucn), !is.na(endemic_range))
message("\nEndemism check, species with BOTH an IUCN and a range-based answer:")
print(table(IUCN = both$endemic_iucn, GARD_range = both$endemic_range))
message("Calibration of ENDEMIC_RANGE_SHARE (IUCN answer taken as truth, assessed species only):")
for (t in c(0.90, 0.95, 0.98, 0.99, 0.999)) {
  r <- both$max_country_share >= t
  message(sprintf("   share >= %.3f: agree %.1f%%  false-yes %d  false-no %d%s", t,
                  100 * mean(r == both$endemic_iucn), sum(r & !both$endemic_iucn),
                  sum(!r & both$endemic_iucn), if (isTRUE(all.equal(t, ENDEMIC_RANGE_SHARE))) "   <- used" else ""))
}
lumped <- spp_master |> filter(!is.na(gard_names), lengths(strsplit(gard_names, "; ")) >= 3)
if (nrow(lumped)) {
  message("\nSpecies that RDB 2026 lumps from 3+ GARD names (threat status may be understated — IUCN may still")
  message("assess the old units separately, e.g. Galapagos tortoises):")
  print(lumped[, c("sci_name", "category", "gard_names")])
}

message("\nIUCN status / category (all study-region species):")
print(table(status = spp_master$iucn_status, category = spp_master$category, useNA = "ifany"))
message("\nMarine classes:"); print(table(spp_master$marine_class, useNA = "ifany"))
message(sprintf("\nSpecies not valid in RDB 2026 (unmatched/ambiguous names kept as-is): %d",
                sum(!spp_master$in_rdb_2026)))
message(sprintf("Species described 2021 or later that DO have a range map here: %d",
                sum(spp_master$year_described >= 2021, na.rm = TRUE)))

# READ THESE NAMES (mammal lesson: bugs were found by reading rows, not rates).
iucn_only <- spp_master |> filter(range_source == "IUCN_only")
message(sprintf("\n%d species have an IUCN map but no GARD map. First 40:", nrow(iucn_only)))
print(head(iucn_only[, c("sci_name", "family", "category", "marine_class", "year_described")], 40))

#..............................................................................
#### 7. WHICH SPECIES ARE IN WHICH AREA (all 6 layers, both range layers) ####
#..............................................................................
# basis "gard"     : GARD polygons only
# basis "iucn"     : IUCN polygons only (parallel number, like mammals' IUCN-led)
# basis "combined" : GARD + species that only IUCN maps (marine, recently
#                    described). THIS is the dashboard's primary number.
# Pick ONE basis per dashboard view and label it (handoff §3).

species_in_layer <- function(spp_sf, lid, basis) {
  poly <- nci[[lid]]
  hits <- sf::st_intersects(spp_sf, poly)
  if (!sum(lengths(hits))) return(NULL)
  data.frame(layer = lid, basis = basis,
             area_code = poly$area_code[unlist(hits)],
             sci_name  = rep(spp_sf$sci_name, lengths(hits)),
             stringsAsFactors = FALSE)
}

# --- 20 Nov 2026 (user decision): Red List assessed but NO IUCN map ----------
# The IUCN basis drives every Red List measure (threatened, Red List mix, trends,
# range-restricted, WEGE). Some assessed species have no IUCN map at all - mainly
# turtles and tortoises assessed in 1996 (e.g. Chelonoidis denticulatus,
# Podocnemis unifilis). For THESE ONLY, their GARD map stands in on the IUCN basis.
# A species whose IUCN map exists but misses the NCI areas is NOT replaced (that
# is a real disagreement between the maps, and IUCN decides).
IUCN_FALLBACK_TO_GARD <- TRUE
gard_fallback <- character(0)
if (IUCN_FALLBACK_TO_GARD && !is.null(iucn_spp)) {
  gard_fallback <- spp_master$sci_name[spp_master$category %in% WEGE_CATEGORIES &
                                       !spp_master$in_iucn_map & spp_master$in_gard &
                                       !(spp_master$extinct %in% TRUE)]
  if (length(gard_fallback)) {
    fb <- gard_spp[gard_spp$sci_name %in% gard_fallback, ]
    fb <- sf::st_sf(sci_name = fb$sci_name, range_area_iucn_km2 = fb$range_area_gard_km2,
                    geometry = sf::st_geometry(fb))
    iucn_spp <- rbind(sf::st_sf(sci_name = iucn_spp$sci_name,
                                range_area_iucn_km2 = iucn_spp$range_area_iucn_km2,
                                geometry = sf::st_geometry(iucn_spp)), fb)
    i_fb <- match(gard_fallback, spp_master$sci_name)
    spp_master$range_area_iucn_km2[i_fb] <- spp_master$range_area_gard_km2[i_fb]
    message(sprintf("\nAssessed species with no IUCN map: their GARD map is used on the IUCN basis (%d species):",
                    length(gard_fallback)))
    print(spp_master[i_fb, c("sci_name", "family_report", "category")], row.names = FALSE)
  }
}
spp_master$iucn_map_from_gard <- spp_master$sci_name %in% gard_fallback

presence_long <- list()
for (lid in names(nci)) {
  presence_long[[paste(lid, "gard")]] <- species_in_layer(gard_spp, lid, "gard")
  if (!is.null(iucn_spp))
    presence_long[[paste(lid, "iucn")]] <- species_in_layer(iucn_spp, lid, "iucn")
  tmsg("  presence: layer %s done", lid)
}
presence_long <- bind_rows(presence_long) |> distinct()

iucn_only_names <- spp_master$sci_name[spp_master$range_source %in% "IUCN_only"]
presence_long <- bind_rows(
  presence_long,
  presence_long |> filter(basis == "gard") |> mutate(basis = "combined"),
  presence_long |> filter(basis == "iucn", sci_name %in% iucn_only_names) |> mutate(basis = "combined")
) |> distinct()

# --- Extinct species never count towards richness ---------------------------
extinct_names <- spp_master$sci_name[spp_master$extinct]
if (length(extinct_names)) {
  message("Removed from all richness counts (IUCN EX/EW): ", paste(extinct_names, collapse = ", "))
  presence_long <- presence_long |> filter(!sci_name %in% extinct_names)
}

# --- Country-consistency check with the Reptile Database country lists --------
# GARD polygons are coarse; near borders they often spill a few km into the
# neighbouring country (e.g. Panamanian Anolis into Colombian border areas,
# US species into northern Mexico). If the Reptile Database does NOT list a
# species for the country an area lies in, the presence is flagged
# (listed_in_country = FALSE). Nothing is deleted: richness keeps GARD's
# answer, and n_not_country_listed tells you how many species per area rest
# on this kind of doubtful overlap.
rd_pairs <- NULL
if (!is.na(RDB_COUNTRY_LIST_DIR)) {
  rd_files <- list.files(RDB_COUNTRY_LIST_DIR, pattern = "^RD_.*\\.csv$", full.names = TRUE)
  if (length(rd_files)) {
    rd_raw <- bind_rows(lapply(rd_files, function(f) {
      x <- read_any(f)
      data.frame(name = to_binomial(x[[find_col(x, c("sci_name", "species", "Species"))]]),
                 iso2 = unname(ISO2_BY_NAME[tolower(stringi::stri_trans_general(
                          sub("^RD_(.*)\\.csv$", "\\1", basename(f)), "Latin-ASCII"))]),
                 stringsAsFactors = FALSE)
    })) |> filter(!is.na(name), !is.na(iso2)) |> distinct()
    rd_xw <- crosswalk_names(unique(rd_raw$name), unname(fam_of_genus[genus_of(unique(rd_raw$name))]))
    rd_pairs <- rd_raw |> mutate(sci_name = rd_xw$sci_name[match(name, rd_xw$source_name)]) |>
      distinct(sci_name, iso2)
    tmsg("Reptile Database country lists: %d species x country pairs (%s)",
         nrow(rd_pairs), paste(sort(unique(rd_pairs$iso2)), collapse = ", "))
  }
}

area_iso <- bind_rows(lapply(names(nci), function(lid) {
  p <- nci[[lid]]
  key <- if (lid == "country") ctry$iso2[match(p$area_code, ctry$area_code)] else if ("pais" %in% names(p))
    unname(ISO2_BY_NAME[tolower(stringi::stri_trans_general(p$pais, "Latin-ASCII"))]) else NA_character_
  data.frame(layer = lid, area_code = p$area_code, area_iso2 = key, stringsAsFactors = FALSE)
})) |> distinct(layer, area_code, .keep_all = TRUE)

if (!is.null(rd_pairs)) {
  presence_long <- presence_long |>
    left_join(area_iso |> rename(area_iso2_tmp = area_iso2), by = c("layer", "area_code")) |>
    rename(area_iso2 = area_iso2_tmp) |>
    mutate(listed_in_country = ifelse(is.na(area_iso2) | !(area_iso2 %in% rd_pairs$iso2), NA,
                                      paste(sci_name, area_iso2) %in% paste(rd_pairs$sci_name, rd_pairs$iso2))) |>
    rename(area_country = area_iso2)        # kept: "species per country" figure
  sp <- presence_long |> filter(basis == "combined", layer == "pa", listed_in_country %in% FALSE) |>
    distinct(sci_name)
  message(sprintf(paste0("  [check] NCI areas: %d species have at least one presence in an area whose country's ",
                         "Reptile Database list does not include them (border spill-over or split). First 25:"),
                  nrow(sp)))
  print(head(sp$sci_name, 25))
} else {
  presence_long <- presence_long |> left_join(area_iso, by = c("layer", "area_code")) |>
    rename(area_country = area_iso2)
  presence_long$listed_in_country <- NA
}

# --- v3.4: GARD map corrections (settings in section 0) ------------------------
n0 <- nrow(presence_long)
for (sp in intersect(GARD_KEEP_ONLY_WHERE_IUCN, presence_long$sci_name)) {
  iu <- presence_long |> filter(basis == "iucn", sci_name == sp) |> distinct(layer, area_code)
  drop <- presence_long$sci_name == sp & presence_long$basis %in% c("gard", "combined") &
          !paste(presence_long$layer, presence_long$area_code) %in% paste(iu$layer, iu$area_code)
  message(sprintf("  [v3.4] %s: %d GARD presences outside its IUCN map removed (%d of them in NCI areas)",
                  sp, sum(drop & presence_long$basis == "gard"),
                  sum(drop & presence_long$basis == "gard" & presence_long$layer == "pa")))
  presence_long <- presence_long[!drop, ]
}
if (nrow(GARD_COUNTRY_RENAMES)) {
  for (k in seq_len(nrow(GARD_COUNTRY_RENAMES))) {
    i <- which(presence_long$sci_name == GARD_COUNTRY_RENAMES$from[k] &
               presence_long$basis %in% c("gard", "combined") &
               presence_long$area_country %in% GARD_COUNTRY_RENAMES$iso2[k])
    presence_long$sci_name[i] <- GARD_COUNTRY_RENAMES$to[k]
    if (length(i)) message(sprintf("  [v3.4] %s -> %s in %s: %d presences renamed",
                                   GARD_COUNTRY_RENAMES$from[k], GARD_COUNTRY_RENAMES$to[k],
                                   GARD_COUNTRY_RENAMES$iso2[k], length(i)))
  }
  if (!is.null(rd_pairs))
    presence_long <- presence_long |>
      mutate(listed_in_country = ifelse(sci_name %in% GARD_COUNTRY_RENAMES$to & !is.na(area_country) &
                                          area_country %in% rd_pairs$iso2,
                                        paste(sci_name, area_country) %in% paste(rd_pairs$sci_name, rd_pairs$iso2),
                                        listed_in_country))
  presence_long <- presence_long |> distinct(layer, basis, area_code, sci_name, .keep_all = TRUE)
}
message(sprintf("  [v3.4] presence table: %d -> %d rows", n0, nrow(presence_long)))

# Species with no presence in ANY area (e.g. only an introduced polygon reached
# the region) are dropped from the species table (extinct ones are kept).
no_pres <- setdiff(spp_master$sci_name[!spp_master$extinct], presence_long$sci_name)
if (length(no_pres)) {
  message("Not present in any area, dropped from the species table: ", paste(no_pres, collapse = ", "))
  spp_master <- spp_master |> filter(!sci_name %in% no_pres)
}

save_table(presence_long, "reptile_species_by_area_long")   # feeds the future species explorer

# --- Mapping gap: species of the 5 countries that have NO range map -----------
# These cannot appear in ANY area count, so every richness figure is a floor.
# Most are species described or split off after GARD's taxonomy (~2021),
# e.g. new Atractus snakes, or Bothriechis/Holcosus species elevated from a
# wider parent species — whose old GARD polygon then covers them unnamed.
if (!is.null(rd_pairs)) {
  gap <- rd_pairs |> filter(!sci_name %in% spp_master$sci_name) |>
    group_by(sci_name) |> summarise(countries = paste(sort(unique(iso2)), collapse = "; "), .groups = "drop") |>
    left_join(rdb |> select(sci_name, family = rdb_family, year_described), by = "sci_name") |>
    mutate(period = cut(year_described, c(0, 2000, 2015, 2020, 2100),
                        labels = c("before 2001", "2001-2015", "2016-2020", "2021 or later")))
  # Does a map exist ELSEWHERE? (GARD/IUCN attribute tables, all species)
  global_names <- character(0)
  gdbf <- sub("\\.shp$", ".dbf", GARD_PATH, ignore.case = TRUE)
  if (file.exists(gdbf)) {
    ga <- as.data.frame(sf::st_read(gdbf, quiet = TRUE))
    gn <- to_binomial(ga[[g_name]], TRUE); ok <- !is.na(gn)
    global_names <- c(global_names, crosswalk_names(gn[ok], ga[[find_col(ga, "family")]][ok])$sci_name)
  }
  if (!is.na(IUCN_RANGE_DIR)) for (idbf in list.files(IUCN_RANGE_DIR, pattern = "\\.dbf$", full.names = TRUE)) {
    ia <- as.data.frame(sf::st_read(idbf, quiet = TRUE)) |> distinct(sci_name, family) |>
      mutate(bn = to_binomial(sci_name)) |> filter(!is.na(bn))
    global_names <- c(global_names, crosswalk_names(ia$bn, ia$family)$sci_name)
  }
  gap <- gap |> mutate(gap_type = ifelse(sci_name %in% global_names,
                                         "map exists but misses the 5 countries (border or introduced)",
                                         "no range map anywhere"))
  message(sprintf("\nMAPPING GAP: %d of %d Reptile-Database species of the 5 countries (%.0f%%) have no range map here.",
                  nrow(gap), n_distinct(rd_pairs$sci_name), 100 * nrow(gap) / n_distinct(rd_pairs$sci_name)))
  print(table(gap$gap_type, gap$period, useNA = "ifany"))
  save_table(gap, "rdb_species_without_range_map")
}

#..............................................................................
#### 7b. RANGE-RESTRICTED THRESHOLD — measured from the data ####
#..............................................................................
# Rule (KBA Guidelines, IUCN 2019, §2.5.1): restricted range = range size at
# or below the 25th percentile of the group's range sizes, floor 10,000 km2,
# cap 50,000 km2. The mammal 20,000 km2 came from the same idea (lowest AOH
# quartile of the 5-country mammals).
#
# What is measured: each species' WHOLE (global) range area — not the part
# inside the country — over the species of THRESHOLD_POPULATION, excluding
# marine-only species (as mammals excluded marine species from AOH).
#
# NOT comparable across taxa: mammals = AOH (habitat only), reptiles = range
# polygon (includes unsuitable habitat, so always larger). Each threshold is
# only valid within its own taxon. Say so in the dashboard tooltip.

# 18 Nov 2026 - FULL RULE (user decision, same as mammals): GARD (+ IUCN-only species) for richness and
# "what lives where"; IUCN ranges for everything tied to a Red List status or an IUCN threshold:
# threatened counts, WEGE, range rarity and range-restricted species. So the quartile is now measured
# on the IUCN range sizes of the species whose IUCN range touches the layer; the old GARD/combined
# quartile is kept in the threshold table for comparison only.
range_pop <- function(lid, basis = "iucn", col = "range_area_iucn_km2") {
  sp <- unique(presence_long$sci_name[presence_long$basis == basis & presence_long$layer == lid])
  v <- spp_master |> filter(sci_name %in% sp, !(is_marine_only %in% TRUE)) |> pull(all_of(col))
  v[!is.na(v)]
}
q_of <- function(v) if (length(v)) unname(quantile(v, THRESHOLD_QUANTILE, type = 7)) else NA_real_

pop_country <- range_pop("country"); pop_pa <- range_pop("pa")
q1_country  <- q_of(pop_country);    q1_pa  <- q_of(pop_pa)
q1_country_gard <- q_of(range_pop("country", "combined", "range_area_km2"))     # old basis, comparison only

q1_global <- NA_real_
if (COMPUTE_GLOBAL_GARD_Q1) {
  # Fast path: GARD ships each species' range area (km2) in its attribute
  # table; your v3 run showed it matches our own areas exactly (ratio 1.000).
  # Reading only the .dbf takes seconds instead of re-reading 850 MB.
  dbf <- sub("\\.shp$", ".dbf", GARD_PATH, ignore.case = TRUE)
  att <- if (file.exists(dbf)) tryCatch(as.data.frame(sf::st_read(dbf, quiet = TRUE)), error = function(e) NULL)
  a_col <- if (!is.null(att)) find_col(att, c("area", "Area")) else NA
  if (!is.na(a_col)) {
    glob <- data.frame(nm = att[[g_name]], a = as.numeric(att[[a_col]])) |>
      group_by(nm) |> summarise(a = sum(a), .groups = "drop")
  } else {
  # Slow path: read the whole GARD file 2,000 features at a time.
  n_feat <- sf::st_layers(GARD_PATH)$features[sf::st_layers(GARD_PATH)$name == gard_layer]
  glob <- lapply(seq(0, n_feat - 1, by = 2000), function(off) {
    # FID ranges (not LIMIT/OFFSET) — works for both .shp and .gpkg
    x <- sf::st_read(GARD_PATH, quiet = TRUE,
                     query = sprintf('SELECT * FROM "%s" WHERE FID >= %d AND FID < %d',
                                     gard_layer, off, off + 2000))
    data.frame(nm = x[[g_name]],
               a  = as.numeric(sf::st_area(sf::st_transform(sf::st_make_valid(x), EQUAL_AREA_CRS))) / 1e6)
  }) |> bind_rows() |> group_by(nm) |> summarise(a = sum(a), .groups = "drop")
  }
  q1_global <- q_of(glob$a)
  tmsg("Global GARD range sizes measured for %d species", nrow(glob))
}

q1_used <- switch(THRESHOLD_POPULATION, country = q1_country, pa = q1_pa)
RANGE_THRESHOLD_KM2 <- min(max(q1_used, KBA_FLOOR_KM2), KBA_CAP_KM2)
threshold_rule <- if (q1_used < KBA_FLOOR_KM2) "KBA floor (quartile below 10,000 km2)" else
                  if (q1_used > KBA_CAP_KM2)   "KBA cap (quartile above 50,000 km2)" else
                  "measured lowest quartile"

threshold_tbl <- data.frame(
  population = c("5 NCI countries (IUCN ranges)", "NCI protected areas (IUCN ranges)", "World (all GARD species, context)",
                 "5 NCI countries (GARD ranges, old basis)"),
  n_species  = c(length(pop_country), length(pop_pa), if (COMPUTE_GLOBAL_GARD_Q1) nrow(glob) else NA,
                 length(range_pop("country", "combined", "range_area_km2"))),
  q25_km2    = round(c(q1_country, q1_pa, q1_global, q1_country_gard)),
  median_km2 = round(c(median(pop_country), median(pop_pa),
                       if (COMPUTE_GLOBAL_GARD_Q1) median(glob$a) else NA, median(range_pop("country", "combined", "range_area_km2")))),
  used       = c(THRESHOLD_POPULATION == "country", THRESHOLD_POPULATION == "pa", FALSE, FALSE))
message("\n=== RANGE-RESTRICTED THRESHOLD ===")
print(threshold_tbl)
message(sprintf("THRESHOLD USED: %s km2  (%s)", format(round(RANGE_THRESHOLD_KM2), big.mark = ","), threshold_rule))
save_table(cbind(threshold_tbl, threshold_used_km2 = round(RANGE_THRESHOLD_KM2), rule = threshold_rule),
           "range_threshold_reptiles")

# range-restricted = IUCN range <= threshold (NA = no IUCN range: cannot be classified, as for mammals)
RANGE_THRESHOLD_GARD_OLD_KM2 <- min(max(q1_country_gard, KBA_FLOOR_KM2), KBA_CAP_KM2)
spp_master <- spp_master |>
  mutate(range_restricted = ifelse(is.na(range_area_iucn_km2) | is_marine_only %in% TRUE, NA,
                                   range_area_iucn_km2 <= RANGE_THRESHOLD_KM2),
         range_restricted_gard_old = ifelse(is.na(range_area_km2) | is_marine_only %in% TRUE, NA,
                                            range_area_km2 <= RANGE_THRESHOLD_GARD_OLD_KM2))

# Who are the range-restricted species? (mammals: Rodentia 66%, Thomasomys 23)
rr_pa <- spp_master |> filter(range_restricted %in% TRUE,
                              sci_name %in% presence_long$sci_name[presence_long$layer == "pa" &
                                                                   presence_long$basis == "iucn"])
rr_pa_old <- spp_master |> filter(range_restricted_gard_old %in% TRUE,
                                  sci_name %in% presence_long$sci_name[presence_long$layer == "pa" & presence_long$basis == "combined"])
message(sprintf("\nRange-restricted species in NCI areas (IUCN range <= %s km2, IUCN range touches an NCI area): %d (old GARD basis, %s km2: %d). By family / genus:",
                format(round(RANGE_THRESHOLD_KM2), big.mark = ","), nrow(rr_pa), format(round(RANGE_THRESHOLD_GARD_OLD_KM2), big.mark = ","), nrow(rr_pa_old)))
print(head(sort(table(rr_pa$family), decreasing = TRUE), 10))
print(head(sort(table(genus_of(rr_pa$sci_name)), decreasing = TRUE), 10))

save_table(spp_master, "rept_spp_master")

#..............................................................................
#### 8. WEGE (Farooq et al. 2020, exactly as in the authors' WEGE R package) ####
#..............................................................................
# Nov 2026 (Simon's review): for every assessed species present in the area,
#   WEGE = sum( sqrt(WE) x ER ),  WE = 1 / global range size (km2),
#   ER = extinction-risk weight (LC .0009, NT .0071, VU .0513, EN .4276, CR .9688, DD = VU).
# WE uses the species' WHOLE global range, not the part inside the area, as get_wege() in Farooq's
# package does. 18 Nov 2026 (FULL RULE): the range is the IUCN range and a species counts in an area
# when its IUCN range touches it (basis "iucn"), so the extinction weight and the range describe the
# same taxon and the same map. Range sizes are per SPECIES (merged per species in section 4).

combined_geom <- rbind(
  std_sf(gard_spp),
  if (!is.null(iucn_spp)) std_sf(iucn_spp[iucn_spp$sci_name %in% iucn_only_names, ])
)
combined_geom$range_km2 <- as.numeric(sf::st_area(combined_geom)) / 1e6

wege_tbl <- list()
for (lid in intersect(WEGE_LAYERS, names(nci))) {
  pl <- presence_long |> filter(layer == lid, basis == "iucn") |>
    left_join(spp_master |> select(sci_name, category, ep_wege, range_area_iucn_km2, is_marine_only), by = "sci_name") |>
    filter(!is.na(ep_wege), !(is_marine_only %in% TRUE))
  pl$range_km2 <- pl$range_area_iucn_km2
  pl <- pl[!is.na(pl$range_km2) & pl$range_km2 > 0, ]
  if (!nrow(pl)) next
  pl$w <- sqrt(1 / pl$range_km2) * pl$ep_wege
  wege_tbl[[lid]] <- pl |> group_by(layer, area_code) |>
    summarise(wege = sum(w),
              wege_threatened = sum(ifelse(category %in% WEGE_THREATENED, w, 0)),
              wege_share_dd_pct = round(100 * sum(ifelse(category %in% "DD", w, 0)) / sum(w), 1),
              wege_top_species = paste(head(sci_name[order(-w)], 3), collapse = "; "),
              wege_top1_pct = round(100 * max(w) / sum(w), 1),
              .groups = "drop")
  tmsg("  WEGE (IUCN ranges): layer %s done (%d species-area pairs)", lid, nrow(pl))
}
wege_tbl <- bind_rows(wege_tbl)
if (!nrow(wege_tbl)) wege_tbl <- data.frame(layer = character(0), area_code = character(0), wege = numeric(0),
                                            wege_threatened = numeric(0), wege_share_dd_pct = numeric(0),
                                            wege_top_species = character(0))

#..............................................................................
#### 9. PER-AREA METRICS — same columns as the bird `metrics` table ####
#..............................................................................
# Shaped so global.R's existing functions (build_map_stats, join_stats_to_sf,
# build_spp_level ...) accept it unchanged — the same trick that made
# global_mammals.R short. Per-area counts are valid PER AREA ONLY: never add
# them up across areas (handoff §4.1: summing gave 842 "threatened" mammals
# against a true 71). Layer totals are in §10.

sm <- data.table::as.data.table(spp_master)
data.table::setkey(sm, sci_name)

area_info <- bind_rows(lapply(names(nci), function(lid) {
  p <- nci[[lid]]
  data.frame(layer = lid, area_code = p$area_code,
             norm_name = if ("norm_name" %in% names(p)) p$norm_name else NA_character_,
             pais      = if ("pais" %in% names(p)) p$pais else NA_character_,
             area_sqkm = as.numeric(sf::st_area(p)) / 1e6,
             stringsAsFactors = FALSE) |>
    group_by(layer, area_code) |>
    summarise(norm_name = first(norm_name), pais = first(pais),
              area_sqkm = sum(area_sqkm), .groups = "drop")
}))

count_rr <- function(m, thr, col = "range_area_iucn_km2") sum(m[[col]] <= thr & !(m$is_marine_only %in% TRUE), na.rm = TRUE)

build_metrics <- function(b) {
  rc <- if (b == "iucn") "range_area_iucn_km2" else "range_area_km2"     # range size that matches the basis
  pl <- presence_long |> filter(basis == b)
  per_area <- pl |> group_by(layer, area_code) |>
    summarise(spp = list(sort(unique(sci_name))), .groups = "drop")
  stats <- lapply(per_area$spp, function(s) {
    m <- sm[s]
    c(richness                  = length(s),
      richness_excl_marine_only = sum(!(m$is_marine_only %in% TRUE)),
      n_threatened         = sum(m$threatened),
      n_cr = sum(m$category %in% "CR"), n_en = sum(m$category %in% "EN"), n_vu = sum(m$category %in% "VU"),
      n_nt = sum(m$category %in% "NT"), n_dd = sum(m$category %in% "DD"),
      n_unassessed         = sum(m$category %in% "NE"),
      n_lookup_failed      = sum(is.na(m$category)),
      n_endemic            = sum(m$endemic %in% TRUE),
      n_endemic_unknown    = sum(is.na(m$endemic)),
      n_marine             = sum(m$marine_class %in% c("marine_only", "marine_coastal")),
      n_range_restricted   = count_rr(m, RANGE_THRESHOLD_KM2, rc),
      range_rarity         = sum(1 / m[[rc]][!is.na(m[[rc]]) & m[[rc]] > 0 & !(m$is_marine_only %in% TRUE)]),
      n_outdated_assessment = sum(m$assessment_outdated %in% TRUE))
  })
  bind_cols(per_area |> mutate(spp_list = vapply(spp, paste, "", collapse = "; ")) |> select(-spp),
            as.data.frame(do.call(rbind, stats))) |>
    right_join(area_info, by = c("layer", "area_code")) |>    # keep areas with 0 species
    mutate(across(c(richness:n_outdated_assessment), ~ tidyr::replace_na(.x, 0)),
           spp_list           = tidyr::replace_na(spp_list, ""),
           basis              = b,
           pct_threatened     = ifelse(richness > 0, round(100 * n_threatened / richness, 1), 0),
           richness_per_km2   = ifelse(area_sqkm > 0, richness / area_sqkm, 0),
           threat_score       = n_threatened,
           # bird-only or mammal-workaround columns, present so shared code
           # doesn't break; NOT to be shown in reptile mode:
           biodiv_surplus_std = NA_real_,       # area explains ~nothing (handoff §6)
           n_micro_endemic    = NA_integer_,    # reptiles use ONE measured threshold,
           n_small_range      = NA_integer_,    # like mammals — not the bird 3 tiers
           n_migratory = NA_integer_, n_full_migrant = NA_integer_,
           n_altitudinal_migrant = NA_integer_, n_nomadic = NA_integer_, n_boreal = NA_integer_) |>
    left_join(presence_long |> filter(basis == b) |> group_by(layer, area_code) |>
                summarise(n_not_country_listed = sum(listed_in_country %in% FALSE), .groups = "drop"),
              by = c("layer", "area_code")) |>
    mutate(n_not_country_listed = tidyr::replace_na(n_not_country_listed, 0L)) |>
    left_join(if (b == "combined") wege_tbl
              else data.frame(layer = character(0), area_code = character(0), wege = numeric(0)),
              by = c("layer", "area_code")) |>
    # WEGE: 0 (not blank) where it WAS computed but no threatened species
    # occurs; stays NA for layers where it was never computed.
    mutate(wege = ifelse(b == "combined" & layer %in% WEGE_LAYERS & is.na(wege), 0, wege))
}

bases <- unique(presence_long$basis)
rept_metrics_all <- bind_rows(lapply(bases, build_metrics))
# 18 Nov 2026 (FULL RULE): in the "combined" rows (the report and dashboard basis) richness, composition and
# endemism stay on GARD + IUCN-only species, but threatened, range-restricted and range rarity are taken from
# the IUCN-range rows ("iucn" basis). The GARD values are kept in *_gard columns for comparison only.
iu_cols <- rept_metrics_all |> filter(basis == "iucn") |>
  select(layer, area_code, richness_iucn = richness, i_thr = n_threatened, i_rr = n_range_restricted, i_rar = range_rarity)
rept_metrics_all <- rept_metrics_all |> left_join(iu_cols, by = c("layer", "area_code")) |>
  mutate(n_threatened_gard = n_threatened, n_range_restricted_gard = n_range_restricted, range_rarity_gard = range_rarity,
         n_threatened       = ifelse(basis == "combined", coalesce(i_thr, 0), n_threatened),
         n_range_restricted = ifelse(basis == "combined", coalesce(i_rr, 0), n_range_restricted),
         range_rarity       = ifelse(basis == "combined", coalesce(i_rar, 0), range_rarity),
         richness_iucn      = coalesce(richness_iucn, 0),
         pct_threatened     = ifelse(basis == "combined", ifelse(richness_iucn > 0, round(100 * n_threatened / richness_iucn, 1), 0), pct_threatened),
         threat_score       = n_threatened) |>
  select(-i_thr, -i_rr, -i_rar)
save_table(rept_metrics_all |> filter(basis == "combined") |> select(-basis), "rept_metrics_combined")
save_table(rept_metrics_all, "rept_metrics_all_bases")

# --- Robustness of the threshold (the mammal 20k-vs-30k test) --------------
# Do the SAME NCI areas come out on top if the threshold were 50% higher?
pa_spp <- presence_long |> filter(layer == "pa", basis == "iucn") |>
  group_by(area_code) |> summarise(spp = list(unique(sci_name)), .groups = "drop")
alt_thr <- RANGE_THRESHOLD_KM2 * 1.5
rr_now <- vapply(pa_spp$spp, function(s) count_rr(sm[s], RANGE_THRESHOLD_KM2), numeric(1))
rr_alt <- vapply(pa_spp$spp, function(s) count_rr(sm[s], alt_thr), numeric(1))
if (length(rr_now) >= 3 && sd(rr_now) > 0 && sd(rr_alt) > 0) {
  top_n <- min(30, length(rr_now))
  overlap <- length(intersect(pa_spp$area_code[order(-rr_now)][1:top_n],
                              pa_spp$area_code[order(-rr_alt)][1:top_n]))
  message(sprintf(paste0("\nThreshold robustness (pa layer): %s vs %s km2 -> Spearman rho = %.2f; ",
                         "%d of the top %d areas shared (mammals: rho 0.93, 27 of 30)"),
                  format(round(RANGE_THRESHOLD_KM2), big.mark = ","), format(round(alt_thr), big.mark = ","),
                  cor(rr_now, rr_alt, method = "spearman"), overlap, top_n))
}

#..............................................................................
#### 10. LAYER TOTALS — "both bases" table (the future validation reference) ####
#..............................................................................
# Distinct species per LAYER — a UNION, never a sum of areas. This is the
# reptile version of table01_both_bases.csv: global_reptiles.R will check
# itself against it at every app start, exactly like global_mammals.R.

table01 <- presence_long |>
  left_join(spp_master |> select(sci_name, threatened, endemic, category, is_marine_only,
                                 range_restricted), by = "sci_name") |>
  distinct(layer, basis, sci_name, .keep_all = TRUE) |>
  group_by(layer, basis) |>
  summarise(species           = n(),
            species_excl_marine_only = sum(!(is_marine_only %in% TRUE)),
            threatened        = sum(threatened),
            endemic           = sum(endemic %in% TRUE),
            endemic_unknown   = sum(is.na(endemic)),
            range_restricted  = sum(range_restricted %in% TRUE),
            data_deficient    = sum(category %in% "DD"),
            not_assessed      = sum(category %in% "NE"),
            lookup_failed     = sum(is.na(category)),
            .groups = "drop") |>
  arrange(match(layer, names(LAYER_FILES)), basis)

message("\n=== REPTILE LAYER TOTALS (distinct species) ===")
print(as.data.frame(table01))
save_table(table01, "table01_reptiles_both_bases")

# --- Comparison with your earlier run (Reptiles_in_CA.csv, 185 NCI areas) -----
# Expect SMALL differences only: that file used raw GARD names (no 2026
# taxonomy) and no IUCN-only species. Large differences = something to check.
if (!is.na(OLD_PA_REFERENCE) && file.exists(OLD_PA_REFERENCE)) {
  old <- read_any(OLD_PA_REFERENCE)
  oc  <- find_col(old, c("CA_ID")); ob <- find_col(old, c("binomial", "sci_name"))
  new_pa <- presence_long |> filter(layer == "pa", basis == "gard")
  message(sprintf("\n[compare] NCI areas, GARD basis: old run %d distinct names -> now %d species (2026 names, extinct removed)",
                  n_distinct(old[[ob]]), n_distinct(new_pa$sci_name)))
  old_rich <- old |> group_by(code = .data[[oc]]) |> summarise(old = n_distinct(.data[[ob]]), .groups = "drop")
  new_rich <- new_pa |> count(area_code, name = "new")
  # area_code is "PA_xxxx" = feature number (mammal handoff §4.10); CA_ID is
  # probably the same feature number. If few areas match, that guess is wrong.
  cmp <- new_rich |> mutate(code = suppressWarnings(as.integer(gsub("\\D", "", area_code)))) |>
    inner_join(old_rich, by = "code")
  if (nrow(cmp)) message(sprintf(paste0("[compare] %d areas paired by number; richness identical in %d, ",
                                         "within +/-3 in %d; Spearman rho = %.2f"),
                                  nrow(cmp), sum(cmp$new == cmp$old), sum(abs(cmp$new - cmp$old) <= 3),
                                  suppressWarnings(cor(cmp$new, cmp$old, method = "spearman"))))
}

message("\nTop 10 NCI protected areas by reptile richness (combined basis):")
print(rept_metrics_all |> filter(basis == "combined", layer == "pa") |>
        arrange(desc(richness)) |>
        select(area_code, norm_name, richness, n_threatened, n_endemic, n_range_restricted, n_unassessed) |>
        head(10) |> as.data.frame())

n_failed <- sum(spp_master$iucn_status %in% "lookup_failed")
if (n_failed > 0) {
  msg <- sprintf(paste0("%d species could NOT be checked against IUCN (network errors). Their category ",
                        "is NA, not NE. Re-run the script (cached species are instant) until this is 0."), n_failed)
  if (FINAL_RUN) stop(msg) else warning(msg, call. = FALSE)
}

#..............................................................................
#### 11. SIMPLIFIED RANGES FOR THE SPECIES EXPLORER (optional) ####
#..............................................................................
if (WRITE_SIMPLIFIED_RANGES) {
  # simplify in metres (equal-area CRS), THEN convert to lat/lon for Leaflet
  simp <- combined_geom |>
    sf::st_simplify(dTolerance = SIMPLIFY_TOL_M, preserveTopology = TRUE) |>
    sf::st_make_valid() |>
    sf::st_transform(4326)
  simp <- simp[!sf::st_is_empty(simp), ] |>
    left_join(spp_master |> select(sci_name, family, category, range_source), by = "sci_name")
  dir.create("Data/RDS", showWarnings = FALSE)
  saveRDS(simp, "Data/RDS/reptile_species_ranges_simplified.rds")
  tmsg("Simplified ranges: %d species, %.1f MB", nrow(simp),
       file.size("Data/RDS/reptile_species_ranges_simplified.rds") / 1e6)
}

# 18 Nov 2026 (FULL RULE): the IUCN ranges of every species that has one, simplified the same way. The
# range-restricted map (fig_reptiles_rr_map_v1.R) now stacks these IUCN ranges, not GARD.
if (!is.null(iucn_spp)) {
  simp_i <- std_sf(iucn_spp) |>
    sf::st_simplify(dTolerance = SIMPLIFY_TOL_M, preserveTopology = TRUE) |>
    sf::st_make_valid() |>
    sf::st_transform(4326)
  simp_i <- simp_i[!sf::st_is_empty(simp_i), ] |>
    left_join(spp_master |> select(sci_name, family, category, range_area_iucn_km2), by = "sci_name")
  dir.create("Data/RDS", showWarnings = FALSE)
  saveRDS(simp_i, "Data/RDS/reptile_species_iucn_ranges_simplified.rds")
  tmsg("Simplified IUCN ranges: %d species, %.1f MB", nrow(simp_i),
       file.size("Data/RDS/reptile_species_iucn_ranges_simplified.rds") / 1e6)
}

tmsg("=== REPTILE PIPELINE DONE ===")
