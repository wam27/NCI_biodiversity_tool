#..............................................................................
#                NCI BIODIVERSITY DASHBOARD — AMPHIBIAN PIPELINE
#                     build_master_data_amphibians_v1.R
#..............................................................................
#
# WHAT THIS SCRIPT DOES (plain language)
#   It answers "which amphibian species (frogs, toads, salamanders and
#   caecilians) live in each NCI area, and how many of them are threatened,
#   possibly extinct, endemic or range-restricted?" for the same 6 spatial
#   layers the dashboard uses for birds, mammals and reptiles (country, pa,
#   programs, potenciales, wdpa, kba).
#
#   Amphibian equivalent of build_master_data_reptiles_v3.R:
#
#     REPTILES (v3)                     AMPHIBIANS (this script)
#     --------------------------------  ------------------------------------------
#     Reptile Database 2026 = backbone  AmphibiaWeb taxonomy file = backbone
#       + 2023 synonym export             (it carries its own synonym list and
#                                          each species' countries; follows
#                                          Amphibian Species of the World, ASW,
#                                          the standard IUCN also uses)
#     GARD 1.7 (primary) + IUCN ranges  IUCN ranges ONLY (Global Amphibian
#                                        Assessment 2, Luedtke et al. 2023).
#                                        There is no GARD for amphibians; the
#                                        AmphibiaWeb maps outside N. America ARE
#                                        the IUCN maps. -> ONE basis: "iucn".
#     3 bases (gard/iucn/combined)      1 basis ("iucn"); the column is kept so
#                                        shared dashboard code keeps working
#     IUCN API v4 = status/threats      same, PLUS: "possibly extinct" flag and
#                                        chytrid fungus (Bd) named as a threat
#     no AOH -> GARD range area         no AOH -> IUCN range area
#     Range-restricted: KBA rule        same rule (lowest quartile, floor
#                                        10,000 km2), measured in section 7b
#     Endemic: IUCN, else GARD >= 98%   IUCN countries, else AmphibiaWeb
#                                        countries, else IUCN range >= 98%
#     marine classes                    not needed (no marine amphibians);
#                                        columns kept = FALSE for the dashboard
#
#   CONSEQUENCE OF "IUCN ONLY" — say it in the report: a species that has
#   never been assessed by IUCN has NO range map, so it can never appear in a
#   range-based count. "Not assessed (NE)" is therefore close to 0 in every
#   range table, and the real assessment gap is the MAPPING GAP table
#   (section 7: AmphibiaWeb species of the 5 countries with no IUCN map).
#   Every amphibian richness figure is a FLOOR, more so than for reptiles,
#   because the Andes still produce dozens of new frog species every year.
#
# RUN ORDER: top to bottom in RStudio, on your machine. Slow steps (reading
# ranges, IUCN downloads) are cached, so after a crash just run it again.
#
# YOU ONLY NEED TO EDIT SECTION 0.
#
# REQUIRED PACKAGES (install once with install.packages(c(...))):
#   sf, dplyr, tidyr, data.table, stringr, stringi, stringdist, readxl,
#   rredlist (>= 1.0.0), arrow (optional, writes .parquet), rgbif (optional:
#   year of description for unassessed species, section 5b)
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

if (!exists("PROJECT_DIR") || !file.exists(file.path(PROJECT_DIR, "Data/RDS/pa_sf.rds"))) PROJECT_DIR <- "Z:/NCI_2026/"   # ignore a PROJECT_DIR left over from another script
setwd(PROJECT_DIR)

# --- Inputs -------------------------------------------------------------------
# IUCN amphibian range maps: the folder where you unzipped AMPHIBIANS.zip from
# https://www.iucnredlist.org/resources/spatial-data-download
# (it holds AMPHIBIANS.shp or AMPHIBIANS_PART1.shp + _PART2.shp; all are read)
# TIP: copy the folder to a local disk (C:/temp/...) — reading over Z: is slow.
IUCN_RANGE_DIR <- "Data/Ranges/AMPHIBIANS_IUCN/"

# AmphibiaWeb taxonomy (species list + synonyms + countries), tab-delimited:
#   download https://amphibiaweb.org/amphib_names.txt  (updated daily)
#   and SAVE IT WITH THE DATE in the name — the report must say which version.
AW_TAXONOMY_PATH <- "Data/Lists/List of Amphibians/amphib_names_2026-10-15.txt"
AW_DATE_LABEL    <- "AmphibiaWeb taxonomy, downloaded 15 Oct 2026"

# YOUR manual decisions for names no rule can resolve (same idea as
# reptile_manual_synonyms.csv). Columns: source_name, sci_name_valid, note.
# Rows with empty sci_name_valid are ignored. Missing file = skipped. The
# script WRITES a pre-filled template (amphibian_manual_synonyms_TODO.csv)
# listing every ambiguous/unmatched name, with an ASW search link.
MANUAL_SYNONYMS_PATH <- "Data/Lists/List of Amphibians/amphibian_manual_synonyms.csv"

# Your earlier per-area amphibian lists for the 185 NCI areas (Report No. 01),
# if you have one. Columns: an area id (CA_ID) and a species name. Used for a
# comparison printout only. NA = skip.
OLD_PA_REFERENCE <- "Data/Lists/List of Amphibians/Amph_in_CA.csv"   # Report No. 01 (857 / 808 species)

# Your per-country checklists (already on Z:, Nov 2025). Used as extra
# country sources (border check, mapping gap, GBIF plausibility) and — ASW
# only — for the YEAR each species was described (its "Scientific Name"
# column carries the authority, e.g. "(Boulenger, 1898)").
#   ASW/ASW_<Country>.csv           columns Cod, sci_name, Scientific Name
#   AmphibiaWeb/AWEB_<Country>.csv  columns Cod, sci_name, ..., Family, Order
# NA = skip.
ASW_COUNTRY_DIR  <- "Data/Lists/List of Amphibians/ASW/"
AWEB_COUNTRY_DIR <- "Data/Lists/List of Amphibians/AmphibiaWeb/"
COUNTRY_LIST_DATE <- "ASW and AmphibiaWeb country lists, Nov 2025"
# v1.2: TRUE = species take the ASW name wherever your ASW lists give a
# one-to-one match (Lithobates, Pithecopus, Dryophytes... as IUCN and ASW use),
# instead of AmphibiaWeb's older genera (Rana, Phyllomedusa, Hyla). Recommended.
PREFER_ASW_NAMES <- TRUE

RDS_DIR  <- "Data/RDS/"                                   # the layers global.R loads
HELPERS  <- "Scripts/Git/NCI_biodiversity_tool/base/amphibians/amphibian_taxonomy_helpers.R"

# --- Outputs ------------------------------------------------------------------
OUT_DIR   <- "Data/Lists/List of Amphibians/output_v1/"
# IUCN download cache — AMPHIBIAN-ONLY folder (the mammal pipeline once
# silently reused BIRD files from a shared cache folder).
CACHE_DIR <- "Data/Lists/List of Amphibians/cache/iucn_api_v4/"

# --- Analysis settings --------------------------------------------------------
NCI_ISO2 <- c("CO", "EC", "PE", "BO", "MX")
EQUAL_AREA_CRS <- "+proj=eqearth +datum=WGS84 +units=m +no_defs"   # Equal Earth

# RANGE-RESTRICTED THRESHOLD (KBA Guidelines, IUCN 2019, §2.5.1): range at or
# below the lowest quartile of the group's range sizes, never below 10,000 km2
# nor above 50,000 km2. Measured over the species of the 5 NCI countries
# (each species' WHOLE global range), exactly as for mammals and reptiles.
THRESHOLD_POPULATION <- "country"   # "country" (recommended) or "pa"
THRESHOLD_QUANTILE   <- 0.25
KBA_FLOOR_KM2        <- 10000
KBA_CAP_KM2          <- 50000
# (v1.3: the micro-endemic tier, <= 100 km2, was tried and dropped — one threshold only)
# Global quartile over ALL ~8,000 IUCN amphibians (strict KBA reading, context
# only). Reads the whole IUCN file in chunks: slow (~20-40 min). Off by default.
COMPUTE_GLOBAL_Q1    <- FALSE

# RANGE CACHE: section 3 (reading the IUCN maps) is saved the first time;
# later runs load it in seconds. DELETE it if you change IUCN_RANGE_DIR, the
# NCI layers, or the presence/origin filters below.
USE_RANGE_CACHE <- TRUE
RANGE_CACHE     <- "Data/Lists/List of Amphibians/cache/ranges_read_v3_extant_native.rds"   # 22 Nov 2026: new filter (presence 1, origin 1) -> rebuilt once

# Endemism, last fallback: share of the species' IUCN range inside one country
ENDEMIC_RANGE_SHARE <- 0.98         # reptile value; the script prints a calibration

# IUCN polygon filters — YOUR decision (15 Oct 2026): native, resident,
# extant ranges only, the same rule as Report No. 01 (808 species).
#   presence 1 Extant, 2 Probably Extant      (kept)
#            3 Possibly Extant, 4 Possibly Extinct, 5 Extinct, 6 Uncertain (dropped)
#   origin   1 Native, 2 Reintroduced          (kept); 3 Introduced etc. dropped
#   seasonal 1 Resident, 2 Breeding season     (kept; every amphibian polygon is 1)
# Note: a species is still counted where it has an extant polygon even if IUCN
# tags the species "CR (Possibly Extinct)"; that tag stays as an attribute.
# 22 Nov 2026: aligned with mammals and reptiles (Reports 03-04): presence 1 (Extant)
# and origin 1 (Native) only. Before: presence 1-2 and origin 1-2. To go back, put c(1, 2).
IUCN_PRESENCE_KEEP <- c(1)
IUCN_ORIGIN_KEEP   <- c(1)
IUCN_SEASONAL_KEEP <- c(1, 2)

# WEGE (Farooq et al. 2020). Nov 2026 (Simon's review): exact Farooq version = every
# assessed species counts, weighted by sqrt(1 / its whole global range) x extinction weight;
# Data Deficient = VU weight (as in the authors' WEGE package); NE species are left out.
WEGE_LAYERS     <- c("pa", "programs", "potenciales")
EP_WEGE         <- c(LC = 0.0009, NT = 0.0071, VU = 0.0513, EN = 0.4276, CR = 0.9688, DD = 0.0513)
WEGE_CATEGORIES <- c("CR", "EN", "VU", "NT", "LC", "DD")
WEGE_THREATENED <- c("CR", "EN", "VU")     # for the threatened-only comparison column

ASSESSMENT_OUTDATED_YEARS <- 10
CURRENT_YEAR <- as.integer(format(Sys.Date(), "%Y"))

# IUCN API
RUN_IUCN_FETCH <- TRUE     # FALSE = use only what is already cached
FINAL_RUN      <- FALSE    # TRUE = stop if any species could not be checked
IUCN_SLEEP_SEC <- 0.5

# Year each species was described: from the IUCN "authority" (assessed
# species); for species IUCN does not know, ask the GBIF name service
# (needs rgbif; ~2 min, cached). Used for the "new species" tables.
FETCH_YEAR_FROM_GBIF <- TRUE

WRITE_SIMPLIFIED_RANGES <- TRUE
SIMPLIFY_TOL_M          <- 1000

sf::sf_use_s2(FALSE)
dir.create(OUT_DIR,   recursive = TRUE, showWarnings = FALSE)
dir.create(CACHE_DIR, recursive = TRUE, showWarnings = FALSE)

#..............................................................................
#### HELPERS (no need to edit) ####
#..............................................................................
if (!file.exists(HELPERS)) stop("Helper file not found: ", file.path(getwd(), HELPERS),
                                "\nCopy amphibian_taxonomy_helpers.R there, or fix HELPERS in section 0.")
source(HELPERS)

save_table <- function(df, name) {
  if (inherits(df, "sf")) df <- sf::st_drop_geometry(df)
  df <- as.data.frame(df)
  for (col in names(df)) if (is.list(df[[col]]))
    df[[col]] <- vapply(df[[col]], function(v) paste(unlist(v), collapse = "; "), "")
  if (requireNamespace("arrow", quietly = TRUE))
    arrow::write_parquet(df, file.path(OUT_DIR, paste0(name, ".parquet")))
  data.table::fwrite(df, file.path(OUT_DIR, paste0(name, ".csv")))      # UTF-8
  tmsg("  wrote %s (%d rows)", name, nrow(df))
}
find_col <- function(df, candidates) {
  hit <- names(df)[match(tolower(candidates), tolower(names(df)), nomatch = 0)]
  if (length(hit)) hit[1] else NA_character_
}
read_any <- function(path) {
  if (grepl("\\.xlsx?$", path, ignore.case = TRUE)) return(as.data.frame(readxl::read_excel(path, sheet = 1)))
  as.data.frame(suppressWarnings(data.table::fread(path, encoding = "UTF-8")))
}
std_sf <- function(x, cols = "sci_name")
  sf::st_sf(sf::st_drop_geometry(x)[, cols, drop = FALSE], geometry = sf::st_geometry(x))

# Reads EVERY row of the listed species (also the pieces far outside the
# study area), so global range sizes are never underestimated.
read_species_rows <- function(path, layer, name_col, raw_names, batch = 200) {
  raw_names <- unique(raw_names)
  chunks <- split(raw_names, ceiling(seq_along(raw_names) / batch))
  bind_rows(lapply(chunks, function(ch) {
    inlist <- paste0("'", gsub("'", "''", ch, fixed = TRUE), "'", collapse = ", ")
    sf::st_read(path, quiet = TRUE,
                query = sprintf('SELECT * FROM "%s" WHERE "%s" IN (%s)', layer, name_col, inlist))
  }))
}
# Geometry repair ladder (from the reptile v3.1 crash fix)
safe_union <- function(g, label = "") {
  tryCatch(sf::st_union(g), error = function(e1)
    tryCatch(sf::st_union(sf::st_make_valid(g)), error = function(e2)
      tryCatch(sf::st_union(sf::st_buffer(sf::st_make_valid(g), 0)), error = function(e3) {
        message("   [union fallback] ", label, ": pieces kept unmerged (", conditionMessage(e1), ")")
        sf::st_make_valid(sf::st_combine(g))
      })))
}
to_mpoly <- function(g) {
  g <- suppressWarnings(tryCatch(sf::st_collection_extract(g, "POLYGON"), error = function(e) g))
  sf::st_cast(g, "MULTIPOLYGON")
}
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
                        geometry = do.call(c, lapply(names(groups), function(nm) to_mpoly(safe_union(groups[[nm]], nm)))),
                        crs = sf::st_crs(x))
    out <- rbind(out, merged)
  }
  out
}

# Country names/codes -> ISO2 (for AmphibiaWeb's country field and the layers)
ISO2_BY_NAME <- c(colombia = "CO", ecuador = "EC", peru = "PE", bolivia = "BO", mexico = "MX",
                  "plurinational state of bolivia" = "BO", "bolivia, plurinational state of" = "BO",
                  co = "CO", ec = "EC", pe = "PE", bo = "BO", mx = "MX")
# Range files in IUCN_RANGE_DIR. Skips the "._AMPHIBIANS_PART1.shp" files a Mac
# leaves behind (4 KB "AppleDouble" junk, not real shapefiles; your folder has
# them) and the other .gpkg files kept in that folder.
iucn_files <- function(ext) {
  f <- list.files(IUCN_RANGE_DIR, pattern = paste0("\\.", ext, "$"), full.names = TRUE)
  f[!grepl("^\\._", basename(f))]
}
ctry_tokens <- function(x) {
  x <- tolower(stringi::stri_trans_general(ifelse(is.na(x), "", x), "Latin-ASCII"))
  lapply(strsplit(x, "\\s*[,;|]\\s*"), function(v) unique(trimws(v[nzchar(trimws(v))])))
}

#..............................................................................
#### 1. NCI SPATIAL LAYERS (the same objects global.R uses) ####
#..............................................................................
LAYER_FILES <- c(country = "countries_sf.rds", pa = "pa_sf.rds", programs = "programs_sf.rds",
                 potenciales = "potenciales_sf.rds", wdpa = "wdpa_sf.rds", kba = "kba_sf.rds")
nci <- lapply(names(LAYER_FILES), function(lid) {
  x <- readRDS(file.path(RDS_DIR, LAYER_FILES[[lid]]))
  if (!"area_code" %in% names(x)) stop("Layer ", lid, " has no area_code column")
  x <- sf::st_make_valid(x); x <- x[!sf::st_is_empty(x), ]
  sf::st_make_valid(sf::st_transform(x, EQUAL_AREA_CRS))
})
names(nci) <- names(LAYER_FILES)
for (lid in names(nci)) tmsg("layer %-11s %5d polygons", lid, nrow(nci[[lid]]))

ctry <- nci$country
name_col <- if ("pais" %in% names(ctry)) "pais" else "norm_name"
ctry$iso2 <- unname(ISO2_BY_NAME[tolower(stringi::stri_trans_general(ctry[[name_col]], "Latin-ASCII"))])
if (any(is.na(ctry$iso2))) { print(unique(ctry[[name_col]][is.na(ctry$iso2)]))
  stop("Could not map the country names above to ISO2 codes. Add them to ISO2_BY_NAME (helpers section).") }
ctry_union <- ctry |> group_by(iso2) |> summarise(.groups = "drop")
study_region <- sf::st_union(do.call(c, lapply(nci, function(x) sf::st_geometry(sf::st_union(x)))))
study_bbox_wkt <- sf::st_as_text(sf::st_as_sfc(sf::st_bbox(sf::st_transform(study_region, 4326))))

#..............................................................................
#### 2. TAXONOMY BACKBONE: AmphibiaWeb ####
#..............................................................................
# Why AmphibiaWeb and not ASW directly: Amphibian Species of the World (Frost,
# AMNH) is THE reference and IUCN follows it, but it offers no bulk download
# (only page-by-page crawling, e.g. the defrostR package). AmphibiaWeb's file
# is a free daily export that follows ASW closely and adds, per species, its
# synonyms (synonymies), its Global Amphibian Assessment name (gaa_name), and
# the countries where it is native (isocc) and introduced (intro_isocc). Those
# country fields replace the Reptile Database country lists (RD_<country>.csv).
#
# The script prints the file's columns; if a needed one has another name, it
# stops and tells you which.

aw_raw <- as.data.frame(data.table::fread(AW_TAXONOMY_PATH, sep = "\t", quote = "", encoding = "UTF-8",
                                          fill = TRUE, showProgress = FALSE))
message("AmphibiaWeb file columns: ", paste(names(aw_raw), collapse = ", "))
c_gen <- find_col(aw_raw, c("genus")); c_sp <- find_col(aw_raw, c("species", "epithet"))
c_sci <- find_col(aw_raw, c("sci_name", "scientific_name", "scientificname"))
c_fam <- find_col(aw_raw, c("family")); c_sub <- find_col(aw_raw, c("subfamily"))
c_ord <- find_col(aw_raw, c("order"))
c_syn <- find_col(aw_raw, c("synonymies", "synonyms"))
c_gaa <- find_col(aw_raw, c("gaa_name")); c_itis <- find_col(aw_raw, c("itis_names"))
c_iso <- find_col(aw_raw, c("isocc", "countries")); c_int <- find_col(aw_raw, c("intro_isocc"))
c_cn  <- find_col(aw_raw, c("common_name"))
if (is.na(c_fam) || (is.na(c_sci) && (is.na(c_gen) || is.na(c_sp))))
  stop("The taxonomy file needs 'family' and either 'genus' + 'species' or 'sci_name'. Send Claude the column line above.")
if (is.na(c_iso)) warning("No country column (isocc) in the taxonomy file: country checks and the mapping gap will be skipped.")

aw_sci <- if (!is.na(c_sci)) aw_raw[[c_sci]] else paste(aw_raw[[c_gen]], aw_raw[[c_sp]])
bb <- data.frame(sci_name   = to_binomial(aw_sci),
                 family     = title_family(aw_raw[[c_fam]]),
                 subfamily  = if (!is.na(c_sub)) title_family(aw_raw[[c_sub]]) else NA_character_,
                 order      = if (!is.na(c_ord)) title_family(aw_raw[[c_ord]]) else NA_character_,
                 common_name = if (!is.na(c_cn)) as.character(aw_raw[[c_cn]]) else NA_character_,
                 aw_countries_raw = if (!is.na(c_iso)) as.character(aw_raw[[c_iso]]) else NA_character_,
                 aw_intro_raw     = if (!is.na(c_int)) as.character(aw_raw[[c_int]]) else NA_character_,
                 stringsAsFactors = FALSE) |>
  filter(!is.na(sci_name)) |> distinct(sci_name, .keep_all = TRUE)
# order names: AmphibiaWeb uses Anura / Caudata / Gymnophiona
tok  <- ctry_tokens(bb$aw_countries_raw)
itok <- ctry_tokens(bb$aw_intro_raw)
# v1.3: AmphibiaWeb's isocc ALSO lists countries where the species was
# introduced (bullfrog: CO, EC, PE...). Native countries = isocc minus intro.
tok <- mapply(setdiff, tok, itok, SIMPLIFY = FALSE)
bb$aw_n_countries <- ifelse(is.na(bb$aw_countries_raw) | bb$aw_countries_raw == "", NA_integer_, lengths(tok))
bb$aw_iso2  <- vapply(tok,  function(v) paste_sorted(unname(ISO2_BY_NAME[v])), "")   # NCI countries only
bb$aw_intro_iso2 <- vapply(itok, function(v) paste_sorted(unname(ISO2_BY_NAME[v])), "")
# v1.1: the AmphibiaWeb file has 'spauthor' ("(Lynch, 1980)") and
# 'year_described' (filled for ~49% of species): used FIRST in section 5b.
c_yr <- find_col(aw_raw, c("year_described")); c_au <- find_col(aw_raw, c("spauthor", "authority"))
aw_year <- data.frame(sci_name = to_binomial(aw_sci),
                      y1 = if (!is.na(c_yr)) suppressWarnings(as.integer(aw_raw[[c_yr]])) else NA_integer_,
                      y2 = if (!is.na(c_au)) vapply(stringr::str_extract_all(ifelse(is.na(aw_raw[[c_au]]), "", aw_raw[[c_au]]),
                                                                            "\\b(17|18|19|20)\\d{2}\\b"),
                                                    function(v) if (length(v)) as.integer(tail(v, 1)) else NA_integer_, 1L)
                           else NA_integer_) |>
  mutate(year_aw = coalesce(y1, y2)) |> filter(!is.na(sci_name)) |> distinct(sci_name, .keep_all = TRUE)
bb$year_described <- NA_integer_      # filled in section 5b
tmsg("Backbone: %d species, %d families; %d occur natively in at least one NCI country",
     nrow(bb), n_distinct(bb$family), sum(bb$aw_iso2 != ""))
print(table(bb$order, useNA = "ifany"))

# Synonym table: every old name -> its valid species. Sources: AmphibiaWeb
# 'synonymies', the old Global Amphibian Assessment name, ITIS names.
split_names <- function(v) strsplit(ifelse(is.na(v), "", as.character(v)), "\\s*[,;|]\\s*")
syn_tbl <- bind_rows(lapply(c(c_syn, c_gaa, c_itis)[!is.na(c(c_syn, c_gaa, c_itis))], function(cl) {
  s <- split_names(aw_raw[[cl]])
  if (!sum(lengths(s))) return(NULL)                         # column present but empty
  data.frame(syn_bin = to_binomial(unlist(s)), current = rep(to_binomial(aw_sci), lengths(s)),
             src = cl, stringsAsFactors = FALSE)
}))
if (!nrow(syn_tbl)) syn_tbl <- data.frame(syn_bin = character(0), current = character(0), src = character(0))
syn_tbl <- syn_tbl |>
  filter(!is.na(syn_bin), !is.na(current), syn_bin != current,
         grepl("^[A-Z][a-z]{2,} [a-z][a-z-]{2,}$", syn_bin)) |>
  distinct(syn_bin, current, .keep_all = TRUE)
tmsg("Synonym table: %d old-name rows (%d old names point to more than one valid species)",
     nrow(syn_tbl), sum(table(syn_tbl$syn_bin) > 1))

manual_map <- character(0)
if (!is.na(MANUAL_SYNONYMS_PATH) && file.exists(MANUAL_SYNONYMS_PATH)) {
  ms <- read_any(MANUAL_SYNONYMS_PATH)
  ms <- ms[!is.na(ms$sci_name_valid) & nzchar(trimws(ms$sci_name_valid)), ]
  # v1.3: sci_name_valid == source_name means "a valid species of its own"
  # (ASW recognises it, AmphibiaWeb does not have it or lumps it): it is ADDED
  # to the backbone. Example (verified on ASW, 15 Oct 2026): Lithobates
  # chichicuahutla (CR, one crater lake in Puebla), L. neovolcanicus,
  # Trachycephalus "vermiculatus" (Mesoamerican populations, Frost 2022).
  ms$source_name <- to_binomial(ms$source_name, allow_trinomial = TRUE); ms$sci_name_valid <- trimws(ms$sci_name_valid)
  keep_own <- ms$sci_name_valid[ms$sci_name_valid == ms$source_name & !ms$sci_name_valid %in% bb$sci_name]
  if (length(keep_own)) {
    gf <- bb |> mutate(g = genus_of(sci_name)) |> distinct(g, .keep_all = TRUE)
    bb <- bind_rows(bb, data.frame(sci_name = keep_own, family = gf$family[match(genus_of(keep_own), gf$g)],
                                   order = gf$order[match(genus_of(keep_own), gf$g)],
                                   aw_iso2 = "", aw_intro_iso2 = "", stringsAsFactors = FALSE))
    syn_tbl <- syn_tbl |> filter(!syn_bin %in% keep_own)            # no longer anyone's synonym
    tmsg("Manual file: %d names kept as species of their own: %s", length(keep_own), paste(keep_own, collapse = ", "))
  }
  bad <- setdiff(ms$sci_name_valid, bb$sci_name)
  if (length(bad)) stop("These sci_name_valid values in the manual synonyms file are not valid species in ",
                        "the AmphibiaWeb file (typo?): ", paste(bad, collapse = ", "),
                        "\nTo keep a name as a species of its own, write the same name in source_name and sci_name_valid.")
  ms <- ms[ms$sci_name_valid != ms$source_name, ]
  manual_map <- setNames(ms$sci_name_valid, ms$source_name)
  tmsg("Manual synonyms applied: %d", length(manual_map))
}

backbone <- list(bb = bb, syn_tbl = syn_tbl, manual_map = manual_map, family_aliases = FAMILY_ALIASES,
                 source_file = AW_TAXONOMY_PATH, source_label = AW_DATE_LABEL, created = Sys.time())
load_taxonomy_backbone(backbone)      # sets the lookups crosswalk_names() uses

# ---- your ASW / AmphibiaWeb country checklists -------------------------------
# Each list is translated to backbone names with the SAME crosswalk, so a
# species ASW and AmphibiaWeb name differently ends up as one species.
# What your Nov 2025 lists showed (checked 15 Oct 2026): ASW and AmphibiaWeb
# disagree on 4-12% of species per country (e.g. Mexico: ASW has lumped
# several Ambystoma that AmphibiaWeb keeps), and the IUCN maps follow ASW
# far more closely (99 of 2,130 IUCN names absent from the ASW lists vs 182
# absent from the AmphibiaWeb lists).
read_country_lists <- function(dir, prefix) {
  if (is.na(dir) || !dir.exists(dir)) return(NULL)
  fs <- list.files(dir, pattern = paste0("^", prefix, "_.*\\.csv$"), full.names = TRUE)
  bind_rows(lapply(fs, function(f) {
    x <- as.data.frame(data.table::fread(f, encoding = "Latin-1"))
    cc <- sub(paste0("^", prefix, "_(.*)\\.csv$"), "\\1", basename(f))
    nmc <- find_col(x, c("sci_name", "species")); auc <- find_col(x, c("Scientific Name", "Scientific.Name"))
    data.frame(name = to_binomial(x[[nmc]]), iso2 = unname(ISO2_BY_NAME[tolower(stringi::stri_trans_general(cc, "Latin-ASCII"))]),
               authority = if (!is.na(auc)) as.character(x[[auc]]) else NA_character_,
               family = if (!is.na(find_col(x, "Family"))) x[[find_col(x, "Family")]] else NA_character_,
               list_source = prefix, stringsAsFactors = FALSE)
  })) |> filter(!is.na(name), !is.na(iso2))
}
clists <- bind_rows(read_country_lists(ASW_COUNTRY_DIR, "ASW"), read_country_lists(AWEB_COUNTRY_DIR, "AWEB"))
list_pairs <- data.frame(sci_name = character(0), iso2 = character(0), list_source = character(0))
asw_year <- data.frame(sci_name = character(0), year_asw = integer(0))
translate_lists <- function() {
  # v1.1: each SOURCE is translated on its own. Translating ASW and AWEB names
  # together made each list "claim" its own spelling, so ASW's Leucostethus
  # alacris was rejected because AWEB's Colostethus alacris was in the same
  # batch (first real run: 40 rejected names, mostly such pairs).
  xw_lists <- bind_rows(lapply(split(clists, clists$list_source), function(cl) {
    cn <- cl |> distinct(name, .keep_all = TRUE)
    crosswalk_names(cn$name, cn$family) |> mutate(list_source = cl$list_source[1])
  }))
  clists$sci_name <- xw_lists$sci_name[match(paste(clists$list_source, clists$name),
                                             paste(xw_lists$list_source, xw_lists$source_name))]
  xw_lists <<- xw_lists; clists <<- clists
  list_pairs <<- clists |> distinct(sci_name, iso2, list_source)
}
if (nrow(clists)) translate_lists()

# ---- v1.2: NAME SPECIES THE ASW WAY (PREFER_ASW_NAMES, section 0) -------------
# AmphibiaWeb keeps some older, broader genera that ASW (and IUCN) no longer
# use. First real run: 21 of the 808 Report No. 01 species got AmphibiaWeb
# names, e.g. Lithobates palmipes -> "Rana palmipes", Pithecopus/Callimedusa
# -> "Phyllomedusa", Dryophytes arenicolor -> "Hyla arenicolor". Same species,
# but the report would print names the IUCN pages and ASW do not use.
# Fix: where an ASW list name points to exactly ONE AmphibiaWeb species (and
# vice versa), that species takes the ASW name; the AmphibiaWeb name becomes
# a synonym. ASW species AmphibiaWeb does not have yet (e.g. Pristimantis
# campesino) are added to the backbone, so GBIF records of them can count.
if (PREFER_ASW_NAMES && nrow(clists)) {
  a <- xw_lists |> filter(list_source == "ASW", sci_name %in% bb$sci_name, source_name != sci_name) |>
    distinct(source_name, sci_name) |>
    group_by(sci_name) |> filter(n() == 1) |> ungroup() |>
    group_by(source_name) |> filter(n() == 1) |> ungroup() |>
    filter(!source_name %in% bb$sci_name) |>
    # guard: if your ASW lists ALSO use the AmphibiaWeb name itself, the two
    # names are two ASW species (or an ASW list glitch), not a renaming —
    # e.g. "Eleutherodactylus petersi" vs Pristimantis petersi (test, 15 Oct)
    filter(!sci_name %in% xw_lists$source_name[xw_lists$list_source == "ASW"]) |>
    # guard: the ASW genus must belong to the SAME family (or be a genus the
    # backbone does not know, e.g. Leucostethus, Amerana). Stops original
    # combinations scraped by mistake ("Hyla nicefori" for the marsupial frog
    # Cryptobatrachus nicefori, Hemiphractidae).
    filter(is.na(unname(fam_of_genus[genus_of(source_name)])) |
           unname(fam_of_genus[genus_of(source_name)]) == unname(fam_of_acc[sci_name]))
  ren <- setNames(a$source_name, a$sci_name)                  # AmphibiaWeb name -> ASW name
  swap <- function(v) ifelse(!is.na(v) & v %in% names(ren), unname(ren[v]), v)
  bb$aw_name  <- bb$sci_name
  bb$sci_name <- swap(bb$sci_name)
  syn_tbl <- bind_rows(syn_tbl |> mutate(current = swap(current)),
                       data.frame(syn_bin = names(ren), current = unname(ren), src = rep("AmphibiaWeb name", length(ren)))) |>
    filter(syn_bin != current) |> distinct(syn_bin, current, .keep_all = TRUE)
  if (length(manual_map)) manual_map[] <- swap(manual_map)
  aw_year$sci_name <- swap(aw_year$sci_name)
  new_asw <- xw_lists |> filter(list_source == "ASW", match_type == "unmatched") |> distinct(source_name)
  if (nrow(new_asw)) {
    g_fam <- bb |> mutate(g = genus_of(sci_name)) |> distinct(g, .keep_all = TRUE)
    bb <- bind_rows(bb, data.frame(sci_name = new_asw$source_name,
                                   family = g_fam$family[match(genus_of(new_asw$source_name), g_fam$g)],
                                   order  = g_fam$order[match(genus_of(new_asw$source_name), g_fam$g)],
                                   aw_iso2 = "", aw_intro_iso2 = "", aw_name = NA_character_,
                                   stringsAsFactors = FALSE))
  }
  # v1.3 — SPLITS that ASW and IUCN recognise but AmphibiaWeb lumps. If an
  # ASW name (a) is translated to another species only through an AmphibiaWeb
  # synonym, (b) that other species is ALSO in your ASW lists, and (c) IUCN
  # maps the name as its own species, then ASW + IUCN agree it is a separate
  # species: it is added to the backbone instead of being merged.
  # Second real run: Leptodactylus intermedius (AW: = L. petersii) and
  # Rhinella amboroensis (AW: = R. quechua).
  iucn_dbf_names <- unique(unlist(lapply(iucn_files("dbf"), function(f) {
    d <- tryCatch(as.data.frame(sf::st_read(f, quiet = TRUE)), error = function(e) NULL)
    if (is.null(d)) NULL else to_binomial(d[[find_col(d, c("sci_name", "binomial"))]]) })))
  asw_src <- xw_lists$source_name[xw_lists$list_source == "ASW"]
  splits <- xw_lists |> filter(list_source == "ASW", grepl("^synonym", match_type), source_name != sci_name,
                               swap(sci_name) != source_name,          # not a simple renaming (those are in `ren`)
                               swap(sci_name) %in% asw_src,           # ASW also lists the other species
                               source_name %in% iucn_dbf_names) |>
    distinct(source_name, sci_name)
  if (nrow(splits)) {
    bb <- bind_rows(bb, data.frame(sci_name = splits$source_name, family = unname(fam_of_acc[splits$sci_name]),
                                   order = bb$order[match(swap(splits$sci_name), bb$sci_name)],
                                   aw_iso2 = "", aw_intro_iso2 = "", aw_name = NA_character_, stringsAsFactors = FALSE))
    syn_tbl <- syn_tbl |> filter(!syn_bin %in% splits$source_name)
    message(sprintf("  ASW + IUCN keep %d species that AmphibiaWeb lumps: %s", nrow(splits),
                    paste(sprintf("%s (AW: = %s)", splits$source_name, splits$sci_name), collapse = "; ")))
  }
  dup <- bb$sci_name[duplicated(bb$sci_name)]
  if (length(dup)) stop("Backbone renaming produced duplicate species names (tell Claude): ", paste(head(dup, 10), collapse = ", "))
  backbone$bb <- bb; backbone$syn_tbl <- syn_tbl; backbone$manual_map <- manual_map
  backbone$source_label <- paste(AW_DATE_LABEL, "+ ASW names (", COUNTRY_LIST_DATE, ")")
  load_taxonomy_backbone(backbone)
  translate_lists()                                            # lists again, now with ASW names
  tmsg("ASW names adopted for %d species; %d ASW-only species added to the backbone", length(ren), nrow(new_asw))
  if (length(ren)) save_table(data.frame(amphibiaweb_name = names(ren), asw_name = unname(ren),
                        match = xw_lists$match_type[match(paste("ASW", unname(ren)), paste(xw_lists$list_source, xw_lists$source_name))]),
             "asw_names_adopted")                               # READ this list once
  print(head(data.frame(AmphibiaWeb = names(ren), ASW = unname(ren)), 25))
}

if (nrow(clists)) {
  message("\nYour country lists, species per country (after translation to backbone names):")
  print(with(list_pairs, table(iso2, list_source)))
  not_in_bb <- xw_lists |> filter(!sci_name %in% bb$sci_name) |> distinct(source_name, .keep_all = TRUE)
  message(sprintf("  %d list names are not valid backbone species (ASW-AmphibiaWeb disagreements); first 20:", nrow(not_in_bb)))
  print(head(not_in_bb[, c("source_name", "match_type", "candidates")], 20))
  save_table(xw_lists |> left_join(clists |> group_by(list_source, name) |> summarise(countries = paste_sorted(iso2), .groups = "drop"),
                                   by = c("list_source", "source_name" = "name")), "country_lists_crosswalk")
  yr_from <- function(a) vapply(stringr::str_extract_all(ifelse(is.na(a), "", a), "\\b(17|18|19|20)\\d{2}\\b"),
                                function(v) if (length(v)) as.integer(tail(v, 1)) else NA_integer_, 1L)
  asw_year <- clists |> filter(list_source == "ASW") |> mutate(year_asw = yr_from(authority)) |>
    filter(!is.na(year_asw)) |> group_by(sci_name) |> summarise(year_asw = min(year_asw), .groups = "drop")
  tmsg("ASW authority gives the year described for %d species", nrow(asw_year))
}

#..............................................................................
#### 3. IUCN RANGES (the only range source) ####
#..............................................................................
if (USE_RANGE_CACHE && file.exists(RANGE_CACHE)) {
  iucn_rng <- readRDS(RANGE_CACHE)
  tmsg("RANGE CACHE loaded (%s): %d features — section 3 skipped", RANGE_CACHE, nrow(iucn_rng))
  # The v1.0/v1.1 cache also holds presence 3-4 polygons: apply today's filter.
  # (Seasonal is not stored in that cache; all amphibian polygons are resident.)
  n0 <- nrow(iucn_rng)
  iucn_rng <- iucn_rng[iucn_rng$shp_presence %in% IUCN_PRESENCE_KEEP, ]
  if ("shp_origin" %in% names(iucn_rng)) iucn_rng <- iucn_rng[iucn_rng$shp_origin %in% IUCN_ORIGIN_KEEP, ]
  if (nrow(iucn_rng) < n0) tmsg("  presence filter applied to the cache: %d -> %d polygons", n0, nrow(iucn_rng))
} else {
  shp_files <- iucn_files("shp")
  if (!length(shp_files)) stop("No .shp file in IUCN_RANGE_DIR (", IUCN_RANGE_DIR, ")")
  tmsg("IUCN ranges: reading %d shapefile(s)", length(shp_files))
  iucn_rng <- lapply(shp_files, function(f) {
    lyr <- sf::st_layers(f)$name[1]
    x <- sf::st_read(f, wkt_filter = study_bbox_wkt, quiet = TRUE)
    nm <- find_col(x, c("sci_name", "binomial")); pr <- find_col(x, "presence"); og <- find_col(x, "origin")
    fm <- find_col(x, c("family", "family_nam")); ct <- find_col(x, c("category", "code"))
    if (any(is.na(c(nm, pr, og)))) stop("IUCN file ", basename(f), " lacks sci_name/presence/origin. Columns: ",
                                        paste(names(x), collapse = ", "))
    se <- find_col(x, "seasonal")
    keep_rows <- function(x) x[[pr]] %in% IUCN_PRESENCE_KEEP & x[[og]] %in% IUCN_ORIGIN_KEEP &
                             (if (is.na(se)) TRUE else x[[se]] %in% IUCN_SEASONAL_KEEP)
    x <- x[keep_rows(x), ]
    hit <- lengths(sf::st_intersects(sf::st_transform(sf::st_make_valid(x), EQUAL_AREA_CRS), study_region)) > 0
    if (!any(hit)) return(NULL)
    x <- read_species_rows(f, lyr, nm, x[[nm]][hit])          # every row, worldwide
    x[keep_rows(x), ] |>
      transmute(iucn_name    = to_binomial(.data[[nm]]),
                iucn_family  = if (!is.na(fm)) title_family(.data[[fm]]) else NA_character_,
                shp_category = if (!is.na(ct)) as.character(.data[[ct]]) else NA_character_,
                shp_presence = as.integer(.data[[pr]]),
                shp_origin   = as.integer(.data[[og]]))
  }) |> bind_rows() |>
    filter(!is.na(iucn_name)) |>
    sf::st_make_valid() |> sf::st_transform(EQUAL_AREA_CRS) |> sf::st_make_valid()
  tmsg("IUCN ranges: %d features / %d species intersect the NCI study region",
       nrow(iucn_rng), n_distinct(iucn_rng$iucn_name))
  dir.create(dirname(RANGE_CACHE), recursive = TRUE, showWarnings = FALSE)
  saveRDS(iucn_rng, RANGE_CACHE, compress = FALSE)   # v1.1: uncompressed = ~16 min faster to write
  tmsg("RANGE CACHE saved to %s", RANGE_CACHE)
}

#..............................................................................
#### 4. TAXONOMY: IUCN map names -> AmphibiaWeb ####
#..............................................................................
# IUCN amphibian maps follow ASW as it was at each assessment (most from
# GAA2, 2016-2022). Since then many Andean frogs moved genus (e.g. Hypsiboas
# -> Boana, several Eleutherodactylus/Pristimantis rearrangements) or were
# split. The crosswalk (helpers file) handles that; READ the review CSV.
iucn_names_df <- sf::st_drop_geometry(iucn_rng) |> distinct(iucn_name, .keep_all = TRUE)
xw_iucn <- crosswalk_names(iucn_names_df$iucn_name, iucn_names_df$iucn_family) |> mutate(source = "IUCN_range")
message("\nCrosswalk result for IUCN map names (READ ambiguous / unmatched / merge / variant rows in the CSV):")
print(table(xw_iucn$match_type))
if (!any(grepl("^synonym", xw_iucn$match_type)) && nrow(xw_iucn) > 50)
  stop("Zero names resolved through the synonym list — check the 'synonymies' column of the taxonomy file.")
save_table(xw_iucn, "amphibian_taxonomy_reconciliation")

# Review template for you (only names that need a human)
todo <- xw_iucn |> filter(match_type %in% c("ambiguous", "unmatched", "epithet_rejected_claimed")) |>
  transmute(source_name, candidates, match_type, source_family,
            sci_name_valid = "", note = "",
            check_here = paste0("https://amphibiansoftheworld.amnh.org/amphib/basic_search?basic_query=",
                                gsub(" ", "+", source_name)))
if (nrow(todo)) {
  data.table::fwrite(todo, file.path(dirname(MANUAL_SYNONYMS_PATH), "amphibian_manual_synonyms_TODO.csv"))
  message(sprintf("  %d names need a human: see amphibian_manual_synonyms_TODO.csv (fill sci_name_valid, save as %s)",
                  nrow(todo), basename(MANUAL_SYNONYMS_PATH)))
}

iucn_rng$sci_name <- xw_iucn$sci_name[match(iucn_rng$iucn_name, xw_iucn$source_name)]

# One geometry per accepted species BEFORE any intersection (mammal bug #8).
iucn_spp <- union_by_species(iucn_rng)
iucn_spp$range_area_km2 <- as.numeric(sf::st_area(iucn_spp)) / 1e6
tmsg("IUCN ranges: %d accepted species after taxonomy (%d map names)", nrow(iucn_spp), nrow(xw_iucn))
lumped <- xw_iucn |> group_by(sci_name) |> filter(n() >= 2) |>
  summarise(iucn_names = paste_sorted(source_name), .groups = "drop")
if (nrow(lumped)) { message(sprintf("\n%d valid species carry 2+ IUCN map names (lumps; their maps were merged). First 20:", nrow(lumped)))
  print(head(as.data.frame(lumped), 20)) }

#..............................................................................
#### 5. IUCN RED LIST ATTRIBUTES (API v4 via rredlist >= 1.0.0) ####
#..............................................................................
# Same fetcher as reptiles (raw answers cached; 404 = "not on the Red List"
# cached; network errors retried next run). Amphibian additions:
#   * possibly_extinct      IUCN's "CR (Possibly Extinct)" tag
#   * bd_named              chytrid fungus (Batrachochytrium) named in threats
#   * authority             "(Lynch, 1980)" -> year described
if (!exists("rl_species_fn"))    rl_species_fn    <- function(genus, species) rredlist::rl_species(genus, species)
if (!exists("rl_assessment_fn")) rl_assessment_fn <- function(id) rredlist::rl_assessment(id)
cache_file_for <- function(name) file.path(CACHE_DIR, paste0(gsub(" ", "_", name), ".rds"))

get_en <- function(df, field = "description") {
  if (is.null(df) || length(df) == 0) return(character(0))
  if (is.data.frame(df)) {
    if (paste0(field, ".en") %in% names(df)) return(as.character(df[[paste0(field, ".en")]]))
    v <- df[[field]]
    if (is.data.frame(v) && "en" %in% names(v)) return(as.character(v$en))
    if (is.list(v)) return(vapply(v, function(z) if (is.list(z) && !is.null(z$en)) as.character(z$en) else as.character(z)[1], ""))
    return(as.character(v))
  }
  if (is.list(df) && !is.null(df[[field]])) { v <- df[[field]]; return(as.character(if (is.list(v) && !is.null(v$en)) v$en else v)) }
  character(0)
}
nz <- function(x, default = NA) if (is.null(x) || length(x) == 0) default else x[[1]]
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
      res <- list(query = name, found = FALSE); saveRDS(res, f); return(res) }
    message("   network/API error for ", name, " (will retry next run): ", conditionMessage(sp)); return(NULL)
  }
  a_tbl <- sp$assessments
  if (is.null(a_tbl) || NROW(a_tbl) == 0) { res <- list(query = name, found = FALSE); saveRDS(res, f); return(res) }
  a_tbl <- as.data.frame(a_tbl)
  is_global <- if ("scopes" %in% names(a_tbl))
    vapply(a_tbl$scopes, function(s) any(get_en(s) == "Global") ||
             any(as.character(if (is.data.frame(s)) s$code else NA) == "1"), logical(1)) else rep(TRUE, nrow(a_tbl))
  is_latest <- if ("latest" %in% names(a_tbl)) as.logical(a_tbl$latest) else rep(TRUE, nrow(a_tbl))
  pick <- which(is_global & is_latest); if (!length(pick)) pick <- which(is_latest); if (!length(pick)) pick <- 1
  Sys.sleep(IUCN_SLEEP_SEC)
  a <- tryCatch(rl_assessment_fn(a_tbl$assessment_id[pick[1]]), error = function(e) e)
  if (inherits(a, "error")) { message("   assessment download failed for ", name, " (will retry next run)"); return(NULL) }
  res <- list(query = name, found = TRUE, species = sp, assessment = a)
  saveRDS(res, f); res
}

parse_iucn <- function(raw) {
  empty <- data.frame(iucn_found = FALSE, iucn_sci_name = NA_character_, category = NA_character_,
                      year_published = NA_integer_, possibly_extinct = NA, possibly_extinct_wild = NA,
                      population_trend = NA_character_, elev_min = NA_real_, elev_max = NA_real_,
                      eoo_km2 = NA_real_, aoo_km2 = NA_real_, systems = NA_character_, habitats = NA_character_,
                      threats = NA_character_, threat_codes = NA_character_, bd_named = NA,
                      conservation_actions = NA_character_, countries = NA_character_,
                      iucn_regions = NA_character_, n_countries = NA_integer_, iucn_family = NA_character_,
                      authority = NA_character_, stringsAsFactors = FALSE)
  if (is.null(raw) || !isTRUE(raw$found)) return(empty)
  a <- raw$assessment; tx <- raw$species$taxon; si <- a$supplementary_info
  loc <- a$locations; ctry_codes <- character(0); region_codes <- character(0)
  if (!is.null(loc) && NROW(loc) > 0) {
    loc <- as.data.frame(loc)
    pres <- tolower(as.character(loc$presence)); orig <- tolower(as.character(loc$origin))
    ok <- (is.na(pres) | pres %in% c("extant", "probably extant", "possibly extant", "possibly extinct")) &
          (is.na(orig) | orig %in% c("native", "reintroduced"))
    codes <- toupper(sub("-.*$", "", as.character(loc$code[ok])))
    ctry_codes   <- sort(unique(codes[nchar(codes) == 2]))      # reptile v3.2 fix: 2-letter codes only
    region_codes <- sort(unique(codes[nchar(codes) != 2]))
  }
  num <- function(x) suppressWarnings(as.numeric(nz(x)))
  thr_txt <- tolower(paste(unlist(a$threats), collapse = " "))   # every text field of the threats table
  data.frame(
    iucn_found        = TRUE,
    iucn_sci_name     = as.character(nz(tx$scientific_name, raw$query)),
    category          = as.character(nz(a$red_list_category$code)),
    year_published    = suppressWarnings(as.integer(nz(a$year_published))),
    possibly_extinct  = as.logical(nz(a$possibly_extinct)),
    possibly_extinct_wild = as.logical(nz(a$possibly_extinct_in_the_wild)),
    population_trend  = en_text(a$population_trend),
    elev_min          = num(si$lower_elevation_limit),
    elev_max          = num(si$upper_elevation_limit),
    eoo_km2           = num(si$estimated_extent_of_occurence),       # one 'r' (mammal bug #2)
    aoo_km2           = num(si$estimated_area_of_occupancy),
    systems           = paste(get_en(a$systems), collapse = "; "),
    habitats          = paste(unique(get_en(a$habitats)), collapse = "; "),
    threats           = paste(unique(get_en(a$threats)), collapse = "; "),
    threat_codes      = paste(unique(as.character(if (is.data.frame(a$threats)) a$threats$code else NULL)), collapse = "; "),
    bd_named          = grepl("batrachochytrium|chytrid", thr_txt),
    conservation_actions = paste(unique(get_en(a$conservation_actions)), collapse = "; "),
    countries         = paste(ctry_codes, collapse = "; "),
    iucn_regions      = paste(region_codes, collapse = "; "),
    n_countries       = length(ctry_codes),
    iucn_family       = title_family(nz(tx$family_name, NA)),
    authority         = as.character(nz(tx$authority, NA)),
    stringsAsFactors  = FALSE)
}

all_species <- sort(unique(iucn_spp$sci_name))
alt_names <- bind_rows(data.frame(sci_name = iucn_rng$sci_name, q = iucn_rng$iucn_name, prio = 1),
                       data.frame(sci_name = all_species, q = all_species, prio = 2)) |>
  distinct(sci_name, q, .keep_all = TRUE) |> arrange(sci_name, prio)
tmsg("IUCN: querying up to %d spellings for %d species (cached ones are instant)", nrow(alt_names), length(all_species))
iucn_rows <- vector("list", length(all_species)); names(iucn_rows) <- all_species
for (k in seq_along(all_species)) {
  sp <- all_species[k]; qs <- alt_names$q[alt_names$sci_name == sp]
  got <- NULL; used <- NA_character_; failed <- FALSE
  for (q in qs) {
    raw <- fetch_iucn_raw(q)
    if (is.null(raw)) failed <- TRUE
    if (!is.null(raw) && isTRUE(raw$found)) { got <- raw; used <- q; break }
  }
  row <- parse_iucn(got); row$iucn_query_used <- used; row$sci_name <- sp
  row$iucn_status <- if (!is.null(got)) "assessed" else if (failed) "lookup_failed" else "not_on_red_list"
  iucn_rows[[sp]] <- row
  if (k %% 100 == 0) tmsg("  IUCN %d / %d", k, length(all_species))
}
iucn_attr <- bind_rows(iucn_rows)

message("\nIUCN fields — % of FOUND species with a value (read these; mammal lesson):")
found <- iucn_attr[iucn_attr$iucn_found, ]
for (f in c("category", "year_published", "possibly_extinct", "population_trend", "elev_min", "elev_max",
            "eoo_km2", "systems", "habitats", "threats", "countries", "authority"))
  message(sprintf("   %-18s %5.1f%%", f, 100 * mean(!is.na(found[[f]]) & found[[f]] != "")))
message(sprintf("   chytrid named as a threat: %d species", sum(found$bd_named %in% TRUE)))
message(sprintf("   (%d of %d species found on the Red List)", nrow(found), nrow(iucn_attr)))

# Cheap validity test: the category printed on the shapefile vs the API answer
shp_cat <- sf::st_drop_geometry(iucn_rng) |> filter(!is.na(shp_category)) |>
  distinct(sci_name, shp_category) |> group_by(sci_name) |> slice(1) |> ungroup()
chk <- inner_join(shp_cat, iucn_attr |> select(sci_name, category), by = "sci_name") |> filter(!is.na(category))
if (nrow(chk)) message(sprintf("  [check] shapefile category = API category for %.1f%% of %d species (differences = reassessed since the maps)",
                               100 * mean(chk$shp_category == chk$category), nrow(chk)))

#..............................................................................
#### 5b. YEAR OF DESCRIPTION ####
#..............................................................................
year_from_authority <- function(a) vapply(stringr::str_extract_all(ifelse(is.na(a), "", a), "\\b(17|18|19|20)\\d{2}\\b"),
                                          function(v) if (length(v)) as.integer(tail(v, 1)) else NA_integer_, 1L)
# Order of sources: AmphibiaWeb file -> ASW authority (your lists) -> IUCN authority -> GBIF
yr <- full_join(asw_year, data.frame(sci_name = iucn_attr$sci_name, year_iucn = year_from_authority(iucn_attr$authority)),
                by = "sci_name") |>
  full_join(aw_year |> select(sci_name, year_aw), by = "sci_name") |>
  mutate(year_described = coalesce(year_aw, year_asw, year_iucn)) |> select(sci_name, year_described)
five_ctry_spp <- union(bb$sci_name[bb$aw_iso2 != ""], list_pairs$sci_name)
need <- setdiff(five_ctry_spp, yr$sci_name[!is.na(yr$year_described)])   # 5-country species still without a year
yr_cache <- file.path(OUT_DIR, "year_described_gbif_cache.rds")
yr_gbif <- if (file.exists(yr_cache)) readRDS(yr_cache) else data.frame(sci_name = character(0), year_gbif = integer(0))
todo_yr <- setdiff(need, yr_gbif$sci_name)
if (FETCH_YEAR_FROM_GBIF && length(todo_yr) && requireNamespace("rgbif", quietly = TRUE)) {
  tmsg("Year described: asking GBIF's name service for %d species", length(todo_yr))
  got <- bind_rows(lapply(split(todo_yr, ceiling(seq_along(todo_yr) / 500)), function(ch) {
    r <- tryCatch(rgbif::name_backbone_checklist(data.frame(name = ch, class = "Amphibia")), error = function(e) NULL)
    if (is.null(r) || !"scientificName" %in% names(r)) return(data.frame(sci_name = ch, year_gbif = NA_integer_))
    ok <- !is.na(r$matchType) & r$matchType == "EXACT"
    data.frame(sci_name = ch, year_gbif = ifelse(ok, year_from_authority(r$scientificName), NA_integer_))
  }))
  yr_gbif <- bind_rows(yr_gbif, got); saveRDS(yr_gbif, yr_cache)
}
yr <- full_join(yr, yr_gbif, by = "sci_name") |> mutate(year_described = coalesce(year_described, year_gbif)) |>
  select(sci_name, year_described)
bb$year_described <- yr$year_described[match(bb$sci_name, yr$sci_name)]
backbone$bb <- bb
backbone$list_pairs <- list_pairs            # your ASW/AWEB country lists, for the GBIF script
saveRDS(backbone, file.path(OUT_DIR, "taxonomy_backbone_amphibians.rds"))   # used by the GBIF script
load_taxonomy_backbone(backbone)
tmsg("Year described known for %d of %d five-country species", sum(five_ctry_spp %in% yr$sci_name[!is.na(yr$year_described)]),
     length(five_ctry_spp))

#..............................................................................
#### 6. SPECIES MASTER TABLE ####
#..............................................................................
# 6a. range share per NCI country (last-resort endemism test)
tmsg("Range share per country: intersecting %d ranges with 5 countries", nrow(iucn_spp))
pairs <- sf::st_intersects(iucn_spp, ctry_union)
range_share <- bind_rows(lapply(seq_len(nrow(iucn_spp)), function(i) {
  js <- pairs[[i]]; if (!length(js)) return(NULL)
  sh <- vapply(js, function(j) safe_inter_km2(sf::st_geometry(iucn_spp)[i], sf::st_geometry(ctry_union)[j],
                                              iucn_spp$sci_name[i]), numeric(1))
  data.frame(sci_name = iucn_spp$sci_name[i], iso2 = ctry_union$iso2[js], share = sh / iucn_spp$range_area_km2[i])
})) |> filter(!is.na(share))
endemic_range_tbl <- if (nrow(range_share)) range_share |> group_by(sci_name) |>
  summarise(max_country_share = max(share), top_iso2 = iso2[which.max(share)], .groups = "drop") |>
  mutate(endemic_range = max_country_share >= ENDEMIC_RANGE_SHARE,
         endemic_range_country = ifelse(endemic_range, top_iso2, NA_character_)) else
  data.frame(sci_name = character(0), max_country_share = numeric(0), endemic_range = logical(0), endemic_range_country = character(0))

spp_master <- data.frame(sci_name = all_species, stringsAsFactors = FALSE) |>
  left_join(sf::st_drop_geometry(iucn_spp), by = "sci_name") |>
  left_join(iucn_attr, by = "sci_name") |>
  left_join(endemic_range_tbl |> select(-top_iso2), by = "sci_name") |>
  left_join(xw_iucn |> group_by(sci_name) |>
              summarise(iucn_map_names = paste_sorted(source_name), iucn_match = paste_sorted(match_type),
                        map_family = first(source_family), .groups = "drop"), by = "sci_name") |>
  left_join(sf::st_drop_geometry(iucn_rng) |> group_by(sci_name) |>
              summarise(only_possibly_extinct_polygons = all(shp_presence == 4), .groups = "drop"), by = "sci_name") |>
  left_join(bb |> select(sci_name, bb_family = family, subfamily, order, common_name, aw_n_countries, aw_iso2,
                         year_described), by = "sci_name") |>
  mutate(
    in_backbone   = sci_name %in% bb$sci_name,
    in_iucn_map   = TRUE,
    range_source  = "IUCN",
    family        = coalesce(bb_family, fam_std(map_family), fam_std(iucn_family)),
    family_report = family,                               # one family concept for amphibians
    category = case_when(iucn_status == "assessed" ~ category,
                         iucn_status == "not_on_red_list" ~ "NE",
                         TRUE ~ NA_character_),
    category = recode(category, "LR/lc" = "LC", "LR/nt" = "NT", "LR/cd" = "NT"),
    threatened = category %in% c("CR", "EN", "VU"),
    possibly_extinct = category %in% "CR" & (possibly_extinct %in% TRUE | possibly_extinct_wild %in% TRUE),
    assessment_age_yr   = CURRENT_YEAR - year_published,
    assessment_outdated = !is.na(assessment_age_yr) & assessment_age_yr > ASSESSMENT_OUTDATED_YEARS,
    # Endemism (single NCI country): IUCN countries -> AmphibiaWeb countries -> range share
    endemic_iucn = ifelse(iucn_status %in% "assessed" & !is.na(n_countries) & n_countries > 0,
                          n_countries == 1 & countries %in% NCI_ISO2, NA),
    endemic_aw   = ifelse(!is.na(aw_n_countries) & aw_n_countries > 0,
                          aw_n_countries == 1 & aw_iso2 %in% NCI_ISO2, NA),
    endemic        = coalesce(endemic_iucn, endemic_aw, endemic_range),
    endemic_source = case_when(!is.na(endemic_iucn) ~ "IUCN countries",
                               !is.na(endemic_aw)   ~ "AmphibiaWeb countries",
                               !is.na(endemic_range) ~ sprintf("IUCN range >= %.0f%% in one country", 100 * ENDEMIC_RANGE_SHARE),
                               TRUE ~ "unknown"),
    endemic_country = case_when(endemic_iucn %in% TRUE ~ countries,
                                is.na(endemic_iucn) & endemic_aw %in% TRUE ~ aw_iso2,
                                is.na(endemic_iucn) & is.na(endemic_aw) & endemic_range %in% TRUE ~ endemic_range_country,
                                TRUE ~ NA_character_),
    climate_threat = grepl("(^|; )11", threat_codes),
    extinct        = category %in% c("EX", "EW"),
    marine_class   = NA_character_,            # kept for shared dashboard code; amphibians are never marine
    is_marine_only = FALSE,
    ep_wege = ifelse(category %in% WEGE_CATEGORIES, unname(EP_WEGE[category]), NA_real_)
  ) |> select(-bb_family)

# Agreement between endemism sources (where both exist)
for (pr in list(c("endemic_iucn", "endemic_aw"), c("endemic_iucn", "endemic_range"))) {
  b <- spp_master[!is.na(spp_master[[pr[1]]]) & !is.na(spp_master[[pr[2]]]), ]
  message(sprintf("\nEndemism agreement %s vs %s (n = %d): %.1f%%", pr[1], pr[2], nrow(b),
                  100 * mean(b[[pr[1]]] == b[[pr[2]]])))
  print(table(b[[pr[1]]], b[[pr[2]]], dnn = pr))
}
both <- spp_master |> filter(!is.na(endemic_iucn), !is.na(max_country_share))
message("Calibration of ENDEMIC_RANGE_SHARE (IUCN answer taken as truth):")
for (t in c(0.90, 0.95, 0.98, 0.99)) { r <- both$max_country_share >= t
  message(sprintf("   share >= %.2f: agree %.1f%%  false-yes %d  false-no %d%s", t, 100 * mean(r == both$endemic_iucn),
                  sum(r & !both$endemic_iucn), sum(!r & both$endemic_iucn),
                  if (isTRUE(all.equal(t, ENDEMIC_RANGE_SHARE))) "   <- used" else "")) }

message("\nIUCN status / category (study-region species):")
print(table(status = spp_master$iucn_status, category = spp_master$category, useNA = "ifany"))
message(sprintf("Possibly extinct (CR-PE): %d species; maps made ONLY of 'possibly extinct' polygons: %d",
                sum(spp_master$possibly_extinct), sum(spp_master$only_possibly_extinct_polygons %in% TRUE)))
message(sprintf("Map species not valid in the backbone (unmatched/ambiguous, kept as-is): %d", sum(!spp_master$in_backbone)))

#..............................................................................
#### 7. WHICH SPECIES ARE IN WHICH AREA ####
#..............................................................................
# One basis, "iucn": native, resident, extant polygons (section 0 filters).
species_in_layer <- function(spp_sf, lid) {
  poly <- nci[[lid]]; hits <- sf::st_intersects(spp_sf, poly)
  if (!sum(lengths(hits))) return(NULL)
  data.frame(layer = lid, basis = "iucn", area_code = poly$area_code[unlist(hits)],
             sci_name = rep(spp_sf$sci_name, lengths(hits)), stringsAsFactors = FALSE)
}
presence_long <- bind_rows(lapply(names(nci), function(lid) { r <- species_in_layer(iucn_spp, lid)
  tmsg("  presence: layer %s done", lid); r })) |> distinct()

extinct_names <- spp_master$sci_name[spp_master$extinct]
if (length(extinct_names)) {
  message("Removed from all richness counts (IUCN EX/EW): ", paste(extinct_names, collapse = ", "))
  presence_long <- presence_long |> filter(!sci_name %in% extinct_names)
}

# Area -> country, and the country-consistency flag from AmphibiaWeb (same
# idea as the reptile RD_<country> check: IUCN polygons that spill over a
# border are FLAGGED, never deleted).
area_iso <- bind_rows(lapply(names(nci), function(lid) {
  p <- nci[[lid]]
  key <- if (lid == "country") ctry$iso2[match(p$area_code, ctry$area_code)] else if ("pais" %in% names(p))
    unname(ISO2_BY_NAME[tolower(stringi::stri_trans_general(p$pais, "Latin-ASCII"))]) else NA_character_
  data.frame(layer = lid, area_code = p$area_code, area_country = key, stringsAsFactors = FALSE)
})) |> distinct(layer, area_code, .keep_all = TRUE)
# species x country pairs = AmphibiaWeb global file (isocc) + your ASW and
# AmphibiaWeb country lists (a species counts as listed if ANY source lists it)
aw_pairs <- bind_rows(bb |> filter(aw_iso2 != "") |> select(sci_name, aw_iso2) |>
                        tidyr::separate_rows(aw_iso2, sep = "; ") |> rename(iso2 = aw_iso2),
                      list_pairs |> select(sci_name, iso2)) |>
  filter(!is.na(sci_name), !is.na(iso2), iso2 != "") |> distinct()
presence_long <- presence_long |> left_join(area_iso, by = c("layer", "area_code")) |>
  mutate(listed_in_country = ifelse(is.na(area_country) | !nrow(aw_pairs), NA,
                                    paste(sci_name, area_country) %in% paste(aw_pairs$sci_name, aw_pairs$iso2)))
sp_flag <- presence_long |> filter(layer == "pa", listed_in_country %in% FALSE) |> distinct(sci_name, area_country)
message(sprintf("  [check] NCI areas: %d species x country pairs where AmphibiaWeb does not list the species for that country (border spill-over or split). First 25:",
                nrow(sp_flag)))
print(head(as.data.frame(sp_flag), 25))

no_pres <- setdiff(spp_master$sci_name[!spp_master$extinct], presence_long$sci_name)
if (length(no_pres)) { message(sprintf("%d species touch the study region's bounding area but no layer polygon: dropped.", length(no_pres)))
  spp_master <- spp_master |> filter(!sci_name %in% no_pres) }
save_table(presence_long, "amphibian_species_by_area_long")

# --- MAPPING GAP: AmphibiaWeb species of the 5 countries with NO IUCN map ----
# These cannot appear in ANY count. For amphibians this is THE assessment gap.
gap <- aw_pairs |> filter(!sci_name %in% spp_master$sci_name) |>
  group_by(sci_name) |> summarise(countries = paste(sort(unique(iso2)), collapse = "; "), .groups = "drop") |>
  left_join(bb |> select(sci_name, family, order, year_described), by = "sci_name") |>
  mutate(period = cut(year_described, c(0, 2000, 2015, 2020, 2100),
                      labels = c("before 2001", "2001-2015", "2016-2020", "2021 or later")))
# v1.3: three gap types. Since the filter keeps only native, extant polygons,
# a species whose IUCN map is ONLY "possibly extinct", "possibly extant",
# "uncertain" or introduced is now a gap species too — labelled apart, so it
# is not confused with a map that merely stops at a border.
dbf_all <- bind_rows(lapply(iucn_files("dbf"), function(idbf) {
  ia <- tryCatch(as.data.frame(sf::st_read(idbf, quiet = TRUE)), error = function(e) NULL)
  if (is.null(ia)) return(NULL)
  nmc <- find_col(ia, c("sci_name", "binomial")); fmc <- find_col(ia, c("family", "family_nam"))
  data.frame(raw = ia[[nmc]], fam = if (!is.na(fmc)) ia[[fmc]] else NA_character_,
             ok = ia$presence %in% IUCN_PRESENCE_KEEP & ia$origin %in% IUCN_ORIGIN_KEEP)
}))
dbf_all$bn <- to_binomial(dbf_all$raw)
dbf_names <- dbf_all |> filter(!is.na(bn)) |> distinct(bn, .keep_all = TRUE)
dbf_xw <- crosswalk_names(dbf_names$bn, dbf_names$fam)
dbf_all$sci_name <- dbf_xw$sci_name[match(dbf_all$bn, dbf_xw$source_name)]
dbf_sp <- dbf_all |> filter(!is.na(sci_name)) |> group_by(sci_name) |> summarise(any_ok = any(ok), .groups = "drop")
gap <- gap |> mutate(gap_type = case_when(
  sci_name %in% dbf_sp$sci_name[dbf_sp$any_ok]  ~ "IUCN map exists but misses NCI layers (border, island, split)",
  sci_name %in% dbf_sp$sci_name[!dbf_sp$any_ok] ~ "IUCN map only possibly extinct / possibly extant / uncertain / introduced (excluded by the filter)",
  TRUE                                          ~ "no IUCN map anywhere (not assessed, or described after its assessment)"))
n5 <- n_distinct(aw_pairs$sci_name)
message(sprintf("\nMAPPING GAP: %d of %d listed species of the 5 countries (AmphibiaWeb + ASW lists) (%.0f%%) have no IUCN map here.",
                nrow(gap), n5, 100 * nrow(gap) / max(n5, 1)))
print(table(gap$gap_type, droplevels(gap$period), useNA = "ifany"))
print(gap |> count(countries, sort = TRUE) |> head(10))
save_table(gap, "aw_species_without_range_map")

#..............................................................................
#### 7b. RANGE-RESTRICTED THRESHOLD — measured ####
#..............................................................................
# Amphibian ranges are MUCH smaller than reptile ranges (many Andean frogs are
# known from one valley), so expect the measured quartile to fall below the
# 10,000 km2 floor and a large share of species to be range-restricted.
# Small IUCN polygons also reflect ignorance (species known from 1-3 sites):
# the family/genus printout below shows where that applies (Pristimantis!).
range_pop <- function(lid) {
  sp <- unique(presence_long$sci_name[presence_long$layer == lid])
  spp_master |> filter(sci_name %in% sp, !is.na(range_area_km2)) |> pull(range_area_km2)
}
q_of <- function(v) if (length(v)) unname(quantile(v, THRESHOLD_QUANTILE, type = 7)) else NA_real_
pop_country <- range_pop("country"); pop_pa <- range_pop("pa")
q1_country <- q_of(pop_country); q1_pa <- q_of(pop_pa)

q1_global <- NA_real_; n_global <- NA_integer_
if (COMPUTE_GLOBAL_Q1) {
  glob <- bind_rows(lapply(iucn_files("shp"), function(f) {
    lyr <- sf::st_layers(f); n_feat <- lyr$features[1]
    bind_rows(lapply(seq(0, n_feat - 1, by = 2000), function(off) {
      x <- sf::st_read(f, quiet = TRUE, query = sprintf('SELECT * FROM "%s" WHERE FID >= %d AND FID < %d', lyr$name[1], off, off + 2000))
      nm <- find_col(x, c("sci_name", "binomial"))
      x <- x[x$presence %in% IUCN_PRESENCE_KEEP & x$origin %in% IUCN_ORIGIN_KEEP, ]
      data.frame(nm = x[[nm]], a = as.numeric(sf::st_area(sf::st_transform(sf::st_make_valid(x), EQUAL_AREA_CRS))) / 1e6)
    }))
  })) |> group_by(nm) |> summarise(a = sum(a), .groups = "drop")
  q1_global <- q_of(glob$a); n_global <- nrow(glob)
}

q1_used <- switch(THRESHOLD_POPULATION, country = q1_country, pa = q1_pa)
RANGE_THRESHOLD_KM2 <- min(max(q1_used, KBA_FLOOR_KM2), KBA_CAP_KM2)
threshold_rule <- if (q1_used < KBA_FLOOR_KM2) "KBA floor (quartile below 10,000 km2)" else
                  if (q1_used > KBA_CAP_KM2) "KBA cap (quartile above 50,000 km2)" else "measured lowest quartile"
threshold_tbl <- data.frame(
  population = c("5 NCI countries (country layer)", "NCI protected areas (pa layer)", "World (all IUCN amphibians)"),
  n_species = c(length(pop_country), length(pop_pa), n_global),
  q25_km2 = round(c(q1_country, q1_pa, q1_global)),
  median_km2 = round(c(median(pop_country), median(pop_pa), if (COMPUTE_GLOBAL_Q1) median(glob$a) else NA)),
  used = c(THRESHOLD_POPULATION == "country", THRESHOLD_POPULATION == "pa", FALSE))
message("\n=== RANGE-RESTRICTED THRESHOLD ==="); print(threshold_tbl)
message(sprintf("THRESHOLD USED: %s km2 (%s). Share of 5-country species at or below it: %.0f%%",
                format(round(RANGE_THRESHOLD_KM2), big.mark = ","), threshold_rule,
                100 * mean(pop_country <= RANGE_THRESHOLD_KM2)))
save_table(cbind(threshold_tbl, threshold_used_km2 = round(RANGE_THRESHOLD_KM2), rule = threshold_rule),
           "range_threshold_amphibians")

spp_master <- spp_master |> mutate(range_restricted = ifelse(is.na(range_area_km2), NA, range_area_km2 <= RANGE_THRESHOLD_KM2))
rr_pa <- spp_master |> filter(range_restricted %in% TRUE, sci_name %in% presence_long$sci_name[presence_long$layer == "pa"])
message(sprintf("\nRange-restricted species in NCI areas: %d. By family / genus:", nrow(rr_pa)))
print(head(sort(table(rr_pa$family), decreasing = TRUE), 10))
print(head(sort(table(genus_of(rr_pa$sci_name)), decreasing = TRUE), 10))
message("Their IUCN categories (a high DD share = small range partly reflects few surveys):")
print(table(rr_pa$category, useNA = "ifany"))
save_table(spp_master, "amph_spp_master")

#..............................................................................
#### 8. WEGE (Farooq et al. 2020, exactly as in the authors' WEGE R package) ####
#..............................................................................
# Nov 2026 (Simon's review): for every assessed species present in the area,
#   WEGE = sum( sqrt(WE) x ER ),  WE = 1 / global range size (km2),
#   ER = extinction-risk weight (LC .0009, NT .0071, VU .0513, EN .4276, CR .9688, DD = VU).
# WE uses the species' WHOLE global range, not the part inside the area (this is
# what get_wege() in Farooq's package does). So no range x area intersection is
# needed any more, and this section now takes seconds instead of hours.
wege_tbl <- list()
for (lid in intersect(WEGE_LAYERS, names(nci))) {
  pl <- presence_long |> filter(layer == lid, basis == "iucn") |>
    left_join(spp_master |> select(sci_name, category, ep_wege, range_area_km2), by = "sci_name") |>
    filter(!is.na(ep_wege), !is.na(range_area_km2), range_area_km2 > 0)
  if (!nrow(pl)) next
  pl$w <- sqrt(1 / pl$range_area_km2) * pl$ep_wege
  wege_tbl[[lid]] <- pl |> group_by(layer, area_code) |>
    summarise(wege = sum(w),
              wege_threatened = sum(ifelse(category %in% WEGE_THREATENED, w, 0)),
              wege_share_dd_pct = round(100 * sum(ifelse(category %in% "DD", w, 0)) / sum(w), 1),
              wege_top_species = paste(head(sci_name[order(-w)], 3), collapse = "; "),
              wege_top1_pct = round(100 * max(w) / sum(w), 1),   # 22 Nov: share of the score from the top species
              wege_without_top1 = sum(w) - max(w),               # robustness: score without that species
              .groups = "drop")
  tmsg("  WEGE: layer %s done (%d species-area pairs)", lid, nrow(pl))
}
wege_tbl <- bind_rows(wege_tbl)
if (!nrow(wege_tbl)) wege_tbl <- data.frame(layer = character(0), area_code = character(0), wege = numeric(0),
                                            wege_threatened = numeric(0), wege_share_dd_pct = numeric(0),
                                            wege_top_species = character(0), wege_top1_pct = numeric(0),
                                            wege_without_top1 = numeric(0))

#..............................................................................
#### 9. PER-AREA METRICS — same columns as the bird / reptile `metrics` table ####
#..............................................................................
# Per-area counts are valid PER AREA ONLY: never add them up (handoff §4.1).
sm <- data.table::as.data.table(spp_master); data.table::setkey(sm, sci_name)
area_info <- bind_rows(lapply(names(nci), function(lid) {
  p <- nci[[lid]]
  data.frame(layer = lid, area_code = p$area_code,
             norm_name = if ("norm_name" %in% names(p)) p$norm_name else NA_character_,
             pais = if ("pais" %in% names(p)) p$pais else NA_character_,
             area_sqkm = as.numeric(sf::st_area(p)) / 1e6, stringsAsFactors = FALSE) |>
    group_by(layer, area_code) |> summarise(norm_name = first(norm_name), pais = first(pais),
                                            area_sqkm = sum(area_sqkm), .groups = "drop")
}))
count_rr <- function(m, thr) sum(m$range_area_km2 <= thr, na.rm = TRUE)
build_metrics <- function(b) {
  pl <- presence_long |> filter(basis == b)
  per_area <- pl |> group_by(layer, area_code) |> summarise(spp = list(sort(unique(sci_name))), .groups = "drop")
  stats <- lapply(per_area$spp, function(s) { m <- sm[s]
    c(richness = length(s), richness_excl_marine_only = length(s),
      n_threatened = sum(m$threatened), n_cr = sum(m$category %in% "CR"), n_en = sum(m$category %in% "EN"),
      n_vu = sum(m$category %in% "VU"), n_nt = sum(m$category %in% "NT"), n_dd = sum(m$category %in% "DD"),
      n_unassessed = sum(m$category %in% "NE"), n_lookup_failed = sum(is.na(m$category)),
      n_possibly_extinct = sum(m$possibly_extinct %in% TRUE),
      n_bd_threat = sum(m$bd_named %in% TRUE), n_climate_threat = sum(m$climate_threat %in% TRUE),
      n_endemic = sum(m$endemic %in% TRUE), n_endemic_unknown = sum(is.na(m$endemic)), n_marine = 0,
      n_range_restricted = count_rr(m, RANGE_THRESHOLD_KM2),
      range_rarity = sum(1 / m$range_area_km2[!is.na(m$range_area_km2) & m$range_area_km2 > 0]),
      n_outdated_assessment = sum(m$assessment_outdated %in% TRUE)) })
  bind_cols(per_area |> mutate(spp_list = vapply(spp, paste, "", collapse = "; ")) |> select(-spp),
            as.data.frame(do.call(rbind, stats))) |>
    right_join(area_info, by = c("layer", "area_code")) |>
    mutate(across(c(richness:n_outdated_assessment), ~ tidyr::replace_na(.x, 0)),
           spp_list = tidyr::replace_na(spp_list, ""), basis = b,
           pct_threatened = ifelse(richness > 0, round(100 * n_threatened / richness, 1), 0),
           richness_per_km2 = ifelse(area_sqkm > 0, richness / area_sqkm, 0), threat_score = n_threatened,
           biodiv_surplus_std = NA_real_, n_micro_endemic = NA_integer_, n_small_range = NA_integer_,
           n_migratory = NA_integer_, n_full_migrant = NA_integer_, n_altitudinal_migrant = NA_integer_,
           n_nomadic = NA_integer_, n_boreal = NA_integer_) |>
    left_join(pl |> group_by(layer, area_code) |>
                summarise(n_not_country_listed = sum(listed_in_country %in% FALSE), .groups = "drop"),
              by = c("layer", "area_code")) |>
    mutate(n_not_country_listed = tidyr::replace_na(n_not_country_listed, 0L)) |>
    left_join(if (b == "iucn") wege_tbl else wege_tbl[0, ], by = c("layer", "area_code")) |>
    mutate(wege = ifelse(b == "iucn" & layer %in% WEGE_LAYERS & is.na(wege), 0, wege))
}
amph_metrics <- build_metrics("iucn")
save_table(amph_metrics, "amph_metrics_iucn")

pa_spp <- presence_long |> filter(layer == "pa", basis == "iucn") |> group_by(area_code) |> summarise(spp = list(unique(sci_name)), .groups = "drop")
alt_thr <- RANGE_THRESHOLD_KM2 * 1.5
rr_now <- vapply(pa_spp$spp, function(s) count_rr(sm[s], RANGE_THRESHOLD_KM2), numeric(1))
rr_alt <- vapply(pa_spp$spp, function(s) count_rr(sm[s], alt_thr), numeric(1))
if (length(rr_now) >= 3 && sd(rr_now) > 0 && sd(rr_alt) > 0) {
  top_n <- min(30, length(rr_now))
  overlap <- length(intersect(pa_spp$area_code[order(-rr_now)][1:top_n], pa_spp$area_code[order(-rr_alt)][1:top_n]))
  message(sprintf("\nThreshold robustness (pa): %s vs %s km2 -> Spearman rho = %.2f; %d of top %d shared (reptiles 0.98, 27/30)",
                  format(round(RANGE_THRESHOLD_KM2), big.mark = ","), format(round(alt_thr), big.mark = ","),
                  cor(rr_now, rr_alt, method = "spearman"), overlap, top_n))
}

#..............................................................................
#### 10. LAYER TOTALS (distinct species = UNION, never a sum) ####
#..............................................................................
table01 <- presence_long |>
  left_join(spp_master |> select(sci_name, threatened, endemic, category, range_restricted, possibly_extinct, bd_named),
            by = "sci_name") |>
  distinct(layer, basis, sci_name, .keep_all = TRUE) |> group_by(layer, basis) |>
  summarise(species = n(), threatened = sum(threatened), possibly_extinct = sum(possibly_extinct %in% TRUE),
            endemic = sum(endemic %in% TRUE), endemic_unknown = sum(is.na(endemic)),
            range_restricted = sum(range_restricted %in% TRUE), data_deficient = sum(category %in% "DD"),
            not_assessed = sum(category %in% "NE"), lookup_failed = sum(is.na(category)),
            bd_named = sum(bd_named %in% TRUE), .groups = "drop") |>
  arrange(match(layer, names(LAYER_FILES)))
table01 <- table01 |> left_join(gap |> tidyr::separate_rows(countries, sep = "; ") |> distinct(sci_name) |>
                                  summarise(layer = "country", species_without_map = n()), by = "layer")
message("\n=== AMPHIBIAN LAYER TOTALS (distinct species, IUCN maps) ==="); print(as.data.frame(table01))
save_table(table01, "table01_amphibians")

if (!is.na(OLD_PA_REFERENCE) && file.exists(OLD_PA_REFERENCE)) {
  old <- as.data.frame(data.table::fread(OLD_PA_REFERENCE, encoding = "Latin-1"))
  oc <- find_col(old, c("PA_ID", "CA_ID", "area_code")); ob <- find_col(old, c("sci_name", "binomial", "species"))
  op <- find_col(old, "presence"); oo <- find_col(old, "origin")
  # Report No. 01 kept every polygon; compare like with like: extant + native
  if (!is.na(op) && !is.na(oo)) {
    message(sprintf("\n[compare] Report No. 01 file: %d species with all polygons; %d with extant (presence 1) native polygons only",
                    n_distinct(old[[ob]]), n_distinct(old[[ob]][old[[op]] == 1 & old[[oo]] == 1])))
    old <- old[old[[op]] %in% 1:3 & old[[oo]] %in% 1:2, ]
  }
  new_pa <- presence_long |> filter(layer == "pa", basis == "iucn")
  message(sprintf("[compare] NCI areas, extant native polygons: Report No. 01 %d names -> now %d species (current names). Names only in the old list: %d; only in the new: %d",
                  n_distinct(old[[ob]]), n_distinct(new_pa$sci_name), length(setdiff(unique(old[[ob]]), new_pa$sci_name)),
                  length(setdiff(unique(new_pa$sci_name), old[[ob]]))))
  old_rich <- old |> group_by(code = suppressWarnings(as.integer(gsub("\\D", "", .data[[oc]])))) |>
    summarise(old = n_distinct(.data[[ob]]), .groups = "drop")
  cmp <- new_pa |> count(area_code, name = "new") |> mutate(code = suppressWarnings(as.integer(gsub("\\D", "", area_code)))) |>
    inner_join(old_rich, by = "code")
  if (nrow(cmp)) message(sprintf("[compare] %d areas paired by number (PA_ID = PA_xxxx?); identical in %d, within +/-3 in %d; Spearman rho = %.2f. Few pairs or low rho = the IDs are not the same numbering.",
                                 nrow(cmp), sum(cmp$new == cmp$old), sum(abs(cmp$new - cmp$old) <= 3),
                                 suppressWarnings(cor(cmp$new, cmp$old, method = "spearman"))))
}

message("\nTop 10 NCI protected areas by amphibian richness:")
print(amph_metrics |> filter(layer == "pa") |> arrange(desc(richness)) |>
        select(area_code, norm_name, richness, n_threatened, n_endemic, n_range_restricted, wege) |>
        head(10) |> as.data.frame())

n_failed <- sum(spp_master$iucn_status %in% "lookup_failed")
if (n_failed > 0) { msg <- sprintf("%d species could NOT be checked against IUCN (network). Category NA, not NE. Re-run until 0.", n_failed)
  if (FINAL_RUN) stop(msg) else warning(msg, call. = FALSE) }

#..............................................................................
#### 11. SIMPLIFIED RANGES (species explorer + GBIF native-range test) ####
#..............................................................................
if (WRITE_SIMPLIFIED_RANGES) {
  simp <- iucn_spp |> sf::st_simplify(dTolerance = SIMPLIFY_TOL_M, preserveTopology = TRUE) |>
    sf::st_make_valid() |> sf::st_transform(4326)
  simp <- simp[!sf::st_is_empty(simp), ] |> left_join(spp_master |> select(sci_name, family, category), by = "sci_name")
  dir.create(RDS_DIR, showWarnings = FALSE)
  saveRDS(simp, file.path(RDS_DIR, "amphibian_species_ranges_simplified.rds"))
  tmsg("Simplified ranges: %d species, %.1f MB", nrow(simp),
       file.size(file.path(RDS_DIR, "amphibian_species_ranges_simplified.rds")) / 1e6)
}
tmsg("=== AMPHIBIAN PIPELINE DONE ===")
