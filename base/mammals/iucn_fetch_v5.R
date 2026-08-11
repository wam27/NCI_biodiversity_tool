# =============================================================================
# iucn_fetch_v5.R
# IUCN Red List API v4 — fetch + parse module
# =============================================================================
# Written against the ACTUAL response structure returned by rredlist 1.1.1 /
# IUCN API 2026-1, verified with probe_iucn_structure.R and a live self-test.
#
# FIXED IN v3 (both found by the self-test, both would have corrupted results):
#   1. n_countries was always 1. Inside tibble(), later arguments see EARLIER
#      COLUMNS, so `n_countries = length(countries)` was measuring the length
#      of the collapsed string, not the country vector. Since endemism derives
#      from n_countries, EVERY species would have been flagged endemic.
#      Fixed by computing the count before the tibble is built.
#   2. EOO/AOO never matched. The real field is `estimated_extent_of_occurence`
#      — IUCN spells "occurrence" with one 'r'. Pattern widened to
#      "extent.*occur".
#
# ADDED IN v3, now that the real supplementary_info names are known:
#   movement_patterns, area_restricted, number_of_locations, population_size,
#   severely_fragmented, continuing_decline, no_of_subpopulations,
#   congregatory, conservation_actions_in_place.
#
# FIXED IN v5 (found by the endemism disagreement list on the v6 run):
#   PRESENCE FILTER dropped "Possibly Extinct" locations, so CR species flagged
#   Possibly Extinct ended up with n_countries = 0 and no endemism at all.
#   Three such species appeared in the disagreement file. Now retained.
#
# FIXED IN v4 (found by the first full pipeline run, 1,257 species):
#   SUB-NATIONAL CODE BUG. IUCN's `locations` table mixes ISO2 country codes
#   (CO, VE, BR) with sub-national subdivision codes (CLM-OO, VEN-OO, BZN-RO).
#   v3 counted both, so genuine endemics listed as "CLM-OO;CO" got
#   n_countries = 2 and endemic = FALSE. This suppressed ~103 endemics out of
#   ~320 — a third of the total. v4 keeps ISO2 codes only and carries the
#   sub-national codes in `subnational_codes` / `n_subnational`.
#   Endemism agreement with IUCN's own flag should rise from 91.5% to ~99.7%.
#
# ALSO CHANGED IN v4:
#   The cache now stores RAW rl_assessment() responses instead of parsed rows,
#   so parser fixes no longer require re-fetching. A v3 cache is detected,
#   backed up and discarded automatically (one-off ~15 min re-fetch).
#
# FIELD SPARSITY, measured on the full 1,257-species region fetch (not a probe):
#   n_subpopulations 1.1% | congregatory 1.2% | population_size 2.5% |
#   aoo_km2 4.6% | n_locations_iucn 7.2% | movement_patterns 9.2% |
#   area_restricted 12.5% | criteria 19.6% | generation_length 23.4% |
#   threat_max_impact 41.8% | eoo_km2 47.6% | min_elev 53.7% | max_elev 64.1% |
#   habitat_codes 98.7% | countries 99.4% | category 99.8%
#
#   NOTE ON movement_patterns: a 6-species probe returned all NA and I wrongly
#   concluded IUCN never fills it for mammals. At scale it IS populated for
#   9.2% — and with the SAME vocabulary as the bird pipeline (Full Migrant,
#   Altitudinal Migrant, Nomadic, Not a Migrant). Lesson: do not generalise
#   field availability from a handful of records.
#   EOO/AOO appear only for criterion-B listings (Santamartamys: 90 km2).
#
# VERIFIED WORKING: category, criteria, year_published, population_trend,
#   countries + n_countries + endemic_iucn (cross-checked against IUCN's own
#   endemic flag), min/max elevation, generation_length, severely_fragmented,
#   threats + max impact, conservation actions, use and trade.
#
# VERIFIED supplementary_info field names (2026-1):
#   area_restricted_is_restricted | number_of_locations |
#   upper_elevation_limit | lower_elevation_limit | lower_depth_limit |
#   upper_depth_limit | population_size | population_severely_fragmented |
#   population_continuing_decline | generational_length | congregatory |
#   movement_patterns | continuing_decline_in_area |
#   conservation_actions_in_place | identification_information |
#   extreme_fluctuations | no_of_subpopulations | ... |
#   estimated_area_of_occupancy | estimated_extent_of_occurence | ...
#
# WHY THIS IS A SEPARATE FILE
#   1. It is the part most likely to break when IUCN changes their API — one
#      file to fix instead of hunting through an 800-line pipeline.
#   2. You need the identical code again for the GBIF occurrence pipeline.
#   3. You can test it on five species in 30 seconds instead of running the
#      whole pipeline for two hours.
#
# USAGE
#   source("iucn_fetch_v2.R")
#   idx  <- iucn_build_index("Mammalia", "cache/mammal_index.parquet")
#   dat  <- iucn_fetch_species(c("Tapirus pinchaque","Tremarctos ornatus"),
#                              index = idx, cache_file = "cache/iucn_cache.rds")
#
# TWO-STAGE DESIGN (this is the efficiency win)
#   STAGE 1  rl_class() paginated once -> scientific name, assessment_id,
#            category, criteria, year published, possibly_extinct FOR EVERY
#            MAMMAL. Costs ~70 calls total, not one per species.
#   STAGE 2  rl_assessment(id) per species -> locations, threats, habitats,
#            conservation actions, use & trade, elevation.
#            One call per species (rl_species_latest would cost two).
# =============================================================================

suppressPackageStartupMessages({
  library(rredlist)
  library(dplyr)
  library(tibble)
  library(stringr)
  library(purrr)
})

# =============================================================================
# 0. SAFE ACCESSORS
# =============================================================================
# The API returns list() of length 0 for absent sections (verified: Caenolestes
# fuliginosus has conservation_actions = list(), use_and_trade = list(),
# criteria = NULL). Every accessor must survive that without erroring.
# -----------------------------------------------------------------------------

.chr1 <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA_character_)
  v <- as.character(unlist(x, use.names = FALSE))
  if (length(v) == 0 || all(is.na(v))) NA_character_ else v[1]
}

.num1 <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA_real_)
  v <- suppressWarnings(as.numeric(unlist(x, use.names = FALSE)))
  if (length(v) == 0 || all(is.na(v))) NA_real_ else v[1]
}

.lgl1 <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA)
  v <- unlist(x, use.names = FALSE)
  if (length(v) == 0) NA else as.logical(v[1])
}

# Is this element a usable data.frame with rows?
.is_df <- function(x) is.data.frame(x) && nrow(x) > 0

# Pull the English description out of a nested `description` column.
# VERIFIED: locations/habitats/threats/systems all carry description as a
# nested data.frame with an `en` column.
.desc_en <- function(df) {
  if (!.is_df(df) || !"description" %in% names(df)) return(character(0))
  d <- df$description
  if (is.data.frame(d)) return(as.character(d$en))
  as.character(unlist(d, use.names = FALSE))
}

.codes <- function(df) {
  if (!.is_df(df) || !"code" %in% names(df)) return(character(0))
  as.character(df$code)
}

# Any code whose top-level (or deeper) prefix matches?  "2_1_3" starts with "2_"
.has_code <- function(codes, prefix) {
  if (length(codes) == 0) return(FALSE)
  any(startsWith(codes, prefix), na.rm = TRUE)
}

# Category code out of red_list_category (list of 3; first element is the
# scheme version "3.1", so we cannot just take [[1]]).
.cat_code <- function(rlc) {
  if (is.null(rlc) || length(rlc) == 0) return(NA_character_)
  if (!is.null(rlc$code)) return(toupper(.chr1(rlc$code)))
  valid <- c("LC","NT","VU","EN","CR","EW","EX","DD","NE",
             "LR/LC","LR/NT","LR/CD")
  v <- toupper(as.character(unlist(rlc, use.names = FALSE)))
  hit <- v[v %in% valid]
  if (length(hit)) hit[1] else NA_character_
}

# population_trend is list(description = list(en = "Decreasing"), code = ...)
.trend <- function(pt) {
  if (is.null(pt) || length(pt) == 0) return(NA_character_)
  if (!is.null(pt$description)) {
    d <- pt$description
    if (is.list(d) && !is.null(d$en)) return(.chr1(d$en))
    return(.chr1(d))
  }
  .chr1(pt)
}


# =============================================================================
# 1. SUPPLEMENTARY INFO — the one part the probe could not resolve
# =============================================================================
# supplementary_info is a 29-element list; its first element was NULL so the
# probe could not show field names. We therefore match by pattern and print
# the real names ONCE on the first fetch. Check that printout and, if the
# elevation fields are named something unexpected, add the name to the
# pattern vectors below.
# -----------------------------------------------------------------------------
.SUPP_NAMES_SHOWN <- new.env(parent = emptyenv())
.SUPP_NAMES_SHOWN$done <- FALSE

.supp_get <- function(supp, patterns) {
  if (is.null(supp) || length(supp) == 0) return(NA_real_)
  nms <- names(supp)
  if (is.null(nms)) return(NA_real_)
  for (p in patterns) {
    hit <- nms[grepl(p, nms, ignore.case = TRUE)]
    for (h in hit) {
      v <- .num1(supp[[h]])
      if (!is.na(v)) return(v)
    }
  }
  NA_real_
}

.supp_report_once <- function(supp) {
  if (.SUPP_NAMES_SHOWN$done) return(invisible())
  .SUPP_NAMES_SHOWN$done <- TRUE
  cat("\n   [diagnostic] supplementary_info field names (verify elevation/EOO/AOO):\n")
  cat("   ", paste(names(supp), collapse = " | "), "\n\n", sep = "")
}

# Text-valued twin of .supp_get(). Needed for movement_patterns, congregatory,
# area_restricted_is_restricted, population_severely_fragmented,
# population_continuing_decline and conservation_actions_in_place, which come
# back as strings or logicals rather than numbers.
.supp_get_chr <- function(supp, patterns) {
  if (is.null(supp) || length(supp) == 0) return(NA_character_)
  nms <- names(supp)
  if (is.null(nms)) return(NA_character_)
  for (p in patterns) {
    hit <- nms[grepl(p, nms, ignore.case = TRUE)]
    for (h in hit) {
      v <- .chr1(supp[[h]])
      if (!is.na(v) && nzchar(v)) return(v)
    }
  }
  NA_character_
}


# =============================================================================
# 2. STAGE 1 — CLASS-LEVEL INDEX
# =============================================================================
# One paginated pass gives category / criteria / year / assessment_id for the
# whole class. Cached; re-run with force = TRUE when a new Red List version
# comes out (check rl_version()).
#
# IMPORTANT FILTERS (both verified necessary from the probe):
#   latest == TRUE  — the index includes SUPERSEDED assessments
#                     (Lemmus lemmus came back with latest = FALSE)
#   Global scope    — some assessments are regional (Europe, Mediterranean);
#                     a regional category is not comparable to a global one
# -----------------------------------------------------------------------------
iucn_build_index <- function(class_name  = "Mammalia",
                             cache_file  = "iucn_index.parquet",
                             force       = FALSE,
                             quiet       = FALSE) {

  if (file.exists(cache_file) && !force) {
    idx <- arrow::read_parquet(cache_file)
    message(sprintf("IUCN index loaded from cache: %s taxa", format(nrow(idx), big.mark = ",")))
    return(idx)
  }

  message(sprintf("Building IUCN index for %s (paginated, a few minutes)...", class_name))
  raw <- rl_class(class = class_name, all = TRUE, quiet = quiet)
  a   <- raw$assessments

  if (!is.data.frame(a)) stop("rl_class() did not return an assessments data.frame.")
  message(sprintf("  Raw assessments returned: %s", format(nrow(a), big.mark = ",")))

  # scopes arrives as a nested structure; flatten it to searchable text
  scope_txt <- if ("scopes" %in% names(a)) {
    if (is.data.frame(a$scopes)) {
      apply(a$scopes, 1, function(r) paste(r, collapse = " "))
    } else {
      vapply(a$scopes, function(s) paste(unlist(s), collapse = " "), character(1))
    }
  } else rep("Global", nrow(a))

  idx <- tibble(
      sci_name         = stringi::stri_trans_general(
                           trimws(as.character(a$taxon_scientific_name)), "Latin-ASCII"),
      assessment_id    = as.integer(a$assessment_id),
      sis_taxon_id     = as.integer(a$sis_taxon_id),
      category         = toupper(trimws(as.character(a$red_list_category_code))),
      criteria         = as.character(a$criteria),
      year_published   = suppressWarnings(as.integer(a$year_published)),
      possibly_extinct = as.logical(a$possibly_extinct),
      latest           = as.logical(a$latest),
      scope_txt        = scope_txt,
      url              = as.character(a$url)
    ) |>
    filter(!is.na(sci_name), sci_name != "")

  n_all <- nrow(idx)

  # Global scope only
  idx <- idx |> filter(grepl("global", scope_txt, ignore.case = TRUE))
  message(sprintf("  After Global-scope filter: %s (dropped %s regional)",
                  format(nrow(idx), big.mark = ","), format(n_all - nrow(idx), big.mark = ",")))

  # Latest assessment per taxon: prefer latest == TRUE, else newest year
  idx <- idx |>
    group_by(sci_name) |>
    arrange(desc(latest %in% TRUE), desc(year_published), .by_group = TRUE) |>
    slice(1) |>
    ungroup() |>
    select(-scope_txt)

  message(sprintf("  Unique taxa in index: %s", format(nrow(idx), big.mark = ",")))
  message(sprintf("  Category breakdown: %s",
                  paste(names(table(idx$category)), table(idx$category),
                        sep = "=", collapse = " ")))

  dir.create(dirname(cache_file), recursive = TRUE, showWarnings = FALSE)
  arrow::write_parquet(idx, cache_file)
  idx
}


# =============================================================================
# 3. PARSER — one assessment object to one row
# =============================================================================
# Every field below was verified against a real response. Codes follow the
# IUCN classification schemes:
#   Threats v3.2      1 development | 2 agriculture | 3 energy & mining
#                     4 transport   | 5 biological resource use
#                     (5_1 hunting, 5_3 logging)
#                     6 human disturbance | 7 natural system modification
#                     8 invasives  | 9 pollution | 10 geological
#                     11 climate change | 12 other
#   Actions v2.0      1_1 site/area protection | 1_2 resource & habitat
#                     protection | 3_1 harvest management | 5 law & policy
#   Habitats v3.1     1 forest | 2 savanna | 3 shrubland | 4 grassland
#                     5 wetlands | 8 desert | 14 artificial-terrestrial
#   Use & trade       1 food-human | 3 medicine | 12 handicrafts | 13 pets
# -----------------------------------------------------------------------------
iucn_parse <- function(x, sci_name = NA_character_) {

  if (is.null(x)) return(iucn_empty_row(sci_name))

  # ---- locations -> endemism -----------------------------------------------
  # NOTE: `loc_iso` is deliberately NOT named `countries`. In v2 the local
  # vector and the tibble column shared a name, so `length(countries)` measured
  # the collapsed string instead of the vector and every species came back with
  # n_countries = 1. Keep these names distinct.
  loc <- x$locations
  loc_iso <- character(0); loc_sub <- character(0); iucn_endemic_flag <- NA
  if (.is_df(loc)) {
    ok <- rep(TRUE, nrow(loc))
    # VERIFIED NECESSARY: Tremarctos ornatus lists Argentina as
    # origin = Vagrant / presence = Presence Uncertain; Tapirus pinchaque
    # lists Venezuela as presence = Extinct Post-1500. Both must be excluded.
    if ("origin"   %in% names(loc))
      ok <- ok & loc$origin   %in% c("Native", "Reintroduced")
    if ("presence" %in% names(loc))
      # FIXED IN v5: "Possibly Extinct" MUST be kept. IUCN presence codes are
      # Extant / Probably Extant / Possibly Extinct / Extinct Post-1500 /
      # Presence Uncertain. v4 kept only the first two, which stripped EVERY
      # location from Critically Endangered species flagged Possibly Extinct —
      # Melanomys zunigae, Peromyscus mekisturus and Tylomys bullaris all came
      # back with n_countries = 0 and were excluded from the endemic count.
      # A CR (Possibly Extinct) species is still listed as extant on the Red
      # List and belongs in that count. Extinct Post-1500 stays excluded.
      ok <- ok & loc$presence %in% c("Extant", "Probably Extant", "Possibly Extinct")
    ok[is.na(ok)] <- FALSE

    raw_codes <- unique(as.character(loc$code[ok]))
    raw_codes <- raw_codes[!is.na(raw_codes) & raw_codes != ""]

    # ---- CRITICAL (fixed in v4) --------------------------------------------
    # IUCN's `locations` table mixes ISO2 COUNTRY codes (CO, VE, BR) with
    # SUB-NATIONAL subdivision codes (CLM-OO = Colombia mainland,
    # VEN-OO = Venezuela mainland, BZN-RO = Brazil/Rondonia).
    # v3 counted both, so a genuine Colombian endemic listed as "CLM-OO;CO"
    # came out with n_countries = 2 and endemic = FALSE. That silently
    # suppressed ~103 endemics (a third of the total) in the first full run.
    # Keep ISO2 only; carry the sub-national codes separately.
    loc_iso <- sort(unique(raw_codes[grepl("^[A-Z]{2}$", raw_codes)]))
    loc_sub <- sort(unique(raw_codes[!grepl("^[A-Z]{2}$", raw_codes)]))

    # Fallback: if an assessment lists ONLY sub-national codes, collapse them
    # to their parent prefix so the species is not left with zero countries.
    if (length(loc_iso) == 0 && length(loc_sub) > 0)
      loc_iso <- sort(unique(sub("-.*$", "", loc_sub)))

    if ("is_endemic" %in% names(loc))
      iucn_endemic_flag <- any(as.logical(loc$is_endemic), na.rm = TRUE)
  }
  n_ctry <- length(loc_iso)

  # ---- threats --------------------------------------------------------------
  thr <- x$threats
  tcodes <- character(0); t_impact <- NA_real_
  if (.is_df(thr)) {
    keep <- rep(TRUE, nrow(thr))
    # Drop threats that have ceased. Keep Ongoing and Future.
    if ("timing" %in% names(thr))
      keep <- !grepl("past", as.character(thr$timing), ignore.case = TRUE)
    keep[is.na(keep)] <- TRUE
    tcodes <- as.character(thr$code[keep])
    if ("score" %in% names(thr)) {
      # score looks like "High Impact: 9" -> 9
      sc <- suppressWarnings(as.numeric(str_extract(as.character(thr$score[keep]), "\\d+$")))
      if (any(!is.na(sc))) t_impact <- max(sc, na.rm = TRUE)
    }
  }

  # ---- conservation actions -------------------------------------------------
  act    <- x$conservation_actions
  acodes <- .codes(act)

  # ---- habitats -------------------------------------------------------------
  hab <- x$habitats
  hcodes <- character(0); forest_major <- FALSE
  if (.is_df(hab)) {
    suit <- if ("suitability" %in% names(hab)) as.character(hab$suitability) else rep("Suitable", nrow(hab))
    majr <- if ("majorImportance" %in% names(hab)) as.character(hab$majorImportance) else rep(NA, nrow(hab))
    keep <- suit %in% c("Suitable", "Marginal") | is.na(suit)
    hcodes <- as.character(hab$code[keep])
    forest_major <- any(startsWith(as.character(hab$code), "1_") &
                        suit %in% "Suitable" & majr %in% "Yes", na.rm = TRUE)
  }

  # ---- use and trade --------------------------------------------------------
  ut <- x$use_and_trade
  ucodes <- .codes(ut)
  subsistence <- if (.is_df(ut) && "subsistence" %in% names(ut))
    any(as.logical(ut$subsistence), na.rm = TRUE) else FALSE
  intl_trade  <- if (.is_df(ut) && "international" %in% names(ut))
    any(as.logical(ut$international), na.rm = TRUE) else FALSE

  # ---- systems --------------------------------------------------------------
  sys_txt <- paste(.desc_en(x$systems), collapse = "; ")

  # ---- supplementary info (elevation / EOO / AOO) ---------------------------
  supp <- x$supplementary_info
  if (!is.null(supp) && length(supp) > 0) .supp_report_once(supp)

  tibble(
    sci_name         = sci_name,
    assessment_id    = .num1(x$assessment_id),
    category         = .cat_code(x$red_list_category),
    criteria         = .chr1(x$criteria),
    year_published   = suppressWarnings(as.integer(.chr1(x$year_published))),
    assessment_date  = substr(.chr1(x$assessment_date), 1, 10),
    possibly_extinct = .lgl1(x$possibly_extinct),
    population_trend = .trend(x$population_trend),

    # --- distribution / endemism ---------------------------------------------
    countries         = if (n_ctry) paste(loc_iso, collapse = ";") else NA_character_,
    n_countries       = n_ctry,
    endemic_iucn      = n_ctry == 1,
    endemic_iucn_flag = iucn_endemic_flag,
    subnational_codes = if (length(loc_sub)) paste(loc_sub, collapse = ";") else NA_character_,
    n_subnational     = length(loc_sub),

    # --- movement / migration -------------------------------------------------
    # IUCN's own field. Same vocabulary the bird pipeline uses, so this feeds
    # `migration` directly and makes n_full_migrant / n_altitudinal_migrant /
    # n_nomadic work for mammals with NO change to compute_metrics_v3.R.
    movement_patterns = .supp_get_chr(supp, c("movement.*pattern")),
    congregatory      = .supp_get_chr(supp, c("congregatory")),

    # --- habitat & elevation --------------------------------------------------
    systems          = if (nzchar(sys_txt)) sys_txt else NA_character_,
    min_elev         = .supp_get(supp, c("lower.*elev", "elev.*lower", "min.*elev")),
    max_elev         = .supp_get(supp, c("upper.*elev", "elev.*upper", "max.*elev")),
    # NOTE the single 'r': IUCN's field is `estimated_extent_of_occurence`.
    eoo_km2          = .supp_get(supp, c("extent.*occur", "^eoo")),
    aoo_km2          = .supp_get(supp, c("area.*occupancy", "^aoo")),
    generation_length= .supp_get(supp, c("generational.*length", "generation")),
    n_habitats       = length(unique(hcodes)),
    habitat_codes    = if (length(hcodes)) paste(unique(hcodes), collapse = ";") else NA_character_,
    is_forest_dependent = forest_major,

    # --- population / range structure (Red List criteria inputs) --------------
    area_restricted        = .supp_get_chr(supp, c("area_restricted", "is_restricted")),
    n_locations_iucn       = .supp_get(supp, c("number_of_locations")),
    population_size        = .supp_get(supp, c("^population_size")),
    severely_fragmented    = .supp_get_chr(supp, c("severely_fragmented")),
    continuing_decline     = .supp_get_chr(supp, c("population_continuing_decline")),
    n_subpopulations       = .supp_get(supp, c("no_of_subpopulations")),
    actions_in_place       = .supp_get_chr(supp, c("conservation_actions_in_place")),

    # --- threats (top-level codes of the IUCN Threats Classification Scheme) --
    threat_codes        = if (length(tcodes)) paste(unique(tcodes), collapse = ";") else NA_character_,
    n_threats           = length(unique(tcodes)),
    threat_max_impact   = t_impact,
    thr_development     = .has_code(tcodes, "1_"),
    thr_agriculture     = .has_code(tcodes, "2_"),
    thr_energy_mining   = .has_code(tcodes, "3_"),
    thr_transport       = .has_code(tcodes, "4_"),
    thr_hunting         = .has_code(tcodes, "5_1"),
    thr_logging         = .has_code(tcodes, "5_3"),
    thr_disturbance     = .has_code(tcodes, "6_"),
    thr_natsys_mod      = .has_code(tcodes, "7_"),
    thr_invasive        = .has_code(tcodes, "8_"),
    thr_pollution       = .has_code(tcodes, "9_"),
    thr_climate         = .has_code(tcodes, "11_"),

    # --- conservation actions NEEDED -----------------------------------------
    action_codes           = if (length(acodes)) paste(unique(acodes), collapse = ";") else NA_character_,
    needs_site_protection  = .has_code(acodes, "1_1"),
    needs_habitat_protect  = .has_code(acodes, "1_2"),
    needs_any_protection   = .has_code(acodes, "1_"),
    needs_harvest_mgmt     = .has_code(acodes, "3_1"),
    needs_species_mgmt     = .has_code(acodes, "3_"),
    needs_law_policy       = .has_code(acodes, "5_"),

    # --- use and trade ---------------------------------------------------------
    use_codes        = if (length(ucodes)) paste(unique(ucodes), collapse = ";") else NA_character_,
    used_food        = "1"  %in% ucodes,
    used_medicine    = "3"  %in% ucodes,
    used_pets        = "13" %in% ucodes,
    used_any         = length(ucodes) > 0,
    use_subsistence  = subsistence,
    use_international= intl_trade,

    fetch_ok         = TRUE
  )
}

iucn_empty_row <- function(sci_name = NA_character_) {
  z <- iucn_parse(list(), sci_name = sci_name)   # builds the schema with blanks
  z$fetch_ok <- FALSE
  z
}


# =============================================================================
# 4. STAGE 2 — FETCH WITH DISK CACHE, RESUMABLE
# =============================================================================
# CHANGED IN v4: the cache now stores the RAW rl_assessment() objects, not the
# parsed rows. v3 cached parsed output, which meant every parser fix required
# re-fetching all ~1,250 species. The sub-national code bug alone would have
# cost a 15-minute re-fetch. Now parsing happens on load, so future parser
# improvements are free.
#
# A v3 cache (parsed rows, data.frames) is detected and discarded with a clear
# message — it cannot be re-parsed because the raw responses were thrown away.
# -----------------------------------------------------------------------------
iucn_fetch_species <- function(sci_names,
                               index,
                               cache_file = "iucn_cache.rds",
                               sleep      = 0.6,
                               checkpoint = 50,
                               force      = FALSE) {

  sci_names <- unique(stringi::stri_trans_general(trimws(sci_names), "Latin-ASCII"))

  cache <- if (file.exists(cache_file) && !force) readRDS(cache_file) else list()

  # ---- legacy cache detection ----------------------------------------------
  if (length(cache) > 0 && any(vapply(cache[seq_len(min(5, length(cache)))],
                                      is.data.frame, logical(1)))) {
    message("\n  !! Legacy cache detected (v3 stored PARSED rows, not raw responses).")
    message("     It cannot be re-parsed, so it is being discarded and re-fetched.")
    message("     This happens once. From v4 onward the raw responses are kept,")
    message("     so parser fixes never cost API calls again.")
    old <- paste0(cache_file, ".v3_parsed_backup")
    if (!file.exists(old)) file.copy(cache_file, old)
    message(sprintf("     Old cache backed up to: %s\n", basename(old)))
    cache <- list()
  }

  message(sprintf("IUCN detail cache: %d raw assessments already stored", length(cache)))

  id_map <- setNames(index$assessment_id, index$sci_name)
  to_do  <- setdiff(sci_names, names(cache))
  has_id <- to_do[to_do %in% names(id_map)]
  no_id  <- setdiff(to_do, has_id)

  if (length(no_id))
    message(sprintf("  %d species not in the IUCN index (no assessment) — skipped",
                    length(no_id)))
  message(sprintf("  %d to fetch (~%.0f min at %.1fs/call)",
                  length(has_id), length(has_id) * sleep / 60, sleep))

  if (length(has_id)) {
    dir.create(dirname(cache_file), recursive = TRUE, showWarnings = FALSE)
    t0 <- Sys.time()
    for (i in seq_along(has_id)) {
      nm  <- has_id[i]
      aid <- id_map[[nm]]
      # Store the RAW response. Parsing happens below, on every load.
      cache[[nm]] <- tryCatch(rl_assessment(id = aid), error = function(e) NULL)
      Sys.sleep(sleep)
      if (i %% checkpoint == 0) {
        saveRDS(cache, cache_file)
        message(sprintf("    %d / %d  (%.0f min elapsed, checkpoint saved)",
                        i, length(has_id),
                        as.numeric(difftime(Sys.time(), t0, units = "mins"))))
      }
    }
    saveRDS(cache, cache_file)
  }

  # ---- parse on load --------------------------------------------------------
  want <- intersect(sci_names, names(cache))
  parsed <- lapply(want, function(nm)
    tryCatch(iucn_parse(cache[[nm]], sci_name = nm),
             error = function(e) iucn_empty_row(nm)))
  out <- bind_rows(parsed)

  # Species with no assessment at all still need a row, so downstream joins
  # do not silently drop them.
  if (length(no_id))
    out <- bind_rows(out, map_dfr(no_id, iucn_empty_row))

  message(sprintf("  Returned %s rows | %d with a successful fetch",
                  format(nrow(out), big.mark = ","), sum(out$fetch_ok, na.rm = TRUE)))
  out
}


# =============================================================================
# 5. FIELD COVERAGE REPORT
# =============================================================================
# IUCN populates supplementary fields inconsistently, and how sparse a field is
# decides whether a metric built on it is viable. VERIFIED SPARSE for mammals
# (all NA across a 6-species probe): movement_patterns, congregatory,
# area_restricted, number_of_locations, population_size, no_of_subpopulations.
# EOO/AOO appear only for criterion-B listings.
#
# Run this after the full fetch. Anything below ~30% coverage should not carry
# a dashboard metric on its own.
# -----------------------------------------------------------------------------
iucn_coverage_report <- function(dat, min_pct_flag = 30) {
  n <- nrow(dat)
  cov <- vapply(dat, function(v) {
    ok <- !is.na(v)
    if (is.character(v)) ok <- ok & nzchar(v)
    100 * sum(ok) / n
  }, numeric(1))

  out <- tibble(field = names(cov), pct_filled = round(unname(cov), 1)) |>
    filter(field != "sci_name") |>
    arrange(pct_filled)

  cat(sprintf("\n=== IUCN FIELD COVERAGE (%s species) ===\n", format(n, big.mark = ",")))
  cat("Fields below", min_pct_flag, "% cannot support a metric on their own:\n\n")
  print(as.data.frame(out), row.names = FALSE)

  thin <- out |> filter(pct_filled < min_pct_flag) |> pull(field)
  if (length(thin))
    cat("\nSPARSE:", paste(thin, collapse = ", "), "\n")

  # The specific question left open by the probe
  if ("movement_patterns" %in% names(dat)) {
    mp <- dat$movement_patterns
    mp <- mp[!is.na(mp) & nzchar(mp)]
    cat("\n-- movement_patterns --\n")
    if (length(mp) == 0) {
      cat("  Empty for all species. Mammal migration must come from the range\n")
      cat("  polygons' `seasonal` codes instead. n_altitudinal_migrant,\n")
      cat("  n_nomadic and n_boreal will be 0 — hide that selector in the app.\n")
    } else {
      cat(sprintf("  Populated for %d species (%.1f%%). Values:\n", length(mp), 100*length(mp)/n))
      print(sort(table(mp), decreasing = TRUE))
      cat("  -> These map onto the bird `migration` column. Send them to me.\n")
    }
  }
  invisible(out)
}


# =============================================================================
# 6. QUICK SELF-TEST — run this before the full pipeline
# =============================================================================
# iucn_selftest()  fetches three species and prints the parsed row so you can
# eyeball it. Costs 3 API calls.
# -----------------------------------------------------------------------------
iucn_selftest <- function(index = NULL) {
  # Six species chosen to exercise every branch:
  #   Tremarctos ornatus       rich record, 5 countries, vagrant row to exclude
  #   Tapirus pinchaque        Extinct Post-1500 row to exclude, max_elev absent
  #   Caenolestes fuliginosus  THIN: empty actions + empty use_and_trade
  #   Santamartamys rufodorsalis  CR single-country endemic -> tests n_countries
  #   Tadarida brasiliensis    known migratory bat -> tests movement_patterns
  #   Leptonycteris nivalis    EN migratory nectar bat, Mexico
  #   Alouatta arctoidea       listed as "VE;VEN-OO" -> the v3 sub-national bug
  #   Aotus brumbacki          listed as "CLM-OO;CO"  -> same bug
  spp <- c("Tremarctos ornatus", "Tapirus pinchaque", "Caenolestes fuliginosus",
           "Santamartamys rufodorsalis", "Tadarida brasiliensis",
           "Leptonycteris nivalis", "Alouatta arctoidea", "Aotus brumbacki",
           "Peromyscus mekisturus")   # CR + Possibly Extinct -> the v4 bug

  if (is.null(index)) {
    message("No index supplied — using rl_species_latest() for the test only.")
    rows <- map_dfr(spp, function(s) {
      p <- strsplit(s, " ")[[1]]
      x <- tryCatch(rl_species_latest(genus = p[1], species = p[2]), error = function(e) NULL)
      Sys.sleep(1)
      iucn_parse(x, sci_name = s)
    })
  } else {
    rows <- iucn_fetch_species(spp, index, cache_file = tempfile(fileext = ".rds"))
  }

  cat("\n=== SELF-TEST RESULT ===\n")
  print(as.data.frame(rows |> select(sci_name, category, n_countries, countries,
                                     subnational_codes, endemic_iucn,
                                     endemic_iucn_flag)))

  cat("\n-- MOVEMENT PATTERNS (the vocabulary we need) --\n")
  print(as.data.frame(rows |> select(sci_name, movement_patterns, congregatory)))

  cat("\n-- elevation / area --\n")
  print(as.data.frame(rows |> select(sci_name, min_elev, max_elev,
                                     eoo_km2, aoo_km2, generation_length)))

  cat("\n-- population structure --\n")
  print(as.data.frame(rows |> select(sci_name, area_restricted, n_locations_iucn,
                                     n_subpopulations, severely_fragmented)))

  cat("\n-- threats --\n")
  print(as.data.frame(rows |> select(sci_name, n_threats, threat_max_impact,
                                     thr_agriculture, thr_hunting, thr_logging,
                                     thr_climate)))

  cat("\n-- actions needed / use --\n")
  print(as.data.frame(rows |> select(sci_name, needs_site_protection,
                                     needs_any_protection, used_food, used_any)))

  # ---- automatic regression checks on the two v2 bugs ----------------------
  cat("\n=== REGRESSION CHECKS ===\n")
  chk <- function(label, ok) cat(sprintf("  [%s] %s\n", if (isTRUE(ok)) "PASS" else "FAIL", label))

  tr <- rows |> filter(sci_name == "Tremarctos ornatus")
  sm <- rows |> filter(sci_name == "Santamartamys rufodorsalis")

  chk("n_countries matches the countries string (was the v2 bug)",
      nrow(tr) == 1 && !is.na(tr$countries) &&
        tr$n_countries == length(strsplit(tr$countries, ";")[[1]]))
  chk("Tremarctos is NOT endemic (5 countries)",
      nrow(tr) == 1 && isFALSE(tr$endemic_iucn))
  chk("Santamartamys IS endemic (Colombia only)",
      nrow(sm) == 1 && isTRUE(sm$endemic_iucn))
  chk("Endemism methods agree (country count vs IUCN is_endemic flag)",
      all(rows$endemic_iucn == rows$endemic_iucn_flag, na.rm = TRUE))
  chk("At least one species returned EOO or AOO (was the v2 typo bug)",
      any(!is.na(rows$eoo_km2)) || any(!is.na(rows$aoo_km2)))
  chk("Rich records parse (Tremarctos returns >10 threats)",
      nrow(tr) == 1 && !is.na(tr$n_threats) && tr$n_threats > 10)

  # v4 regression: sub-national codes must not inflate the country count
  aa <- rows |> filter(sci_name == "Alouatta arctoidea")
  ab <- rows |> filter(sci_name == "Aotus brumbacki")
  chk("Alouatta arctoidea endemic to VE (was 'VE;VEN-OO' -> n_countries 2)",
      nrow(aa) == 1 && isTRUE(aa$endemic_iucn) && identical(aa$countries, "VE"))
  chk("Aotus brumbacki endemic to CO (was 'CLM-OO;CO' -> n_countries 2)",
      nrow(ab) == 1 && isTRUE(ab$endemic_iucn) && identical(ab$countries, "CO"))
  chk("Sub-national codes captured separately, not dropped",
      any(!is.na(rows$subnational_codes)))

  # v5 regression: Possibly Extinct locations must still count
  pm <- rows |> filter(sci_name == "Peromyscus mekisturus")
  chk("Peromyscus mekisturus (CR, Possibly Extinct) has >=1 country",
      nrow(pm) == 1 && !is.na(pm$n_countries) && pm$n_countries >= 1)
  chk("No species returned zero countries",
      all(rows$n_countries >= 1, na.rm = TRUE))

  # movement_patterns is NOT a pass/fail check. It is CONFIRMED EMPTY for
  # mammals, so a FAIL here would be a permanent false alarm — and a suite
  # that always shows a failure trains you to ignore failures.
  n_mp <- sum(!is.na(rows$movement_patterns))
  cat(sprintf("\n  [INFO] movement_patterns populated for %d of %d species.\n",
              n_mp, nrow(rows)))
  if (n_mp == 0) {
    cat("         Small samples usually return none. At scale it IS populated:\n")
    cat("         9.2% of 1,257 region species (Full Migrant 19, Not a Migrant 75,\n")
    cat("         Unknown 20, Altitudinal 1, Nomadic 1). The pipeline uses it as\n")
    cat("         the primary migration source, with `seasonal` codes as fallback.\n")
  } else {
    cat("         UNEXPECTED — values found. Send these to me:\n")
    print(table(rows$movement_patterns, useNA = "no"))
  }

  invisible(rows)
}
