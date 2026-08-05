# =============================================================================
# iucn_fetch_v2.R
# IUCN Red List API v4 — fetch + parse module
# =============================================================================
# Written against the ACTUAL response structure returned by rredlist 1.1.1 /
# IUCN API 2026-1, verified with probe_iucn_structure.R. Not a guess.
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
  loc <- x$locations
  countries <- character(0); iucn_endemic_flag <- NA
  if (.is_df(loc)) {
    ok <- rep(TRUE, nrow(loc))
    if ("origin"   %in% names(loc))
      ok <- ok & loc$origin   %in% c("Native", "Reintroduced")
    if ("presence" %in% names(loc))
      ok <- ok & loc$presence %in% c("Extant", "Probably Extant")
    ok[is.na(ok)] <- FALSE
    countries <- unique(as.character(loc$code[ok]))
    countries <- countries[!is.na(countries) & countries != ""]
    if ("is_endemic" %in% names(loc))
      iucn_endemic_flag <- any(as.logical(loc$is_endemic), na.rm = TRUE)
  }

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
    countries         = if (length(countries)) paste(sort(countries), collapse = ";") else NA_character_,
    n_countries       = length(countries),
    endemic_iucn_flag = iucn_endemic_flag,

    # --- habitat & elevation --------------------------------------------------
    systems          = if (nzchar(sys_txt)) sys_txt else NA_character_,
    min_elev         = .supp_get(supp, c("lower.*elev", "elev.*lower", "min.*elev")),
    max_elev         = .supp_get(supp, c("upper.*elev", "elev.*upper", "max.*elev")),
    eoo_km2          = .supp_get(supp, c("^eoo", "extent.*occurrence")),
    aoo_km2          = .supp_get(supp, c("^aoo", "area.*occupancy")),
    generation_length= .supp_get(supp, c("generation")),
    n_habitats       = length(unique(hcodes)),
    habitat_codes    = if (length(hcodes)) paste(unique(hcodes), collapse = ";") else NA_character_,
    is_forest_dependent = forest_major,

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
# Checkpoints every `checkpoint` species. If R crashes at species 1,200 you
# lose at most `checkpoint` calls, not the whole run.
# -----------------------------------------------------------------------------
iucn_fetch_species <- function(sci_names,
                               index,
                               cache_file = "iucn_cache.rds",
                               sleep      = 0.6,
                               checkpoint = 50,
                               force      = FALSE) {

  sci_names <- unique(stringi::stri_trans_general(trimws(sci_names), "Latin-ASCII"))

  cache <- if (file.exists(cache_file) && !force) readRDS(cache_file) else list()
  message(sprintf("IUCN detail cache: %d species already stored", length(cache)))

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
      x <- tryCatch(rl_assessment(id = aid), error = function(e) NULL)
      cache[[nm]] <- tryCatch(iucn_parse(x, sci_name = nm),
                              error = function(e) iucn_empty_row(nm))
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

  out <- bind_rows(cache[intersect(sci_names, names(cache))])

  # Species with no assessment at all still need a row, so downstream joins
  # do not silently drop them.
  if (length(no_id))
    out <- bind_rows(out, map_dfr(no_id, iucn_empty_row))

  message(sprintf("  Returned %s rows | %d with a successful fetch",
                  format(nrow(out), big.mark = ","), sum(out$fetch_ok, na.rm = TRUE)))
  out
}


# =============================================================================
# 5. QUICK SELF-TEST — run this before the full pipeline
# =============================================================================
# iucn_selftest()  fetches three species and prints the parsed row so you can
# eyeball it. Costs 3 API calls.
# -----------------------------------------------------------------------------
iucn_selftest <- function(index = NULL) {
  spp <- c("Tremarctos ornatus", "Tapirus pinchaque", "Caenolestes fuliginosus")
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
  print(as.data.frame(rows |> select(sci_name, category, year_published,
                                     population_trend, n_countries, countries,
                                     endemic_iucn_flag)))
  cat("\n-- elevation / area --\n")
  print(as.data.frame(rows |> select(sci_name, min_elev, max_elev, eoo_km2, aoo_km2)))
  cat("\n-- threats --\n")
  print(as.data.frame(rows |> select(sci_name, n_threats, threat_max_impact,
                                     thr_agriculture, thr_hunting, thr_logging,
                                     thr_climate)))
  cat("\n-- actions needed / use --\n")
  print(as.data.frame(rows |> select(sci_name, needs_site_protection,
                                     needs_any_protection, used_food, used_any)))
  cat("\nEXPECTED (from the probe):\n")
  cat("  Tremarctos ornatus      VU, Decreasing, needs_site_protection TRUE, used_food TRUE,\n")
  cat("                          thr_climate TRUE (11_1), thr_transport TRUE (4_1),\n")
  cat("                          thr_agriculture TRUE (2_1_3), max impact 9\n")
  cat("  Tapirus pinchaque       EN, needs_site_protection TRUE, thr_hunting TRUE (5_1_1),\n")
  cat("                          thr_logging TRUE (5_3_5), used_food TRUE\n")
  cat("  Caenolestes fuliginosus LC, Unknown trend, needs_site_protection FALSE (empty),\n")
  cat("                          used_any FALSE, only threat 2_3_2 -> thr_agriculture TRUE\n")
  cat("\nIf any of these disagree, send me the output before running the pipeline.\n")
  invisible(rows)
}
