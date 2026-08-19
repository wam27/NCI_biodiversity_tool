# =============================================================================
# crosswalk_names_v1.R
# Five-pass scientific-name crosswalk between two taxonomies
# =============================================================================
# EXTRACTED from build_master_data_mammals_v15.R, where it reconciled MDD to
# IUCN. GBIF has the same problem - its backbone uses Neogale where IUCN uses
# Mustela, Dermanura where IUCN uses Artibeus - so the logic is now shared
# rather than reimplemented.
#
# THE PASSES, in priority order
# v1.1 FIX: q and r are rebuilt with dot-prefixed internal columns only. v1
#   kept the caller's columns, so a query table carrying its own `family`
#   collided on join and bare `family` resolved to stats::family().
#
#   0 manual synonym file        - for renames no rule can verify
#   1 exact scientific name
#   2 normalised common name     - optional, skipped if names not supplied
#   3 epithet unique WITHIN a family
#   4 epithet unique GLOBALLY, and same family
#   else no match
#
# TWO GUARDS, both learned the hard way
#   FAMILY GUARD (pass 4). Uniqueness alone is not evidence of identity: Latin
#   epithets are reused across unrelated genera, which produced matches like
#   Lasiurus villosissimus -> Rattus villosissimus (a bat to a rat) and
#   Natalus lanatus -> Caluromys lanatus (a bat to an opossum). A pass-4 match
#   now requires the same family on both sides.
#
#   ALREADY-CLAIMED GUARD (passes 3 and 4). A target that exists as its own
#   query-side species CANNOT be a synonym of a different query name. This
#   caught Peromyscus oaxacensis -> Microtus oaxacensis (both Cricetidae, so
#   the family guard passed - but Microtus oaxacensis is a valid species in
#   its own right, a vole rather than a deermouse).
#
# EVERY REJECTION IS RETURNED. attr(result, "rejected") holds what was refused
# and why. Do not discard it: in this project, every taxonomic bug was found by
# reading rejected and accepted matches by name, never by checking a rate.
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr); library(tibble); library(stringr); library(stringi)
})

.norm_common <- function(x)
  x |> stri_trans_general("Latin-ASCII") |> str_to_lower() |>
    str_replace_all("[^a-z ]", " ") |> str_squish()

.epithet <- function(x) sub("^\\S+\\s+", "", x)
.genus   <- function(x) sub(" .*", "", x)


#' Crosswalk one taxonomy onto another
#'
#' @param query      data.frame with sci_name, and optionally family, comm_name
#' @param ref        data.frame with sci_name and family (the target taxonomy)
#' @param ref_all    optional character vector of names in the UNFILTERED
#'                   reference, to distinguish "absent" from "filtered out"
#' @param manual     optional data.frame with sci_name_query, sci_name_ref
#' @param verbose    print pass counts, accepted pass-4 matches and rejections
#' @return tibble: sci_name, matched_name, match_type, plus a "rejected"
#'         attribute holding refused candidates with reasons
crosswalk_names <- function(query, ref, ref_all = NULL, manual = NULL,
                            verbose = TRUE) {

  stopifnot("sci_name" %in% names(query), all(c("sci_name","family") %in% names(ref)))
  say <- function(...) if (verbose) cat(sprintf(...), "\n", sep = "")

  # Both tables are rebuilt with EXPLICIT dot-prefixed columns and nothing
  # else. v1 kept the caller's columns, so when the query already had a
  # `family` column the join below produced family.x / family.y, bare `family`
  # stopped resolving to a column, and R silently fell back to stats::family -
  # "must be a vector, not a function". Carrying no user columns makes that
  # class of collision impossible regardless of what the caller passes.
  q <- tibble(
    sci_name = stri_trans_general(trimws(query$sci_name), "Latin-ASCII"),
    .fam  = if ("family"    %in% names(query)) na_if(as.character(query$family), "Unknown")
            else NA_character_,
    .comm = if ("comm_name" %in% names(query)) .norm_common(query$comm_name)
            else NA_character_) |>
    mutate(.epi = .epithet(sci_name), .gen = .genus(sci_name)) |>
    filter(!is.na(sci_name), sci_name != "") |>
    distinct(sci_name, .keep_all = TRUE)

  r <- tibble(
    sci_name = stri_trans_general(trimws(ref$sci_name), "Latin-ASCII"),
    .rfam = as.character(ref$family),
    .rcomm = if ("comm_name" %in% names(ref)) .norm_common(ref$comm_name)
             else NA_character_) |>
    mutate(.epi = .epithet(sci_name)) |>
    filter(!is.na(sci_name), sci_name != "") |>
    distinct(sci_name, .keep_all = TRUE)

  ref_names <- r$sci_name
  q_names   <- q$sci_name

  # --- pass 0 dictionary ---------------------------------------------------
  d0 <- if (!is.null(manual) && nrow(manual)) {
    manual |> transmute(sci_name = trimws(sci_name_query),
                        h0       = trimws(sci_name_ref)) |>
      filter(!is.na(h0), h0 != "") |> distinct(sci_name, .keep_all = TRUE)
  } else tibble(sci_name = character(), h0 = character())

  bad0 <- d0 |> filter(!h0 %in% ref_names)
  if (nrow(bad0)) {
    say("   [warn] %d manual synonyms point at names absent from the reference:",
        nrow(bad0))
    if (verbose) print(as.data.frame(bad0), row.names = FALSE)
  }

  # --- pass 2 dictionary: common name -> reference name --------------------
  # Pass 2 needs common names on BOTH sides. The || here was wrong: it would
  # engage the pass when only one side had them, producing an empty dictionary
  # that silently does nothing.
  d2 <- if (any(!is.na(q$.comm)) && any(!is.na(r$.rcomm))) {
    r |> filter(!is.na(.rcomm), .rcomm != "") |>
      distinct(.rcomm, .keep_all = TRUE) |>
      transmute(.comm = .rcomm, h2 = sci_name)
  } else tibble(.comm = character(), h2 = character())

  # --- pass 3 and 4 dictionaries -------------------------------------------
  d3 <- r |> add_count(.rfam, .epi, name = "k") |> filter(k == 1) |>
    transmute(.fam = .rfam, .epi, h3 = sci_name)

  d4 <- r |> add_count(.epi, name = "k") |> filter(k == 1) |>
    transmute(.epi, h4_raw = sci_name, h4_fam = .rfam)

  # Genus -> family for the query side, so pass 4 can be verified even where
  # the query row itself has no family: take the family of the reference match
  # of OTHER species in the same genus.
  gfam <- bind_rows(
      q |> filter(!is.na(.fam)) |> transmute(.gen, .f = .fam),
      q |> filter(sci_name %in% ref_names) |>
        left_join(r |> select(sci_name, .rfam), by = "sci_name") |>
        transmute(.gen, .f = .rfam)) |>
    filter(!is.na(.f), .f != "Unknown") |>
    count(.gen, .f, name = "k") |>
    group_by(.gen) |> slice_max(k, n = 1, with_ties = FALSE) |> ungroup() |>
    transmute(.gen, .gfam = .f)

  # --- build ----------------------------------------------------------------
  x <- q |>
    left_join(d0,   by = "sci_name") |>
    left_join(d2,   by = ".comm") |>
    left_join(d3,   by = c(".fam", ".epi")) |>
    left_join(d4,   by = ".epi") |>
    left_join(gfam, by = ".gen") |>
    mutate(
      h1      = if_else(sci_name %in% ref_names, sci_name, NA_character_),
      fam_eff = coalesce(.fam, .gfam),

      h4_famok  = !is.na(h4_raw) & !is.na(fam_eff) & h4_fam == fam_eff,
      h3_claim  = !is.na(h3)     & h3     %in% q_names,
      h4_claim  = !is.na(h4_raw) & h4_raw %in% q_names,

      h3_raw = h3,                                   # keep before nulling
      h3     = if_else(h3_claim, NA_character_, h3),
      h4     = if_else(h4_famok & !h4_claim, h4_raw, NA_character_),

      # A rejection only matters if no earlier pass already matched. A globally
      # unique epithet trivially "matches" its own species; those are noise.
      solved     = !is.na(h0) | !is.na(h1) | !is.na(h2),
      self_match = !is.na(h4_raw) & h4_raw == sci_name,

      h3_rej = h3_claim & !solved,
      h4_rej = !is.na(h4_raw) & is.na(h4) & !solved & !self_match,
      h4_why = case_when(
        !h4_rej        ~ NA_character_,
        h4_claim       ~ "target is itself a valid query-side species",
        is.na(fam_eff) ~ "no family available to verify",
        TRUE           ~ "family mismatch"),

      h5 = if (!is.null(ref_all))
             if_else(sci_name %in% ref_all, sci_name, NA_character_)
           else NA_character_,

      matched_name = coalesce(h0, h1, h2, h3, h4),
      match_type = case_when(
        !is.na(h0) ~ "manual_synonym",
        !is.na(h1) ~ "exact_name",
        !is.na(h2) ~ "common_name",
        !is.na(h3) ~ "rename_family_epithet",
        !is.na(h4) ~ "rename_global_epithet",
        !is.na(h5) ~ "in_reference_but_filtered",
        TRUE       ~ "no_match"))

  rejected <- bind_rows(
    x |> filter(h3_rej) |>
      transmute(pass = "3 (epithet within family)", sci_name,
                would_have_matched = h3_raw,
                reason = "target is itself a valid query-side species",
                query_family = fam_eff, ref_family = fam_eff),
    x |> filter(h4_rej) |>
      transmute(pass = "4 (globally unique epithet)", sci_name,
                would_have_matched = h4_raw, reason = h4_why,
                query_family = fam_eff, ref_family = h4_fam)) |>
    arrange(pass, sci_name)

  if (verbose) {
    say("   Crosswalk: %s query names against %s reference names",
        format(nrow(x), big.mark = ","), format(nrow(r), big.mark = ","))
    print(as.data.frame(count(x, match_type, name = "n") |> arrange(desc(n))),
          row.names = FALSE)

    p4 <- x |> filter(match_type == "rename_global_epithet")
    if (nrow(p4)) {
      say("\n   Pass-4 matches accepted (VERIFY THESE BY NAME):")
      print(as.data.frame(p4 |> select(sci_name, matched_name) |> head(20)),
            row.names = FALSE)
    }
    n_self <- sum(x$self_match & x$solved, na.rm = TRUE)
    say("\n   (%d trivial self-matches suppressed from the rejection report)", n_self)
    if (nrow(rejected)) {
      say("   Rejected candidates (%d):", nrow(rejected))
      print(as.data.frame(count(rejected, pass, reason, name = "n")), row.names = FALSE)
    }
  }

  out <- x |> select(sci_name, matched_name, match_type)
  attr(out, "rejected") <- rejected
  out
}
