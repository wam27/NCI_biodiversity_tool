#..............................................................................
#  amphibian_taxonomy_helpers.R  —  shared name-matching rules (v1, Oct 2026)
#..............................................................................
# ONE file used by BOTH amphibian scripts:
#   build_master_data_amphibians_v1.R      (IUCN range names -> backbone)
#   build_master_data_amphibians_occ_v1.R  (GBIF names       -> backbone)
# so that "predicted" (range maps) and "recorded" (GBIF) species lists can only
# disagree because of the animals, never because of naming.
#
# Lesson from the reptile pipeline: there the rules lived inside the master
# and were COPIED into a helper file; two copies can drift apart. Here the
# master itself sources this file. Edit rules HERE only.
#
# Use:
#   source("amphibian_taxonomy_helpers.R")
#   load_taxonomy_backbone("…/taxonomy_backbone_amphibians.rds")
#   crosswalk_names(names, families) -> data.frame(source_name, sci_name, match_type, ...)
#..............................................................................

suppressPackageStartupMessages({ library(dplyr) })

`%||%` <- function(a, b) if (is.null(a)) b else a

# ---- name cleaning ----------------------------------------------------------
# "PRISTIMANTIS (Hypodictyon) ridens (Cope, 1866)" -> "Pristimantis ridens"
# Trinomials return NA unless allow_trinomial = TRUE (then the subspecies is
# cut back to its species). A trinomial must NOT become a binomial silently in
# a synonym list: "Hyla boans x" would look like a synonym of something else.
SMALL_AUTHOR_WORDS <- c("de", "da", "del", "der", "van", "von", "du", "la", "le",
                        "in", "et", "and", "y", "e", "ex", "cf", "aff", "sp", "gr")
to_binomial <- function(x, allow_trinomial = FALSE) {
  x <- stringi::stri_trans_general(as.character(x), "Latin-ASCII")
  x <- gsub("\\([^)]*\\)", " ", x)                 # (Subgenus) / (Author, year)
  x <- gsub("\\b(cf|aff|gr)\\.?\\s", " ", x)        # "Pristimantis cf. unistrigatus"
  # v1.2: hyphens are KEPT inside an epithet (Pristimantis w-nigrum, Scinax
  # x-signatus). v1.1 replaced them by a space, which turned the name into a
  # 3-word "trinomial" and silently dropped the species (77 NCI areas lost).
  x <- gsub("[^A-Za-z -]", " ", x)
  x <- gsub("(^|\\s)-+|-+(\\s|$)", " ", x)          # stray dashes between words
  w <- strsplit(stringr::str_squish(x), " ", fixed = TRUE)
  vapply(w, function(v) {
    # "Hyla Hypsiboas boans": capitalised 2nd word = subgenus without brackets
    if (length(v) >= 3 && grepl("^[A-Z][a-z]+$", v[2]) && grepl("^[a-z]", v[3])) v <- v[-2]
    if (length(v) < 2 || !grepl("^[A-Za-z][A-Za-z-]*[A-Za-z]$", v[2])) return(NA_character_)
    if (tolower(v[2]) %in% c("sp", "spp", "cf", "aff", "gr", "indet")) return(NA_character_)
    if (!allow_trinomial && length(v) >= 3 &&
        grepl("^[a-z]{3,}$", v[3]) && !(v[3] %in% SMALL_AUTHOR_WORDS))
      return(NA_character_)
    paste0(toupper(substr(v[1], 1, 1)), tolower(substring(v[1], 2)), " ", tolower(v[2]))
  }, character(1))
}

title_family <- function(x) {
  x <- stringr::str_squish(as.character(x))
  ifelse(is.na(x) | x == "", NA_character_,
         paste0(toupper(substr(x, 1, 1)), tolower(substring(x, 2))))
}
paste_sorted <- function(x) paste(sort(unique(x[!is.na(x) & x != ""])), collapse = "; ")
genus_of   <- function(x) sub(" .*$", "", x)
epithet_of <- function(x) sub("^\\S+ ", "", x)

# ---- family concepts --------------------------------------------------------
# IUCN, GBIF and AmphibiaWeb do not always draw family lines in the same
# place. An alias is applied ONLY when the source family does not exist in the
# backbone (so if AmphibiaWeb recognises e.g. Phyllomedusidae, nothing changes).
# Families split into several (Craugastoridae / Strabomantidae for Pristimantis)
# are handled by GENUS inside crosswalk_names(), not here.
FAMILY_ALIASES <- c(Leiuperidae = "Leptodactylidae",
                    Phyllomedusidae = "Hylidae",
                    Pelodryadidae = "Hylidae",
                    Aromobatidae = "Dendrobatidae",
                    Amphignathodontidae = "Hemiphractidae",
                    Cryptobatrachidae = "Hemiphractidae",
                    Strabomantidae = "Craugastoridae",
                    Ceuthomantidae = "Craugastoridae",
                    Caeciliaidae = "Caeciliidae",
                    Siphonopidae = "Caeciliidae",
                    Typhlonectidae = "Caeciliidae",
                    Cycloramphidae = "Leptodactylidae",
                    Telmatobiidae = "Ceratophryidae",
                    Batrachylidae = "Ceratophryidae")
fam_std <- function(x) {
  x <- title_family(x)
  known <- if (exists("bb_families", inherits = TRUE)) bb_families else character(0)
  swap  <- !is.na(x) & !(x %in% known) & x %in% names(FAMILY_ALIASES)
  x[swap] <- unname(FAMILY_ALIASES[x[swap]])
  x
}

# ---- epithet comparisons ----------------------------------------------------
# GENDER AGREEMENT. When a species moves to a genus of another grammatical
# gender its epithet ending changes (Hyla pellucens -> Boana pellucens is fine,
# but Eleutherodactylus unistrigatus -> Pristimantis unistrigatus keeps -us
# while Hyla rubra -> Scinax ruber changes). The reptile pipeline lacked this
# (open item "add -us/-a/-um matching"); it is built in here.
# Rule: remove one Latin ending; the remaining stem (>= 4 letters) must match.
gender_stem <- function(e) {
  e <- tolower(e)
  # (leftmost match wins: "rubra" loses "ra", "ruber" loses "er" -> both "rub")
  st <- sub("(ensis|ense|ae|us|um|a|is|e|er|ra|rum|os|on|i)$", "", e)
  ifelse(nchar(st) >= 4, st, e)              # short stems are never used (lima/limon)
}
epi_gender_eq <- function(a, b) gender_stem(a) == gender_stem(b)

# Among candidate species, keep those whose epithet continues the source's
# (identical, else a gender variant). A name moves with its type specimen, so
# when an old name is now spread over several species (a split), the one that
# kept the epithet is the name's continuation.
epithet_continuers <- function(src_name, cands) {
  if (!length(cands)) return(character(0))
  e <- epithet_of(src_name); ce <- epithet_of(cands)
  same <- cands[ce == e]
  if (length(same)) return(same)
  cands[epi_gender_eq(e, ce)]
}

# ---- the crosswalk ----------------------------------------------------------
# Passes, in order (first hit wins):
#   0 manual           your decisions in the manual-synonyms CSV
#   1 exact            name is a valid backbone species (runs before any
#                      synonym step, so a valid species can never be renamed as
#                      someone else's synonym: the "already-claimed" guard)
#   1b spelling_variant same genus, same epithet up to a gender ending, unique
#   2 synonym          backbone synonym list -> exactly one valid species
#   3 synonym guards   several candidates -> same family -> keeps the epithet;
#                      still several -> "ambiguous" (kept under its own name)
#   4 epithet_in_family genus transfer: same epithet (or gender variant) in the
#                      same family, unique, not already claimed
#   else "unmatched"   kept under its own name, listed for review
# Names that end "ambiguous"/"unmatched" are NOT valid backbone species; the
# occurrence script drops them from counts, the master lists them for you.
crosswalk_names <- function(src_names, src_families = NA_character_) {
  if (length(src_families) == 1 && length(src_names) > 1) src_families <- rep(src_families, length(src_names))
  src <- data.frame(source_name = src_names, src_family = fam_std(src_families),
                    stringsAsFactors = FALSE) |>
    filter(!is.na(source_name), nzchar(source_name)) |>
    distinct(source_name, .keep_all = TRUE)
  exact_claimed <- src$source_name[src$source_name %in% bb_accepted]

  res <- lapply(seq_len(nrow(src)), function(i) {
    nm <- src$source_name[i]
    ok_fams <- unique(na.omit(c(src$src_family[i], unname(fam_of_genus[genus_of(nm)]))))
    out <- function(sci, type, cands = character(0))
      data.frame(source_name = nm, sci_name = sci, match_type = type,
                 n_candidates = length(cands), candidates = paste(cands, collapse = " | "),
                 source_family = src$src_family[i],
                 bb_family = unname(fam_of_acc[sci]), stringsAsFactors = FALSE)

    if (nm %in% names(manual_map)) return(out(manual_map[[nm]], "manual"))       # 0
    if (nm %in% bb_accepted)       return(out(nm, "exact"))                      # 1

    g_pool <- acc_by_genus[[genus_of(nm)]]                                       # 1b
    if (length(g_pool)) {
      v <- g_pool[epi_gender_eq(epithet_of(nm), epithet_of(g_pool))]
      # v1.1 (first real run): NO "already claimed" guard here. Two spellings
      # of the same epithet in the same genus (tolimense / tolimensis,
      # geckoidea / geckoideum) are one name, never two species; the guard
      # had wrongly rejected 12 such pairs from your ASW + AWEB lists.
      if (length(v) == 1) return(out(v, "spelling_variant", v))
    }

    rows <- syn_split[[nm]]                                                      # 2-3
    if (!is.null(rows)) {
      cands <- unique(rows$current)
      if (length(cands) == 1)
        return(out(cands, if (cands %in% exact_claimed) "synonym_merge" else "synonym", cands))
      same_fam <- cands[unname(fam_of_acc[cands]) %in% ok_fams]
      if (length(same_fam) == 1)
        return(out(same_fam, if (same_fam %in% exact_claimed) "synonym_merge" else "synonym_family_guard", cands))
      pool <- if (length(same_fam)) same_fam else cands
      cont <- epithet_continuers(nm, pool)
      if (length(cont) > 1 && sum(genus_of(cont) == genus_of(nm)) == 1) cont <- cont[genus_of(cont) == genus_of(nm)]
      if (length(cont) == 1)
        return(out(cont, if (cont %in% exact_claimed) "synonym_merge" else "synonym_epithet_tiebreak", cands))
      return(out(nm, "ambiguous", cands))
    }

    if (length(ok_fams)) {                                                       # 4
      pool <- setdiff(unlist(acc_by_fam[ok_fams], use.names = FALSE), nm)
      ex <- pool[epithet_of(pool) == epithet_of(nm)]
      fz <- if (length(ex)) character(0) else pool[epi_gender_eq(epithet_of(nm), epithet_of(pool))]
      for (cs in list(list(ex, "epithet_in_family"), list(fz, "epithet_in_family_gender"))) {
        c1 <- cs[[1]]
        if (length(c1) == 1) {
          if (c1 %in% exact_claimed) return(out(nm, "epithet_rejected_claimed", c1))
          return(out(c1, cs[[2]], c1))
        }
        if (length(c1) > 1) return(out(nm, "ambiguous", c1))
      }
    }
    # pass 5 (v1.1) — the genus is unknown to the backbone AND the source gave
    # no family (your ASW lists have none): e.g. ASW "Amerana boylii" =
    # AmphibiaWeb "Rana boylii". Accept only an epithet that exists in exactly
    # ONE backbone species worldwide and is not already claimed. Listed as
    # "epithet_unique_global" — glance at these in the CSV.
    if (!length(ok_fams)) {
      c1 <- setdiff(bb_accepted[epithet_of(bb_accepted) == epithet_of(nm)], nm)
      if (length(c1) == 1 && !(c1 %in% exact_claimed)) return(out(c1, "epithet_unique_global", c1))
    }
    out(nm, "unmatched")
  })
  bind_rows(res)
}

# ---- backbone loader ---------------------------------------------------------
# Sets the lookup objects crosswalk_names() needs, from the .rds the master saves.
load_taxonomy_backbone <- function(path) {
  b <- if (is.character(path)) readRDS(path) else path
  bb          <<- b$bb
  syn_tbl     <<- b$syn_tbl
  manual_map  <<- b$manual_map
  bb_accepted <<- bb$sci_name
  bb_families <<- sort(unique(na.omit(bb$family)))
  fam_of_acc  <<- setNames(bb$family, bb$sci_name)
  gf <- bb |> mutate(g = genus_of(sci_name)) |> count(g, family) |>
    group_by(g) |> slice_max(n, n = 1, with_ties = FALSE) |> ungroup()
  fam_of_genus <<- setNames(gf$family, gf$g)
  acc_by_fam   <<- split(bb_accepted, unname(fam_of_acc[bb_accepted]))
  acc_by_genus <<- split(bb_accepted, genus_of(bb_accepted))
  syn_split    <<- split(syn_tbl, syn_tbl$syn_bin)
  message(sprintf("Amphibian backbone loaded: %d species, %d families, %d synonym rows, %d manual names (%s)",
                  length(bb_accepted), length(bb_families), nrow(syn_tbl), length(manual_map),
                  b$source_label %||% ""))
  invisible(TRUE)
}
