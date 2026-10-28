#..............................................................................
#  reptile_taxonomy_helpers.R  —  shared name-matching rules (DO NOT EDIT BY HAND)
#..............................................................................
# Extracted VERBATIM from build_master_data_reptiles_v3.R so that GBIF names
# are translated with exactly the same rules as the range data. Loads the
# reference tables the master saved in taxonomy_backbone.rds.
#   source("reptile_taxonomy_helpers.R"); load_taxonomy_backbone(<path to rds>)
#   crosswalk_names(names, families)  -> data.frame(source_name, sci_name, match_type, ...)
#..............................................................................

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


load_taxonomy_backbone <- function(path) {
  b <- readRDS(path)
  rdb <<- b$rdb; syn_tbl <<- b$syn_tbl; manual_map <<- b$manual_map
  rdb_accepted <<- rdb$sci_name
  fam_of_acc   <<- setNames(rdb$rdb_family, rdb$sci_name)
  genus_of     <<- function(x) sub(" .*$", "", x)
  epithet_of   <<- function(x) sub("^\\S+ ", "", x)
  gf <- rdb |> dplyr::mutate(g = genus_of(sci_name)) |> dplyr::distinct(g, .keep_all = TRUE)
  fam_of_genus <<- setNames(gf$rdb_family, gf$g)
  acc_by_epi   <<- split(rdb_accepted, epithet_of(rdb_accepted))
  acc_by_fam   <<- split(rdb_accepted, unname(fam_of_acc[rdb_accepted]))
  syn_split    <<- split(syn_tbl, syn_tbl$syn_bin)
  message(sprintf("Taxonomy backbone loaded: %d species, %d synonym rows, %d manual names (saved %s)",
                  length(rdb_accepted), nrow(syn_tbl), length(manual_map), format(b$created)))
  invisible(TRUE)
}
