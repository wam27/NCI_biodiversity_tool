# =============================================================================
# mammal_v2_02_crosswalk.R     PHASE 1 of the mammal rebuild.   Writes 4 small CSVs.
# It does NOT touch the big range files, so it runs in about a minute.
#
# WHAT IT DOES
#   The range maps follow MDD v1.2 (6,485 species). The names and statuses we want
#   follow MDD v2.3 (6,836 species). This script links every v1.2 species to its
#   v2.3 species using, in this order:
#     0. your manual decisions   (file mammal_v2_manual_v12_to_v23.csv, optional)
#     1. same MDD id             (catches renamed species, e.g. genus changes)
#     2. same scientific name
#     3. the MDD synonym table   (catches species that were lumped into another)
#   Whatever is left is written to a file for you to decide.
#   It then classifies each v2.3 species as terrestrial / freshwater / marine,
#   reads its status and country list, and previews the numbers for the 185 areas.
#
# HOW TO RUN
#   1. Needs the package data.table:  install.packages("data.table")   (once)
#   2. Open this file in RStudio, click Source (Ctrl+Shift+S).
#   3. Send me the file  mammal_v2_02_crosswalk_log.txt  (written in OUT folder).
# =============================================================================

ROOT <- "Z:/NCI_2026/Data"
LST  <- file.path(ROOT, "Lists/List of Mammals")
RNG  <- file.path(ROOT, "Ranges/MAMMALS_MDD")
OUT  <- file.path(LST, "v2")                       # new folder, nothing old is touched
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)

NCI_COUNTRIES <- c("Colombia", "Ecuador", "Peru", "Bolivia", "Mexico")

# Families that are marine. Your decision of 19 Oct 2026: the species below are
# moved to FRESHWATER (river dolphins and the Amazonian manatee). The West Indian
# manatee (Trichechus manatus) stays marine, as you decided earlier.
MARINE_FAMILIES <- tolower(c(
  "Balaenidae", "Balaenopteridae", "Eschrichtiidae", "Neobalaenidae", "Physeteridae",
  "Kogiidae", "Ziphiidae", "Delphinidae", "Phocoenidae", "Monodontidae", "Iniidae",
  "Pontoporiidae", "Platanistidae", "Lipotidae", "Trichechidae", "Dugongidae",
  "Otariidae", "Phocidae", "Odobenidae"))
FRESHWATER_OVERRIDE <- c("Inia geoffrensis", "Inia boliviensis", "Inia araguaiaensis",
                         "Sotalia fluviatilis", "Trichechus inunguis")

norm <- function(x) trimws(gsub("_", " ", x))
rd   <- function(f) read.csv(f, check.names = FALSE, stringsAsFactors = FALSE, encoding = "UTF-8")
say  <- function(...) cat(sprintf(...), "\n", sep = "")
hdr  <- function(t) cat("\n=====", t, "=====\n")

main <- function() {
  if (!requireNamespace("data.table", quietly = TRUE))
    stop("Please run  install.packages('data.table')  once, then source this file again.")

  # ---- 1. READ ---------------------------------------------------------------
  hdr("1. Read the MDD tables")
  m23 <- rd(file.path(LST, "MDD", "MDD_v2.3_6836species.csv"))
  m12 <- rd(file.path(RNG, "MDD_v1.2_all_6485species.csv"))
  m23$name <- norm(m23$sciName); m12$name <- norm(m12$sciName)
  say("v2.3: %d species | v1.2: %d species", nrow(m23), nrow(m12))
  # STOP GUARDS: ids and names must be unique, otherwise every join below is wrong
  if (anyDuplicated(m23$id))   stop("Duplicated ids in MDD v2.3.")
  if (anyDuplicated(m12$id))   stop("Duplicated ids in MDD v1.2.")
  if (anyDuplicated(m23$name)) stop("Duplicated names in MDD v2.3.")
  if (anyDuplicated(m12$name)) stop("Duplicated names in MDD v1.2.")

  # FIX (run 1 resolved 0 names here): MDD_genus / MDD_specificEpithet describe the VALID
  # species, not the old name. The old names live in the "original combination" columns.
  synraw <- data.table::fread(file.path(LST, "MDD", "Species_Syn_v2.3.csv"),
                           select = c("MDD_species_id", "MDD_genus", "MDD_root_name",
                                      "MDD_original_combination", "MDD_normalized_original_combination"),
                           data.table = FALSE, encoding = "UTF-8")
  cat("first rows of the synonym table (for checking):\n"); print(head(synraw, 4))
  keyf <- function(x) tolower(trimws(gsub("[_ ]+", " ", x)))
  syn <- rbind(
    data.frame(bin = keyf(synraw$MDD_original_combination), MDD_species_id = synraw$MDD_species_id),
    data.frame(bin = keyf(synraw$MDD_normalized_original_combination), MDD_species_id = synraw$MDD_species_id),
    data.frame(bin = keyf(paste(synraw$MDD_genus, synraw$MDD_root_name)), MDD_species_id = synraw$MDD_species_id))
  syn <- syn[!is.na(syn$MDD_species_id) & !is.na(syn$bin) & nzchar(syn$bin), ]
  syn <- unique(syn)
  say("synonym table: %d distinct names", length(unique(syn$bin)))
  if (!any(syn$MDD_species_id %in% m23$id)) stop("Synonym table ids do not match v2.3 ids - tell me.")

  # ---- 2. CROSSWALK v1.2 -> v2.3 -----------------------------------------------
  hdr("2. Crosswalk v1.2 -> v2.3")
  xw <- data.frame(id12 = m12$id, name12 = m12$name, family12 = m12$family,
                   epithet12 = m12$specificEpithet, id23 = NA_integer_, pass = NA_character_,
                   stringsAsFactors = FALSE)
  bin12 <- tolower(xw$name12)

  # pass 0: manual decisions
  mf <- file.path(OUT, "mammal_v2_manual_v12_to_v23.csv")
  if (file.exists(mf)) {
    man <- rd(mf); man <- man[nzchar(man$name_v23), ]
    i <- match(norm(man$name_v12), xw$name12); j <- match(norm(man$name_v23), m23$name)
    ok <- !is.na(i) & !is.na(j)
    xw$id23[i[ok]] <- m23$id[j[ok]]; xw$pass[i[ok]] <- "0_manual"
    say("manual decisions applied: %d of %d rows", sum(ok), nrow(man))
  } else say("no manual file yet (%s) - fine for the first run", basename(mf))

  # pass 1: same id
  k <- is.na(xw$id23) & xw$id12 %in% m23$id
  xw$id23[k] <- xw$id12[k]; xw$pass[k] <- "1_same_id"
  # pass 2: same name
  k <- is.na(xw$id23) & xw$name12 %in% m23$name
  xw$id23[k] <- m23$id[match(xw$name12[k], m23$name)]; xw$pass[k] <- "2_same_name"
  # pass 3: synonym table (only when it points to exactly ONE species of v2.3)
  nt <- tapply(syn$MDD_species_id, syn$bin, function(v) length(unique(v)))
  ambiguous <- character(0)
  for (r in which(is.na(xw$id23))) {
    b <- bin12[r]
    if (b %in% names(nt)) {
      if (nt[[b]] == 1) {
        tid <- syn$MDD_species_id[syn$bin == b][1]
        if (tid %in% m23$id) { xw$id23[r] <- tid; xw$pass[r] <- "3_synonym" }
      } else ambiguous <- c(ambiguous, xw$name12[r])
    }
  }
  xw$pass[is.na(xw$pass)] <- ifelse(xw$name12[is.na(xw$pass)] %in% ambiguous, "ambiguous", "unresolved")
  xw$name23 <- m23$name[match(xw$id23, m23$id)]
  xw$renamed <- !is.na(xw$name23) & xw$name12 != xw$name23
  print(table(xw$pass))
  say("v1.2 species now linked to a v2.3 species: %d of %d", sum(!is.na(xw$id23)), nrow(xw))
  # STOP GUARD: every link must point to a real v2.3 species
  if (any(!is.na(xw$id23) & !xw$id23 %in% m23$id)) stop("A link points to a missing v2.3 id.")
  # collision check: same-id rename whose OLD name is ALSO a different v2.3 species
  coll <- xw$pass == "1_same_id" & xw$renamed & xw$name12 %in% m23$name
  say("collision check (renamed by id, but old name is another v2.3 species): %d", sum(coll))
  if (any(coll)) print(xw[coll, c("name12", "name23")])

  unres <- xw[xw$pass %in% c("unresolved", "ambiguous"), c("id12", "name12", "family12", "pass", "epithet12")]
  if (nrow(unres)) {
    unres$same_epithet_in_v23 <- vapply(unres$epithet12, function(e)
      paste(head(m23$name[m23$specificEpithet == e], 6), collapse = "; "), character(1))
  }
  write.csv(unres, file.path(OUT, "mammal_v2_crosswalk_unresolved.csv"), row.names = FALSE)
  write.csv(xw, file.path(OUT, "mammal_v2_crosswalk_v12_to_v23.csv"), row.names = FALSE)
  say("unresolved or ambiguous v1.2 names written for your decision: %d", nrow(unres))

  # ---- 3. BACKBONE: one row per v2.3 species ----------------------------------
  hdr("3. Backbone: one row per v2.3 species")
  bb <- m23[, c("id", "name", "order", "family", "genus", "mainCommonName",
                "countryDistribution", "biogeographicRealm", "iucnStatus", "extinct", "domestic")]
  names(bb)[1] <- "id23"
  src <- split(xw$name12[!is.na(xw$id23)], xw$id23[!is.na(xw$id23)])
  bb$n_v12_sources <- vapply(as.character(bb$id23), function(i) length(src[[i]]), integer(1))
  bb$v12_names     <- vapply(as.character(bb$id23), function(i) paste(src[[i]], collapse = "; "), character(1))
  bb$relation <- ifelse(bb$n_v12_sources == 0, "new_in_v2.3_no_v1.2_map",
                 ifelse(bb$n_v12_sources == 1, "one_to_one", "lump_of_several_v1.2"))
  print(table(bb$relation))

  # status as MDD records it (a snapshot of IUCN, can be old): "LC (as Pecari tajacu)" -> LC
  st <- trimws(bb$iucnStatus); st[is.na(st) | st == ""] <- "NE"
  bb$mdd_status <- sub("^([A-Z]{2}).*$", "\\1", st)
  bb$mdd_status_is_other_name <- grepl("\\(as ", st)

  # countries
  split_ctry <- function(s) {
    if (is.na(s) || !nzchar(s)) return(character(0))
    unique(trimws(gsub("\\?", "", unlist(strsplit(s, "\\|")))))
  }
  cl <- lapply(bb$countryDistribution, split_ctry)
  bb$n_countries     <- vapply(cl, length, integer(1))
  bb$in_nci_country  <- vapply(cl, function(v) any(v %in% NCI_COUNTRIES), logical(1))
  bb$endemic_nci     <- bb$n_countries == 1 & vapply(cl, function(v) length(v) == 1 && v %in% NCI_COUNTRIES, logical(1))
  bb$endemic_country <- ifelse(bb$endemic_nci, vapply(cl, function(v) if (length(v) == 1) v else NA_character_, character(1)), NA_character_)
  bb$country_uncertain <- grepl("\\?", bb$countryDistribution)
  nw <- bb$relation == "new_in_v2.3_no_v1.2_map"
  say("v2.3 species with no v1.2 map: %d | of these listing one of the 5 countries: %d  (richness floor)",
      sum(nw), sum(nw & bb$in_nci_country))
  say("v1.2 species that remain unlinked: %d | of these listing one of the 5 countries (by v1.2 table): see unresolved file",
      sum(is.na(xw$id23)))

  # realm class
  bb$realm_class <- ifelse(tolower(bb$family) %in% MARINE_FAMILIES, "marine", "terrestrial")
  bb$realm_class[bb$name %in% FRESHWATER_OVERRIDE] <- "freshwater"
  miss <- setdiff(FRESHWATER_OVERRIDE, bb$name)
  if (length(miss)) say("note: not in v2.3 under that name (ignore if not a species of ours): %s", paste(miss, collapse = ", "))
  write.csv(bb, file.path(OUT, "mammal_v2_backbone_v23.csv"), row.names = FALSE)

  # ---- 4. PREVIEW FOR THE 185 PROTECTED AREAS -----------------------------------
  hdr("4. Preview: species of the 185 protected areas, v1.2 maps -> v2.3 names")
  by_area <- rd(file.path(LST, "mammal_mdd_by_area.csv"))
  pa_t <- unique(norm(unlist(strsplit(by_area$spp_list[by_area$layer == "pa"], "; "))))
  pa_m <- character(0)
  mar <- tryCatch(rd(file.path(LST, "mammal_marine_by_area.csv")), error = function(e) NULL)
  if (!is.null(mar)) pa_m <- unique(norm(unlist(strsplit(mar$marine_spp_list[mar$layer == "pa"], "[;|,] ?"))))
  pa_t <- pa_t[nzchar(pa_t) & !is.na(pa_t)]; pa_m <- pa_m[nzchar(pa_m) & !is.na(pa_m)]
  uni <- union(pa_t, pa_m)
  ca <- tryCatch(rd(file.path(LST, "Mammals_in_CA.csv")), error = function(e) NULL)
  if (!is.null(ca)) {
    ca_n <- unique(norm(ca$sciname))
    say("old file Mammals_in_CA.csv: %d names | not in our list: %d | in our list but not in it: %d",
        length(ca_n), length(setdiff(ca_n, uni)), length(setdiff(uni, ca_n)))
    cat("old file only:\n"); print(head(setdiff(ca_n, uni), 20))
  }
  say("v1.2 names in the PA lists: %d terrestrial-list + %d marine-list = %d (earlier report: 815)",
      length(pa_t), length(pa_m), length(uni))
  u <- xw[match(uni, xw$name12), ]
  if (any(is.na(u$id12))) { say("names not found in v1.2 at all: %d", sum(is.na(u$id12))); print(head(uni[is.na(u$id12)])) }
  say("linked to v2.3: %d | unresolved or ambiguous: %d", sum(!is.na(u$id23)), sum(is.na(u$id23)))
  if (any(is.na(u$id23))) { cat("UNRESOLVED PA NAMES:\n"); print(u$name12[is.na(u$id23)]) }
  ids <- unique(u$id23[!is.na(u$id23)])
  p <- bb[bb$id23 %in% ids, ]
  say("distinct v2.3 species in the PAs: %d (lumps merge several v1.2 names into one)", nrow(p))
  say("  of which lumps: %d", sum(p$relation == "lump_of_several_v1.2"))
  cat("realm class:\n"); print(table(p$realm_class))
  cat("marine:\n");     print(p$name[p$realm_class == "marine"])
  cat("freshwater (moved by your decision):\n"); print(p$name[p$realm_class == "freshwater"])
  terr <- p[p$realm_class != "marine", ]
  say("terrestrial + freshwater species (marine removed): %d  (earlier: 785 terrestrial after the 30 marine)", nrow(terr))
  cat("MDD status (snapshot, parsed):\n"); print(table(terr$mdd_status))
  say("threatened by MDD status (CR+EN+VU): %d   | DD: %d | NE: %d  (IUCN report basis: 76)",
      sum(terr$mdd_status %in% c("CR", "EN", "VU")), sum(terr$mdd_status == "DD"), sum(terr$mdd_status == "NE"))
  say("species whose MDD status refers to ANOTHER name ('as ...'): %d", sum(terr$mdd_status_is_other_name))
  say("endemic to one of the 5 countries by MDD: %d   (earlier report: 117 on the MDD layer)", sum(terr$endemic_nci))
  print(table(terr$endemic_country, useNA = "no"))
  say("single-country species whose country is NOT one of the 5 (map or list problem): %d",
      sum(terr$n_countries == 1 & !terr$endemic_nci))
  print(terr$name[terr$n_countries == 1 & !terr$endemic_nci])
  say("species in the PAs whose MDD country list has none of the 5 countries: %d", sum(!terr$in_nci_country))
  print(terr$name[!terr$in_nci_country])
  write.csv(data.frame(name12 = uni, u[, c("id23", "name23", "pass")], row.names = NULL),
            file.path(OUT, "mammal_v2_pa_universe.csv"), row.names = FALSE)
  hdr("DONE")
  say("Files are in: %s", OUT)
}

LOG <- file.path(OUT, "mammal_v2_02_crosswalk_log.txt")
sink(LOG, split = TRUE)
tryCatch(main(), error = function(e) cat("\nSTOPPED:", conditionMessage(e), "\n"), finally = sink())
