# =============================================================================
# mammal_v2_14b_names_review.R     PHASE 5, step 3b: WHICH of the undecided GBIF names matter?
# READ-ONLY on inputs. Takes ~1 minute.
#
# WHY: script 14 left 490 names without a single v1.2 species. Most are fossils (Mastodon,
# Mylodon, Equus fossils...). This script
#   1. separates fossil specimens (basisOfRecord) from modern records,
#   2. for the modern undecided names prints the MDD v2.3 "taxonomy notes" (they usually say
#      which older species the new one was split from) and the v1.2 candidates,
#   3. for names found nowhere (e.g. Notosciurus granatensis) suggests v1.2 look-alikes
#      (same epithet in another genus, or a spelling variant in the same genus),
#   4. writes a SHORT file to fill in:  mammal_v12_occ_names_to_decide2.csv
#
# Send me  mammal_v2_14b_names_review_log.txt  (v2 folder).
# =============================================================================
suppressPackageStartupMessages({ library(arrow); library(dplyr) })
ROOT <- "Z:/NCI_2026/Data"; LST <- file.path(ROOT, "Lists/List of Mammals"); OUT <- file.path(LST, "v2")
OCC  <- file.path(ROOT, "Occurrences/MAMMALS_GBIF")
norm <- function(x) trimws(gsub("[_ ]+", " ", x))
rd   <- function(f) read.csv(f, check.names = FALSE, stringsAsFactors = FALSE, encoding = "UTF-8")
say  <- function(...) cat(sprintf(...), "\n", sep = ""); hdr <- function(t) cat("\n=====", t, "=====\n")
cut <- function(s, n) ifelse(nchar(s) > n, paste0(substr(s, 1, n), "..."), s)

main <- function() {
  hdr("1. Read")
  rt <- rd(file.path(OUT, "mammal_v12_occ_name_resolution.csv"))
  b  <- rd(file.path(OUT, "mammal_v12_backbone.csv"))
  lk <- rd(file.path(OUT, "mammal_v12_iucn_link.csv"))
  m23 <- rd(file.path(LST, "MDD", "MDD_v2.3_6836species.csv")); m23$name <- norm(m23$sciName)
  nt <- names(m23)[grepl("taxonomyNotes$", names(m23), ignore.case = TRUE)][1]
  say("taxonomy-notes column in MDD v2.3: %s", ifelse(is.na(nt), "NOT FOUND (columns: first 40 printed below)", nt))
  if (is.na(nt)) { print(head(names(m23), 40)); m23$notes <- "" } else m23$notes <- m23[[nt]]
  synraw <- data.table::fread(file.path(LST, "MDD", "Species_Syn_v2.3.csv"),
                              select = c("MDD_species_id", "MDD_genus", "MDD_root_name", "MDD_original_combination",
                                         "MDD_normalized_original_combination"), data.table = FALSE, encoding = "UTF-8")
  syn <- rbind(data.frame(bin = norm(synraw$MDD_original_combination), id = synraw$MDD_species_id),
               data.frame(bin = norm(synraw$MDD_normalized_original_combination), id = synraw$MDD_species_id),
               data.frame(bin = norm(paste(synraw$MDD_genus, synraw$MDD_root_name)), id = synraw$MDD_species_id))
  syn$bin <- tolower(syn$bin); syn <- unique(syn[!is.na(syn$id) & nzchar(syn$bin), ])
  synmap <- lapply(split(syn$id, syn$bin), unique)

  hdr("2. Basis of record of the undecided names")
  ds <- arrow::open_dataset(file.path(OCC, "cache/gbif_mammals_clean.parquet"))
  x <- ds |> dplyr::select(species, basisOfRecord, countryCode, is_domestic_introduced) |> dplyr::collect()
  x <- x[!(x$is_domestic_introduced %in% TRUE), ]; x$sp <- norm(x$species)
  cat("basisOfRecord, whole analysis set:\n"); print(sort(table(x$basisOfRecord), decreasing = TRUE))
  und <- rt[is.na(rt$id12), ]
  xu <- x[x$sp %in% und$gbif_name, ]
  fos <- tapply(xu$basisOfRecord == "FOSSIL_SPECIMEN", xu$sp, sum)
  und$n_fossil <- as.integer(fos[und$gbif_name]); und$n_fossil[is.na(und$n_fossil)] <- 0L
  und$fossil_only <- und$n_fossil >= 0.9 * und$records
  ctry <- tapply(xu$countryCode, xu$sp, function(v) paste(names(sort(table(v), decreasing = TRUE))[1:min(3, length(unique(v)))], collapse = ","))
  und$countries <- ctry[und$gbif_name]
  say("undecided names: %d (%s records) | fossil-only: %d names, %s records | modern: %d names, %s records",
      nrow(und), format(sum(und$records), big.mark = ","), sum(und$fossil_only), format(sum(und$records[und$fossil_only]), big.mark = ","),
      sum(!und$fossil_only), format(sum(und$records[!und$fossil_only]), big.mark = ","))
  mm <- x$sp %in% rt$gbif_name[!is.na(rt$id12)]
  say("fossil specimens among records of names that DID match a species: %s  <- will be excluded from the modern analysis",
      format(sum(x$basisOfRecord[mm] == "FOSSIL_SPECIMEN"), big.mark = ","))

  hdr("3. Modern undecided names with their taxonomy notes")
  mo <- und[!und$fossil_only, ]; mo <- mo[order(-mo$records), ]
  id23of <- function(nm) { k <- tolower(nm); i <- m23$id[match(k, tolower(m23$name))]
    if (is.na(i) && !is.null(synmap[[k]]) && length(synmap[[k]]) == 1) i <- synmap[[k]]; i }
  mo$id23 <- vapply(mo$gbif_name, id23of, 1L)
  mo$v23_name <- m23$name[match(mo$id23, m23$id)]
  mo$notes <- cut(gsub("\\s+", " ", m23$notes[match(mo$id23, m23$id)]), 260)
  top <- mo[mo$records >= 3, ]
  for (i in seq_len(nrow(top))) with(top[i, ], {
    cat(sprintf("\n[%s]  %s records | %s | countries %s | family %s\n", gbif_name, records, rule, countries, family))
    if (!is.na(v23_name)) cat("   v2.3 species:", v23_name, "\n")
    if (nzchar(candidates)) cat("   v1.2 candidates:", candidates, "\n")
    if (!is.na(notes) && nzchar(notes)) cat("   MDD notes:", notes, "\n") })

  hdr("4. Look-alikes in v1.2 for names found nowhere (modern, >= 3 records)")
  ep <- sub("^[^ ]+ ", "", b$name12); ge <- b$genus
  nf <- mo[mo$rule == "unresolved" & mo$records >= 3, ]
  mo$suggestion <- ""
  for (i in seq_len(nrow(nf))) {
    nm <- nf$gbif_name[i]; g <- sub(" .*$", "", nm); e <- sub("^[^ ]+ ", "", nm)
    s1 <- b$name12[ep == e]
    d <- utils::adist(e, ep[ge == g]); s2 <- b$name12[ge == g][which(d <= 2)]
    sg <- unique(c(s1, s2)); mo$suggestion[mo$gbif_name == nm] <- paste(sg, collapse = "; ")
    cat(sprintf("%-32s %5d records -> %s\n", nm, nf$records[i], ifelse(length(sg), paste(sg, collapse = "; "), "(nothing close)")))
  }

  hdr("5. Short file to fill in")
  keep <- mo[mo$records >= 3 | mo$rule %in% c("R3_synonym_lump", "R3_synonym_ambiguous", "R2_v23_name_new_in_v23"), ]
  keep$name12 <- ""
  write.csv(keep[, c("gbif_name", "name12", "records", "rule", "family", "countries", "candidates", "v23_name", "suggestion", "notes")],
            file.path(OUT, "mammal_v12_occ_names_to_decide2.csv"), row.names = FALSE)
  say("names in the short file: %d (records %s of the %s undecided modern records)", nrow(keep),
      format(sum(keep$records), big.mark = ","), format(sum(mo$records), big.mark = ","))
  say("modern undecided names with < 3 records, left out: %d (%s records)", sum(!mo$gbif_name %in% keep$gbif_name),
      format(sum(mo$records[!mo$gbif_name %in% keep$gbif_name]), big.mark = ","))
}
LOG <- file.path(OUT, "mammal_v2_14b_names_review_log.txt")
sink(LOG, split = TRUE)
tryCatch(main(), error = function(e) cat("\nSTOPPED:", conditionMessage(e), "\n"), finally = sink())
