# =============================================================================
# mammal_v2_14_occ_names.R     PHASE 5, step 3: GBIF NAMES -> MDD v1.2 SPECIES.
# READ-ONLY on inputs (writes only new files in v2). Takes 1-3 minutes.
#
# WHAT IT DOES
#   Every distinct name in the GBIF `species` column (analysis set = records NOT flagged
#   domestic/introduced by the old cleaning) is matched to an MDD v1.2 species with a fixed
#   cascade; the first rule that works wins:
#     R0  your manual decisions   (optional file  mammal_v12_occ_manual_names.csv
#                                  with columns  gbif_name , name12 )
#     R1  the name IS a v1.2 name
#     R2  the name IS a v2.3 name  -> its v1.2 species (via the crosswalk of script 02)
#     R3  the name is an MDD synonym (Species_Syn_v2.3) -> v2.3 species -> v1.2 species
#     R4  the old pipeline's IUCN crosswalk -> IUCN name -> v1.2 species (last resort)
#   Outcomes that are NOT a clean one-to-one match are kept apart and NEVER guessed:
#     *_lump          several v1.2 species share that v2.3 species (needs the range map)
#     *_new_in_v23    a v2.3 species that has no v1.2 map (a split not in our basis)
#     *_ambiguous     a synonym of more than one species
#     unresolved      nothing found
#   Names with one word only (genus-level) are not species records and are set aside.
#
# ALSO: lists the records the old cleaning flagged as domestic/introduced/suspect, so we can
# check that no WILD species of our list was thrown out.
#
# Send me  mammal_v2_14_occ_names_log.txt  (v2 folder).
# =============================================================================
suppressPackageStartupMessages({ library(arrow); library(dplyr) })
ROOT <- "Z:/NCI_2026/Data"; LST <- file.path(ROOT, "Lists/List of Mammals"); OUT <- file.path(LST, "v2")
OCC  <- file.path(ROOT, "Occurrences/MAMMALS_GBIF")
norm <- function(x) trimws(gsub("[_ ]+", " ", x))
rd   <- function(f) read.csv(f, check.names = FALSE, stringsAsFactors = FALSE, encoding = "UTF-8")
say  <- function(...) cat(sprintf(...), "\n", sep = ""); hdr <- function(t) cat("\n=====", t, "=====\n")

main <- function() {
  hdr("1. Read the tables")
  b  <- rd(file.path(OUT, "mammal_v12_backbone.csv"))
  xw <- rd(file.path(OUT, "mammal_v2_crosswalk_v12_to_v23.csv"))
  lk <- rd(file.path(OUT, "mammal_v12_iucn_link.csv"))
  m23 <- rd(file.path(LST, "MDD", "MDD_v2.3_6836species.csv")); m23$name <- norm(m23$sciName)
  synraw <- data.table::fread(file.path(LST, "MDD", "Species_Syn_v2.3.csv"),
                              select = c("MDD_species_id", "MDD_genus", "MDD_root_name",
                                         "MDD_original_combination", "MDD_normalized_original_combination"),
                              data.table = FALSE, encoding = "UTF-8")
  syn <- rbind(data.frame(bin = norm(synraw$MDD_original_combination), id = synraw$MDD_species_id),
               data.frame(bin = norm(synraw$MDD_normalized_original_combination), id = synraw$MDD_species_id),
               data.frame(bin = norm(paste(synraw$MDD_genus, synraw$MDD_root_name)), id = synraw$MDD_species_id))
  syn$bin <- tolower(syn$bin); syn <- unique(syn[!is.na(syn$id) & !is.na(syn$bin) & nzchar(syn$bin), ])
  synmap <- lapply(split(syn$id, syn$bin), unique)

  v12    <- setNames(as.list(b$id12), tolower(b$name12))
  v23id  <- setNames(as.list(m23$id), tolower(m23$name))
  x23to12 <- split(xw$id12[!is.na(xw$id23)], as.character(xw$id23[!is.na(xw$id23)]))
  oldx <- rd(file.path(OCC, "output/occ_taxonomy_crosswalk.csv"))
  oldx <- oldx[!is.na(oldx$matched_name) & nzchar(oldx$matched_name), ]
  oldmap <- setNames(as.list(oldx$matched_name), tolower(norm(oldx$sci_name)))
  lk1 <- sub(";.*$", "", lk$iucn_name); okl <- !is.na(lk1) & nzchar(lk1)
  iu2id12 <- split(lk$id12[okl], tolower(norm(lk1[okl])))
  mf <- file.path(OUT, "mammal_v12_occ_manual_names.csv")
  man <- if (file.exists(mf)) { m <- rd(mf); data.frame(k = tolower(norm(m$gbif_name)), n12k = tolower(norm(m$name12)), stringsAsFactors = FALSE) } else NULL
  say("v1.2 species %d | v2.3 species %d | synonym keys %d | old crosswalk rows %d | manual decisions %d",
      nrow(b), nrow(m23), length(synmap), nrow(oldx), if (is.null(man)) 0L else nrow(man))

  hdr("2. The GBIF records")
  ds <- arrow::open_dataset(file.path(OCC, "cache/gbif_mammals_clean.parquet"))
  x <- ds |> dplyr::select(gbifID, species, family, genus, countryCode, basisOfRecord, is_domestic_introduced) |> dplyr::collect()
  x$sp <- norm(x$species); x$flag <- x$is_domestic_introduced %in% TRUE
  A <- x[!x$flag, ]
  say("cache: %s records | flagged domestic/introduced/suspect: %s | analysis set: %s",
      format(nrow(x), big.mark = ","), format(sum(x$flag), big.mark = ","), format(nrow(A), big.mark = ","))
  isbin <- !is.na(A$sp) & grepl("^[A-Z][a-z-]+ [a-z-]+$", A$sp)
  go <- !is.na(A$sp) & !grepl(" ", A$sp)
  say("records with a proper Genus species name: %s | one-word (genus-level) names: %s | other formats: %s",
      format(sum(isbin), big.mark = ","), format(sum(go), big.mark = ","), format(sum(!isbin & !go), big.mark = ","))
  if (any(go)) { cat("genus-level names (set aside):\n"); print(head(sort(table(A$sp[go]), decreasing = TRUE), 8)) }
  tb <- sort(table(A$sp[isbin]), decreasing = TRUE); names_vec <- names(tb); recs <- as.integer(tb)

  hdr("3. Name resolution")
  res <- lapply(names_vec, function(nm) {
    k <- tolower(nm)
    if (!is.null(man)) { j <- match(k, man$k)
      if (!is.na(j)) { t <- v12[[man$n12k[j]]]; if (!is.null(t)) return(list(rule = "R0_manual", ids = t)) } }
    if (!is.null(v12[[k]])) return(list(rule = "R1_v12_name", ids = v12[[k]]))
    id23 <- NULL; r <- NULL
    if (!is.null(v23id[[k]])) { id23 <- v23id[[k]]; r <- "R2_v23_name" }
    else if (!is.null(synmap[[k]])) {
      ids <- synmap[[k]]
      if (length(ids) == 1) { id23 <- ids; r <- "R3_synonym" }
      else return(list(rule = "R3_synonym_ambiguous", ids = unique(unlist(x23to12[as.character(ids)]))))
    }
    if (!is.null(id23)) {
      ids12 <- x23to12[[as.character(id23)]]
      if (length(ids12) == 1) return(list(rule = r, ids = ids12))
      if (length(ids12) > 1)  return(list(rule = paste0(r, "_lump"), ids = ids12))
      return(list(rule = paste0(r, "_new_in_v23"), ids = integer(0)))
    }
    if (!is.null(oldmap[[k]])) {
      ids <- iu2id12[[tolower(norm(oldmap[[k]]))]]
      if (length(ids) == 1) return(list(rule = "R4_old_crosswalk", ids = ids))
      if (length(ids) > 1)  return(list(rule = "R4_old_crosswalk_lump", ids = ids))
    }
    list(rule = "unresolved", ids = integer(0))
  })
  rule <- vapply(res, `[[`, "", "rule"); nid <- vapply(res, function(r) length(r$ids), 1L)
  rt <- data.frame(gbif_name = names_vec, records = recs, rule = rule, n_candidates = nid, stringsAsFactors = FALSE)
  clean <- !grepl("lump|ambiguous", rule) & nid == 1
  rt$id12 <- ifelse(clean, vapply(res, function(r) if (length(r$ids)) as.integer(r$ids[1]) else NA_integer_, 1L), NA_integer_)
  rt$name12 <- b$name12[match(rt$id12, b$id12)]
  rt$candidates <- vapply(res, function(r) paste(head(b$name12[match(r$ids, b$id12)], 8), collapse = "; "), "")
  gen <- sub(" .*$", "", rt$gbif_name); inlk <- b$id12 %in% lk$id12
  rt$same_genus_in_5_countries <- vapply(gen, function(g) paste(head(b$name12[b$genus == g & inlk], 6), collapse = "; "), "")
  rt$family <- A$family[match(rt$gbif_name, A$sp)]
  write.csv(rt, file.path(OUT, "mammal_v12_occ_name_resolution.csv"), row.names = FALSE)

  st <- aggregate(records ~ rule, rt, sum); st$names <- as.integer(table(rt$rule)[st$rule])
  st$pct_of_records <- round(100 * st$records / nrow(A), 2)
  cat("Resolution by rule (analysis-set records):\n"); print(st[order(-st$records), ], row.names = FALSE)
  one <- sum(rt$records[!is.na(rt$id12)]); amb <- sum(rt$records[is.na(rt$id12) & rt$n_candidates > 1])
  say("\nrecords matched to ONE v1.2 species: %s (%.2f%% of the analysis set)", format(one, big.mark = ","), 100 * one / nrow(A))
  say("records with several candidate v1.2 species (need the range map): %s (%.2f%%)", format(amb, big.mark = ","), 100 * amb / nrow(A))
  say("records not matched / v2.3-only / genus-level / other: %s (%.2f%%)", format(nrow(A) - one - amb, big.mark = ","), 100 * (nrow(A) - one - amb) / nrow(A))

  uni <- lk$id12[lk$realm_class != "marine"]
  r1 <- unique(rt$id12[rt$rule %in% c("R0_manual", "R1_v12_name")]); rall <- unique(rt$id12[!is.na(rt$id12)])
  say("\nnon-marine species of the five countries (%d) with >=1 record: exact v1.2 name %d | after the cascade (unique matches) %d",
      length(uni), sum(uni %in% r1), sum(uni %in% rall))

  cat("\nThe 40 biggest names still to decide (several candidates, v2.3-only, or unresolved):\n")
  td <- rt[is.na(rt$id12), ]; td <- td[order(-td$records), ]
  print(head(td[, c("gbif_name", "family", "records", "rule", "candidates", "same_genus_in_5_countries")], 40), row.names = FALSE)
  td$name12 <- ""   # <- fill this column and save as mammal_v12_occ_manual_names.csv (gbif_name, name12)
  write.csv(td[, c("gbif_name", "name12", "family", "records", "rule", "candidates", "same_genus_in_5_countries")],
            file.path(OUT, "mammal_v12_occ_names_to_decide.csv"), row.names = FALSE)
  say("names to decide: %d (file mammal_v12_occ_names_to_decide.csv)", nrow(td))

  hdr("4. Records the old cleaning removed (domestic / introduced / suspect)")
  fl <- x[x$flag & !is.na(x$sp), ]
  ft <- aggregate(gbifID ~ sp, fl, length); names(ft) <- c("name", "flagged")
  kept <- table(A$sp); ft$kept_not_flagged <- as.integer(kept[ft$name]); ft$kept_not_flagged[is.na(ft$kept_not_flagged)] <- 0L
  j <- match(tolower(ft$name), tolower(rt$gbif_name)); ft$id12 <- rt$id12[j]
  jb <- match(tolower(ft$name), tolower(b$name12)); ft$id12[is.na(ft$id12)] <- b$id12[jb][is.na(ft$id12)]
  ft$on_our_list <- ft$id12 %in% lk$id12
  ft$countries <- vapply(ft$name, function(s) paste(names(sort(table(fl$countryCode[fl$sp == s]), decreasing = TRUE)), collapse = ","), "")
  ft <- ft[order(-ft$flagged), ]
  say("species with flagged records: %d | records flagged: %s", nrow(ft), format(sum(ft$flagged), big.mark = ","))
  cat("\nTop 30 by flagged records:\n"); print(head(ft, 30), row.names = FALSE)
  cat("\nFlagged species that ARE on our list of wild species of the five countries (check these):\n")
  print(ft[ft$on_our_list, ], row.names = FALSE)
  write.csv(ft, file.path(OUT, "mammal_v12_occ_flagged_species.csv"), row.names = FALSE)
}
LOG <- file.path(OUT, "mammal_v2_14_occ_names_log.txt")
sink(LOG, split = TRUE)
tryCatch(main(), error = function(e) cat("\nSTOPPED:", conditionMessage(e), "\n"), finally = sink())
