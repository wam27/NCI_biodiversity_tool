# =============================================================================
# mammal_v2_14c_names_final.R     PHASE 5, step 3c: FINAL GBIF-name -> MDD v1.2 table.
# Takes <1 minute. Reads the output of script 14 and writes NEW files only.
#
# RULES ADDED (each recorded in the column `rule`; nothing is guessed silently)
#   R5A  same genus, epithet spelled with another gender ending (-a/-us/-um/-o/-is/-e)
#        and exactly ONE such species in v1.2
#          e.g. Cryptotis mexicana -> C. mexicanus ; Leopardus colocolo -> L. colocola
#   R5B  the genus does NOT exist in v1.2 (it was moved), same FAMILY, same epithet (any
#        gender ending) and exactly ONE such species in v1.2
#          e.g. Micoureus regina -> Marmosa regina ; Notosciurus granatensis -> Sciurus granatensis
#   R6   species that MDD v2.3 SPLIT from an older one: v1.2 still holds the older, broader
#        species, so the record belongs to the PARENT named in the MDD v2.3 taxonomy notes
#          e.g. Glossophaga mutica -> G. soricina ; Spilogale interrupta -> S. putorius
#   Species described after v1.2 with no parent ("recently described") stay OUT.
#   Whatever is left is split into: modern-looking (genus exists in v1.2) vs extinct/fossil
#   (genus unknown to v1.2).  Both stay OUT of the modern analysis; the first group is listed.
#
# ALSO searches the MDD files for "impavid" (Marmosops impavidus, 92 records, not found).
# Send me  mammal_v2_14c_names_final_log.txt  (v2 folder).
# =============================================================================
ROOT <- "Z:/NCI_2026/Data"; LST <- file.path(ROOT, "Lists/List of Mammals"); OUT <- file.path(LST, "v2")
norm <- function(x) trimws(gsub("[_ ]+", " ", x))
rd   <- function(f) read.csv(f, check.names = FALSE, stringsAsFactors = FALSE, encoding = "UTF-8")
say  <- function(...) cat(sprintf(...), "\n", sep = ""); hdr <- function(t) cat("\n=====", t, "=====\n")

variants <- function(e) {                 # all gender spellings of an epithet, including itself
  v <- e
  if (grepl("us$", e)) v <- c(v, sub("us$", "a", e), sub("us$", "um", e))
  if (grepl("um$", e)) v <- c(v, sub("um$", "us", e), sub("um$", "a", e))
  if (grepl("a$",  e)) v <- c(v, sub("a$", "us", e), sub("a$", "um", e), sub("a$", "o", e))
  if (grepl("o$",  e)) v <- c(v, sub("o$", "a", e), sub("o$", "us", e))
  if (grepl("is$", e)) v <- c(v, sub("is$", "e", e))
  if (grepl("e$",  e)) v <- c(v, sub("e$", "is", e))
  unique(v)
}

main <- function() {
  hdr("1. Read")
  rt <- rd(file.path(OUT, "mammal_v12_occ_name_resolution.csv"))
  b  <- rd(file.path(OUT, "mammal_v12_backbone.csv"))
  xw <- rd(file.path(OUT, "mammal_v2_crosswalk_v12_to_v23.csv"))
  m23 <- rd(file.path(LST, "MDD", "MDD_v2.3_6836species.csv")); m23$name <- norm(m23$sciName)
  b$epi <- sub("^[^ ]+ ", "", b$name12); b$gen <- sub(" .*$", "", b$name12)
  b$fam <- tolower(xw$family12[match(b$id12, xw$id12)])
  rt$gen <- sub(" .*$", "", rt$gbif_name); rt$epi <- sub("^[^ ]+ ", "", rt$gbif_name)
  rt$fam <- tolower(rt$family)
  rt$rule_final <- rt$rule; rt$id12_final <- rt$id12
  say("names %d | already matched to one species %d | undecided %d", nrow(rt), sum(!is.na(rt$id12)), sum(is.na(rt$id12)))

  hdr("2. R5A / R5B: spelling (gender) and genus changes")
  for (i in which(is.na(rt$id12_final))) {
    vs <- variants(rt$epi[i])
    a <- b[b$gen == rt$gen[i] & b$epi %in% vs, ]
    if (nrow(a) == 1) { rt$id12_final[i] <- a$id12; rt$rule_final[i] <- "R5A_gender_spelling"; next }
    if (nrow(a) == 0 && !(rt$gen[i] %in% b$gen) && !is.na(rt$fam[i]) && nzchar(rt$fam[i])) {
      bb <- b[!is.na(b$fam) & b$fam == rt$fam[i] & b$epi %in% vs, ]
      if (nrow(bb) == 1) { rt$id12_final[i] <- bb$id12; rt$rule_final[i] <- "R5B_genus_moved" }
    }
  }
  print(table(rt$rule_final[rt$rule_final %in% c("R5A_gender_spelling", "R5B_genus_moved")]))

  hdr("3. R6: species split in v2.3 -> parent species of v1.2 (from the MDD notes)")
  nt <- m23$taxonomyNotes; nt[is.na(nt)] <- ""
  for (i in which(is.na(rt$id12_final) & rt$rule == "R2_v23_name_new_in_v23")) {
    note <- gsub("\\s+", " ", nt[match(tolower(rt$gbif_name[i]), tolower(m23$name))])
    mt <- regmatches(note, regexec("(split f(?:rom|orm)|synonym or subspecies of|synonym of) ([A-Z])\\. ([a-z-]+)", note, perl = TRUE))[[1]]
    if (length(mt) == 4) {
      par <- paste(rt$gen[i], mt[4]); j <- match(tolower(par), tolower(b$name12))
      if (!is.na(j)) { rt$id12_final[i] <- b$id12[j]; rt$rule_final[i] <- "R6_split_parent"
        say("%-26s -> %-26s (%s records)  note: %s", rt$gbif_name[i], b$name12[j], rt$records[i], substr(note, 1, 70)); next }
    }
    say("%-26s -> no parent in v1.2 (%s records)  note: %s", rt$gbif_name[i], rt$records[i], substr(note, 1, 70))
  }

  hdr("4. Search of the MDD files for names not found")
  for (pat in c("impavid", "colocol")) {
    cat(sprintf("\n-- pattern '%s' in the v2.3 species file:\n", pat)); print(m23$name[grepl(pat, m23$name, ignore.case = TRUE)])
    cat("-- in v1.2 species:\n"); print(b$name12[grepl(pat, b$name12, ignore.case = TRUE)])
  }
  syn <- data.table::fread(file.path(LST, "MDD", "Species_Syn_v2.3.csv"), data.table = FALSE, encoding = "UTF-8")
  hit <- apply(syn, 1, function(r) any(grepl("impavid", r, ignore.case = TRUE)))
  cat("\n-- synonym-table rows containing 'impavid':", sum(hit), "\n")
  if (any(hit)) { sh <- syn[hit, intersect(c("MDD_species_id", "MDD_syn_id", "MDD_validity", "MDD_original_combination",
        "MDD_genus", "MDD_root_name", "MDD_author", "MDD_year"), names(syn)), drop = FALSE]; print(head(sh, 8), row.names = FALSE) }

  hdr("5. What is left")
  left <- rt[is.na(rt$id12_final), ]
  left$class <- ifelse(left$rule == "R2_v23_name_new_in_v23", "recently_described_no_parent",
                ifelse(left$rule %in% c("R3_synonym_lump", "R3_synonym_ambiguous"), "ambiguous_between_species",
                ifelse(left$gen %in% b$gen, "modern_looking_genus_in_v12", "extinct_or_fossil_genus")))
  s <- aggregate(records ~ class, left, sum); s$names <- as.integer(table(left$class)[s$class]); print(s, row.names = FALSE)
  cat("\nAmbiguous or recently described (listed in full):\n")
  print(left[left$class %in% c("recently_described_no_parent", "ambiguous_between_species"),
             c("gbif_name", "records", "rule", "candidates")], row.names = FALSE)
  cat("\nModern-looking genus, not found (top 25 by records) - fossils of genera that also have living species, or typos:\n")
  print(head(left[left$class == "modern_looking_genus_in_v12", c("gbif_name", "records", "family")][order(-left$records[left$class == "modern_looking_genus_in_v12"]), ], 25), row.names = FALSE)

  hdr("6. Totals")
  N <- sum(rt$records); ok <- !is.na(rt$id12_final)
  say("binomial records in the analysis set: %s (plus 2,430 genus-level records set aside)", format(N, big.mark = ","))
  say("assigned to ONE v1.2 species: %s (%.2f%%)  [script 14 alone: %s]", format(sum(rt$records[ok]), big.mark = ","),
      100 * sum(rt$records[ok]) / N, format(sum(rt$records[!is.na(rt$id12)]), big.mark = ","))
  for (r in c("R5A_gender_spelling", "R5B_genus_moved", "R6_split_parent"))
    say("   %-22s %4d names, %s records", r, sum(rt$rule_final == r), format(sum(rt$records[rt$rule_final == r]), big.mark = ","))
  lk <- rd(file.path(OUT, "mammal_v12_iucn_link.csv")); uni <- lk$id12[lk$realm_class != "marine"]
  say("non-marine species of the five countries (%d) with >=1 record: script 14: %d | now: %d", length(uni),
      sum(uni %in% rt$id12), sum(uni %in% rt$id12_final))
  gain <- setdiff(intersect(uni, rt$id12_final), rt$id12)
  say("species that got their FIRST record only through the new rules: %d  %s", length(gain), paste(head(b$name12[match(gain, b$id12)], 8), collapse = "; "))

  fin <- rt[, c("gbif_name", "family", "records", "rule", "rule_final", "id12_final")]
  names(fin)[6] <- "id12"; fin$name12 <- b$name12[match(fin$id12, b$id12)]
  write.csv(fin, file.path(OUT, "mammal_v12_occ_name_final.csv"), row.names = FALSE)
  write.csv(left[, c("gbif_name", "family", "records", "rule", "class", "candidates")], file.path(OUT, "mammal_v12_occ_name_excluded.csv"), row.names = FALSE)
  say("\nwritten: mammal_v12_occ_name_final.csv (all names) and mammal_v12_occ_name_excluded.csv")
}
LOG <- file.path(OUT, "mammal_v2_14c_names_final_log.txt")
sink(LOG, split = TRUE)
tryCatch(main(), error = function(e) cat("\nSTOPPED:", conditionMessage(e), "\n"), finally = sink())
