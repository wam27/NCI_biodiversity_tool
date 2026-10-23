# =============================================================================
# mammal_v2_09_backbone_v12.R     The MDD v1.2 edition of Phase 1 (decision of 19 Oct).
# Report basis = MDD v1.2 species (the same species as the range maps). MDD v2.3 is
# kept only as a "current name" column and for a taxonomy-change note.
#
# Run AFTER mammal_v2_04b_marine_overlay.R (it works without it, but then marine
# species are missing from the totals).  About 1-2 minutes.
# Send me  mammal_v2_09_backbone_v12_log.txt  (v2 folder).
# =============================================================================
suppressPackageStartupMessages({ library(arrow) })
ROOT <- "Z:/NCI_2026/Data"; LST <- file.path(ROOT, "Lists/List of Mammals"); OUT <- file.path(LST, "v2")
norm <- function(x) trimws(gsub("_", " ", x))
rd   <- function(f) read.csv(f, check.names = FALSE, stringsAsFactors = FALSE, encoding = "UTF-8")
hdr  <- function(t) cat("\n=====", t, "=====\n"); say <- function(...) cat(sprintf(...), "\n", sep = "")
NCI_COUNTRIES <- c("Colombia", "Ecuador", "Peru", "Bolivia", "Mexico")
MIN_OVERLAP_KM2 <- 0.01    # sliver rule, same as Report 02 (1 hectare); 0 = off
MARINE_FAMILIES <- tolower(c("Balaenidae", "Balaenopteridae", "Eschrichtiidae", "Neobalaenidae", "Physeteridae",
  "Kogiidae", "Ziphiidae", "Delphinidae", "Phocoenidae", "Monodontidae", "Iniidae", "Pontoporiidae",
  "Platanistidae", "Lipotidae", "Trichechidae", "Dugongidae", "Otariidae", "Phocidae", "Odobenidae"))
FRESHWATER_OVERRIDE <- c("Inia geoffrensis", "Inia boliviensis", "Inia araguaiaensis", "Sotalia fluviatilis", "Trichechus inunguis")

main <- function() {
  m12 <- rd(file.path(ROOT, "Ranges/MAMMALS_MDD/MDD_v1.2_all_6485species.csv")); m12$name12 <- norm(m12$sciName)
  xw  <- rd(file.path(OUT, "mammal_v2_crosswalk_v12_to_v23.csv"))
  ra  <- rd(file.path(OUT, "mammal_v2_range_area_v12.csv"))
  iu  <- as.data.frame(arrow::read_parquet(file.path(LST, "mam_spp_slim.parquet"))); iu$name <- norm(iu$sci_name)

  # ---- 1. BACKBONE ON v1.2 ---------------------------------------------------------
  hdr("1. Backbone on MDD v1.2 (one row per v1.2 species)")
  b <- data.frame(id12 = m12$id, name12 = m12$name12, order = m12$order, family = m12$family, genus = m12$genus,
                  common_name = m12$mainCommonName, countryDistribution = m12$countryDistribution,
                  iucnStatus_mdd = m12$iucnStatus, extinct = m12$extinct, domestic = m12$domestic, stringsAsFactors = FALSE)
  b$realm_class <- ifelse(tolower(b$family) %in% MARINE_FAMILIES, "marine", "terrestrial")
  b$realm_class[b$name12 %in% FRESHWATER_OVERRIDE] <- "freshwater"
  st <- trimws(b$iucnStatus_mdd); st[is.na(st) | st == ""] <- "NE"; b$mdd_status <- sub("^([A-Z]{2}).*$", "\\1", st)
  cl <- lapply(b$countryDistribution, function(s) if (is.na(s) || !nzchar(s)) character(0) else
        unique(trimws(gsub("\\?", "", unlist(strsplit(s, "\\|"))))))
  b$n_countries <- vapply(cl, length, 1L)
  b$in_nci_country <- vapply(cl, function(v) any(v %in% NCI_COUNTRIES), TRUE)
  b$endemic_nci <- vapply(cl, function(v) length(v) == 1 && v %in% NCI_COUNTRIES, TRUE)
  b$endemic_country <- ifelse(b$endemic_nci, vapply(cl, function(v) if (length(v) == 1) v else NA_character_, ""), NA_character_)
  j <- match(b$id12, xw$id12)
  b$id23 <- xw$id23[j]; b$name23 <- xw$name23[j]
  n_per <- table(xw$id23)
  b$v23_change <- ifelse(is.na(b$id23), "unlinked_to_v2.3",
                  ifelse(n_per[as.character(b$id23)] > 1, "merged_with_other_v1.2_names",
                  ifelse(b$name12 == b$name23, "same_name", "renamed")))
  b$map_area_km2 <- ra$area_km2[match(b$name12, ra$name12)]
  write.csv(b, file.path(OUT, "mammal_v12_backbone.csv"), row.names = FALSE)
  say("v1.2 species: %d | extinct flagged: %d | domestic flagged: %d", nrow(b), sum(b$extinct %in% 1), sum(b$domestic %in% 1))

  # ---- 2. LONG TABLE (v1.2 names) --------------------------------------------------
  hdr("2. Species x area table on v1.2 names")
  a <- read.csv(file.path(OUT, "overlay_checkpoint.csv"), stringsAsFactors = FALSE)
  mf <- file.path(OUT, "overlay_marine_checkpoint.csv"); has_marine <- file.exists(mf)
  if (has_marine) a <- rbind(a[, c("layer", "area_code", "name12", "overlap_km2")],
                             read.csv(mf, stringsAsFactors = FALSE)[, c("layer", "area_code", "name12", "overlap_km2")]) else {
    a <- a[, c("layer", "area_code", "name12", "overlap_km2")]; cat("NOTE: marine overlay not found - marine species are missing below.\n") }
  a <- a[!duplicated(paste(a$layer, a$area_code, a$name12)), ]
  # SLIVER RULE (20 Oct): an overlap smaller than MIN_OVERLAP_KM2 is a boundary touch, not a presence.
  # Same rule as Report 02 (KBA overlaps < 0.01 km2 excluded). Marine pairs have no area (NA) and are kept.
  # Set MIN_OVERLAP_KM2 <- 0 at the top of the script to switch the rule off.
  tiny <- !is.na(a$overlap_km2) & a$overlap_km2 < MIN_OVERLAP_KM2
  say("sliver rule: pairs with overlap < %g km2 removed: %d (by layer below)", MIN_OVERLAP_KM2, sum(tiny)); print(table(a$layer[tiny]))
  before <- unique(a$name12[a$layer == "pa"]); a <- a[!tiny, ]; after <- unique(a$name12[a$layer == "pa"])
  say("species lost from the protected-area list by the rule: %d %s", length(setdiff(before, after)),
      if (length(setdiff(before, after))) paste0("(", paste(setdiff(before, after), collapse = "; "), ")") else "")
  excl <- b$name12[b$extinct %in% 1 | b$domestic %in% 1]
  say("pairs removed because the species is extinct or domestic: %d (%s)", sum(a$name12 %in% excl),
      paste(head(unique(a$name12[a$name12 %in% excl]), 8), collapse = "; "))
  a <- a[!a$name12 %in% excl, ]
  i <- match(a$name12, b$name12)
  a$id12 <- b$id12[i]; a$sci_name <- a$name12; a$family <- b$family[i]; a$realm_class <- b$realm_class[i]
  a$range_km2 <- b$map_area_km2[i]
  a$range_fraction <- ifelse(is.na(a$overlap_km2), NA, pmin(1, a$overlap_km2 / a$range_km2))
  write.csv(a, file.path(OUT, "mammal_v12_species_area_long.csv"), row.names = FALSE)
  say("rows: %d", nrow(a))
  cat("Species per layer (distinct v1.2 species):\n")
  print(sapply(split(a$name12, a$layer), function(v) length(unique(v))))
  cat("   of which non-marine:\n")
  print(sapply(split(a$name12[a$realm_class != "marine"], a$layer[a$realm_class != "marine"]), function(v) length(unique(v))))

  # ---- 3. THE 815 ----------------------------------------------------------------------
  hdr("3. Reproducing the 815 and the 54 families")
  pa <- a[a$layer == "pa", ]; spp <- unique(pa$name12)
  say("species touching the 185 protected areas: %d", length(spp))
  print(tapply(!duplicated(pa$name12), pa$realm_class, sum))
  ca <- rd(file.path(LST, "Mammals_in_CA.csv")); old <- unique(norm(ca$sciname)); old <- old[!is.na(old) & nzchar(old)]
  say("old list: %d | in both: %d | old only: %d | new only: %d", length(old), length(intersect(old, spp)),
      length(setdiff(old, spp)), length(setdiff(spp, old)))
  if (length(setdiff(old, spp))) { cat("old only:\n"); print(setdiff(old, spp)) }
  if (length(setdiff(spp, old))) { cat("new only:\n"); print(setdiff(spp, old)) }
  fam <- b$family[match(spp, b$name12)]
  say("families among these species: %d | orders: %d", length(unique(fam)), length(unique(b$order[match(spp, b$name12)])))

  # ---- 4. ENDEMISM AND MAP/COUNTRY CHECK --------------------------------------------------
  hdr("4. Endemism (MDD v1.2 country lists) and plausibility")
  nm <- b[b$name12 %in% spp & b$realm_class != "marine", ]
  say("non-marine species in the protected areas: %d", nrow(nm))
  say("endemic to one of the 5 countries (MDD v1.2): %d   (old report: 117 on the MDD layer)", sum(nm$endemic_nci))
  print(table(nm$endemic_country, useNA = "no"))
  odd <- nm[!nm$in_nci_country, ]
  say("species in the protected areas whose MDD country list has NONE of the 5 countries: %d", nrow(odd))
  if (nrow(odd)) { o <- data.frame(name12 = odd$name12, countries = odd$countryDistribution,
                                   n_PAs = sapply(odd$name12, function(s) length(unique(pa$area_code[pa$name12 == s]))))
                   print(o, row.names = FALSE); write.csv(o, file.path(OUT, "mammal_v12_map_country_conflicts.csv"), row.names = FALSE) }

  # ---- 5. IS v1.2 CLOSER TO IUCN NAMES THAN v2.3? ----------------------------------------------
  hdr("5. Name agreement with the IUCN list (non-marine protected-area species)")
  e12 <- nm$name12 %in% iu$name
  lk  <- nm[!is.na(nm$name23), ]
  e23 <- lk$name23 %in% iu$name
  say("v1.2 names identical to an IUCN name:      %d of %d (%.1f%%)", sum(e12), nrow(nm), 100 * mean(e12))
  say("v2.3 names identical to an IUCN name:      %d of %d (%.1f%%)  [linked species only]", sum(e23), nrow(lk), 100 * mean(e23))
  both <- nm$name12 %in% lk$name12
  say("same species set, v1.2 names: %.1f%% | v2.3 names: %.1f%%",
      100 * mean(nm$name12[both] %in% iu$name), 100 * mean(lk$name23[lk$name12 %in% nm$name12] %in% iu$name))
  rec <- tryCatch(rd(file.path(LST, "mammal_taxonomy_reconciliation.csv")), error = function(e) NULL)
  man <- tryCatch(rd(file.path(LST, "mammal_manual_synonyms.csv")), error = function(e) NULL)
  known <- unique(c(if (!is.null(rec)) norm(rec$sci_name_mdd), if (!is.null(man)) norm(man$sci_name_mdd)))
  no <- nm[!e12, ]
  say("v1.2 names with no identical IUCN name: %d | of these covered by your reconciliation / manual files: %d",
      nrow(no), sum(no$name12 %in% known))
  left <- no[!no$name12 %in% known, c("name12", "family", "mdd_status")]
  say("still without any IUCN link: %d (first 40)", nrow(left)); print(head(left, 40), row.names = FALSE)
  write.csv(left, file.path(OUT, "mammal_v12_no_iucn_link_pa.csv"), row.names = FALSE)

  # ---- 6. TAXONOMY NOTE FOR THE REPORT --------------------------------------------------------------
  hdr("6. What MDD v2.3 would change for these species (for a footnote / appendix)")
  print(table(nm$v23_change))
  ch <- b[b$name12 %in% spp & b$v23_change != "same_name", c("name12", "name23", "v23_change", "family")]
  write.csv(ch[order(ch$v23_change, ch$name12), ], file.path(OUT, "mammal_v12_taxonomy_changes_in_v23.csv"), row.names = FALSE)
  say("saved %d changed names", nrow(ch))
}
sink(file.path(OUT, "mammal_v2_09_backbone_v12_log.txt"), split = TRUE)
tryCatch(main(), error = function(e) cat("\nSTOPPED:", conditionMessage(e), "\n"), finally = sink())
