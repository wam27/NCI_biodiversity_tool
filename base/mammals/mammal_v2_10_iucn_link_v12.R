# =============================================================================
# mammal_v2_10_iucn_link_v12.R     PHASE 4a (MDD v1.2 edition) of the mammal rebuild.
# Replaces mammal_v2_06_iucn_link.R (that one was written for MDD v2.3 species).
# READ-ONLY on inputs.  Takes about 1 minute.
#
# WHAT IT DOES
#   1. Links every MDD v1.2 species found in the five countries (marine included) to its
#      IUCN assessment, to get category, trend, elevation, etc.
#      Passes, in order (the first that works wins):
#        M   your manual decisions (optional file mammal_v12_manual_iucn.csv,
#            columns: name12, name_iucn)
#        E1  v1.2 name = IUCN name
#        E2  current MDD v2.3 name = IUCN name
#        R   your old reconciliation / manual-synonym files
#   2. Gives each species ONE of three status states:
#        assessed                  one IUCN assessment for this species alone
#        assessed_broader_concept  IUCN still treats it as part of a larger species
#                                  (its category belongs to the whole group)
#        not_linked                no IUCN assessment found (NE, or a naming gap to check)
#   3. Counts the species of the 185 protected areas by category, with and without marine,
#      and compares with 76 (old report) and with the MDD status.
#   4. Checks that the two MDD map files (MDD_ALL_spatial for richness, MDD_Global for the
#      range-restricted threshold) give the same areas.
#
# Send me  mammal_v2_10_iucn_link_v12_log.txt  (v2 folder).
# =============================================================================
suppressPackageStartupMessages({ library(arrow) })
ROOT <- "Z:/NCI_2026/Data"; LST <- file.path(ROOT, "Lists/List of Mammals"); OUT <- file.path(LST, "v2")
norm <- function(x) trimws(gsub("_", " ", x))
rd   <- function(f) read.csv(f, check.names = FALSE, stringsAsFactors = FALSE, encoding = "UTF-8")
say  <- function(...) cat(sprintf(...), "\n", sep = "")
hdr  <- function(t) cat("\n=====", t, "=====\n")
THREAT <- c("CR", "EN", "VU")
THRESHOLD_KM2 <- 27299     # KBA rule on the global MDD quartile (script 03b)

main <- function() {
  bb <- rd(file.path(OUT, "mammal_v12_backbone.csv"))
  lg <- read.csv(file.path(OUT, "mammal_v12_species_area_long.csv"), stringsAsFactors = FALSE)
  iu <- as.data.frame(arrow::read_parquet(file.path(LST, "mam_spp_slim.parquet")))
  iu$name <- norm(iu$sci_name)
  if (anyDuplicated(iu$name)) stop("Duplicated names in the IUCN table.")
  cat("IUCN categories found:\n"); print(table(iu$category, useNA = "ifany"))
  if (!any(iu$category %in% THREAT)) stop("Categories are not CR/EN/VU codes - tell me what the table above shows.")

  hdr("1. Universe")
  uni <- bb[bb$id12 %in% lg$id12[lg$layer == "country"], ]
  say("species present in the 5 countries (extinct and domestic removed): %d  (marine: %d)",
      nrow(uni), sum(uni$realm_class == "marine"))

  # old reconciliation and manual files (your earlier work)
  rec <- tryCatch(rd(file.path(LST, "mammal_taxonomy_reconciliation.csv")), error = function(e) NULL)
  man <- tryCatch(rd(file.path(LST, "mammal_manual_synonyms.csv")), error = function(e) NULL)
  old <- rbind(if (!is.null(rec)) data.frame(a = norm(rec$sci_name_mdd), b = norm(rec$sci_name_iucn), stringsAsFactors = FALSE),
               if (!is.null(man)) data.frame(a = norm(man$sci_name_mdd), b = norm(man$sci_name_iucn), stringsAsFactors = FALSE))
  if (is.null(old)) old <- data.frame(a = character(0), b = character(0), stringsAsFactors = FALSE)
  old <- unique(old[!is.na(old$a) & !is.na(old$b) & nzchar(old$b) & old$b %in% iu$name, ])
  mf <- file.path(OUT, "mammal_v12_manual_iucn.csv")
  mm <- if (file.exists(mf)) rd(mf) else NULL

  hdr("2. Link to IUCN")
  res <- lapply(seq_len(nrow(uni)), function(i) {
    n12 <- uni$name12[i]; n23 <- uni$name23[i]
    if (is.na(n23) || !nzchar(n23)) n23 <- NA_character_
    keys <- unique(c(n12, if (!is.na(n23)) n23))
    if (!is.null(mm) && n12 %in% norm(mm$name12)) {
      t <- norm(mm$name_iucn[norm(mm$name12) == n12]); t <- t[t %in% iu$name]
      if (length(t)) return(list(pass = "M_manual", iucn = unique(t)))
    }
    if (n12 %in% iu$name) return(list(pass = "E1_v12_name", iucn = n12))
    if (!is.na(n23) && n23 %in% iu$name) return(list(pass = "E2_v23_name", iucn = n23))
    r <- unique(old$b[old$a %in% keys])
    if (length(r)) return(list(pass = "R_old_files", iucn = r))
    list(pass = "none", iucn = character(0))
  })
  uni$pass      <- vapply(res, `[[`, "", "pass")
  uni$iucn_name <- vapply(res, function(r) paste(r$iucn, collapse = "; "), "")
  uni$n_iucn    <- vapply(res, function(r) length(r$iucn), 1L)
  cat("link pass used:\n"); print(table(uni$pass, uni$realm_class))

  first <- vapply(res, function(r) if (length(r$iucn)) r$iucn[1] else NA_character_, "")
  shared <- table(first[!is.na(first)]); shared <- names(shared)[shared > 1]
  uni$status_basis <- ifelse(uni$pass == "none", "not_linked",
                      ifelse(first %in% shared | uni$n_iucn > 1, "assessed_broader_concept", "assessed"))
  i <- match(first, iu$name)
  uni$iucn_category <- iu$category[i]
  for (cc in intersect(c("population_trend", "year_published", "assessment_age", "is_outdated", "min_elev", "max_elev"), names(iu)))
    uni[[cc]] <- iu[[cc]][i]
  uni$disagrees_with_mdd <- !is.na(uni$iucn_category) & uni$iucn_category != uni$mdd_status & uni$mdd_status != "NE"
  cat("status states (all species of the 5 countries):\n"); print(table(uni$status_basis, uni$realm_class))
  write.csv(uni, file.path(OUT, "mammal_v12_iucn_link.csv"), row.names = FALSE)

  hdr("3. Protected-area species")
  lp <- lg[lg$layer == "pa", ]
  npa <- tapply(lp$area_code, lp$id12, function(v) length(unique(v)))
  pa <- uni[uni$id12 %in% lp$id12, ]
  pa$n_PAs <- as.integer(npa[as.character(pa$id12)])
  say("species touching the 185 PAs: %d  (non-marine %d | marine %d)", nrow(pa),
      sum(pa$realm_class != "marine"), sum(pa$realm_class == "marine"))
  cat("status states:\n"); print(table(pa$status_basis, pa$realm_class))
  cat("IUCN category by realm (NA = not linked):\n"); print(table(pa$iucn_category, pa$realm_class, useNA = "ifany"))
  thr <- pa$iucn_category %in% THREAT
  say("threatened (CR+EN+VU) by IUCN: %d in total | %d non-marine | %d marine", sum(thr),
      sum(thr & pa$realm_class != "marine"), sum(thr & pa$realm_class == "marine"))
  say("   CR %d | EN %d | VU %d", sum(pa$iucn_category %in% "CR"), sum(pa$iucn_category %in% "EN"), sum(pa$iucn_category %in% "VU"))
  say("   of the threatened: assessed alone %d | under a broader concept %d",
      sum(thr & pa$status_basis == "assessed"), sum(thr & pa$status_basis == "assessed_broader_concept"))
  say("not linked to IUCN: %d | Data Deficient: %d   (old report: 76 threatened; MDD status gave 66)",
      sum(pa$status_basis == "not_linked"), sum(pa$iucn_category %in% "DD"))

  cat("\nMDD says threatened but the IUCN link says otherwise or nothing:\n")
  x <- pa[pa$mdd_status %in% THREAT & !thr, c("name12", "mdd_status", "iucn_name", "iucn_category", "pass")]
  print(x, row.names = FALSE)
  cat("\nIUCN link says threatened but MDD does not (first 40):\n")
  x <- pa[thr & !pa$mdd_status %in% THREAT, c("name12", "mdd_status", "iucn_name", "iucn_category", "pass")]
  print(head(x, 40), row.names = FALSE)
  cat("\nPA species with NO IUCN link (first 60):\n")
  nl <- pa[pa$status_basis == "not_linked", c("name12", "family", "realm_class", "mdd_status")]
  print(head(nl, 60), row.names = FALSE)
  write.csv(nl, file.path(OUT, "mammal_v12_iucn_not_linked_pa.csv"), row.names = FALSE)

  tt <- pa[thr, c("name12", "common_name", "family", "realm_class", "iucn_category", "status_basis", "n_PAs")]
  tt <- tt[order(factor(tt$iucn_category, THREAT), -tt$n_PAs), ]
  write.csv(tt, file.path(OUT, "mammal_v12_threatened_pa_species.csv"), row.names = FALSE)
  say("\nsaved the list of %d threatened PA species (mammal_v12_threatened_pa_species.csv)", nrow(tt))

  hdr("4. Same ruler? MDD_ALL_spatial areas (richness) versus MDD_Global areas (threshold)")
  ra <- rd(file.path(OUT, "mammal_v2_range_area_v12.csv"))
  gk <- read.csv(file.path(OUT, "range_area_global_checkpoint.csv"), stringsAsFactors = FALSE)
  gk <- gk[!duplicated(gk$sciname), ]; gk$name12 <- norm(gk$sciname)
  j <- merge(data.frame(name12 = ra$name12, a_all = ra$area_km2, stringsAsFactors = FALSE),
             data.frame(name12 = gk$name12, a_glob = gk$area_km2, stringsAsFactors = FALSE), by = "name12")
  j <- j[!is.na(j$a_all) & !is.na(j$a_glob) & j$a_all > 0 & j$a_glob > 0, ]
  rr <- j$a_glob / j$a_all
  say("species with an area in both files: %d", nrow(j))
  say("ratio Global / ALL: median %.3f | within 1%%: %.1f%% | within 5%%: %.1f%%", median(rr),
      100 * mean(abs(rr - 1) <= .01), 100 * mean(abs(rr - 1) <= .05))
  if (any(abs(rr - 1) > .05)) { cat("largest differences:\n")
    d <- j[order(-abs(log(rr))), ]; d$ratio <- round(d$a_glob / d$a_all, 3); print(head(d, 10), row.names = FALSE) }
  sp <- unique(lg[lg$layer == "pa" & lg$realm_class != "marine", c("name12", "range_km2")])
  sg <- merge(sp, data.frame(name12 = gk$name12, a_glob = gk$area_km2, stringsAsFactors = FALSE), by = "name12", all.x = TRUE)
  say("PA species restricted at %s km2: by ALL-file areas %d | by Global-file areas %d | disagree: %d",
      format(THRESHOLD_KM2, big.mark = ","), sum(sg$range_km2 <= THRESHOLD_KM2, na.rm = TRUE),
      sum(sg$a_glob <= THRESHOLD_KM2, na.rm = TRUE),
      sum((sg$range_km2 <= THRESHOLD_KM2) != (sg$a_glob <= THRESHOLD_KM2), na.rm = TRUE))

  hdr("5. The one extra species (Aotus jorgehernandezi)")
  ov <- read.csv(file.path(OUT, "overlay_checkpoint.csv"), stringsAsFactors = FALSE)
  print(ov[ov$name12 == "Aotus jorgehernandezi" & ov$layer %in% c("pa", "country"), ], row.names = FALSE)
}
LOG <- file.path(OUT, "mammal_v2_10_iucn_link_v12_log.txt")
sink(LOG, split = TRUE)
tryCatch(main(), error = function(e) cat("\nSTOPPED:", conditionMessage(e), "\n"), finally = sink())
