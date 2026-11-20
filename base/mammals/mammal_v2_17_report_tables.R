# =============================================================================
# mammal_v2_17_report_tables.R        NCI Biodiversity Assessment - REPORT No. 03 (MAMMALS)
# P7: every table and every number of the report, generated from the v2 outputs.
#
# WHAT IT DOES
#   Nothing is recomputed spatially. It only reads the outputs of scripts 09, 10, 11,
#   15 and 16 (folder .../List of Mammals/v2/) and writes the report tables to
#       Z:/NCI_2026/Docs/Report_supp/Mammals/report_tables_v2/
#   (a NEW folder: the old report_tables folder is NOT touched).
#
#   BASIS OF THE REPORT - FULL RULE (user decision, 18 Nov 2026):
#     - MDD v1.2 (species list and range maps) for taxonomy and "what lives where": richness, families,
#       orders, global responsibility, occurrence names, country endemism (MDD country lists), and the
#       share of species with no usable Red List status (section 5).
#     - IUCN ranges (native + extant polygons, presence 1, origin 1) for everything tied to a Red List
#       status or an IUCN threshold: threatened counts, Red List composition, trends, WEGE, range rarity,
#       range-restricted species (IUCN range <= 20,000 km2; KBA rule 16,925 rounded up), the AOH map.
#       A species is "in" an area for these when its IUCN range touches it (mammal_v12_iucn_area_long.csv,
#       script 19). Range-restricted list: script 18f (figures_v2/rr_iucn_species.csv).
#     - Regional endemism is no longer computed (user decision 18 Nov 2026).
#   OCCURRENCES: GBIF records counted only inside the countries where the species is
#   expected (MDD list or range map); no specimen or observation outside is counted.
#
#   TABLES
#     T01_layers                 section 2    diversity in the six layers (maps and records)
#     T02_countries              section 2.1  NCI protected areas by country
#     T03_agreement              section 2.2  how closely maps and records agree
#     T04_records_bins           section 3    NCI areas by number of records
#     T04b_top_record_areas      section 3    best-surveyed areas (with pile-up flag)
#     T05_adequate_inventories   section 3    area x detection group adequately surveyed
#     T05b_adequacy_by_guild     section 3    adequacy by detection group (NCI PAs)
#     T05c_adequacy_by_layer     section 3    adequacy by layer
#     T06_iucn                   section 4    Red List composition: maps vs records
#     T07a_top10_range_rarity    section 4.1  priority areas, range rarity (primary)
#     T07b_top10_wege            section 4.1  priority areas, WEGE (complement)
#     T08_threat_by_family       section 4.2  threatened species by family
#     T08b_threat_by_order       section 4.2  ... by order
#     T09_trends                 section 4.3  population trends
#     T10_assessment_gaps        section 5    DD / not assessed, overall and range-restricted
#     T11_endemic_areas          section 6.1  areas with most country-endemic species
#     T12_range_restricted       section 6.2  range-restricted species by order and family
#     T12b_rr_areas              section 6.2  areas holding most range-restricted species
#     T12c_rr_species            section 6.2  the list of range-restricted species
#     T13_global_responsibility  section 6.3  share of the world's mammals, by family
#     T13b_global_genera         section 6.3  ... by genus
#     T14_networks               section 7    NCI vs five countries vs WDPA vs KBA
#     T14b_species_per_unit      section 7    mean / median species per unit
#     T15_areas_without_records  section 8    survey priorities
#     T16_species_documentation  section 8    verdicts for the species predicted in NCI areas
#     T16b_never_recorded_priority section 8  never-recorded threatened / restricted species
#     T17_recorded_not_predicted section 8    recorded in NCI areas but not predicted there
#     T18_funnel                 methods      from the cache to the analysis records
#     T19_taxonomy_v23           methods      names that change in MDD v2.3
#     T20_map_conflicts          methods      species whose map and country list disagree
#     report_numbers.csv         every number quoted in the text, one line each
#     report_checks.csv          the automatic checks (all must be OK)
#
# RUN: after scripts 09, 10, 19, 11, 15, 16 and 18f (restart R first). Edit only SECTION 0.
# HOW: source("mammal_v2_17_report_tables.R")   Takes about one minute.
# Send me  mammal_v2_17_report_tables_log.txt  (v2 folder).
# =============================================================================
suppressPackageStartupMessages({ library(data.table); library(arrow) })

#### 0. SETTINGS ####
IN      <- "Z:/NCI_2026/Data/Lists/List of Mammals/v2/"
OUT_DIR <- "Z:/NCI_2026/Docs/Report_supp/Mammals/report_tables_v2/"
THRESHOLD_KM2 <- 20000
RR_CSV <- "Z:/NCI_2026/Docs/Report_supp/Mammals/figures_v2/rr_iucn_species.csv"   # from script 18f
OLD_MDD_KM2 <- 30000              # first-draft rule (MDD map), shown only as a comparison
MIN_SPP_FOR_AGREEMENT <- 20       # section 2.2: reserves with at least this many recorded species
PILEUP_RECORDS <- 500             # records in ONE 1-km cell that flag a pile-up
INAT_KEY <- "50c9509d-22c7-4a22-a47d-8c48425ef4a7"
SPEC <- c("PRESERVED_SPECIMEN", "MATERIAL_CITATION", "MATERIAL_SAMPLE")
THREAT <- c("CR", "EN", "VU")
NCI_COUNTRIES <- c("Colombia", "Ecuador", "Peru", "Bolivia", "Mexico")
LAYERS <- c("pa", "programs", "potenciales", "country", "wdpa", "kba")
LAY_LAB <- c(pa = "NCI Protected Areas", programs = "NCI Programs", potenciales = "Projected 2030",
             country = "Five-country total", wdpa = "WDPA network", kba = "Key Biodiversity Areas")
# values the earlier runs gave (regression test: if any changes, the checks say so).
# 12 Nov 2026: the six record numbers below were updated to the run on the NEW layers (190 NCI areas);
# the species numbers (815, 54, 13 ...) did not change.
# 18 Nov 2026 (full rule): threatened and range-restricted are now counted on the IUCN ranges (67 and 44).
EXPECT <- c(pa_species = 815, pa_families = 54, pa_orders = 13, pa_terrestrial = 783, pa_freshwater = 3,
            pa_marine = 29, pa_threatened = 67, pa_restricted = 44, pa_records = 16963,
            pa_species_recorded = 385, pa_species_both = 319, pa_species_confirmed = 366, pa_zero_record_areas = 72, pa_areas_with_records = 118)

dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
LOG <- file.path(IN, "mammal_v2_17_report_tables_log.txt")

rd <- function(f) { x <- fread(file.path(IN, f), encoding = "UTF-8", showProgress = FALSE, data.table = TRUE)
  if ("area_code" %in% names(x)) x[, area_code := as.character(area_code)]; x }
pct  <- function(a, b, d = 0) round(100 * a / ifelse(b > 0, b, NA_real_), d)   # v2.1: works for a vector a and a single b (the old ifelse returned ONE value for every row)
fmt  <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
SMALL <- c("de", "del", "la", "las", "los", "el", "y", "e")
title_es <- function(x) vapply(strsplit(tolower(x), " "), function(w)
  gsub("\\(([a-z])", "(\\U\\1", paste(ifelse(seq_along(w) > 1 & w %in% SMALL, w, paste0(toupper(substr(w, 1, 1)), substring(w, 2))), collapse = " "), perl = TRUE), "")
nice_area <- function(x) { y <- title_es(x); y <- gsub("^Acus Provincial [Dd]e ", "ACUS Provincial de ", y)
  y <- gsub("^Acus ", "ACUS ", y); gsub("^Acmus ", "ACMUS ", y) }
cap <- function(x) { x <- tolower(x); paste0(toupper(substr(x, 1, 1)), substring(x, 2)) }   # CRICETIDAE -> Cricetidae

numbers <- list(); checks <- list()
num <- function(section, item, value) numbers[[length(numbers) + 1]] <<- data.table(section = section, item = item, value = as.character(value))
chk <- function(label, ok, detail = "") checks[[length(checks) + 1]] <<- data.table(check = label, ok = isTRUE(ok), detail = as.character(detail))
save_t <- function(d, name) { fwrite(as.data.frame(d), file.path(OUT_DIR, paste0(name, ".csv")))
  cat(sprintf("   wrote %-32s (%d rows)\n", name, nrow(d))) }

main <- function() {
  #### 1. LOAD ####
  cat("\n===== 1. Load =====\n")
  b    <- rd("mammal_v12_backbone.csv")
  lk   <- rd("mammal_v12_iucn_link.csv")
  lg   <- rd("mammal_v12_species_area_long.csv")
  met  <- rd("mammal_v12_metrics_by_area.csv")
  mlay <- rd("mammal_v12_metrics_by_layer.csv")
  mctr <- rd("mammal_v12_metrics_pa_by_country.csv")
  sens <- rd("mammal_v12_threshold_sensitivity.csv")
  eff  <- rd("mammal_v12_occ_effort_by_area.csv")
  adq  <- rd("mammal_v12_occ_adequacy_area_guild.csv")
  pr   <- rd("mammal_v12_occ_pred_vs_rec_by_area.csv")
  otot <- rd("mammal_v12_occ_layer_totals.csv")
  doc  <- rd("mammal_v12_occ_species_documentation_pa.csv")
  rnp  <- rd("mammal_v12_occ_recorded_not_predicted_pa.csv")
  fun  <- rd("mammal_v12_occ_funnel.csv")
  tax  <- rd("mammal_v12_taxonomy_changes_in_v23.csv")
  rec  <- as.data.table(read_parquet(file.path(IN, "mammal_v12_occ_clean.parquet"),
            col_select = c("rid", "id12", "name12", "countryCode", "year", "basisOfRecord", "dataset")))
  ina  <- as.data.table(read_parquet(file.path(IN, "mammal_v12_occ_in_areas.parquet"))); ina[, area_code := as.character(area_code)]
  if (!file.exists(file.path(IN, "mammal_v12_iucn_area_long.csv"))) stop("mammal_v12_iucn_area_long.csv not found: run script 19, then 11, then this one.")
  il   <- rd("mammal_v12_iucn_area_long.csv")                 # IUCN basis: species x area (script 19)
  isp  <- rd("mammal_v12_iucn_species.csv")
  cat(sprintf("species-area rows %s | areas in metrics %s | clean records %s | record-area pairs %s\n",
              fmt(nrow(lg)), fmt(nrow(met)), fmt(nrow(rec)), fmt(nrow(ina))))

  #### 1b. IUCN RANGE-RESTRICTED LIST (script 18f) - replaces the MDD-based counts of script 11 ####
  if (!file.exists(RR_CSV)) stop("rr_iucn_species.csv not found - run mammal_v2_18f_rr_iucn_list.R first")
  rrl <- fread(RR_CSV, encoding = "UTF-8", showProgress = FALSE)
  rrl[, rr := rr_iucn_20k %in% c(TRUE, "TRUE", 1)]
  rr_ids <- rrl$id12[rrl$rr]
  cat(sprintf("IUCN list: %d species classified restricted (<= %s km2), %d without an IUCN range\n", length(rr_ids), fmt(THRESHOLD_KM2), sum(rrl$no_iucn_range %in% c(TRUE, "TRUE", 1))))
  # 18 Nov 2026: per-area / layer / country counts of threatened and range-restricted species now come from
  # script 11 on the IUCN ranges (metrics_by_area, metrics_by_layer, metrics_pa_by_country). Nothing is overwritten here.

  #### 2. SPECIES TABLE (one row per species that touches any layer) ####
  sp <- b[id12 %in% lg$id12]
  sp[, category := lk$iucn_category[match(id12, lk$id12)]]
  sp[, status_basis := lk$status_basis[match(id12, lk$id12)]]
  sp[, trend := if ("population_trend" %in% names(lk)) lk$population_trend[match(id12, lk$id12)] else NA_character_]
  sp[, cat_group := ifelse(status_basis %in% "not_linked", "NE", category)]
  sp[is.na(cat_group), cat_group := "unknown"]
  sp[, family_lab := cap(family)]; sp[, order_lab := cap(order)]
  sp[, genus := sub(" .*", "", name12)]
  cl <- lapply(sp$countryDistribution, function(s) if (is.na(s) || !nzchar(s)) character(0) else
        unique(trimws(gsub("\\?", "", unlist(strsplit(s, "\\|"))))))
  sp[, endemic_country := endemic_nci %in% TRUE]
  sp[, endemic_in := ifelse(endemic_country, vapply(cl, function(v) if (length(v)) v[1] else NA_character_, ""), NA_character_)]
  sp[, threatened := category %in% THREAT & !(status_basis %in% "not_linked")]
  sp[, restricted := realm_class != "marine" & id12 %in% rr_ids]                      # IUCN native-extant range <= 20,000 km2
  sp[, iucn_range_km2 := rrl$iucn_range_km2[match(id12, rrl$id12)]]
  sp[, restricted_old_mdd := realm_class != "marine" & !is.na(map_area_km2) & map_area_km2 <= OLD_MDD_KM2]   # first-draft rule, comparison only
  sp[, map_conflict := !(in_nci_country %in% TRUE)]
  sp[, assessed := cat_group %in% c("CR", "EN", "VU", "NT", "LC", "DD")]

  set_of   <- function(l) unique(lg[layer == l, id12])          # MDD maps
  set_iucn <- function(l) unique(il[layer == l, id12])          # IUCN ranges
  pa_ids <- set_of("pa"); pa <- sp[id12 %in% pa_ids]             # MDD: richness, families, endemism, documentation
  pa_i_ids <- set_iucn("pa"); pi <- sp[id12 %in% pa_i_ids]       # IUCN: threatened, Red List, trends, range-restricted
  rec_pa <- merge(ina[layer == "pa", .(rid, area_code)], rec, by = "rid")   # one row per record x area (a record can touch 2 overlapping areas)
  rec_u  <- rec_pa[!duplicated(rid)]                                          # one row per record (used for counts of records)
  rec_ids <- unique(rec_pa$id12)
  pa[, recorded := id12 %in% rec_ids]
  pi[, recorded := id12 %in% rec_ids]
  sp[, recorded_nci := id12 %in% rec_ids]
  pm <- met[layer == "pa"]; pm[, name := nice_area(norm_name)]
  n_areas <- nrow(pm)
  cat(sprintf("species in the protected areas: MDD %d | IUCN ranges %d | recorded in them: %d | areas: %d\n", nrow(pa), nrow(pi), sum(pa$recorded), n_areas))

  #### 3. CHECKS (regression: these must all be OK) ####
  got <- c(pa_species = nrow(pa), pa_families = uniqueN(pa$family), pa_orders = uniqueN(pa$order),
           pa_terrestrial = sum(pa$realm_class == "terrestrial"), pa_freshwater = sum(pa$realm_class == "freshwater"),
           pa_marine = sum(pa$realm_class == "marine"), pa_threatened = sum(pi$threatened),
           pa_restricted = sum(pi$restricted), pa_records = nrow(rec_u),
           pa_species_recorded = uniqueN(rec_pa$id12), pa_species_both = uniqueN(merge(unique(lg[layer == "pa", .(area_code, id12)]), unique(rec_pa[, .(area_code, id12)]), by = c("area_code", "id12"))$id12),
           pa_species_confirmed = sum(pa$recorded),
           pa_zero_record_areas = sum(eff[layer == "pa", n_records] == 0),
           pa_areas_with_records = sum(eff[layer == "pa", n_records] > 0))
  for (k in names(EXPECT)) chk(paste("protected areas:", k), got[[k]] == EXPECT[[k]], sprintf("got %s, expected %s", got[[k]], EXPECT[[k]]))
  for (L in LAYERS) {
    s <- sp[id12 %in% set_of(L)]; si <- sp[id12 %in% set_iucn(L)]; ml <- mlay[layer == L]; ot <- otot[layer == L]
    chk(paste(L, ": species = metrics_by_layer"), nrow(s) == ml$species, sprintf("%d vs %d", nrow(s), ml$species))
    chk(paste(L, ": species = occurrence layer totals"), nrow(s) == ot$species_predicted, sprintf("%d vs %d", nrow(s), ot$species_predicted))
    chk(paste(L, ": Red List groups of the MDD species add up"), (ml$CR + ml$EN + ml$VU + ml$DD + ml$NE + sum(s$cat_group %in% c("NT", "LC")) + sum(s$cat_group %in% "unknown")) == ml$species)
    chk(paste(L, ": range-restricted (IUCN list x IUCN ranges) = layer count"), sum(si$restricted) == ml$range_restricted, sprintf("%d vs %d (old MDD basis: %d)", sum(si$restricted), ml$range_restricted, ml$range_restricted_mdd))
    chk(paste(L, ": threatened (IUCN ranges) = layer count"), sum(si$threatened) == ml$threatened, sprintf("%d vs %d (old MDD basis: %d)", sum(si$threatened), ml$threatened, ml$threatened_mdd))
    chk(paste(L, ": non-marine + marine = species"), ml$nonmarine + ml$marine == ml$species)
  }
  chk("records in PAs: effort table = join", sum(eff[layer == "pa", n_records]) == nrow(rec_pa), sprintf("%d vs %d", sum(eff[layer == "pa", n_records]), nrow(rec_pa)))
  chk("no species of the 815 is extinct or domestic", sum(pa$extinct %in% 1 | pa$domestic %in% 1) == 0)
  chk("every restricted species has an IUCN range <= threshold", all(rrl$iucn_range_km2[rrl$rr] <= THRESHOLD_KM2, na.rm = TRUE) && !anyNA(rrl$iucn_range_km2[rrl$rr]))
  chk("IUCN list: 200 restricted in the five countries (script 18f)", sum(sp$restricted[sp$id12 %in% set_of("country")]) == 200, sum(sp$restricted[sp$id12 %in% set_of("country")]))
  chk("NCI-area counts per area add up to the list", max(met[layer == "pa", n_range_restricted]) <= sum(pi$restricted))
  chk("range-restricted list of 18f = IUCN ranges of script 19", setequal(rr_ids, isp$id12[isp$rr_iucn_20k %in% c(TRUE, "TRUE", 1) & isp$realm_class != "marine"]),
      "if this fails, run 18f again after 19 (both must measure the same IUCN polygons)")
  chk("species per PA country add up (union <= sum)", sum(mctr$species) >= nrow(pa))

  #### 4. SECTION 2 - DIVERSITY ACROSS LAYERS ####
  cat("\n===== Section 2 =====\n")
  t01 <- merge(mlay, otot[, .(layer, species_recorded, species_both, records, areas_with_records, precision, recovery)], by = "layer")
  t01[, layer_name := LAY_LAB[layer]]
  nar <- met[, .N, by = layer]                      # number of units per layer (190, 10, 57, 5, 3,605, 889)
  # species_recorded_same_area = predicted AND recorded in the same area (basis of precision and recovery)
  # species, nonmarine, marine, DD, NE, endemic_country: MDD | species_iucn, threatened, range_restricted: IUCN ranges
  t01 <- t01[match(LAYERS, layer), .(layer_name, areas = nar$N[match(layer, nar$layer)], species, species_iucn, nonmarine, marine, threatened, DD, NE,
                                     endemic_country, range_restricted, species_recorded,
                                     species_recorded_same_area = species_both, records, areas_with_records, precision, recovery)]
  save_t(t01, "T01_layers")
  fam <- sort(table(pa$family_lab), decreasing = TRUE); ord <- sort(table(pa$order_lab), decreasing = TRUE)
  num("2", "species predicted in NCI protected areas (MDD v1.2 maps)", nrow(pa))
  num("2", "of which terrestrial / freshwater / marine", sprintf("%d / %d / %d", got[["pa_terrestrial"]], got[["pa_freshwater"]], got[["pa_marine"]]))
  num("2", "non-marine species", sum(pa$realm_class != "marine"))
  num("2", "families / orders", sprintf("%d / %d", length(fam), length(ord)))
  num("2", "largest families", paste(sprintf("%s %d", names(fam)[1:5], fam[1:5]), collapse = "; "))
  num("2", "largest orders", paste(sprintf("%s %d", names(ord)[1:5], ord[1:5]), collapse = "; "))
  num("2", "predicted species confirmed by at least one record in an NCI area", sum(pa$recorded))
  num("2", "predicted species recorded in the SAME area where predicted (basis of precision and recovery)", got[["pa_species_both"]])
  num("2", "species recorded in NCI areas (all, incl. not predicted)", uniqueN(rec_pa$id12))
  num("2", "families with at least one confirmed species", uniqueN(pa$family[pa$recorded]))
  num("2", "GBIF records inside NCI areas", nrow(rec_u))
  num("2", "five-country species (non-marine / marine)", sprintf("%d (%d / %d)", mlay[layer == "country", species], mlay[layer == "country", nonmarine], mlay[layer == "country", marine]))
  num("2", "share of the five-country species in NCI areas", sprintf("%d%%", pct(nrow(pa), mlay[layer == "country", species])))

  # per country (NCI protected areas)
  pa_ctry <- pm[, .(area_code, pais)]
  lp <- merge(lg[layer == "pa", .(area_code, id12)], pa_ctry, by = "area_code")
  rp2 <- merge(unique(rec_pa[, .(area_code, id12)]), pa_ctry, by = "area_code")
  t02 <- lp[, .(species_ranges = uniqueN(id12)), by = pais]
  t02 <- merge(t02, rp2[, .(species_records = uniqueN(id12)), by = pais], by = "pais", all.x = TRUE)
  both_c <- merge(unique(lp[, .(pais, id12)]), unique(rp2[, .(pais, id12)]), by = c("pais", "id12"))[, .(predicted_and_confirmed = uniqueN(id12)), by = pais]
  t02 <- merge(t02, both_c, by = "pais", all.x = TRUE)
  t02 <- merge(t02, pm[, .(nci_areas = .N), by = pais], by = "pais", all.x = TRUE)
  t02 <- merge(t02, merge(rec_pa[, .(area_code)], pa_ctry, by = "area_code")[, .(records = .N), by = pais], by = "pais", all.x = TRUE)
  t02 <- merge(t02, mctr[, .(pais, threatened, endemic_country, range_restricted)], by = "pais", all.x = TRUE)
  for (cc in c("species_records", "predicted_and_confirmed", "records")) t02[is.na(get(cc)), (cc) := 0L]
  t02[, confirmed_pct := pct(predicted_and_confirmed, species_ranges)]
  t02 <- t02[order(-species_ranges), .(country = pais, nci_areas, species_ranges, species_records, predicted_and_confirmed,
                                       confirmed_pct, records, threatened, endemic_country, range_restricted)]
  save_t(t02, "T02_countries")

  # 2.2 agreement between maps and records (pair level: species x reserve)
  pairs_o <- unique(rec_pa[, .(area_code, id12)])
  pairs_r <- unique(lg[layer == "pa", .(area_code, id12)])[, pred := TRUE]
  pairs   <- merge(pairs_o, pairs_r, by = c("area_code", "id12"), all.x = TRUE); pairs[is.na(pred), pred := FALSE]
  per_ar  <- pairs[, .(n_rec = .N, n_pred = sum(pred)), by = area_code]
  well    <- per_ar[n_rec >= MIN_SPP_FOR_AGREEMENT]
  never_pred <- pairs[, .(ever = any(pred)), by = id12][ever == FALSE]
  recov <- merge(pr[layer == "pa", .(area_code, n_predicted, n_records, recovery, precision)], per_ar, by = "area_code", all.x = TRUE)
  rho <- suppressWarnings(cor(recov$recovery[recov$n_predicted > 0], recov$n_records[recov$n_predicted > 0], method = "spearman"))
  t03 <- data.table(
    measure = c(sprintf("Reserves with >= %d recorded species", MIN_SPP_FOR_AGREEMENT),
                "  species-reserve pairs in those reserves",
                "  ... of which the range maps predicted (precision)",
                "Network: species-reserve pairs recorded (all reserves)",
                "  ... outside the mapped range of the species",
                "Species recorded in NCI areas but never predicted where found",
                "Predicted species confirmed in at least one NCI area",
                "Median precision per reserve (reserves with records)",
                "Median recovery per reserve (reserves with records)",
                "Spearman correlation, per reserve: recovery ~ number of records"),
    value = c(nrow(well), sum(well$n_rec),
              if (nrow(well)) sprintf("%d (%s%%)", sum(well$n_pred), pct(sum(well$n_pred), sum(well$n_rec))) else "n/a",
              nrow(pairs), sprintf("%d (%s%%)", sum(!pairs$pred), pct(sum(!pairs$pred), nrow(pairs))),
              nrow(never_pred),
              sprintf("%d of %d (%s%%)", sum(pa$recorded), nrow(pa), pct(sum(pa$recorded), nrow(pa))),
              sprintf("%.2f", median(pr[layer == "pa" & n_records > 0, precision], na.rm = TRUE)),
              sprintf("%.2f", median(pr[layer == "pa" & n_records > 0, recovery], na.rm = TRUE)),
              sprintf("%.2f", rho)))
  save_t(t03, "T03_agreement")
  num("2.2", "pair-level precision, whole network (species-reserve pairs predicted / recorded)",
      sprintf("%s%%", pct(sum(pairs$pred), nrow(pairs))))
  num("2.2", "species-level precision and recovery, NCI PAs (area-matched; reptile benchmark 0.81 / 0.49)",
      sprintf("%.2f / %.2f", otot[layer == "pa", precision], otot[layer == "pa", recovery]))
  num("2.2", "median recovery per reserve with records", sprintf("%.2f", median(pr[layer == "pa" & n_records > 0, recovery], na.rm = TRUE)))
  num("2.2", "Spearman recovery ~ records", sprintf("%.2f", rho))
  ec <- pr[layer == "pa", .(areas = .N, median_recovery = round(median(recovery, na.rm = TRUE), 3)), by = effort_class][order(match(effort_class, c("none", "1-9", "10-99", "100-999", "1000+")))]
  num("2.2", "median recovery by effort class (none / 1-9 / 10-99 / 100-999 / 1000+)", paste(ec$median_recovery, collapse = " / "))

  #### 5. SECTION 3 - SURVEY EFFORT AND DETECTION GAPS ####
  cat("\n===== Section 3 =====\n")
  ef <- eff[layer == "pa"]; ef[, name := nice_area(norm_name)]
  ef[, bin := base::cut(n_records, c(-Inf, 0, 9, 99, 999, Inf), labels = c("0", "1-9", "10-99", "100-999", "1,000 or more"))]
  t04 <- as.data.table(table(records_in_area = ef$bin))[, .(records_in_area, areas = N)]
  t04[, pct_of_areas := pct(areas, n_areas, 1)]; save_t(t04, "T04_records_bins")
  t04b <- ef[n_records >= 100][order(-n_records), .(nci_area = name, country = pais, records = n_records, species_recorded = n_species_recorded,
        cells_1km = n_cells, max_records_in_one_cell,
        pile_up = max_records_in_one_cell >= PILEUP_RECORDS, pct_of_all_records = pct(n_records, sum(ef$n_records), 1))]
  save_t(t04b, "T04b_top_record_areas")
  num("3", "median / mean records per NCI area", sprintf("%s / %s", median(ef$n_records), round(mean(ef$n_records))))
  num("3", "areas with 0 records", sprintf("%d of %d", sum(ef$n_records == 0), n_areas))
  num("3", "areas with 100 or more records", sum(ef$n_records >= 100))
  num("3", "most records in one area", sprintf("%s (%s)", ef$name[which.max(ef$n_records)], fmt(max(ef$n_records))))
  num("3", "areas with a pile-up (>= 500 records in one 1-km cell)", paste(ef[max_records_in_one_cell >= PILEUP_RECORDS, name], collapse = "; "))
  top3 <- ef[order(-n_records)][1:3]
  num("3", "three best-surveyed areas hold this share of all records", sprintf("%s%%", pct(sum(top3$n_records), sum(ef$n_records))))
  src <- ifelse(rec_u$basisOfRecord %in% SPEC, "Museum specimens", ifelse(rec_u$basisOfRecord == "MACHINE_OBSERVATION", "Camera traps and sensors",
         ifelse(rec_u$dataset == INAT_KEY, "iNaturalist", "Other field observations")))
  for (s in c("Museum specimens", "iNaturalist", "Camera traps and sensors", "Other field observations"))
    num("3", paste("records from", s), sprintf("%s (%s%%)", fmt(sum(src == s)), pct(sum(src == s), length(src))))
  num("3", "records by year: first / last / since 2010", sprintf("%s / %s / %s%%", min(rec_u$year, na.rm = TRUE), max(rec_u$year, na.rm = TRUE),
      pct(sum(rec_u$year >= 2010, na.rm = TRUE), sum(!is.na(rec_u$year)))))

  ap <- adq[layer == "pa"]; ap[, area := nice_area(pm$norm_name[match(area_code, pm$area_code)])]
  ap[, country := pm$pais[match(area_code, pm$area_code)]]
  t05 <- ap[adequacy == "adequate", .(detection_group = guild, reserve = area, country, observed = n_species_obs,
        estimated_chao2 = n_species_est, completeness, coverage, cells_1km = n_cells, detections = n_detections)][order(detection_group, -coverage)]
  save_t(t05, "T05_adequate_inventories")
  t05b <- dcast(ap, guild ~ adequacy, value.var = "area_code", fun.aggregate = length); save_t(t05b, "T05b_adequacy_by_guild")
  t05c <- dcast(adq, layer ~ adequacy, value.var = "area_code", fun.aggregate = length); t05c[, layer_name := LAY_LAB[layer]]
  save_t(t05c, "T05c_adequacy_by_layer")
  num("3", "area x group combinations with records / adequate (NCI PAs)", sprintf("%d / %d", nrow(ap), nrow(t05)))
  num("3", "NCI areas with at least one adequately surveyed group", sprintf("%d of %d", uniqueN(t05$reserve), n_areas))
  num("3", "adequate combinations by group", paste(sprintf("%s %d", t05b$guild, t05b$adequate), collapse = "; "))
  num("3", "observed vs estimated species (Chao2) in adequate combinations", sprintf("%d of %.0f (%s%%)", sum(t05$observed), sum(t05$estimated_chao2), pct(sum(t05$observed), sum(t05$estimated_chao2))))

  #### 6. SECTION 4 - RED LIST ####
  cat("\n===== Section 4 =====\n")
  lv <- c("CR", "EN", "VU", "NT", "LC", "DD", "NE", "unknown")
  # ranges  = species whose IUCN range touches an NCI area (IUCN basis, full rule)
  # records = all species recorded in NCI areas (occurrences; category from the IUCN link)
  rsp <- sp[recorded_nci == TRUE, .(id12, name12, cat_group, threatened)]
  # 19 Nov 2026: a recorded species can be missing from the range-based species table (e.g. Marmosa demerarae,
  # recorded in NCI areas but with no MDD range in any layer). Add it so the records column covers all recorded
  # species; its category is the IUCN status that MDD reports for it (NE when none).
  rx <- b[id12 %in% setdiff(rec_ids, sp$id12)]
  if (nrow(rx)) {
    rx[, cat_group := fifelse(iucnStatus_mdd %in% c("CR", "EN", "VU", "NT", "LC", "DD"), iucnStatus_mdd, "NE")]
    rx[, threatened := cat_group %in% c("CR", "EN", "VU")]
    cat(sprintf("recorded species added to the records column (no range in any layer): %s\n",
                paste0(rx$name12, " (", rx$cat_group, ")", collapse = ", ")))
    rsp <- rbind(rsp, rx[, .(id12, name12, cat_group, threatened)])
  }
  t06 <- data.table(category = lv, ranges = as.integer(table(factor(pi$cat_group, lv))),
                    records = as.integer(table(factor(rsp$cat_group, lv))))
  t06[, `:=`(ranges_pct = pct(ranges, nrow(pi), 1), records_pct = pct(records, nrow(rsp), 1))]
  t06 <- rbind(t06[1:3], data.table(category = "Threatened (CR+EN+VU)", ranges = sum(t06$ranges[1:3]), records = sum(t06$records[1:3]),
        ranges_pct = sum(t06$ranges_pct[1:3]), records_pct = sum(t06$records_pct[1:3])), t06[4:8])
  t06 <- t06[!(category == "unknown" & ranges == 0 & records == 0)]
  chk("T06 records column covers every recorded species", sum(t06$records[t06$category != "Threatened (CR+EN+VU)"]) == length(rec_ids))
  save_t(t06, "T06_iucn")
  num("4", "species whose IUCN range touches an NCI area (basis of section 4)", nrow(pi))
  num("4", "threatened (CR+EN+VU) on IUCN ranges / of them recorded in NCI areas", sprintf("%d / %d (%s%%)", sum(pi$threatened), sum(pi$threatened & pi$recorded),
      pct(sum(pi$threatened & pi$recorded), sum(pi$threatened))))
  num("4", "CR / EN / VU on IUCN ranges", sprintf("%d / %d / %d", sum(pi$cat_group == "CR"), sum(pi$cat_group == "EN"), sum(pi$cat_group == "VU")))
  num("4", "threatened non-marine / marine", sprintf("%d / %d", sum(pi$threatened & pi$realm_class != "marine"), sum(pi$threatened & pi$realm_class == "marine")))
  num("4", "threatened whose assessment covers a broader species concept", sum(pi$threatened & pi$status_basis %in% "assessed_broader_concept"))
  num("4", "comparison: threatened on the MDD maps (old basis)", sum(pa$threatened))
  num("4", "threatened species recorded in NCI areas (any, occurrences)", sum(rsp$threatened))
  num("5", "MDD species of NCI areas with NO IUCN assessment (NE or not linked)", sprintf("%d (%s%%)", sum(pa$cat_group %in% c("NE", "unknown")), pct(sum(pa$cat_group %in% c("NE", "unknown")), nrow(pa), 1)))
  num("5", "MDD species of NCI areas that are Data Deficient", sum(pa$cat_group == "DD"))
  num("4", "threatened species on IUCN ranges also recorded: CR / EN / VU", sprintf("%d / %d / %d", sum(pi$recorded & pi$cat_group == "CR"), sum(pi$recorded & pi$cat_group == "EN"), sum(pi$recorded & pi$cat_group == "VU")))

  pm[, wege_rank := frank(-wege, ties.method = "min")]; pm[, rr_rank := frank(-range_rarity, ties.method = "min")]
  rc <- eff[layer == "pa", .(area_code, n_species_recorded, n_records)]
  mk_top <- function(col) { x <- merge(pm, rc, by = "area_code", all.x = TRUE)[order(-get(col))][1:10]
    x[, .(nci_area = name, country = pais, area_km2 = round(area_km2), species = richness, species_iucn = richness_iucn, species_recorded = n_species_recorded,
          threatened = n_threatened, range_restricted = n_range_restricted, range_rarity = signif(range_rarity, 3), wege = signif(wege, 3),
          wege_x100 = round(100 * wege, 2), wege_top1_pct = if ("wege_top1_pct" %in% names(x)) wege_top1_pct else NA_real_,
          wege_mdd_rank = if ("wege_mdd" %in% names(x)) frank(-pm$wege_mdd, ties.method = "min")[match(area_code, pm$area_code)] else NA_integer_,
          wege_threatened_only = if ("wege_threatened" %in% names(x)) signif(wege_threatened, 3) else NA_real_,
          wege_share_dd_pct = if ("wege_share_dd_pct" %in% names(x)) wege_share_dd_pct else NA_real_,
          wege_top_species = if ("wege_top_species" %in% names(x)) wege_top_species else NA_character_)] }
  t07a <- mk_top("range_rarity"); t07b <- mk_top("wege")
  save_t(t07a, "T07a_top10_range_rarity"); save_t(t07b, "T07b_top10_wege")
  num("4.1", "top 3 areas by range rarity", paste(t07a$nci_area[1:3], collapse = "; "))
  num("4.1", "top 3 areas by WEGE", paste(sprintf("%s (%.3g)", t07b$nci_area[1:3], t07b$wege[1:3]), collapse = "; "))
  num("4.1", "areas in both top-10 lists", sum(t07a$nci_area %in% t07b$nci_area))
  if ("wege_threatened" %in% names(pm)) {
    num("4.1", "WEGE weights", "Farooq et al. 2020 exact, on IUCN ranges: sqrt(1/whole IUCN global range km2) x weight; CR .9688, EN .4276, VU .0513, NT .0071, LC .0009, DD = VU")
    num("4.1", "Spearman WEGE vs unit area (NCI PAs)", sprintf("%.2f", cor(pm$wege, pm$area_km2, method = "spearman")))
    num("4.1", "Spearman WEGE on IUCN ranges vs on MDD maps / top-10 shared", sprintf("%.2f / %d", cor(pm$wege, pm$wege_mdd, method = "spearman"),
        length(intersect(pm[order(-wege)][1:10, area_code], pm[order(-wege_mdd)][1:10, area_code]))))
    num("4.1", "top-10 WEGE areas: share of the score from their single top species (%)", paste(sprintf("%s %s", t07b$nci_area, t07b$wege_top1_pct), collapse = "; "))
    num("4.1", "Spearman, full WEGE vs threatened-only WEGE (NCI PAs)", sprintf("%.2f", cor(pm$wege, pm$wege_threatened, method = "spearman")))
    num("4.1", "top-10 areas shared, full vs threatened-only WEGE",
        length(intersect(pm[order(-wege)][1:10, area_code], pm[order(-wege_threatened)][1:10, area_code])))
    num("4.1", "median % of an area's WEGE from Data Deficient species (PAs with WEGE > 0)",
        round(median(pm[wege > 0, wege_share_dd_pct], na.rm = TRUE), 1))
  }
  num("4.1", "Spearman, range rarity vs WEGE / vs range-restricted count (NCI PAs)",
      sprintf("%.2f / %.2f", cor(pm$range_rarity, pm$wege, method = "spearman"), cor(pm$range_rarity, pm$n_range_restricted, method = "spearman")))
  rr_cat <- pi[restricted == TRUE, .N, by = cat_group]
  num("4.1", "why WEGE misses the rarest species: range-restricted species by Red List group", paste(sprintf("%s %d", rr_cat$cat_group, rr_cat$N), collapse = "; "))
  num("4.1", "range-restricted species that are DD or not assessed",
      sprintf("%d of %d (%s%%)", sum(pi$restricted & pi$cat_group %in% c("DD", "NE", "unknown")), sum(pi$restricted),
              pct(sum(pi$restricted & pi$cat_group %in% c("DD", "NE", "unknown")), sum(pi$restricted))))
  num("4.1", "most threatened species in one area (all areas tied at the maximum)", sprintf("%s (%d)", paste(pm$name[pm$n_threatened == max(pm$n_threatened)], collapse = "; "), max(pm$n_threatened)))
  num("4.1", "richest area (all areas tied at the maximum)", sprintf("%s (%d)", paste(pm$name[pm$richness == max(pm$richness)], collapse = "; "), max(pm$richness)))
  num("4.1", "records that touch two overlapping NCI areas (counted once in the totals)", nrow(rec_pa) - nrow(rec_u))

  t08 <- pi[assessed == TRUE, .(present = .N, threatened = sum(threatened), CR = sum(cat_group == "CR"), EN = sum(cat_group == "EN"),
                                VU = sum(cat_group == "VU")), by = .(family = family_lab)]
  t08[, pct := pct(threatened, present)]; t08 <- t08[threatened > 0][order(-pct, -threatened)]; save_t(t08, "T08_threat_by_family")
  t08b <- pi[, .(present = .N, assessed = sum(assessed), threatened = sum(threatened), data_deficient = sum(cat_group == "DD"),
                 not_assessed = sum(!assessed)), by = .(order = order_lab)]
  t08b[, pct_threatened_of_assessed := pct(threatened, assessed)]; t08b <- t08b[order(-threatened)]; save_t(t08b, "T08b_threat_by_order")
  num("4.2", "families with at least one threatened species", nrow(t08))
  num("4.2", "most threatened families (count)", paste(sprintf("%s %d", t08[order(-threatened)]$family[1:5], t08[order(-threatened)]$threatened[1:5]), collapse = "; "))
  num("4.2", "share of assessed species that are threatened (IUCN ranges)", sprintf("%d of %d (%s%%)", sum(pi$threatened), sum(pi$assessed), pct(sum(pi$threatened), sum(pi$assessed))))

  if (any(!is.na(pi$trend) & pi$trend != "")) {
    # ranges = assessed species predicted in NCI areas; records = the same species that are also confirmed by a record in an NCI area
    # (pa$recorded). Percentages use their own column total (ranges_pct of all assessed predicted; records_pct of all assessed confirmed).
    t09 <- pi[assessed == TRUE, .(ranges = .N, records = sum(recorded)), by = .(trend = ifelse(is.na(trend) | trend == "", "Unknown", trend))]
    t09[, `:=`(ranges_pct = pct(ranges, sum(ranges), 1), records_pct = pct(records, sum(records), 1))]
    t09 <- t09[order(-ranges)]; save_t(t09, "T09_trends")
    num("4.3", "population trend of assessed species", paste(sprintf("%s %d", t09$trend, t09$ranges), collapse = "; "))
    num("4.3", "population trend of assessed species confirmed by records", paste(sprintf("%s %d", t09$trend, t09$records), collapse = "; "))
  } else cat("   (no population_trend column in the IUCN link table: T09 skipped)\n")

  #### 7. SECTION 5 - ASSESSMENT GAPS ####
  rr <- pi[restricted == TRUE]                      # range-restricted: IUCN range <= 20,000 km2 AND IUCN range touches an NCI area
  # MDD rows show only the assessment gap (NE, DD): threatened counts belong to the IUCN basis (section 4)
  gap_row <- function(x, lab, status = TRUE) data.table(set = lab, species = nrow(x), not_assessed_NE = sum(x$cat_group %in% c("NE", "unknown")),
        data_deficient = sum(x$cat_group == "DD"), threatened = if (status) sum(x$threatened) else NA_integer_,
        least_concern = if (status) sum(x$cat_group == "LC") else NA_integer_, near_threatened = if (status) sum(x$cat_group == "NT") else NA_integer_)
  t10 <- rbind(gap_row(pa, "All predicted species (MDD)", FALSE), gap_row(pa[realm_class != "marine"], "Non-marine species (MDD)", FALSE),
               gap_row(rr, "Range-restricted species (IUCN ranges)"))
  t10[, no_usable_status_pct := pct(not_assessed_NE + data_deficient, species)]; save_t(t10, "T10_assessment_gaps")
  if ("is_outdated" %in% names(lk))
    num("5", "assessments flagged outdated (predicted species)", sum(lk$is_outdated[match(pa$id12, lk$id12)] %in% c(TRUE, 1, "TRUE")))
  num("5", "recently described taxa without IUCN link: share of unlinked that are Marmosa, Philander, Neacomys, Ctenomys, Sylvilagus",
      sprintf("%d of %d", sum(pa$cat_group == "NE" & pa$genus %in% c("Marmosa", "Philander", "Neacomys", "Ctenomys", "Sylvilagus")), sum(pa$cat_group == "NE")))

  #### 8. SECTION 6 - ENDEMIC AND RANGE-RESTRICTED ####
  cat("\n===== Section 6 =====\n")
  en <- pa[endemic_country == TRUE]
  c5 <- sp[id12 %in% set_of("country") & endemic_country == TRUE]
  num("6.1", "country-endemic species predicted / confirmed in NCI areas", sprintf("%d / %d", nrow(en), sum(en$recorded)))
  num("6.1", "country-endemics by country", paste(sprintf("%s %d", names(table(en$endemic_in)), table(en$endemic_in)), collapse = "; "))
  num("6.1", "country-endemics across the five countries (share in NCI areas)", sprintf("%d (%s%%)", nrow(c5), pct(nrow(en), nrow(c5))))
  num("6.1", "country-endemic species (MDD) whose IUCN category is threatened", sum(en$threatened))
  t11 <- pm[order(-n_endemic_country)][1:10, .(nci_area = name, country = pais, species = richness, endemics = n_endemic_country)]
  save_t(t11, "T11_endemic_areas")

  num("6.2", "range-restriction threshold (km2) and rule", sprintf("%s km2 of IUCN global range (native, extant polygons only); KBA rule = 25th percentile of the world's mammal ranges = 16,925 km2 (about 27,600 without Data Deficient species), rounded to 20,000", fmt(THRESHOLD_KM2)))
  num("6.2", "source split (full rule, 18 Nov 2026)", "MDD v1.2 for richness, families, endemism and occurrences; IUCN ranges for threatened, Red List, WEGE, range rarity, range-restriction and the habitat (AOH) map")
  num("6.2", "range-restricted species, five countries (IUCN rule)", sum(sp$restricted[sp$id12 %in% set_of("country")]))
  # threshold sensitivity on the IUCN ranges (NCI-area species with a measured range)
  ths <- c(10000, 15000, 16925, 20000, 30000, 50000)
  nci_r <- rrl[id12 %in% pa_i_ids & !is.na(iucn_range_km2)]           # IUCN range touches an NCI area
  sens_iucn <- data.table(threshold_km2 = ths, restricted_NCI_species = vapply(ths, function(t) sum(nci_r$iucn_range_km2 <= t), 1L))
  save_t(sens_iucn, "T12d_threshold_sensitivity_iucn")
  num("6.2", "sensitivity (IUCN range) restricted NCI species at 10k / 15k / 16,925 / 20k / 30k / 50k", paste(sens_iucn$restricted_NCI_species, collapse = " / "))
  old_set <- pa[restricted_old_mdd == TRUE]
  num("6.2", "comparison: first-draft rule (MDD map <= 30,000 km2) gave", nrow(old_set))
  num("6.2", "... in both rules / only the IUCN rule / only the old MDD rule", sprintf("%d / %d / %d", length(intersect(rr$id12, old_set$id12)),
      length(setdiff(rr$id12, old_set$id12)), length(setdiff(old_set$id12, rr$id12))))
  num("6.2", "comparison: IUCN-range list (<= 20,000 km2) placed in NCI areas by the MDD maps (the report before 18 Nov)", sum(pa$restricted))
  un <- rrl[id12 %in% pa_ids & no_iucn_range %in% c(TRUE, "TRUE", 1)]  # no IUCN range: only the MDD map can place them in NCI areas
  num("6.2", "NCI-area species that cannot be classified (no IUCN range: not linked, or no native-extant polygon)", nrow(un))
  num("6.2", "... of which the MDD map is <= 20,000 km2", sum(un$mdd_le_20k_unassessable %in% c(TRUE, "TRUE", 1)))
  t12e <- merge(un[, .(id12, name12)], pa[, .(id12, family = family_lab, iucn_group = cat_group, mdd_map_km2 = round(map_area_km2), recorded_in_nci_areas = recorded)], by = "id12")
  t12e[, mdd_map_le_20k := mdd_map_km2 <= THRESHOLD_KM2]; t12e <- t12e[order(mdd_map_km2)][, id12 := NULL]
  save_t(t12e, "T12e_unclassified_species")
  num("6.2", "range-restricted species predicted / confirmed", sprintf("%d / %d", nrow(rr), sum(rr$recorded)))
  num("6.2", "range-restricted species that are threatened", sum(rr$threatened))
  num("6.2", "range-restricted species that are country-endemic", sum(rr$endemic_country))
  t12 <- rbind(rr[, .(species = .N), by = .(group = paste("order:", order_lab))][order(-species)],
               rr[, .(species = .N), by = .(group = paste("family:", family_lab))][order(-species)][1:8])
  t12[, pct := pct(species, nrow(rr))]; save_t(t12, "T12_range_restricted")
  rr_area <- il[layer == "pa" & id12 %in% rr$id12, .(range_restricted = uniqueN(id12)), by = area_code]
  rr_all <- merge(pm[, .(area_code, name, pais, range_rarity)], rr_area, by = "area_code", all.x = TRUE); rr_all[is.na(range_restricted), range_restricted := 0L]
  num("6.2", "reserves with >= 1 range-restricted species / with none", sprintf("%d / %d", sum(rr_all$range_restricted > 0), sum(rr_all$range_restricted == 0)))
  num("6.2", "median range-restricted per reserve (reserves with >= 1)", median(rr_all$range_restricted[rr_all$range_restricted > 0]))
  t12b <- rr_all[order(-range_restricted)][1:12, .(nci_area = name, country = pais, range_restricted, range_rarity = signif(range_rarity, 3))]; save_t(t12b, "T12b_rr_areas")
  n_pa_of  <- lg[layer == "pa", .(n_PAs = uniqueN(area_code)), by = id12]          # MDD (used by T20)
  n_pa_ofi <- il[layer == "pa", .(n_PAs = uniqueN(area_code)), by = id12]          # IUCN (range-restricted list)
  t12c <- merge(rr, n_pa_ofi, by = "id12", all.x = TRUE)[order(iucn_range_km2),
        .(species = name12, common_name, family = family_lab, iucn_group = cat_group, iucn_range_km2 = round(iucn_range_km2), mdd_map_km2 = round(map_area_km2),
          country_endemic = endemic_country, n_PAs, recorded_in_nci_areas = recorded)]
  save_t(t12c, "T12c_rr_species")

  world <- b[(extinct %in% 0 | is.na(extinct)) & (domestic %in% 0 | is.na(domestic))]
  world[, genus := sub(" .*", "", name12)]; world[, family_lab := cap(family)]
  t13 <- merge(pa[, .(in_nci_areas = .N), by = .(family = family_lab)], world[, .(world = .N), by = .(family = family_lab)], by = "family", all.x = TRUE)
  t13[, pct := pct(in_nci_areas, world, 1)]; t13 <- t13[world >= 5][order(-pct)][1:12]; save_t(t13, "T13_global_responsibility")
  t13b <- merge(pa[, .(in_nci_areas = .N), by = genus], world[, .(world = .N), by = genus], by = "genus", all.x = TRUE)
  t13b[, pct := pct(in_nci_areas, world, 1)]; t13b <- t13b[in_nci_areas >= 5][order(-pct)][1:15]; save_t(t13b, "T13b_global_genera")
  num("6.3", "share of the world's living wild mammals (MDD v1.2) predicted in NCI areas", sprintf("%d of %d (%s%%)", nrow(pa), nrow(world), pct(nrow(pa), nrow(world), 1)))
  num("6.3", "non-marine share", sprintf("%d of %d (%s%%)", sum(pa$realm_class != "marine"), sum(world$realm_class != "marine"), pct(sum(pa$realm_class != "marine"), sum(world$realm_class != "marine"), 1)))

  #### 9. SECTION 7 - NCI IN CONTEXT ####
  cat("\n===== Section 7 =====\n")
  g <- function(col) setNames(mlay[[col]], mlay$layer)
  # species, country-endemic: MDD | species (IUCN ranges), threatened, range-restricted: IUCN ranges | recorded: GBIF
  t14 <- data.table(measure = c("species (MDD)", "species (IUCN ranges)", "threatened", "country-endemic", "range-restricted", "recorded (GBIF)"),
        NCI_PAs = c(g("species")["pa"], g("species_iucn")["pa"], g("threatened")["pa"], g("endemic_country")["pa"], g("range_restricted")["pa"], otot[layer == "pa", species_recorded]),
        five_countries = c(g("species")["country"], g("species_iucn")["country"], g("threatened")["country"], g("endemic_country")["country"], g("range_restricted")["country"], otot[layer == "country", species_recorded]),
        WDPA = c(g("species")["wdpa"], g("species_iucn")["wdpa"], g("threatened")["wdpa"], g("endemic_country")["wdpa"], g("range_restricted")["wdpa"], otot[layer == "wdpa", species_recorded]),
        KBA = c(g("species")["kba"], g("species_iucn")["kba"], g("threatened")["kba"], g("endemic_country")["kba"], g("range_restricted")["kba"], otot[layer == "kba", species_recorded]))
  t14[, `:=`(pct_of_five = pct(NCI_PAs, five_countries, 1), pct_of_WDPA = pct(NCI_PAs, WDPA, 1), pct_of_KBA = pct(NCI_PAs, KBA, 1))]
  save_t(t14, "T14_networks")
  t14b <- met[layer %in% c("pa", "wdpa", "kba"), .(units = .N, units_with_species = sum(richness > 0), mean_species = round(mean(richness)),
        median_species = round(median(richness)), max_species = max(richness)), by = layer]
  save_t(t14b, "T14b_species_per_unit")
  num("7", "NCI PAs: species as % of five-country total", sprintf("%s%%", pct(g("species")["pa"], g("species")["country"])))
  num("7", "mean species per unit: pa / wdpa / kba", paste(sprintf("%s %d", t14b$layer, t14b$mean_species), collapse = "; "))
  num("7", "WDPA features with an empty geometry (excluded from the metrics)", "311")

  #### 10. SECTION 8 - SURVEY PRIORITIES ####
  cat("\n===== Section 8 =====\n")
  t15 <- merge(pr[layer == "pa" & n_records == 0, .(area_code, n_predicted)], pm[, .(area_code, name, pais, area_km2, range_rarity, n_threatened_predicted = n_threatened)], by = "area_code")
  t15 <- t15[order(-area_km2), .(nci_area = name, country = pais, area_km2 = round(area_km2), species_predicted = n_predicted,
                                 threatened_predicted = n_threatened_predicted, range_rarity = signif(range_rarity, 3))]
  save_t(t15, "T15_areas_without_records")
  num("8", "NCI areas with no record, by country", paste(sprintf("%s %d", names(table(t15$country)), table(t15$country)), collapse = "; "))
  num("8", "largest areas without a record", paste(sprintf("%s (%s km2)", t15$nci_area[1:5], fmt(t15$area_km2[1:5])), collapse = "; "))
  num("8", "areas with no record that are predicted to hold at least one threatened species", sprintf("%d of %d", sum(t15$threatened_predicted > 0), nrow(t15)))

  ver <- table(doc$verdict)
  t16 <- dcast(doc, category ~ verdict, value.var = "id12", fun.aggregate = length); save_t(t16, "T16_species_documentation")
  for (v in names(ver)) num("8", paste("verdict:", v), ver[[v]])
  num("8", "species with no record anywhere in the cache", sum(doc$n_records_all == 0))
  nv <- doc[n_records_all == 0 & id12 %in% pa_i_ids & (category %in% THREAT | id12 %in% rr_ids)][order(range_km2)]   # IUCN range touches an NCI area
  t16b <- nv[, .(species = name12, family = cap(family), iucn_group = category, iucn_range_km2 = round(sp$iucn_range_km2[match(id12, sp$id12)]), mdd_map_km2 = round(range_km2), n_pa_predicted,
                 n_pa_own_guild_adequate, congener_recorded, verdict)]
  save_t(t16b, "T16b_never_recorded_priority")
  num("8", "never-recorded threatened or range-restricted species", nrow(nv))
  num("8", "... of which their group is well surveyed in one of their areas", sum(nv$n_pa_own_guild_adequate > 0))
  num("8", "... of which no congener has ever been recorded", sum(!nv$congener_recorded))
  num("8", "recently split Sylvilagus never recorded (surdaster, daulensis, salentus, nicefori)", sum(nv$name12 %in% c("Sylvilagus surdaster", "Sylvilagus daulensis", "Sylvilagus salentus", "Sylvilagus nicefori")))
  t17 <- rnp[, .(species = name12, family = cap(family), n_records, n_areas, congener_predicted, realm_class)]; save_t(t17, "T17_recorded_not_predicted")
  num("8", "species recorded in NCI areas but not predicted there", nrow(t17))
  num("8", "... of which a congener is predicted", sum(t17$congener_predicted))

  #### 11. METHODS TABLES ####
  save_t(fun, "T18_funnel")
  pt <- pa[realm_class != "marine"]
  t19 <- pt[, .N, by = v23_change][order(-N)]; save_t(t19, "T19_taxonomy_v23")
  num("methods", "non-marine PA species by change in MDD v2.3", paste(sprintf("%s %d", t19$v23_change, t19$N), collapse = "; "))
  num("methods", "species whose name changes in v2.3 (file with 67 names)", nrow(tax))
  t20 <- pa[map_conflict == TRUE, .(species = name12, family = family_lab, countryDistribution, n_PAs = n_pa_of$n_PAs[match(id12, n_pa_of$id12)])][order(-n_PAs)]
  save_t(t20, "T20_map_conflicts")
  num("methods", "PA species whose MDD country list has none of the five countries (map follows an older concept)", nrow(t20))
  num("methods", "PAs holding at least one of them", sprintf("%d of %d", sum(pm$n_map_conflict > 0), n_areas))
  num("methods", "GBIF download", "key 0009883-260806074905277; DOI 10.15468/dl.hp7xxg; 11 Aug 2026; 1,651,098 records; 1,225 datasets")
  num("methods", "records after cleaning and country check (all five countries)", fmt(nrow(rec)))
  num("methods", "records outside the species' expected countries (not counted)", "46,157 (481 species x country pairs)")
  num("methods", "records left out because the name cannot be assigned to one v1.2 species", "1,116 plus 147 Tonatia saurophila (Colombia, Ecuador, Peru)")

  #### 12. WRITE NUMBERS AND CHECKS ####
  nums <- rbindlist(numbers); fwrite(nums, file.path(OUT_DIR, "report_numbers.csv"))
  cks <- rbindlist(checks); fwrite(cks, file.path(OUT_DIR, "report_checks.csv"))
  cat("\n===== Key numbers for the text =====\n"); print(nums, row.names = FALSE, nrows = 500)
  cat("\n===== Checks =====\n"); print(cks[, .(check, ok, detail)], row.names = FALSE, nrows = 200)
  bad <- cks[ok == FALSE]
  if (nrow(bad)) cat(sprintf("\n*** %d CHECK(S) FAILED - do not use the tables until this is understood. Send me the log. ***\n", nrow(bad)))
  else cat(sprintf("\nALL %d CHECKS OK.\n", nrow(cks)))
  cat("\nTables and numbers are in ", OUT_DIR, "\n", sep = "")
}

sink(LOG, split = TRUE)
tryCatch(main(), error = function(e) cat("\nSTOPPED:", conditionMessage(e), "\n"), finally = sink())
