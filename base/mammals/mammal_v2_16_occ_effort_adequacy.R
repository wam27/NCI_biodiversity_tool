# =============================================================================
# mammal_v2_16_occ_effort_adequacy.R     PHASE 5, step 5: EFFORT, SURVEY ADEQUACY, PRECISION / RECOVERY,
# SPECIES DOCUMENTATION.  Reads the outputs of script 15; writes NEW files only. ~2-5 minutes.
#
# 1  Pre-checks: (a) the 7 species MDD v1.2 flags extinct/domestic that had records, (b) outside-country
#    observations of species expected in NONE of the five countries (feral horses, pets, misidentifications),
#    (c) how many counted records inside the protected areas come from the "rescued observations" rule
# 2  Detection guild of each species: IUCN lookup of the old pipeline -> family rule learned from it
# 3  Effort per area (records, species, 1-km cells, datasets, years, pile-up)
# 4  Survey adequacy per area x guild (sample coverage and Chao2 richness from the iNEXT package, version 3.0.2;
#    adequate = coverage >= 0.80, >= 20 detections, >= 5 cells)
# 5  Predicted (MDD maps) vs recorded (GBIF): precision and recovery per area and per layer
# 6  One row per NCI-area species: records, areas, years, verdict (never recorded / recorded elsewhere ...)
#    and the species recorded but not predicted
# Send me  mammal_v2_16_occ_effort_adequacy_log.txt  (v2 folder).
# =============================================================================
suppressPackageStartupMessages({ library(arrow); library(data.table); library(iNEXT) })   # iNEXT: install.packages("iNEXT") once
ROOT <- "Z:/NCI_2026/Data"; LST <- file.path(ROOT, "Lists/List of Mammals"); OUT <- file.path(LST, "v2")
OUTP <- file.path(ROOT, "Occurrences/MAMMALS_GBIF/output")
ADEQ_COVERAGE <- 0.80; ADEQ_MIN_DETECT <- 20; ADEQ_MIN_CELLS <- 5
INAT_KEY <- "50c9509d-22c7-4a22-a47d-8c48425ef4a7"
THREAT <- c("CR", "EN", "VU"); SPEC <- c("PRESERVED_SPECIMEN", "MATERIAL_CITATION", "MATERIAL_SAMPLE")
LAYERS <- c("country", "pa", "programs", "potenciales", "wdpa", "kba")
rd  <- function(f) read.csv(f, check.names = FALSE, stringsAsFactors = FALSE, encoding = "UTF-8")
say <- function(...) cat(sprintf(...), "\n", sep = ""); hdr <- function(t) cat("\n=====", t, "=====\n")
yr_min <- function(y) if (all(is.na(y))) NA_integer_ else as.integer(min(y, na.rm = TRUE))
yr_max <- function(y) if (all(is.na(y))) NA_integer_ else as.integer(max(y, na.rm = TRUE))
wr <- function(d, nm) { write.csv(as.data.frame(d), file.path(OUT, nm), row.names = FALSE); say("   written: %s (%d rows)", nm, nrow(d)) }

# Sample coverage (Chao & Jost 2012; Chao et al. 2014) and Chao2 richness, both computed by the iNEXT package.
# Input = presence per 1-km cell: for each species, the number of cells where it was detected ("incidence_freq" format:
# first the number of cells T, then the cell count of every species). No hand-coded formula is used.
coverage_fn <- function(sp, cell) {
  inc <- unique(data.table(sp, cell)); Tn <- uniqueN(inc$cell); U <- nrow(inc)
  f <- inc[, .N, by = sp]$N; S <- length(f)
  if (U == 0 || Tn < 2)       # coverage is not defined with a single occupied cell
    return(list(n_species_obs = as.numeric(S), n_species_est = as.numeric(S), n_cells = as.numeric(Tn), n_detections = as.numeric(U),
                Q1 = as.numeric(sum(f == 1)), Q2 = as.numeric(sum(f == 2)), coverage = NA_real_))   # as.numeric: every group must return the SAME column types (fix 12 Nov 2026)
  x  <- list(a = c(Tn, f))
  di <- suppressWarnings(suppressMessages(iNEXT::DataInfo(x, datatype = "incidence_freq")))
  ce <- suppressWarnings(suppressMessages(iNEXT::ChaoRichness(x, datatype = "incidence_freq")))
  list(n_species_obs = as.numeric(di$S.obs[1]), n_species_est = as.numeric(round(ce$Estimator[1], 1)), n_cells = as.numeric(di$T[1]),
       n_detections = as.numeric(di$U[1]), Q1 = as.numeric(di$Q1[1]), Q2 = as.numeric(di$Q2[1]), coverage = as.numeric(round(di$SC[1], 3)))
}

main <- function() {
  hdr("0. Read")
  rec   <- as.data.table(arrow::read_parquet(file.path(OUT, "mammal_v12_occ_clean.parquet")))
  pairs <- as.data.table(arrow::read_parquet(file.path(OUT, "mammal_v12_occ_in_areas.parquet"))); pairs[, area_code := as.character(area_code)]
  b   <- as.data.table(rd(file.path(OUT, "mammal_v12_backbone.csv")))
  lk  <- as.data.table(rd(file.path(OUT, "mammal_v12_iucn_link.csv")))
  lg  <- as.data.table(rd(file.path(OUT, "mammal_v12_species_area_long.csv"))); lg[, area_code := as.character(area_code)]
  met <- as.data.table(rd(file.path(OUT, "mammal_v12_metrics_by_area.csv"))); met[, area_code := as.character(area_code)]
  fin <- as.data.table(rd(file.path(OUT, "mammal_v12_occ_name_final.csv")))
  rv  <- rd(file.path(OUT, "mammal_v12_occ_country_review.csv"))
  say("clean records %s | record-area pairs %s | areas in metrics table %d", format(nrow(rec), big.mark = ","), format(nrow(pairs), big.mark = ","), nrow(met))

  hdr("1. Pre-checks")
  ex <- b$id12[b$extinct %in% 1 | b$domestic %in% 1]
  cat("1a. Names that resolved to a species MDD v1.2 flags extinct or domestic (their records were dropped):\n")
  print(fin[id12 %in% ex, .(gbif_name, name12, records)][order(-records)], row.names = FALSE)
  cat("\nAll species flagged extinct or domestic in MDD v1.2 that are in one of the five countries (is the flag right? a living species here would be wrongly excluded from every count):\n")
  print(b[(extinct %in% 1 | domestic %in% 1) & in_nci_country %in% TRUE, .(name12, family, extinct, domestic, mdd_status, map_area_km2)], row.names = FALSE)
  cat("\n1b. Outside-country records of species expected in NONE of the five countries (NOT counted; top 30 by records):\n")
  z <- rv[(is.na(rv$expected_in) | rv$expected_in == ""), c("name12", "iso2", "records", "counted", "n_obs", "n_specimens", "decision")]
  z <- z[order(-z$records), ]; say("pairs: %d | records: %s | of which observations: %s", nrow(z), format(sum(z$records), big.mark = ","), format(sum(z$n_obs), big.mark = ","))
  print(head(z, 30), row.names = FALSE)
  pa_r <- merge(pairs[layer == "pa"], rec[, .(rid, id12, name12, countryCode, rescued, basisOfRecord)], by = "rid")
  resc <- pa_r[rescued == TRUE]
  cat("\n1c. Rescued observations (outside the expected country, counted) INSIDE the NCI protected areas:\n")
  say("records %s of %s in PAs (%.1f%%) | species %d | species whose ONLY PA evidence is rescued: %d",
      format(nrow(resc), big.mark = ","), format(nrow(pa_r), big.mark = ","), 100 * nrow(resc) / max(1, nrow(pa_r)), uniqueN(resc$id12),
      length(setdiff(unique(resc$id12), unique(pa_r[rescued == FALSE]$id12))))
  rt <- resc[, .(records = .N, areas = uniqueN(area_code)), by = .(name12, countryCode)][order(-records)]
  rt[, only_rescued := !(name12 %in% unique(pa_r[rescued == FALSE]$name12))]
  print(head(rt, 25), row.names = FALSE); wr(rt, "mammal_v12_occ_rescued_in_pa.csv")

  hdr("2. Detection guilds")
  lkp <- rd(file.path(OUTP, "detection_guild_lookup.csv")); lkp <- lkp[!is.na(lkp$guild) & nzchar(lkp$guild), ]
  sp <- unique(b[id12 %in% c(lg$id12, rec$id12), .(id12, name12, family, order, genus, realm_class)])
  l1 <- sub(";.*$", "", lk$iucn_name); sp[, iucn := l1[match(id12, lk$id12)]]
  sp[, guild := lkp$guild[match(iucn, lkp$sci_name)]]; sp[, method := ifelse(!is.na(guild), "iucn_lookup", NA_character_)]
  lkd <- as.data.table(lkp); lkd[, fam := tolower(family)]
  fm <- lkd[, .(guild_major = names(which.max(table(guild))), share = max(table(guild)) / .N, n = .N), by = fam]
  gm <- fm$guild_major[match(lkd$fam, fm$fam)]
  say("old lookup: %d species | guilds: %s", nrow(lkp), paste(names(table(lkp$guild)), table(lkp$guild), sep = " ", collapse = " | "))
  say("how well a family rule reproduces the old guild of the species in the lookup: %.1f%%", 100 * mean(lkp$guild == gm))
  cat("families where the guild is MIXED (family share of the majority guild < 0.8), top 12 by size:\n")
  print(head(fm[share < 0.8][order(-n)], 12), row.names = FALSE)
  # genus rule first (more precise in mixed families such as Didelphidae or Echimyidae): >= 2 species in the lookup and >= 80% agree
  lkd[, gen := sub(" .*$", "", sci_name)]
  gg <- lkd[, .(guild_major = names(which.max(table(guild))), share = max(table(guild)) / .N, n = .N), by = gen]
  jg <- match(sp$genus, gg$gen); okg <- is.na(sp$guild) & !is.na(jg) & gg$n[jg] >= 2 & gg$share[jg] >= 0.8
  sp[okg, `:=`(guild = gg$guild_major[jg[okg]], method = "genus_rule")]
  j <- match(tolower(sp$family), fm$fam); okf <- is.na(sp$guild) & !is.na(j) & fm$share[j] >= 0.8
  sp[okf, `:=`(guild = fm$guild_major[j[okf]], method = "family_rule")]
  # 25 Nov 2026 (Simon's review, point 12): genera split in MDD v1.2 AFTER the old IUCN lookup was made, so neither
  # the lookup nor the genus/family rules reach them. Assigned by hand from their biology:
  #   Tlacuatzin (Mexican mouse opossums; T. canescens split into 5 species in 2018): small scansorial marsupials
  #     caught in small-mammal traps, like Marmosa -> small_terrestrial
  #   Metachirus (brown four-eyed opossums; M. nudicaudatus split): terrestrial, live-trap/camera size, like Philander
  #     -> conspicuous_terrestrial
  # None of these species is recorded inside an NCI protected area, so no number of Report No. 03 changes.
  MANUAL_GUILD <- c(Tlacuatzin = "small_terrestrial", Metachirus = "conspicuous_terrestrial")
  okm <- is.na(sp$guild) & sp$genus %in% names(MANUAL_GUILD)
  sp[okm, `:=`(guild = unname(MANUAL_GUILD[genus]), method = "expert_rule")]
  say("expert rule (genera split after the lookup): %d species -> %s", sum(okm), paste(sp$name12[okm], collapse = ", "))
  sp[is.na(guild), `:=`(guild = "unassigned", method = "none")]
  cat("\nGuild assignment of the species in this analysis (", nrow(sp), "):\n"); print(table(sp$method)); print(table(sp$guild))
  wr(sp[, .(id12, name12, family, order, guild, method)], "mammal_v12_guild_assignment.csv")
  rec[, guild := sp$guild[match(id12, sp$id12)]]

  hdr("3. Effort per area")
  rp <- merge(pairs, rec[, .(rid, id12, guild, year, dataset, basisOfRecord, cx, cy)], by = "rid")
  rp[, cell := paste(cx, cy)]
  eff <- rp[, .(n_records = .N, n_species_recorded = uniqueN(id12), n_cells = uniqueN(cell), n_datasets = uniqueN(dataset),
                year_first = yr_min(year), year_last = yr_max(year),
                pct_inaturalist = round(100 * mean(dataset == INAT_KEY, na.rm = TRUE), 1),
                pct_camera_trap = round(100 * mean(basisOfRecord == "MACHINE_OBSERVATION"), 1),
                pct_specimens = round(100 * mean(basisOfRecord %in% SPEC), 1),
                max_records_in_one_cell = max(tabulate(match(cell, unique(cell))))), by = .(layer, area_code)]
  base <- met[, intersect(c("layer", "area_code", "norm_name", "pais", "area_km2"), names(met)), with = FALSE]
  eff <- merge(base, eff, by = c("layer", "area_code"), all.x = TRUE)
  for (cc in c("n_records", "n_species_recorded", "n_cells", "n_datasets")) set(eff, which(is.na(eff[[cc]])), cc, 0L)
  eff[, rec_per_100km2 := round(100 * n_records / area_km2, 2)]
  eff[, effort_class := base::cut(n_records, c(-Inf, 0, 9, 99, 999, Inf), labels = c("none", "1-9", "10-99", "100-999", "1000+"))]
  wr(eff, "mammal_v12_occ_effort_by_area.csv")
  cat("NCI protected areas by effort class (records):\n"); print(table(eff[layer == "pa", effort_class]))
  say("PAs with zero records: %d of %d | median records per PA (zeros included): %s", sum(eff[layer == "pa", n_records] == 0),
      sum(eff$layer == "pa"), median(eff[layer == "pa", n_records]))
  cat("\nPile-up: PAs with >= 500 records in ONE 1-km cell (records concentrated in a single spot):\n")
  print(eff[layer == "pa" & max_records_in_one_cell >= 500, .(area_code, norm_name, n_records, n_cells, n_species_recorded, max_records_in_one_cell)], row.names = FALSE)

  hdr("4. Survey adequacy per area x guild")
  adq <- rp[guild != "unassigned", coverage_fn(id12, cell), by = .(layer, area_code, guild)]
  adq[, completeness := round(n_species_obs / n_species_est, 3)]
  adq[, adequacy := ifelse(n_detections == 0, "no_records",
                    ifelse(!is.na(coverage) & coverage >= ADEQ_COVERAGE & n_detections >= ADEQ_MIN_DETECT & n_cells >= ADEQ_MIN_CELLS, "adequate",
                    ifelse(n_detections >= ADEQ_MIN_DETECT, "partial", "insufficient")))]
  wr(adq, "mammal_v12_occ_adequacy_area_guild.csv")
  cat("Area x guild combinations that have records, by layer and adequacy:\n"); print(dcast(adq, layer ~ adequacy, value.var = "area_code", fun.aggregate = length))
  cat("\nNCI protected areas: guild x adequacy\n"); print(dcast(adq[layer == "pa"], guild ~ adequacy, value.var = "area_code", fun.aggregate = length))
  na_ad <- adq[adequacy == "adequate", .(n_guilds_adequate = .N), by = .(layer, area_code)]
  eff <- merge(eff, na_ad, by = c("layer", "area_code"), all.x = TRUE); eff[is.na(n_guilds_adequate), n_guilds_adequate := 0L]
  say("PAs with at least one adequately surveyed guild: %d of %d", sum(eff[layer == "pa", n_guilds_adequate] > 0), sum(eff$layer == "pa"))

  hdr("5. Predicted (maps) vs recorded (GBIF)")
  pred <- unique(lg[, .(layer, area_code, id12)]); reco <- unique(rp[, .(layer, area_code, id12)])
  thr <- lk$id12[lk$iucn_category %in% THREAT & !(lk$status_basis %in% "not_linked")]
  a1 <- pred[, .(n_predicted = .N, n_threatened_predicted = sum(id12 %in% thr)), by = .(layer, area_code)]
  a2 <- reco[, .(n_recorded = .N, n_threatened_recorded = sum(id12 %in% thr)), by = .(layer, area_code)]
  a3 <- merge(pred, reco, by = c("layer", "area_code", "id12"))[, .(n_both = .N), by = .(layer, area_code)]
  pr <- Reduce(function(x, y) merge(x, y, by = c("layer", "area_code"), all = TRUE), list(a1, a2, a3)); pr[is.na(pr)] <- 0
  pr[, `:=`(precision = ifelse(n_recorded > 0, round(n_both / n_recorded, 3), NA_real_), recovery = ifelse(n_predicted > 0, round(n_both / n_predicted, 3), NA_real_))]
  pr <- merge(eff, pr, by = c("layer", "area_code"), all.x = TRUE); wr(pr, "mammal_v12_occ_pred_vs_rec_by_area.csv")
  tot <- rbindlist(lapply(LAYERS, function(L) {
    p <- pred[layer == L]; r <- reco[layer == L]; both <- merge(p, r, by = c("layer", "area_code", "id12"))
    data.table(layer = L, records = rp[layer == L, uniqueN(rid)], species_predicted = uniqueN(p$id12), species_recorded = uniqueN(r$id12),
               species_both = uniqueN(both$id12), threatened_predicted = uniqueN(p$id12[p$id12 %in% thr]),
               threatened_recorded = uniqueN(r$id12[r$id12 %in% thr]), areas = nrow(met[layer == L]), areas_with_records = uniqueN(r$area_code))
  }))
  tot[, `:=`(precision = round(species_both / species_recorded, 3), recovery = round(species_both / species_predicted, 3))]
  cat("LAYER TOTALS (distinct species = union; thresholds of the reptile benchmark: precision 0.81, recovery 0.49):\n"); print(tot)
  wr(tot, "mammal_v12_occ_layer_totals.csv")
  p <- pr[layer == "pa"]
  say("\nNCI protected areas with records (%d): median precision %.2f | median recovery %.2f | IQR recovery %.2f-%.2f",
      sum(p$n_records > 0), median(p$precision, na.rm = TRUE), median(p$recovery[p$n_records > 0], na.rm = TRUE),
      quantile(p$recovery[p$n_records > 0], .25, na.rm = TRUE), quantile(p$recovery[p$n_records > 0], .75, na.rm = TRUE))
  cat("Recovery by effort class (NCI protected areas): recovery climbs with fieldwork, precision is a property of the maps\n")
  print(p[, .(areas = .N, median_recovery = round(median(recovery, na.rm = TRUE), 3), median_precision = round(median(precision, na.rm = TRUE), 3),
              median_predicted = as.numeric(median(n_predicted))), by = effort_class][order(effort_class)])

  hdr("6. Species documentation (species predicted in the NCI protected areas)")
  pp <- merge(pred[layer == "pa"], sp[, .(id12, guild)], by = "id12")
  ad_pa <- adq[layer == "pa" & adequacy == "adequate"]
  pp[, own_ok := paste(area_code, guild) %in% paste(ad_pa$area_code, ad_pa$guild)]
  rpa <- rp[layer == "pa", .(n_records_pa = .N, n_areas_recorded = uniqueN(area_code), year_first_pa = yr_min(year), year_last_pa = yr_max(year)), by = id12]
  rall <- rec[, .(n_records_all = .N), by = id12]
  rctry <- rp[layer == "country", .(n_records_country_layer = uniqueN(rid)), by = id12]
  sd <- pp[, .(n_pa_predicted = uniqueN(area_code), n_pa_own_guild_adequate = sum(own_ok)), by = id12]
  sd <- Reduce(function(x, y) merge(x, y, by = "id12", all.x = TRUE), list(sd, rpa, rall, rctry))
  for (cc in c("n_records_pa", "n_areas_recorded", "n_records_all", "n_records_country_layer")) set(sd, which(is.na(sd[[cc]])), cc, 0L)
  sd <- merge(sd, sp[, .(id12, name12, family, genus, guild)], by = "id12")
  sd[, `:=`(category = ifelse(lk$status_basis[match(id12, lk$id12)] %in% "not_linked", "NE", lk$iucn_category[match(id12, lk$id12)]),
            range_km2 = b$map_area_km2[match(id12, b$id12)], realm = b$realm_class[match(id12, b$id12)])]
  gen_rec <- unique(b$genus[match(unique(rec$id12), b$id12)])
  sd[, congener_recorded := genus %in% gen_rec]
  sd[, verdict := ifelse(n_records_pa > 0, "recorded in NCI areas",
                  ifelse(n_records_all > 0, "recorded elsewhere, not yet in an NCI area",
                  ifelse(n_pa_own_guild_adequate > 0, "never recorded although its guild is well surveyed in one of its areas",
                  ifelse(realm == "marine", "marine (not expected in GBIF land records)", "never recorded; its guild is not well surveyed where it is predicted"))))]
  sd <- sd[order(verdict, -n_pa_predicted)]
  wr(sd, "mammal_v12_occ_species_documentation_pa.csv")
  cat("Verdicts for the species predicted in the NCI protected areas:\n"); print(table(sd$verdict))
  cat("\nBy IUCN group (NE = not linked):\n"); print(table(sd$category, sd$verdict))
  cat("\nNever recorded anywhere, threatened or restricted species (top 25 by range rarity):\n")
  nv <- sd[n_records_all == 0 & (category %in% THREAT | (!is.na(range_km2) & range_km2 <= 30000))][order(range_km2)]
  print(head(nv[, .(name12, family, category, range_km2 = round(range_km2), n_pa_predicted, congener_recorded, verdict)], 25), row.names = FALSE)

  cat("\nRecorded but NOT predicted (country layer and NCI areas; top 20 each):\n")
  for (L in c("country", "pa")) {
    d <- fsetdiff(reco[layer == L, .(id12)], pred[layer == L, .(id12)])
    d <- merge(d, sp[, .(id12, name12, family, genus, realm_class)], by = "id12")
    d[, n_records := rp[layer == L][, .N, by = id12]$N[match(id12, rp[layer == L][, .N, by = id12]$id12)]]
    d[, n_areas := reco[layer == L][, .N, by = id12]$N[match(id12, reco[layer == L][, .N, by = id12]$id12)]]
    d[, congener_predicted := genus %in% b$genus[match(unique(pred[layer == L]$id12), b$id12)]]
    say("\n-- layer %s: %d species", L, nrow(d)); print(head(d[order(-n_records), .(name12, family, n_records, n_areas, congener_predicted, realm_class)], 20), row.names = FALSE)
    wr(d[order(-n_records)], paste0("mammal_v12_occ_recorded_not_predicted_", L, ".csv"))
  }
  cat("\nNCI areas without any record: the 15 largest (candidates for survey effort):\n")
  print(head(pr[layer == "pa" & n_records == 0][order(-area_km2), .(area_code, norm_name, pais, area_km2 = round(area_km2), n_predicted, n_threatened_predicted)], 15), row.names = FALSE)
  say("\ndone")
}
LOG <- file.path(OUT, "mammal_v2_16_occ_effort_adequacy_log.txt")
sink(LOG, split = TRUE)
tryCatch(main(), error = function(e) cat("\nSTOPPED:", conditionMessage(e), "\n"), finally = sink())
