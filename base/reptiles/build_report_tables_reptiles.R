#..............................................................................
#         NCI BIODIVERSITY ASSESSMENT — REPORT No. 04 (REPTILES): TABLES
#                  build_report_tables_reptiles.R   (v1.2)
#..............................................................................
#
# WHAT THIS DOES
#   Produces every table and every number the reptile report needs that the
#   infographic pages do not already give, following the structure of
#   Report No. 03 (mammals). Nothing is recomputed spatially: it only reads
#   the outputs of
#     build_master_data_reptiles_v3.R      (ranges, IUCN, WEGE)
#     build_master_data_reptiles_occ_v1.R  (GBIF records, survey adequacy)
#   so it runs in about a minute.
#
#   Output folder: Docs/Report_supp/Reptiles/report_tables/
#     T01_layers.csv               §2   diversity across NCI layers
#     T02_countries.csv            §2.1 predicted vs confirmed per country
#     T03_agreement.csv            §2.2 how closely maps and records agree
#     T04_records_bins.csv         §3   NCI areas by number of records
#     T04b_top_record_areas.csv    §3   best-surveyed areas
#     T05_adequate_inventories.csv §3   area x detection group adequate, with
#                                       Chao2 estimated richness
#     T06_iucn.csv                 §4   Red List composition, ranges & records
#     T07_wege_top10.csv           §4.1 conservation priority (WEGE)
#     T08_threat_by_family.csv     §4.2 threatened species by family
#     T08b_threat_by_group.csv     §4.2 ... by group (lizards, snakes ...)
#     T09_trends.csv               §4.3 population trends
#     T10_assessment_gaps.csv      §5   DD / not assessed, overall & range-restr.
#     T11_endemic_areas.csv        §6.1 most endemic-rich areas
#     T12_range_restricted.csv     §6.2 range-restricted composition
#     T12b_rr_areas.csv            §6.2 areas holding most range-restricted spp.
#     T13_global_responsibility.csv §6.3 share of the world's species (families)
#     T13b_global_genera.csv       §6.3 same, genera
#     T14_networks.csv             §7   NCI vs five countries vs WDPA vs KBA
#     T15_threats_by_area.csv      §8   predominant IUCN threat per area
#     T15b_threats_overall.csv     §8   species per threat type
#     T16_new_species.csv          NEW  species described since 2000
#     T17_confirmed_not_mapped.csv NEW  confirmed species absent from range maps
#     T05c_adequacy_sensitivity.csv §3  (v1.2) adequacy under two stricter rules
#
# v1.2 (27 Oct 2026), with build_master_data_reptiles_occ_v1.R v1.6 (iNEXT):
#   * Chao2 in T05 is read from the occurrence output (iNEXT), not recomputed;
#   * new numbers for the text: unique records vs record-area pairs, records
#     in 2+ overlapping units, combinations of reserve x group that hold any
#     record, distinct reserves with an adequate inventory, record ages,
#     the two sensitivity tests, and the definitions behind "confirmed";
#   * T06: the Threatened row percentage is now computed from the sum of the
#     counts (it was the sum of three rounded percentages: 8.3 instead of 8.4).
#     report_numbers.csv           every number quoted in the text, one line each
#
# RUN: after the two master scripts. Edit only SECTION 0.
# PACKAGES: dplyr, data.table (arrow optional, faster)
#..............................................................................

library(dplyr)
library(data.table)

#### 0. SETTINGS ####
# use Z:/NCI_2026 unless PROJECT_DIR already points to a project folder (only my test copies do that);
# a PROJECT_DIR left over from another script can no longer send the run to the wrong folder
if (!exists("PROJECT_DIR") || !file.exists(file.path(PROJECT_DIR, "Data/RDS/pa_sf.rds"))) PROJECT_DIR <- "Z:/NCI_2026/"
setwd(PROJECT_DIR)

IN_DIR  <- "Data/Lists/List of Reptiles/output_v3/"
OCC_DIR <- "Data/Occurrences/REPTILES_GBIF/output/"
OUT_DIR <- "Docs/Report_supp/Reptiles/report_tables/"
BASIS   <- "gard"           # range basis for richness, families, endemism, global responsibility (as the infographic)
IBASIS  <- "iucn"           # 18 Nov 2026 FULL RULE: IUCN ranges for threatened, Red List, trends, threats, WEGE,
                            # range rarity and range-restricted species (same rule as the mammal report)
LAYER   <- "pa"             # NCI protected areas
MIN_SPP_FOR_AGREEMENT <- 20 # §2.2: reserves with at least this many recorded species
NEW_SPECIES_SINCE     <- 2000
INAT_KEY <- "50c9509d-22c7-4a22-a47d-8c48425ef4a7"
ISO_NAME <- c(EC = "Ecuador", PE = "Peru", CO = "Colombia", BO = "Bolivia", MX = "Mexico")
THREATENED <- c("CR", "EN", "VU")

# IUCN threat classification, level 1 (threat_codes look like "2_1_3")
THREAT_L1 <- c("1" = "Residential & commercial development", "2" = "Agriculture & aquaculture",
               "3" = "Energy production & mining", "4" = "Transportation & service corridors",
               "5" = "Biological resource use", "6" = "Human intrusions & disturbance",
               "7" = "Natural system modifications", "8" = "Invasive species & diseases",
               "9" = "Pollution", "10" = "Geological events", "11" = "Climate change & severe weather",
               "12" = "Other")
# reptile-specific threats worth naming in the text
THREAT_SPECIAL <- c("5_1_1" = "Hunting & collecting (species targeted: pets, meat, skins, eggs)",
                    "5_1_3" = "Persecution / control (e.g. snakes killed on sight)",
                    "4_1"   = "Roads & railroads",
                    "2_1"   = "Annual & perennial non-timber crops",
                    "2_3"   = "Livestock farming & ranching",
                    "5_3"   = "Logging & wood harvesting",
                    "3_2"   = "Mining & quarrying")

AMPHISBAENIA <- c("Amphisbaenidae", "Bipedidae", "Blanidae", "Cadeidae", "Rhineuridae", "Trogonophidae")

dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

#### 1. LOAD ####
read_tab <- function(dir, name, cols = NULL) {
  pq <- file.path(dir, paste0(name, ".parquet"))
  if (requireNamespace("arrow", quietly = TRUE) && file.exists(pq)) {
    x <- if (is.null(cols)) arrow::read_parquet(pq) else arrow::read_parquet(pq, col_select = dplyr::all_of(cols))
    return(as.data.frame(x))
  }
  as.data.frame(data.table::fread(file.path(dir, paste0(name, ".csv")), encoding = "UTF-8",
                                  select = cols, showProgress = FALSE))
}
spp   <- read_tab(IN_DIR, "rept_spp_master")
pres  <- read_tab(IN_DIR, "reptile_species_by_area_long")
mets  <- read_tab(IN_DIR, "rept_metrics_combined")
tab01 <- read_tab(IN_DIR, "table01_reptiles_both_bases")
thr   <- read_tab(IN_DIR, "range_threshold_reptiles")
rdb   <- readRDS(file.path(IN_DIR, "taxonomy_backbone.rds"))$rdb      # RDB 2026 world checklist
gap   <- read_tab(IN_DIR, "rdb_species_without_range_map")
omet  <- read_tab(OCC_DIR, "occ_metrics_by_area")
otot  <- read_tab(OCC_DIR, "occ_table_layer_totals")
adeq  <- read_tab(OCC_DIR, "occ_adequacy_area_by_group")
rec   <- read_tab(OCC_DIR, "occ_records_in_areas",
                  c("layer", "area_code", "gbifID", "sci_name", "family", "year", "basisOfRecord", "datasetKey"))   # v1.2: + gbifID
rec   <- rec[rec$layer == LAYER, ]

save_t <- function(df, name) { data.table::fwrite(as.data.frame(df), file.path(OUT_DIR, paste0(name, ".csv")))
  message(sprintf("  wrote %-30s (%d rows)", name, nrow(df))) }
numbers <- list()
num <- function(section, item, value) {
  numbers[[length(numbers) + 1]] <<- data.frame(section = section, item = item, value = as.character(value))
}
pct <- function(a, b, d = 0) round(100 * a / b, d)

# names as on the infographic pages
SMALL <- c("de", "del", "la", "las", "los", "el", "y", "e")
title_es <- function(x) vapply(strsplit(tolower(x), " "), function(w)
  paste(ifelse(seq_along(w) > 1 & w %in% SMALL, w, paste0(toupper(substr(w, 1, 1)), substring(w, 2))),
        collapse = " "), "")
nm_tab <- mets |> filter(layer == LAYER) |> distinct(area_code, norm_name) |>
  mutate(name = title_es(norm_name),
         name = gsub("^Acus Provincial [Dd]e ", "ACUS Provincial de ", name),
         name = gsub("^Acus ", "ACUS ", name), name = gsub("^Acmus ", "ACMUS ", name))
area_info <- pres |> filter(layer == LAYER) |> distinct(area_code, area_country) |>
  left_join(nm_tab, by = "area_code") |>
  left_join(mets |> filter(layer == LAYER) |> select(area_code, area_sqkm, wege,
                                                     any_of(c("wege_threatened", "wege_share_dd_pct", "wege_top_species", "wege_top1_pct"))), by = "area_code") |>
  mutate(country = ISO_NAME[area_country])
n_areas <- n_distinct(area_info$area_code)

grp_of  <- function(order, family) case_when(order == "Testudines" ~ "Turtles",
                                             order == "Crocodylia" ~ "Crocodilians",
                                             order == "Serpentes"  ~ "Snakes",
                                             family %in% AMPHISBAENIA ~ "Amphisbaenians (worm lizards)",
                                             TRUE ~ "Lizards")
# group: GARD's own group label first (lizard/snake/...), else from RDB order & family
GROUP_LAB <- c(lizard = "Lizards", snake = "Snakes", turtle = "Turtles", croc = "Crocodilians",
               amphisbaenian = "Amphisbaenians (worm lizards)")
spp$group <- ifelse(!is.na(spp$group) & spp$group %in% names(GROUP_LAB), GROUP_LAB[spp$group],
                    grp_of(spp$order, spp$family))
# species sets
pres_r  <- pres |> filter(layer == LAYER, basis == BASIS)
pa_r    <- spp |> filter(sci_name %in% pres_r$sci_name)          # GARD: richness, families, endemism
pres_i  <- pres |> filter(layer == LAYER, basis == IBASIS)
pa_i    <- spp |> filter(sci_name %in% pres_i$sci_name)          # IUCN: Red List metrics
pa_o    <- unique(rec$sci_name)
is_assessed <- function(cat) !is.na(cat) & cat != "NE"

#### 2. §2 — DIVERSITY ACROSS LAYERS ####
lay_lab <- c(pa = "NCI Protected Areas", programs = "NCI Programs", potenciales = "Projected 2030",
             country = "Five-country total", wdpa = "WDPA network", kba = "Key Biodiversity Areas")
units <- mets |> count(layer, name = "units")
t01 <- tab01 |> filter(basis == BASIS) |>
  select(layer, species_ranges = species, endemic, data_deficient, not_assessed) |>
  left_join(tab01 |> filter(basis == IBASIS) |> select(layer, species_iucn_ranges = species, threatened, range_restricted), by = "layer") |>
  left_join(as.data.frame(otot) |> select(layer, species_records = recorded, records,
                                          predicted_and_recorded), by = "layer") |>
  left_join(units, by = "layer") |>
  mutate(layer_name = lay_lab[layer], confirmed_pct = pct(predicted_and_recorded, species_ranges)) |>
  arrange(match(layer, names(lay_lab))) |>
  select(layer_name, units, species_ranges, species_iucn_ranges, threatened, endemic, range_restricted,
         species_records, confirmed_pct, records)
save_t(t01, "T01_layers")

fam_r <- sort(table(pa_r$family_report), decreasing = TRUE)
num("2", "species predicted (GARD) in NCI areas", nrow(pa_r))
num("2", "species confirmed by records in NCI areas", length(pa_o))
num("2", "families predicted (report names)", length(fam_r))
# confirmed species without a range map are not in the master table: their
# family is the one GBIF gives (same rule as the infographic page)
fam_o <- coalesce(spp$family_report[match(pa_o, spp$sci_name)], rec$family[match(pa_o, rec$sci_name)])
num("2", "families confirmed", n_distinct(fam_o, na.rm = TRUE))
num("2", "top family predicted", sprintf("%s %d; %s %d", names(fam_r)[1], fam_r[1], names(fam_r)[2], fam_r[2]))
num("2", "records inside NCI areas", nrow(rec))
for (g in sort(unique(pa_r$group)))
  num("2", paste("predicted species:", g), sum(pa_r$group == g))
mar <- spp |> filter(sci_name %in% pres$sci_name[pres$layer == LAYER & pres$basis == "combined"],
                     is_marine_only %in% TRUE)
num("2", "marine-only species (combined basis, not in GARD count)", paste(mar$sci_name, collapse = "; "))

# Table 1 shows richness from BOTH range sources (as the mammal report).
# How far do GARD and IUCN agree on which species reach NCI areas?
g_set <- unique(pres_r$sci_name)
i_set <- unique(pres$sci_name[pres$layer == LAYER & pres$basis == "iucn"])
g_only <- spp |> filter(sci_name %in% setdiff(g_set, i_set))
i_only <- spp |> filter(sci_name %in% setdiff(i_set, g_set))
num("2", "species in NCI areas: GARD / IUCN / both", sprintf("%d / %d / %d", length(g_set), length(i_set),
                                                             length(intersect(g_set, i_set))))
num("2", "GARD only: no IUCN map / IUCN map misses NCI areas / of which not assessed (NE)",
    sprintf("%d / %d / %d", sum(!g_only$in_iucn_map %in% TRUE), sum(g_only$in_iucn_map %in% TRUE),
            sum(g_only$category %in% "NE")))
num("2", "IUCN only: no GARD map / GARD map misses NCI areas",
    sprintf("%d / %d", sum(!i_only$in_gard %in% TRUE), sum(i_only$in_gard %in% TRUE)))

#### 3. §2.1 — PER COUNTRY ####
r_ctry <- pres_r |> distinct(area_country, sci_name)
o_ctry <- rec |> left_join(area_info |> select(area_code, area_country), by = "area_code") |>
  distinct(area_country, sci_name)
t02 <- r_ctry |> count(area_country, name = "species_ranges") |>
  full_join(o_ctry |> count(area_country, name = "species_records"), by = "area_country") |>
  left_join(inner_join(r_ctry, o_ctry, by = c("area_country", "sci_name")) |>
              count(area_country, name = "predicted_and_confirmed"), by = "area_country") |>
  left_join(area_info |> count(area_country, name = "nci_areas"), by = "area_country") |>
  left_join(rec |> left_join(area_info |> select(area_code, area_country), by = "area_code") |>
              count(area_country, name = "records"), by = "area_country") |>
  mutate(across(c(species_records, predicted_and_confirmed, records), ~ coalesce(.x, 0L)),
         confirmed_pct = pct(predicted_and_confirmed, species_ranges),
         country = ISO_NAME[area_country]) |>
  arrange(desc(species_ranges)) |>
  select(country, nci_areas, species_ranges, species_records, predicted_and_confirmed, confirmed_pct, records)
save_t(t02, "T02_countries")

#### 4. §2.2 — HOW CLOSELY MAPS AND RECORDS AGREE ####
pairs_o <- rec |> distinct(area_code, sci_name)
pairs_r <- pres_r |> distinct(area_code, sci_name) |> mutate(pred = TRUE)
pairs   <- pairs_o |> left_join(pairs_r, by = c("area_code", "sci_name")) |> mutate(pred = coalesce(pred, FALSE))
per_ar  <- pairs |> group_by(area_code) |> summarise(n_rec = n(), n_pred = sum(pred), .groups = "drop")
well    <- per_ar |> filter(n_rec >= MIN_SPP_FOR_AGREEMENT)
recov   <- pairs_r |> group_by(area_code) |> summarise(n_predicted = n(), .groups = "drop") |>
  left_join(per_ar, by = "area_code") |> mutate(n_pred = coalesce(n_pred, 0L), recovery = n_pred / n_predicted) |>
  left_join(rec |> count(area_code, name = "records"), by = "area_code") |> mutate(records = coalesce(records, 0L))
never_pred <- pairs |> group_by(sci_name) |> summarise(ever = any(pred), .groups = "drop") |> filter(!ever)
t03 <- data.frame(
  measure = c(sprintf("Reserves with >= %d recorded species", MIN_SPP_FOR_AGREEMENT),
              "  species-reserve records in those reserves",
              "  ... of which the range maps predicted (precision)",
              "Network: species-reserve records (all reserves)",
              "  ... outside the mapped range of the species",
              "Species recorded somewhere but never predicted where found",
              "Network: predicted species confirmed anywhere in NCI areas (recovery)",
              "Spearman correlation, per reserve: recovery ~ number of records"),
  value = c(nrow(well), sum(well$n_rec), sprintf("%d (%s%%)", sum(well$n_pred), pct(sum(well$n_pred), sum(well$n_rec))),
            nrow(pairs), sprintf("%d (%s%%)", sum(!pairs$pred), pct(sum(!pairs$pred), nrow(pairs))),
            nrow(never_pred),
            sprintf("%d of %d (%s%%)", sum(pa_r$sci_name %in% pa_o), nrow(pa_r), pct(sum(pa_r$sci_name %in% pa_o), nrow(pa_r))),
            sprintf("%.2f", suppressWarnings(cor(recov$recovery, recov$records, method = "spearman")))))
save_t(t03, "T03_agreement")

#### 5. §3 — SURVEY EFFORT AND DETECTION GAPS ####
rpa <- area_info |> select(area_code, name, country) |>
  left_join(rec |> count(area_code, name = "records"), by = "area_code") |>
  mutate(records = coalesce(records, 0L))
bins <- cut(rpa$records, c(-Inf, 0, 9, 99, 999, Inf), labels = c("0", "1-9", "10-99", "100-999", "1,000 or more"))
t04 <- as.data.frame(table(records_in_area = bins)) |> rename(areas = Freq) |>
  mutate(pct_of_areas = pct(areas, n_areas, 1))
save_t(t04, "T04_records_bins")
t04b <- rpa |> arrange(desc(records)) |> filter(records >= 100) |>
  mutate(pct_of_all_records = pct(records, sum(rpa$records), 1))
save_t(t04b, "T04b_top_record_areas")
num("3", "median records per NCI area", median(rpa$records))
num("3", "mean records per NCI area", round(mean(rpa$records)))
num("3", "max records in one area", sprintf("%s (%d)", rpa$name[which.max(rpa$records)], max(rpa$records)))
num("3", "areas with 0 records", sum(rpa$records == 0))

# Chao2 (incidence) estimated richness for adequate area x group combinations.
# v1.2: read from the occurrence output (iNEXT, occ script v1.6); the old
# closed formula is only a fallback for outputs made before v1.6.
adq <- as.data.frame(adeq) |> filter(layer == LAYER)
if (!"chao2" %in% names(adq)) {
  message("NOTE: occ_adequacy_area_by_group has no chao2 column - run build_master_data_reptiles_occ_v1.R v1.6 first. Using the old formula.")
  adq$chao2 <- with(adq, ifelse(Q2 > 0, n_species_obs + ((n_cells - 1) / n_cells) * Q1^2 / (2 * Q2),
                                n_species_obs + ((n_cells - 1) / n_cells) * Q1 * (Q1 - 1) / 2))
}
# Nov 2026: species PREDICTED by the range maps for the same reserve and detection
# group (same group rule as the occurrence script), next to observed and Chao2.
FOSSORIAL_FAMILIES <- c("Amphisbaenidae", "Typhlopidae", "Leptotyphlopidae", "Anomalepididae", "Aniliidae", "Rhineuridae")
FOSSORIAL_GENERA   <- c("Atractus", "Geophis", "Adelphicos", "Bachia", "Calyptommatus", "Ninia", "Tantilla", "Stenorrhina")
det_group <- function(sci) {
  ord <- rdb$rdb_order[match(sci, rdb$sci_name)]; fam <- rdb$rdb_family[match(sci, rdb$sci_name)]
  ord <- coalesce(ord, spp$order[match(sci, spp$sci_name)]); fam <- coalesce(fam, spp$family[match(sci, spp$sci_name)])
  case_when(fam %in% FOSSORIAL_FAMILIES | sub(" .*", "", sci) %in% FOSSORIAL_GENERA ~ "fossorial",
            fam %in% "Testudinidae" ~ "terrestrial",
            ord %in% c("Testudines", "Crocodylia") ~ "aquatic",
            TRUE ~ "terrestrial")
}
pred_g <- pres_r |> distinct(area_code, sci_name) |> mutate(group = det_group(sci_name)) |>
  count(area_code, group, name = "predicted_by_maps")
t05 <- adq |> filter(adequacy == "adequate") |>
  left_join(area_info |> select(area_code, name, country), by = "area_code") |>
  left_join(pred_g, by = c("area_code", "group")) |>
  transmute(detection_group = group, reserve = name, country, observed = n_species_obs,
            estimated = round(chao2, 1), predicted_by_maps = coalesce(predicted_by_maps, 0L),
            coverage = round(coverage, 2), records_cells = n_cells,
            completeness_pct = pct(n_species_obs, chao2)) |>
  arrange(detection_group, desc(coverage))
save_t(t05, "T05_adequate_inventories")
t05_all <- adq |> left_join(area_info |> select(area_code, name, country), by = "area_code") |>
  left_join(pred_g, by = c("area_code", "group")) |>
  transmute(detection_group = group, reserve = name, country, adequacy, observed = n_species_obs,
            estimated = round(chao2, 1), predicted_by_maps = coalesce(predicted_by_maps, 0L),
            coverage = round(coverage, 2), detections = n_detections, records_cells = n_cells) |>
  arrange(reserve, detection_group)
save_t(t05_all, "T05d_all_inventories")
num("3", "adequate combos: observed / Chao2 / predicted by maps (sums)",
    sprintf("%d / %.0f / %d", sum(t05$observed), sum(t05$estimated), sum(t05$predicted_by_maps)))
n_groups <- n_distinct(adq$group)
num("3", "area x group combinations assessed (NCI areas x groups) / with any record / adequate",
    sprintf("%d / %d / %d (%s%% of those with records)", n_areas * n_groups, nrow(adq), nrow(t05), pct(nrow(t05), nrow(adq))))
num("3", "distinct reserves with at least one adequate inventory", n_distinct(t05$reserve))
num("3", "adequate combinations by group", paste(names(table(t05$detection_group)), table(t05$detection_group),
                                                 collapse = "; "))
num("3", "adequate combinations by country", paste(names(table(t05$country)), table(t05$country), collapse = "; "))
num("3", "observed vs estimated in adequate combos",
    sprintf("%d observed of %.0f estimated (%s%%)", sum(t05$observed), sum(t05$estimated),
            pct(sum(t05$observed), sum(t05$estimated))))
if (exists("packageVersion") && requireNamespace("iNEXT", quietly = TRUE))
  num("3", "iNEXT version (for Methods)", as.character(packageVersion("iNEXT")))

# v1.2: sensitivity of the adequacy rule (occ script v1.6, section 8b)
sens_file <- file.path(OCC_DIR, "occ_adequacy_sensitivity.csv")
if (file.exists(sens_file)) {
  sens <- as.data.frame(data.table::fread(sens_file, encoding = "UTF-8")) |>
    left_join(area_info |> select(area_code, name, country), by = "area_code")
  t05c <- sens |> filter(adequate) |>
    transmute(detection_group = group, reserve = name, country, observed = n_species_obs, estimated = round(chao2, 1),
              completeness_pct = round(100 * completeness), coverage = round(coverage, 2),
              adequate_with_records_le_1km = adequate_strict_coords,
              adequate_if_observed_ge_70pct = adequate_and_complete) |>
    arrange(detection_group, desc(coverage))
  save_t(t05c, "T05c_adequacy_sensitivity")
  num("3", "sensitivity: adequate / only records <= 1 km / also observed >= 70% of Chao2",
      sprintf("%d / %d / %d", nrow(t05c), sum(t05c$adequate_with_records_le_1km), sum(t05c$adequate_if_observed_ge_70pct)))
  drop70 <- t05c |> filter(!adequate_if_observed_ge_70pct)
  num("3", "inventories that fail the 70% rule (observed / estimated)",
      paste(sprintf("%s %s %d/%.1f", drop70$reserve, drop70$detection_group, drop70$observed, drop70$estimated), collapse = "; "))
  all4 <- t05c |> group_by(reserve) |> summarise(n = n(), n70 = sum(adequate_if_observed_ge_70pct), .groups = "drop")
  num("3", "reserves adequate for every group (all 4) / with the 70% rule",
      sprintf("%s / %s", paste(all4$reserve[all4$n == n_groups], collapse = "; "),
              paste(all4$reserve[all4$n70 == n_groups], collapse = "; ")))
  if ("coord_unc_m" %in% names(as.data.frame(data.table::fread(file.path(OCC_DIR, "occ_records_in_areas.csv"), nrows = 1)))) {
    unc <- read_tab(OCC_DIR, "occ_records_in_areas", c("layer", "coord_unc_m"))
    unc <- unc$coord_unc_m[unc$layer == LAYER]
    num("3", "records in NCI areas: stated precision <= 1 km / no precision stated / > 1 km",
        sprintf("%s%% / %s%% / %s%%", pct(sum(!is.na(unc) & unc <= 1000), length(unc)), pct(sum(is.na(unc)), length(unc)),
                pct(sum(!is.na(unc) & unc > 1000), length(unc))))
  }
} else message("NOTE: no occ_adequacy_sensitivity.csv - run the occurrence script v1.6 to get T05c.")

# v1.2: records - unique records vs record-area pairs (a record inside two
# overlapping units, e.g. an ACMUS inside an ACUS, is counted in each unit)
u_rec <- rec |> distinct(gbifID, .keep_all = TRUE)
k_rec <- rec |> count(gbifID)
num("3", "record-area pairs / unique records / records in 2+ overlapping units",
    sprintf("%s / %s / %d", format(nrow(rec), big.mark = ","), format(nrow(u_rec), big.mark = ","), sum(k_rec$n > 1)))
top1 <- rpa[which.max(rpa$records), ]
num("3", "largest unit: share of pairs / of unique records",
    sprintf("%s: %s%% / %s%%", top1$name, pct(top1$records, nrow(rec)), pct(top1$records, nrow(u_rec))))
num("3", "record ages (unique records): dated from 2000 on / from 2010 on / undated",
    sprintf("%s%% of dated / %s%% of dated / %d undated", pct(sum(u_rec$year >= 2000, na.rm = TRUE), sum(!is.na(u_rec$year))),
            pct(sum(u_rec$year >= 2010, na.rm = TRUE), sum(!is.na(u_rec$year))), sum(is.na(u_rec$year))))
num("3", "datasets contributing records in NCI areas", n_distinct(rec$datasetKey))
src <- ifelse(rec$basisOfRecord %in% c("PRESERVED_SPECIMEN", "MATERIAL_CITATION", "MATERIAL_SAMPLE"), "Museum specimens",
       ifelse(rec$datasetKey == INAT_KEY, "iNaturalist", "Other field observations"))
for (s in c("Museum specimens", "iNaturalist", "Other field observations"))
  num("3", paste("records from", s), sprintf("%d (%s%%)", sum(src == s), pct(sum(src == s), length(src))))
num("3", "  ... of the specimens: preserved / tissue samples (MATERIAL_SAMPLE) / literature citations",
    sprintf("%d / %d / %d", sum(rec$basisOfRecord == "PRESERVED_SPECIMEN"), sum(rec$basisOfRecord == "MATERIAL_SAMPLE"),
            sum(rec$basisOfRecord == "MATERIAL_CITATION")))

# v1.2: the three meanings of "confirmed" (mammal review: say which one)
same_area <- as.data.frame(otot) |> filter(layer == LAYER)
num("2.2", "recorded species / predicted & recorded anywhere in NCI areas / recorded inside an area their map covers",
    sprintf("%d / %d / %d", length(pa_o), sum(pa_r$sci_name %in% pa_o), same_area$predicted_and_recorded))
num("2.2", "  => never predicted for any NCI area / recorded only outside their mapped areas",
    sprintf("%d / %d", length(pa_o) - sum(pa_r$sci_name %in% pa_o), length(pa_o) - same_area$predicted_and_recorded))

#### 6. §4 — THREATENED SPECIES ####
cat_levels <- c("CR", "EN", "VU", "NT", "LC", "DD", "NE")
cat_o <- spp$category[match(pa_o, spp$sci_name)]; cat_o[is.na(cat_o)] <- "NE"
t06 <- data.frame(category = cat_levels,
                  ranges = as.integer(table(factor(coalesce(pa_i$category, "NE"), cat_levels))),   # IUCN ranges
                  records = as.integer(table(factor(cat_o, cat_levels)))) |>
  mutate(ranges_pct = pct(ranges, nrow(pa_i), 1), records_pct = pct(records, length(pa_o), 1))
t06 <- bind_rows(t06[1:3, ], data.frame(category = "Threatened (CR+EN+VU)", ranges = sum(t06$ranges[1:3]),
                                        records = sum(t06$records[1:3]),
                                        ranges_pct = pct(sum(t06$ranges[1:3]), nrow(pa_i), 1),        # v1.2 fix
                                        records_pct = pct(sum(t06$records[1:3]), length(pa_o), 1)),
                 t06[4:7, ])
save_t(t06, "T06_iucn")
thr_r <- pa_i$sci_name[pa_i$category %in% THREATENED]
num("4", "species whose IUCN range touches an NCI area (basis of section 4)", nrow(pa_i))
num("4", "comparison: threatened on the GARD maps (old basis)", sum(pa_r$category %in% THREATENED))
num("4", "threatened on IUCN ranges / of them recorded", sprintf("%d / %d (%s%%)", length(thr_r),
                                                     sum(thr_r %in% pa_o), pct(sum(thr_r %in% pa_o), length(thr_r))))

# WEGE top 10 (IUCN ranges, as computed by the master since 18 Nov 2026)
o_rich <- rec |> group_by(area_code) |> summarise(species_recorded = n_distinct(sci_name), .groups = "drop")
r_rich <- pres_r |> group_by(area_code) |> summarise(species = n_distinct(sci_name), .groups = "drop")        # GARD
i_rich <- pres_i |> left_join(spp |> select(sci_name, category), by = "sci_name") |>                         # IUCN
  group_by(area_code) |> summarise(species_iucn = n_distinct(sci_name),
                                   threatened = n_distinct(sci_name[category %in% THREATENED]), .groups = "drop")
t07 <- area_info |> filter(!is.na(wege)) |> left_join(r_rich, by = "area_code") |> left_join(i_rich, by = "area_code") |>
  left_join(o_rich, by = "area_code") |> mutate(species_recorded = coalesce(species_recorded, 0L)) |>
  arrange(desc(wege)) |> slice_head(n = 10) |>
  transmute(nci_area = name, country, area_km2 = round(area_sqkm), species, species_iucn, species_recorded, threatened,
            wege = signif(wege, 3), wege_x100 = round(100 * wege, 2),
            wege_threatened_only = if ("wege_threatened" %in% names(area_info)) signif(wege_threatened, 3) else NA_real_,
            wege_top1_pct = if ("wege_top1_pct" %in% names(area_info)) wege_top1_pct else NA_real_,
            drivers = if ("wege_top_species" %in% names(area_info)) wege_top_species else NA_character_)
save_t(t07, "T07_wege_top10")

# threatened by family (denominator: assessed species, as in Report No. 3)
fam_t <- pa_i |> filter(is_assessed(category)) |> group_by(family = family_report) |>
  summarise(present = n(), threatened = sum(category %in% THREATENED),
            CR = sum(category == "CR"), EN = sum(category == "EN"), VU = sum(category == "VU"), .groups = "drop") |>
  mutate(pct = pct(threatened, present)) |> filter(threatened > 0) |> arrange(desc(pct), desc(threatened))
save_t(fam_t, "T08_threat_by_family")
grp_t <- pa_i |> group_by(group) |>
  summarise(present = n(), assessed = sum(is_assessed(category)), threatened = sum(category %in% THREATENED),
            data_deficient = sum(category %in% "DD"), not_assessed = sum(!is_assessed(category)), .groups = "drop") |>
  mutate(pct_threatened_of_assessed = pct(threatened, assessed)) |> arrange(desc(pct_threatened_of_assessed))
save_t(grp_t, "T08b_threat_by_group")

t09 <- pa_i |> filter(is_assessed(category)) |>
  mutate(trend = ifelse(is.na(population_trend) | population_trend == "", "Unknown", population_trend)) |>
  count(trend, name = "ranges") |> mutate(pct = pct(ranges, sum(ranges), 1)) |> arrange(desc(ranges))
save_t(t09, "T09_trends")

#### 7. §5 — ASSESSMENT GAPS ####
rr_r <- pa_i |> filter(range_restricted %in% TRUE)      # IUCN range <= threshold AND IUCN range touches an NCI area
# GARD row: only the assessment gap (NE, DD); threatened counts belong to the IUCN basis (section 4)
t10 <- data.frame(
  set = c("All predicted species (GARD)", "Range-restricted species (IUCN ranges)"),
  species = c(nrow(pa_r), nrow(rr_r)),
  not_assessed_NE = c(sum(!is_assessed(pa_r$category)), sum(!is_assessed(rr_r$category))),
  data_deficient = c(sum(pa_r$category %in% "DD"), sum(rr_r$category %in% "DD")),
  threatened = c(NA, sum(rr_r$category %in% THREATENED)),
  least_concern = c(NA, sum(rr_r$category %in% "LC")),
  outdated_assessment = c(sum(pa_r$assessment_outdated %in% TRUE), sum(rr_r$assessment_outdated %in% TRUE))) |>
  mutate(no_usable_status_pct = pct(not_assessed_NE + data_deficient, species))
save_t(t10, "T10_assessment_gaps")

#### 8. §6 — ENDEMIC AND RANGE-RESTRICTED SPECIES ####
end_r <- pa_r |> filter(endemic %in% TRUE)
num("6.1", "country-endemic species predicted / confirmed",
    sprintf("%d / %d", nrow(end_r), sum(end_r$sci_name %in% pa_o)))
num("6.1", "country-endemics by country", paste(names(table(end_r$endemic_country)), table(end_r$endemic_country),
                                                collapse = "; "))
end5 <- spp |> filter(sci_name %in% pres$sci_name[pres$layer == "country" & pres$basis == BASIS], endemic %in% TRUE)
num("6.1", "country-endemics across five countries (share in NCI areas)",
    sprintf("%d (%s%%)", nrow(end5), pct(nrow(end_r), nrow(end5))))
t11 <- pres_r |> filter(sci_name %in% end_r$sci_name) |> count(area_code, name = "endemics") |>
  left_join(area_info |> select(area_code, name, country), by = "area_code") |>
  left_join(r_rich |> select(area_code, species), by = "area_code") |>
  arrange(desc(endemics)) |> slice_head(n = 10) |> select(nci_area = name, country, species, endemics)
save_t(t11, "T11_endemic_areas")

thr_used <- thr$threshold_used_km2[thr$used %in% TRUE][1]
num("6.2", "range-restriction threshold (km2) and rule", sprintf("%s; %s", format(thr_used, big.mark = ","),
                                                                thr$rule[thr$used %in% TRUE][1]))
num("6.2", "first quartile of range size, five countries (km2)", format(thr$q25_km2[thr$used %in% TRUE][1], big.mark = ","))
num("6.2", "range-restricted species predicted / confirmed",
    sprintf("%d / %d", nrow(rr_r), sum(rr_r$sci_name %in% pa_o)))
t12 <- rr_r |> count(group, name = "species") |> mutate(pct = pct(species, sum(species))) |> arrange(desc(species))
t12 <- bind_rows(t12, rr_r |> count(group = paste("  family:", family_report), name = "species") |>
                   arrange(desc(species)) |> slice_head(n = 6) |> mutate(pct = pct(species, nrow(rr_r))))
save_t(t12, "T12_range_restricted")
rr_area <- pres_i |> filter(sci_name %in% rr_r$sci_name) |> count(area_code, name = "range_restricted")
rr_all  <- area_info |> select(area_code, name, country) |> left_join(rr_area, by = "area_code") |>
  mutate(range_restricted = coalesce(range_restricted, 0L))
num("6.2", "reserves with >= 1 range-restricted species", sum(rr_all$range_restricted > 0))
num("6.2", "median range-restricted per reserve (reserves with >=1)", median(rr_all$range_restricted[rr_all$range_restricted > 0]))
num("6.2", "reserves with none", sum(rr_all$range_restricted == 0))
t12b <- rr_all |> arrange(desc(range_restricted)) |> slice_head(n = 12) |>
  left_join(mets |> filter(layer == LAYER) |> select(area_code, range_rarity), by = "area_code")
save_t(t12b, "T12b_rr_areas")

# global responsibility: NCI species / world species (RDB 2026)
world_fam <- as.data.frame(table(family = rdb$rdb_family), responseName = "world")
nci_fam   <- pa_r |> count(family, name = "in_nci_areas")
t13 <- nci_fam |> left_join(world_fam, by = "family") |> mutate(pct = pct(in_nci_areas, world, 1)) |>
  filter(world >= 3) |> arrange(desc(pct)) |> slice_head(n = 12)
save_t(t13, "T13_global_responsibility")
rdb$genus <- sub(" .*", "", rdb$sci_name)
world_gen <- as.data.frame(table(genus = rdb$genus), responseName = "world")
t13b <- pa_r |> mutate(genus = sub(" .*", "", sci_name)) |> count(genus, name = "in_nci_areas") |>
  left_join(world_gen, by = "genus") |> mutate(pct = pct(in_nci_areas, world, 1)) |>
  filter(in_nci_areas >= 5) |> arrange(desc(pct)) |> slice_head(n = 15)
save_t(t13b, "T13b_global_genera")
num("6.3", "share of the world's reptiles predicted in NCI areas",
    sprintf("%d of %d (%s%%)", nrow(pa_r), nrow(rdb), pct(nrow(pa_r), nrow(rdb), 1)))

#### 9. §7 — NCI IN CONTEXT (five countries, WDPA, KBA) ####
lay_sets <- function(l) {
  r <- unique(pres$sci_name[pres$layer == l & pres$basis == BASIS]); s <- spp[spp$sci_name %in% r, ]       # GARD
  ri <- unique(pres$sci_name[pres$layer == l & pres$basis == IBASIS]); si <- spp[spp$sci_name %in% ri, ]  # IUCN
  c(species = length(r), species_iucn = length(ri), threatened = sum(si$category %in% THREATENED), endemic = sum(s$endemic %in% TRUE),
    range_restricted = sum(si$range_restricted %in% TRUE),
    confirmed = otot$recorded[otot$layer == l][1])
}
ctx <- sapply(c("pa", "country", "wdpa", "kba"), lay_sets)
t14 <- data.frame(measure = rownames(ctx), NCI_PAs = ctx[, "pa"], five_countries = ctx[, "country"],
                  pct_of_five = pct(ctx[, "pa"], ctx[, "country"], 1), WDPA = ctx[, "wdpa"],
                  pct_of_WDPA = pct(ctx[, "pa"], ctx[, "wdpa"], 1), KBA = ctx[, "kba"])
# v1.x (13 Oct 2026): per-unit richness on the REPORT basis (GARD), so it matches
# Table 14. Before, it came from mets$richness, which is the COMBINED basis
# (GARD + IUCN-only species such as sea turtles) and inflated coastal/marine units.
# Units with no GARD species are kept with 0 (taken from the full unit list in mets).
unit_list <- mets |> filter(layer %in% c("pa", "wdpa", "kba")) |>
  distinct(layer, area_code, richness_combined = richness)
unit_rich <- pres |> filter(layer %in% c("pa", "wdpa", "kba"), basis == BASIS) |>
  distinct(layer, area_code, sci_name) |> count(layer, area_code, name = "richness_gard")
unit_rich <- unit_list |> left_join(unit_rich, by = c("layer", "area_code")) |>
  mutate(richness_gard = coalesce(richness_gard, 0L))
mean_rich <- unit_rich |> group_by(layer) |>
  summarise(units          = n(),
            mean_gard      = round(mean(richness_gard)),
            median_gard    = round(median(richness_gard)),
            mean_combined  = round(mean(richness_combined, na.rm = TRUE)),
            .groups = "drop")
print(mean_rich)
save_t(t14, "T14_networks")
save_t(mean_rich, "T14b_species_per_unit")
num("7", "mean species per unit (GARD basis): pa / wdpa / kba",
    paste(mean_rich$layer, mean_rich$mean_gard, collapse = "; "))
num("7", "median species per unit (GARD basis): pa / wdpa / kba",
    paste(mean_rich$layer, mean_rich$median_gard, collapse = "; "))

#### 10. §8 — THREATS AND CONSERVATION ACTIONS ####
sp_thr <- pa_i |> filter(!is.na(threat_codes), threat_codes != "") |> select(sci_name, threat_codes)      # Red List data: IUCN basis
long_thr <- data.frame(sci_name = rep(sp_thr$sci_name, lengths(strsplit(sp_thr$threat_codes, ";\\s*"))),
                       code = trimws(unlist(strsplit(sp_thr$threat_codes, ";\\s*"))))
long_thr$l1 <- sub("_.*", "", long_thr$code)
long_thr$l2 <- sub("^([0-9]+_[0-9]+).*", "\\1", long_thr$code)
t15b <- long_thr |> distinct(sci_name, l1) |> count(l1, name = "species") |>
  mutate(threat = THREAT_L1[l1], pct_of_species_with_threats = pct(species, nrow(sp_thr))) |>
  arrange(desc(species))
spec <- bind_rows(lapply(names(THREAT_SPECIAL), function(k) {
  s <- unique(long_thr$sci_name[long_thr$code == k | long_thr$l2 == k])
  data.frame(l1 = k, species = length(s), threat = THREAT_SPECIAL[[k]],
             pct_of_species_with_threats = pct(length(s), nrow(sp_thr)))
}))
save_t(bind_rows(t15b, spec), "T15b_threats_overall")
num("8", "species (IUCN ranges) with IUCN threat information", sprintf("%d of %d", nrow(sp_thr), nrow(pa_i)))
area_thr <- pres_i |> inner_join(long_thr |> distinct(sci_name, l1), by = "sci_name", relationship = "many-to-many") |>
  count(area_code, l1, name = "species") |> group_by(area_code) |>
  slice_max(species, n = 1, with_ties = FALSE) |> ungroup() |> mutate(predominant = THREAT_L1[l1])
t15 <- area_thr |> count(predominant, name = "areas") |> mutate(pct = pct(areas, n_areas)) |> arrange(desc(areas))
save_t(t15, "T15_threats_by_area")
hunted <- unique(long_thr$sci_name[long_thr$code == "5_1_1"])
h_area <- pres_i |> filter(sci_name %in% hunted) |> count(area_code, name = "n")
num("8", "areas with >= 1 species targeted by hunting/collecting (5.1.1)", sprintf("%d of %d", nrow(h_area), n_areas))
num("8", "median / max targeted species per area", sprintf("%s / %s", median(c(h_area$n, rep(0, n_areas - nrow(h_area)))),
                                                         max(h_area$n)))
act <- pa_i |> filter(!is.na(conservation_actions), conservation_actions != "")
act_l <- trimws(unlist(strsplit(act$conservation_actions, ";")))
num("8", "most cited conservation actions (species)", paste(head(names(sort(table(act_l), decreasing = TRUE)), 5),
                                                             head(sort(table(act_l), decreasing = TRUE), 5), collapse = "; "))

#### 11. NEW — SPECIES NEW TO SCIENCE AND SPECIES THE MAPS MISS ####
yr <- rdb$year_described[match(pa_r$sci_name, rdb$sci_name)]
t16 <- pa_r |> mutate(year_described = yr) |> filter(!is.na(year_described), year_described >= NEW_SPECIES_SINCE) |>
  select(sci_name, family = family_report, year_described, category, endemic, range_restricted) |>
  mutate(confirmed = sci_name %in% pa_o) |> arrange(desc(year_described))
save_t(t16, "T16_new_species")
num("NEW", sprintf("predicted species described since %d", NEW_SPECIES_SINCE), nrow(t16))
o_yr <- rdb$year_described[match(pa_o, rdb$sci_name)]
num("NEW", sprintf("confirmed species described since %d", NEW_SPECIES_SINCE), sum(o_yr >= NEW_SPECIES_SINCE, na.rm = TRUE))
num("NEW", "most recent species confirmed in NCI areas", paste(head(pa_o[order(-o_yr)], 5), head(sort(o_yr, decreasing = TRUE), 5),
                                                            collapse = "; "))
t17 <- data.frame(sci_name = setdiff(pa_o, pa_r$sci_name)) |>
  mutate(has_any_range_map = sci_name %in% spp$sci_name,
         year_described = rdb$year_described[match(sci_name, rdb$sci_name)],
         family = rdb$rdb_family[match(sci_name, rdb$sci_name)]) |>
  left_join(rec |> group_by(sci_name) |> summarise(records = n(), areas = n_distinct(area_code), .groups = "drop"),
            by = "sci_name") |> arrange(has_any_range_map, desc(year_described))
save_t(t17, "T17_confirmed_not_mapped")
num("NEW", "RDB species of the five countries with no range map", nrow(gap))

#### 12. NUMBERS FILE ####
nums <- bind_rows(numbers)
data.table::fwrite(nums, file.path(OUT_DIR, "report_numbers.csv"))
message("\nKey numbers for the text:"); print(nums, row.names = FALSE)
message("\nDone. Tables in ", OUT_DIR)
