#..............................................................................
#        NCI BIODIVERSITY ASSESSMENT — REPORT No. 05 (AMPHIBIANS): TABLES
#                      build_report_tables_amphibians.R
#..............................................................................
#
# v1.1 (26 Oct 2026): pct() fixed (vector-safe); Chao2 read from the iNEXT
#   values written by build_master_data_amphibians_occ_v1.R v1.3; new numbers:
#   unique records vs record-by-area pairs (overlapping units), reserve x group
#   combinations WITH records (the right denominator for "adequate"), and the
#   adequacy sensitivity tests.
#
# WHAT THIS DOES
#   Every table and every number the amphibian report needs, following the
#   structure of Report No. 04 (reptiles). Nothing spatial is recomputed: it
#   only reads the outputs of
#     build_master_data_amphibians_v1.R      (IUCN ranges, Red List, WEGE)
#     build_master_data_amphibians_occ_v1.R  (GBIF records, survey adequacy)
#   so it runs in about a minute.
#
#   Output folder: Docs/Report_supp/Amphibians/report_tables/
#     T01_layers.csv                §2   diversity across NCI layers
#     T02_countries.csv             §2.1 predicted vs confirmed per country
#     T03_agreement.csv             §2.2 maps vs records
#     T04_records_bins.csv          §3   NCI areas by number of records
#     T04b_top_record_areas.csv     §3   best-surveyed areas
#     T05_adequate_inventories.csv  §3   adequate area x detection group, Chao2
#     T05b_adequacy_by_group.csv    §3   adequacy counts per detection group
#     T06_iucn.csv                  §4   Red List composition (ranges & records)
#     T07_wege_top10.csv            §4.1 conservation priority (WEGE)
#     T08_threat_by_family.csv      §4.2 threatened species by family
#     T08b_threat_by_group.csv      §4.2 frogs & toads / salamanders / caecilians
#     T09_trends.csv                §4.3 population trends
#     T10_assessment_gaps.csv       §5   DD / NE / no map at all
#     T11_endemic_areas.csv         §6.1 most endemic-rich areas
#     T12_range_restricted.csv      §6.2 range-restricted composition
#     T12b_rr_areas.csv             §6.2 areas with most range-restricted spp.
#     T13_global_responsibility.csv §6.3 share of the world's species (families)
#     T13b_global_genera.csv        §6.3 same, genera
#     T14_networks.csv              §7   NCI vs five countries vs WDPA vs KBA
#     T14b_species_per_unit.csv     §7   median & mean species per unit
#     T15_threats_by_area.csv       §8   predominant IUCN threat per area
#     T15b_threats_overall.csv      §8   species per threat type
#     T16_new_species.csv           NEW  species described since 2000
#     T17_confirmed_not_mapped.csv  NEW  confirmed species absent from the maps
#     T19_chytrid_areas.csv         NEW  areas holding most species threatened by chytrid
#     report_numbers.csv            every number quoted in the text
#
# RUN: after the two master scripts. Edit only SECTION 0.
#..............................................................................

library(dplyr)
library(data.table)

#### 0. SETTINGS ####
if (!exists("PROJECT_DIR") || !file.exists(file.path(PROJECT_DIR, "Data/RDS/pa_sf.rds"))) PROJECT_DIR <- "Z:/NCI_2026/"   # ignore a PROJECT_DIR left over from another script
setwd(PROJECT_DIR)
IN_DIR  <- "Data/Lists/List of Amphibians/output_v1/"
OCC_DIR <- "Data/Occurrences/AMPHIBIANS_GBIF/output/"
OUT_DIR <- "Docs/Report_supp/Amphibians/report_tables/"
BASIS   <- "iucn"
LAYER   <- "pa"
MIN_SPP_FOR_AGREEMENT <- 20
NEW_SPECIES_SINCE     <- 2000
INAT_KEY <- "50c9509d-22c7-4a22-a47d-8c48425ef4a7"
ISO_NAME <- c(EC = "Ecuador", PE = "Peru", CO = "Colombia", BO = "Bolivia", MX = "Mexico")
THREATENED <- c("CR", "EN", "VU")
THREAT_L1 <- c("1" = "Residential & commercial development", "2" = "Agriculture & aquaculture",
               "3" = "Energy production & mining", "4" = "Transportation & service corridors",
               "5" = "Biological resource use", "6" = "Human intrusions & disturbance",
               "7" = "Natural system modifications", "8" = "Invasive species & diseases",
               "9" = "Pollution", "10" = "Geological events", "11" = "Climate change & severe weather", "12" = "Other")
# amphibian-specific threats worth naming in the text
THREAT_SPECIAL <- c("8_1_2" = "Named invasive species or disease (mostly chytrid fungus, Bd)",
                    "8_2"   = "Problematic native species / diseases",
                    "11_1"  = "Habitat shifting & alteration (climate)",
                    "11_2"  = "Droughts",
                    "2_1"   = "Annual & perennial non-timber crops",
                    "2_3"   = "Livestock farming & ranching",
                    "5_3"   = "Logging & wood harvesting",
                    "9_3"   = "Agricultural & forestry effluents (pesticides, fertilisers)",
                    "3_2"   = "Mining & quarrying",
                    "7_2"   = "Dams & water management",
                    "5_1_1" = "Collection (e.g. pet trade in poison frogs)")
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

#### 1. LOAD ####
read_tab <- function(dir, name, cols = NULL) {
  pq <- file.path(dir, paste0(name, ".parquet"))
  if (requireNamespace("arrow", quietly = TRUE) && file.exists(pq)) {
    x <- if (is.null(cols)) arrow::read_parquet(pq) else arrow::read_parquet(pq, col_select = dplyr::all_of(cols))
    return(as.data.frame(x))
  }
  as.data.frame(data.table::fread(file.path(dir, paste0(name, ".csv")), encoding = "UTF-8", select = cols, showProgress = FALSE))
}
spp   <- read_tab(IN_DIR, "amph_spp_master")
for (cl in intersect(c("threat_codes", "conservation_actions", "population_trend", "endemic_country", "countries",
                       "category", "family", "order"), names(spp)))
  spp[[cl]] <- as.character(spp[[cl]])        # an all-empty column is read as TRUE/FALSE otherwise
pres  <- read_tab(IN_DIR, "amphibian_species_by_area_long")
mets  <- read_tab(IN_DIR, "amph_metrics_iucn")
tab01 <- read_tab(IN_DIR, "table01_amphibians")
thr   <- read_tab(IN_DIR, "range_threshold_amphibians")
bb    <- readRDS(file.path(IN_DIR, "taxonomy_backbone_amphibians.rds"))$bb     # world backbone
gap   <- read_tab(IN_DIR, "aw_species_without_range_map")
otot  <- read_tab(OCC_DIR, "occ_table_layer_totals")
adeq  <- read_tab(OCC_DIR, "occ_adequacy_area_by_group")
sprec <- read_tab(OCC_DIR, "occ_species_by_layer")
rec   <- read_tab(OCC_DIR, "occ_records_in_areas", c("layer", "area_code", "gbifID", "sci_name", "family", "year", "basisOfRecord", "datasetKey"))
rec   <- rec[rec$layer == LAYER, ]

save_t <- function(df, name) { data.table::fwrite(as.data.frame(df), file.path(OUT_DIR, paste0(name, ".csv")))
  message(sprintf("  wrote %-30s (%d rows)", name, nrow(df))) }
numbers <- list()
num <- function(section, item, value) numbers[[length(numbers) + 1]] <<- data.frame(section = section, item = item, value = as.character(value))
pct <- function(a, b, d = 0) { out <- round(100 * a / b, d); out[!(rep_len(b, length(out)) > 0)] <- NA; out }  # v1.1 fix: vector-safe

SMALL <- c("de", "del", "la", "las", "los", "el", "y", "e")
title_es <- function(x) vapply(strsplit(tolower(x), " "), function(w)
  paste(ifelse(seq_along(w) > 1 & w %in% SMALL, w, paste0(toupper(substr(w, 1, 1)), substring(w, 2))), collapse = " "), "")
nm_tab <- mets |> filter(layer == LAYER) |> distinct(area_code, norm_name) |>
  mutate(name = title_es(norm_name), name = gsub("^Acus Provincial [Dd]e ", "ACUS Provincial de ", name),
         name = gsub("^Acus ", "ACUS ", name), name = gsub("^Acmus ", "ACMUS ", name))
area_info <- mets |> filter(layer == LAYER) |> select(area_code, area_sqkm, wege, any_of(c("wege_threatened", "wege_share_dd_pct", "wege_top_species", "wege_top1_pct", "wege_without_top1"))) |>
  left_join(nm_tab, by = "area_code") |>
  left_join(pres |> filter(layer == LAYER) |> distinct(area_code, area_country), by = "area_code") |>
  mutate(country = ISO_NAME[area_country])
n_areas <- n_distinct(area_info$area_code)

grp_of <- function(order) case_when(order == "Caudata" ~ "Salamanders", order == "Gymnophiona" ~ "Caecilians",
                                    TRUE ~ "Frogs & toads")
spp$group <- grp_of(spp$order)
pres_r <- pres |> filter(layer == LAYER, basis == BASIS)
pa_r   <- spp |> filter(sci_name %in% pres_r$sci_name)
pa_o   <- unique(rec$sci_name)
is_assessed <- function(cat) !is.na(cat) & cat != "NE"

#### 2. §2 — DIVERSITY ACROSS LAYERS ####
lay_lab <- c(pa = "NCI conservation units", programs = "NCI Programs", potenciales = "Projected 2030",
             country = "Five-country total", wdpa = "Official protected areas", kba = "Key Biodiversity Areas")   # 22 Nov: names as in Reports 03-04
units <- mets |> count(layer, name = "units")
t01 <- tab01 |> filter(basis == BASIS) |>
  select(layer, species_ranges = species, threatened, endemic, range_restricted, data_deficient) |>
  left_join(as.data.frame(otot) |> select(layer, species_records = recorded, records, predicted_and_recorded), by = "layer") |>
  left_join(units, by = "layer") |>
  mutate(layer_name = lay_lab[layer], confirmed_pct = pct(predicted_and_recorded, species_ranges)) |>
  arrange(match(layer, names(lay_lab))) |>
  select(layer_name, units, species_ranges, threatened, endemic, range_restricted,
         data_deficient, species_records, confirmed_pct, records)
save_t(t01, "T01_layers")

fam_r <- sort(table(pa_r$family), decreasing = TRUE)
num("2", "species predicted (IUCN maps) in NCI areas", nrow(pa_r))
num("2", "species recorded in NCI areas (any record)", length(pa_o))
num("2", "CONFIRMED (D2) = predicted for >= 1 unit AND recorded in >= 1 unit", sprintf("%d of %d predicted (%s%%)",
    sum(pa_r$sci_name %in% pa_o), nrow(pa_r), pct(sum(pa_r$sci_name %in% pa_o), nrow(pa_r))))
num("2", "recorded but never predicted for any NCI unit", sum(!pa_o %in% pa_r$sci_name))
num("2", "families predicted", length(fam_r))
fam_o <- coalesce(bb$family[match(pa_o, bb$sci_name)], rec$family[match(pa_o, rec$sci_name)])
num("2", "families confirmed", n_distinct(fam_o, na.rm = TRUE))
num("2", "top families predicted", paste(names(fam_r)[1:min(3, length(fam_r))], fam_r[1:min(3, length(fam_r))], collapse = "; "))
num("2", "records inside NCI areas (record x area pairs)", nrow(rec))
num("2", "unique records inside NCI areas (a record in 2-3 overlapping units counted once)", dplyr::n_distinct(rec$gbifID))
num("2", "records that fall in more than one NCI unit", sum(table(rec$gbifID) > 1))
for (g in sort(unique(pa_r$group))) num("2", paste("predicted species:", g), sum(pa_r$group == g))
gen_r <- sort(table(sub(" .*", "", pa_r$sci_name)), decreasing = TRUE)
num("2", "top genera predicted", paste(names(gen_r)[1:min(5, length(gen_r))], gen_r[1:min(5, length(gen_r))], collapse = "; "))

#### 3. §2.1 — PER COUNTRY ####
r_ctry <- pres_r |> distinct(area_country, sci_name)
o_ctry <- rec |> left_join(area_info |> select(area_code, area_country), by = "area_code") |> distinct(area_country, sci_name)
t02 <- r_ctry |> count(area_country, name = "species_ranges") |>
  full_join(o_ctry |> count(area_country, name = "species_records"), by = "area_country") |>
  left_join(inner_join(r_ctry, o_ctry, by = c("area_country", "sci_name")) |> count(area_country, name = "predicted_and_confirmed"),
            by = "area_country") |>
  left_join(area_info |> count(area_country, name = "nci_areas"), by = "area_country") |>
  left_join(rec |> left_join(area_info |> select(area_code, area_country), by = "area_code") |> count(area_country, name = "records"),
            by = "area_country") |>
  mutate(across(c(species_ranges, species_records, predicted_and_confirmed, records), ~ coalesce(.x, 0L)),
         confirmed_pct = pct(predicted_and_confirmed, species_ranges), country = ISO_NAME[area_country]) |>
  arrange(desc(species_ranges)) |>
  select(country, nci_areas, species_ranges, species_records, predicted_and_confirmed, confirmed_pct, records)
save_t(t02, "T02_countries")

#### 4. §2.2 — MAPS VS RECORDS ####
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
              "  species-reserve records in those reserves", "  ... of which the range maps predicted (precision)",
              "Network: species-reserve records (all reserves)", "  ... outside the mapped range of the species",
              "Species recorded somewhere but never predicted where found",
              "Network: predicted species confirmed anywhere in NCI areas (recovery)",
              "Spearman correlation, per reserve: recovery ~ number of records"),
  value = c(nrow(well), sum(well$n_rec), sprintf("%d (%s%%)", sum(well$n_pred), pct(sum(well$n_pred), sum(well$n_rec))),
            nrow(pairs), sprintf("%d (%s%%)", sum(!pairs$pred), pct(sum(!pairs$pred), nrow(pairs))), nrow(never_pred),
            sprintf("%d of %d (%s%%)", sum(pa_r$sci_name %in% pa_o), nrow(pa_r), pct(sum(pa_r$sci_name %in% pa_o), nrow(pa_r))),
            sprintf("%.2f", suppressWarnings(cor(recov$recovery, recov$records, method = "spearman")))))
save_t(t03, "T03_agreement")

#### 5. §3 — SURVEY EFFORT ####
rpa <- area_info |> select(area_code, name, country) |> left_join(rec |> count(area_code, name = "records"), by = "area_code") |>
  mutate(records = coalesce(records, 0L))
bins <- cut(rpa$records, c(-Inf, 0, 9, 99, 999, Inf), labels = c("0", "1-9", "10-99", "100-999", "1,000 or more"))
t04 <- as.data.frame(table(records_in_area = bins)) |> rename(areas = Freq) |> mutate(pct_of_areas = pct(areas, n_areas, 1))
save_t(t04, "T04_records_bins")
save_t(rpa |> arrange(desc(records)) |> filter(records >= 100) |> mutate(pct_of_all_records = pct(records, sum(rpa$records), 1)),
       "T04b_top_record_areas")
num("3", "median records per NCI area", median(rpa$records))
num("3", "max records in one area", sprintf("%s (%d)", rpa$name[which.max(rpa$records)], max(rpa$records)))
num("3", "areas with 0 records", sum(rpa$records == 0))

adq <- as.data.frame(adeq) |> filter(layer == LAYER)
# v1.1: Chao2 as computed by iNEXT in the occurrence script (v1.3); the old
# formula is kept only as a fallback for occurrence outputs older than v1.3.
if (!"chao2" %in% names(adq)) {
  message("occ_adequacy_area_by_group has no chao2 column: re-run build_master_data_amphibians_occ_v1.R (v1.3, iNEXT). Using the formula meanwhile.")
  adq$chao2 <- with(adq, ifelse(Q2 > 0, n_species_obs + ((n_cells - 1) / n_cells) * Q1^2 / (2 * Q2),
                                n_species_obs + ((n_cells - 1) / n_cells) * Q1 * (Q1 - 1) / 2))
}
# Nov 2026: + species PREDICTED by the range maps for the same reserve and group,
# so observed (records), estimated (Chao2) and potential (maps) sit side by side.
pred_g <- pres_r |> distinct(area_code, sci_name) |> left_join(spp |> select(sci_name, group), by = "sci_name") |>
  mutate(group = tolower(group)) |> count(area_code, group, name = "predicted_by_maps")
t05 <- adq |> filter(adequacy == "adequate") |> left_join(area_info |> select(area_code, name, country), by = "area_code") |>
  left_join(pred_g, by = c("area_code", "group")) |>
  transmute(detection_group = group, reserve = name, country, observed = n_species_obs, estimated = round(chao2, 1),
            predicted_by_maps = coalesce(predicted_by_maps, 0L), coverage, records_cells = n_cells) |>
  arrange(detection_group, desc(coverage))
save_t(t05, "T05_adequate_inventories")
# Full Table 4 (all reserves x groups with records), for the report's complete table
t05_all <- adq |> left_join(area_info |> select(area_code, name, country), by = "area_code") |>
  left_join(pred_g, by = c("area_code", "group")) |>
  transmute(detection_group = group, reserve = name, country, adequacy, observed = n_species_obs, estimated = round(chao2, 1),
            predicted_by_maps = coalesce(predicted_by_maps, 0L), coverage, detections = n_detections, records_cells = n_cells) |>
  arrange(reserve, detection_group)
save_t(t05_all, "T05d_all_inventories")
t05b <- adq |> count(group, adequacy) |> tidyr::pivot_wider(names_from = adequacy, values_from = n, values_fill = 0)
save_t(t05b, "T05b_adequacy_by_group")
num("3", "area x group combinations evaluated / adequate", sprintf("%d / %d", n_areas * n_distinct(adq$group), nrow(t05)))
num("3", "area x group combinations WITH at least one record / adequate", sprintf("%d / %d (%s%%)", nrow(adq), nrow(t05), pct(nrow(t05), nrow(adq))))
num("3", "distinct reserves with >= 1 adequate group", n_distinct(t05$reserve))
sens_f <- file.path(OCC_DIR, "occ_adequacy_sensitivity.csv")
if (file.exists(sens_f)) {
  sens <- data.table::fread(sens_f)
  num("3", "SENSITIVITY adequate if only records located to <= 1 km are used", sum(sens$adequate_strict_coords))
  num("3", "SENSITIVITY adequate if observed >= 70% of Chao2 is also required", sum(sens$adequate_and_complete))
  num("3", "SENSITIVITY reserves adequate for frogs & toads under the 70% rule",
      sum(sens$adequate_and_complete & sens$group == "frogs & toads"))
  save_t(sens, "T05c_adequacy_sensitivity")
}
num("3", "observed vs estimated in adequate combos", sprintf("%d observed of %.0f estimated (%s%%)", sum(t05$observed),
                                                            sum(t05$estimated), pct(sum(t05$observed), sum(t05$estimated))))
num("3", "adequate combos: observed / Chao2 / predicted by maps (sums)",
    sprintf("%d / %.0f / %d", sum(t05$observed), sum(t05$estimated), sum(t05$predicted_by_maps)))
num("3", "adequate combos where Chao2 is ABOVE the map prediction", sum(t05$estimated > t05$predicted_by_maps))
src <- ifelse(rec$basisOfRecord %in% c("PRESERVED_SPECIMEN", "MATERIAL_CITATION", "MATERIAL_SAMPLE"), "Museum specimens",
       ifelse(rec$datasetKey == INAT_KEY, "iNaturalist", "Other field observations"))
for (s in c("Museum specimens", "iNaturalist", "Other field observations"))
  num("3", paste("records from", s), sprintf("%d (%s%%)", sum(src == s), pct(sum(src == s), length(src))))

#### 6. §4 — THREATENED SPECIES ####
cat_levels <- c("CR", "EN", "VU", "NT", "LC", "DD", "NE")
cat_o <- spp$category[match(pa_o, spp$sci_name)]; cat_o[is.na(cat_o)] <- "NE"
t06 <- data.frame(category = cat_levels,
                  ranges = as.integer(table(factor(coalesce(pa_r$category, "NE"), cat_levels))),
                  records = as.integer(table(factor(cat_o, cat_levels)))) |>
  mutate(ranges_pct = pct(ranges, nrow(pa_r), 1), records_pct = pct(records, length(pa_o), 1))
t06 <- bind_rows(t06[1:3, ], data.frame(category = "Threatened (CR+EN+VU)", ranges = sum(t06$ranges[1:3]), records = sum(t06$records[1:3]),
                                        ranges_pct = sum(t06$ranges_pct[1:3]), records_pct = sum(t06$records_pct[1:3])), t06[4:7, ])
save_t(t06, "T06_iucn")
thr_r <- pa_r$sci_name[pa_r$category %in% THREATENED]
num("4", "threatened predicted / confirmed", sprintf("%d / %d (%s%%)", length(thr_r), sum(thr_r %in% pa_o), pct(sum(thr_r %in% pa_o), length(thr_r))))
num("4", "share of assessed predicted species that are threatened", sprintf("%s%%", pct(length(thr_r), sum(is_assessed(pa_r$category)))))
num("4", "NE on the occurrence side = confirmed species with no IUCN map", sum(!pa_o %in% spp$sci_name))

o_rich <- rec |> group_by(area_code) |> summarise(species_recorded = n_distinct(sci_name), .groups = "drop")
# 22 Nov: WEGE robustness = rank of each unit when its single top species is removed
if ("wege_without_top1" %in% names(area_info)) area_info <- area_info |>
  mutate(rank_wege = rank(-wege, ties.method = "min"), rank_without_top1 = rank(-wege_without_top1, ties.method = "min"))
r_rich <- pres_r |> left_join(spp |> select(sci_name, category), by = "sci_name") |> group_by(area_code) |>
  summarise(species = n_distinct(sci_name), threatened = n_distinct(sci_name[category %in% THREATENED]), .groups = "drop")
t07 <- area_info |> filter(!is.na(wege)) |> left_join(r_rich, by = "area_code") |> left_join(o_rich, by = "area_code") |>
  mutate(species_recorded = coalesce(species_recorded, 0L)) |> arrange(desc(wege)) |> slice_head(n = 10) |>
  transmute(nci_area = name, country, area_km2 = round(area_sqkm), species, species_recorded, threatened, wege = signif(wege, 3),
            wege_top1_pct = if ("wege_top1_pct" %in% names(area_info)) wege_top1_pct else NA_real_,
            rank_without_top1 = if ("rank_without_top1" %in% names(area_info)) rank_without_top1 else NA_real_,
            wege_threatened_only = if ("wege_threatened" %in% names(area_info)) signif(wege_threatened, 3) else NA_real_,
            drivers = if ("wege_top_species" %in% names(area_info)) wege_top_species else NA_character_)
save_t(t07, "T07_wege_top10")
if (all(!is.na(t07$rank_without_top1)))
  num("4.1", "WEGE robustness: rank of each top-10 unit without its single top species",
      paste(sprintf("%s %s", t07$nci_area, t07$rank_without_top1), collapse = "; "))

fam_t <- pa_r |> filter(is_assessed(category)) |> group_by(family) |>
  summarise(present = n(), threatened = sum(category %in% THREATENED), CR = sum(category == "CR"), EN = sum(category == "EN"),
            VU = sum(category == "VU"), possibly_extinct = sum(possibly_extinct %in% TRUE), .groups = "drop") |>
  mutate(pct = pct(threatened, present)) |> filter(threatened > 0) |> arrange(desc(pct), desc(threatened))
save_t(fam_t, "T08_threat_by_family")
grp_t <- pa_r |> group_by(group) |>
  summarise(present = n(), assessed = sum(is_assessed(category)), threatened = sum(category %in% THREATENED),
            possibly_extinct = sum(possibly_extinct %in% TRUE), data_deficient = sum(category %in% "DD"), .groups = "drop") |>
  mutate(pct_threatened_of_assessed = pct(threatened, assessed)) |> arrange(desc(pct_threatened_of_assessed))
save_t(grp_t, "T08b_threat_by_group")
t09 <- pa_r |> filter(is_assessed(category)) |>
  mutate(trend = ifelse(is.na(population_trend) | population_trend == "", "Unknown", population_trend)) |>
  count(trend, name = "ranges") |> mutate(pct = pct(ranges, sum(ranges), 1)) |> arrange(desc(ranges))
save_t(t09, "T09_trends")

#### 7. §5 — ASSESSMENT GAPS ####
rr_r <- pa_r |> filter(range_restricted %in% TRUE)
t10 <- data.frame(set = c("All predicted species", "Range-restricted species"), species = c(nrow(pa_r), nrow(rr_r)),
                  data_deficient = c(sum(pa_r$category %in% "DD"), sum(rr_r$category %in% "DD")),
                  threatened = c(sum(pa_r$category %in% THREATENED), sum(rr_r$category %in% THREATENED)),
                  least_concern = c(sum(pa_r$category %in% "LC"), sum(rr_r$category %in% "LC")),
                  outdated_assessment = c(sum(pa_r$assessment_outdated %in% TRUE), sum(rr_r$assessment_outdated %in% TRUE))) |>
  mutate(dd_pct = pct(data_deficient, species))
save_t(t10, "T10_assessment_gaps")
# v1.1: denominator = every species LISTED for the five countries (AmphibiaWeb
# file + your ASW/AWEB country lists), the same set the master uses (2,395);
# v1.0 used AmphibiaWeb alone (2,318), which overstated the gap share.
listed5 <- unique(c(bb$sci_name[bb$aw_iso2 != ""], readRDS(file.path(IN_DIR, "taxonomy_backbone_amphibians.rds"))$list_pairs$sci_name))
listed5 <- listed5[!is.na(listed5)]
num("5", "five-country species with NO usable IUCN map (all gap types)", sprintf("%d of %d (%s%%)", nrow(gap), length(listed5),
                                                                                 pct(nrow(gap), length(listed5))))
num("5", "five-country species never mapped by IUCN at all", sprintf("%d of %d (%s%%)",
    sum(grepl("^no IUCN map", gap$gap_type)), length(listed5), pct(sum(grepl("^no IUCN map", gap$gap_type)), length(listed5))))
num("5", "mapping gap by type", paste(names(table(gap$gap_type)), table(gap$gap_type), collapse = "; "))
num("5", "mapping gap by country", paste(names(table(unlist(strsplit(gap$countries, "; ")))),
                                          table(unlist(strsplit(gap$countries, "; "))), collapse = "; "))

#### 8. §6 — ENDEMIC AND RANGE-RESTRICTED ####
end_r <- pa_r |> filter(endemic %in% TRUE)
num("6.1", "country-endemic species predicted / confirmed", sprintf("%d / %d", nrow(end_r), sum(end_r$sci_name %in% pa_o)))
num("6.1", "country-endemics by country", paste(names(table(end_r$endemic_country)), table(end_r$endemic_country), collapse = "; "))
end5 <- spp |> filter(sci_name %in% pres$sci_name[pres$layer == "country"], endemic %in% TRUE)
num("6.1", "country-endemics across five countries (share in NCI areas)", sprintf("%d (%s%%)", nrow(end5), pct(nrow(end_r), nrow(end5))))
t11 <- pres_r |> filter(sci_name %in% end_r$sci_name) |> count(area_code, name = "endemics") |>
  left_join(area_info |> select(area_code, name, country), by = "area_code") |>
  left_join(r_rich |> select(area_code, species), by = "area_code") |>
  arrange(desc(endemics)) |> slice_head(n = 10) |> select(nci_area = name, country, species, endemics)
save_t(t11, "T11_endemic_areas")

u <- thr$used %in% TRUE | thr$used %in% "TRUE"
num("6.2", "range-restriction threshold (km2) and rule", sprintf("%s; %s", format(thr$threshold_used_km2[u][1], big.mark = ","), thr$rule[u][1]))
num("6.2", "first quartile of range size, five countries (km2)", format(thr$q25_km2[u][1], big.mark = ","))
num("6.2", "range-restricted species predicted / confirmed", sprintf("%d / %d", nrow(rr_r), sum(rr_r$sci_name %in% pa_o)))
t12 <- bind_rows(rr_r |> count(group, name = "species") |> mutate(pct = pct(species, sum(species))) |> arrange(desc(species)),
                 rr_r |> count(group = paste("  family:", family), name = "species") |> arrange(desc(species)) |> slice_head(n = 6) |>
                   mutate(pct = pct(species, nrow(rr_r))),
                 rr_r |> count(group = paste("  genus:", sub(" .*", "", sci_name)), name = "species") |> arrange(desc(species)) |>
                   slice_head(n = 6) |> mutate(pct = pct(species, nrow(rr_r))))
save_t(t12, "T12_range_restricted")
rr_all <- area_info |> select(area_code, name, country) |>
  left_join(pres_r |> filter(sci_name %in% rr_r$sci_name) |> count(area_code, name = "range_restricted"), by = "area_code") |>
  mutate(range_restricted = coalesce(range_restricted, 0L))
num("6.2", "reserves with >= 1 range-restricted species", sum(rr_all$range_restricted > 0))
num("6.2", "median range-restricted per reserve (reserves with >= 1)", median(rr_all$range_restricted[rr_all$range_restricted > 0]))
save_t(rr_all |> arrange(desc(range_restricted)) |> slice_head(n = 12) |>
         left_join(mets |> filter(layer == LAYER) |> select(area_code, range_rarity), by = "area_code"), "T12b_rr_areas")

world_fam <- as.data.frame(table(family = bb$family), responseName = "world")
t13 <- pa_r |> count(family, name = "in_nci_areas") |> left_join(world_fam, by = "family") |>
  mutate(pct = pct(in_nci_areas, world, 1)) |> filter(world >= 3) |> arrange(desc(pct)) |> slice_head(n = 12)
save_t(t13, "T13_global_responsibility")
world_gen <- as.data.frame(table(genus = sub(" .*", "", bb$sci_name)), responseName = "world")
t13b <- pa_r |> mutate(genus = sub(" .*", "", sci_name)) |> count(genus, name = "in_nci_areas") |>
  left_join(world_gen, by = "genus") |> mutate(pct = pct(in_nci_areas, world, 1)) |>
  filter(in_nci_areas >= 5) |> arrange(desc(pct)) |> slice_head(n = 15)
save_t(t13b, "T13b_global_genera")
num("6.3", "share of the world's amphibians predicted in NCI areas", sprintf("%d of %d (%s%%)", nrow(pa_r), nrow(bb), pct(nrow(pa_r), nrow(bb), 1)))

#### 9. §7 — NCI IN CONTEXT ####
lay_sets <- function(l) { r <- unique(pres$sci_name[pres$layer == l & pres$basis == BASIS]); s <- spp[spp$sci_name %in% r, ]
  c(species = length(r), threatened = sum(s$category %in% THREATENED), possibly_extinct = sum(s$possibly_extinct %in% TRUE),
    endemic = sum(s$endemic %in% TRUE), range_restricted = sum(s$range_restricted %in% TRUE),
    confirmed = coalesce(otot$recorded[otot$layer == l][1], 0L)) }
ctx <- sapply(c("pa", "country", "wdpa", "kba"), lay_sets)
t14 <- data.frame(measure = rownames(ctx), NCI_PAs = ctx[, "pa"], five_countries = ctx[, "country"],
                  pct_of_five = pct(ctx[, "pa"], ctx[, "country"], 1), WDPA = ctx[, "wdpa"],
                  pct_of_WDPA = pct(ctx[, "pa"], ctx[, "wdpa"], 1), KBA = ctx[, "kba"])
save_t(t14, "T14_networks")
mean_rich <- mets |> filter(layer %in% c("pa", "wdpa", "kba")) |> group_by(layer) |>
  summarise(units = n(), median_species = round(median(richness)), mean_species = round(mean(richness)), .groups = "drop")
save_t(mean_rich, "T14b_species_per_unit")
num("7", "NCI share of five-country amphibian species", sprintf("%s%%", t14$pct_of_five[t14$measure == "species"]))
num("7", "median / mean species per unit: pa, wdpa, kba", paste(mean_rich$layer, mean_rich$median_species, mean_rich$mean_species, collapse = "; "))

#### 10. §8 — THREATS ####
sp_thr <- pa_r |> filter(!is.na(threat_codes), threat_codes != "") |> select(sci_name, threat_codes)
long_thr <- data.frame(sci_name = rep(sp_thr$sci_name, lengths(strsplit(sp_thr$threat_codes, ";\\s*"))),
                       code = trimws(unlist(strsplit(sp_thr$threat_codes, ";\\s*"))))
long_thr$l1 <- sub("_.*", "", long_thr$code)
long_thr$l2 <- sub("^([0-9]+_[0-9]+).*", "\\1", long_thr$code)
t15b <- long_thr |> distinct(sci_name, l1) |> count(l1, name = "species") |>
  mutate(threat = THREAT_L1[l1], pct_of_species_with_threats = pct(species, nrow(sp_thr))) |> arrange(desc(species))
spec <- bind_rows(lapply(names(THREAT_SPECIAL), function(k) { s <- unique(long_thr$sci_name[long_thr$code == k | long_thr$l2 == k])
  data.frame(l1 = k, species = length(s), threat = THREAT_SPECIAL[[k]], pct_of_species_with_threats = pct(length(s), nrow(sp_thr))) }))
bd <- data.frame(l1 = "Bd (text)", species = sum(pa_r$bd_named %in% TRUE),
                 threat = "Chytrid fungus named in the IUCN threat text", pct_of_species_with_threats = pct(sum(pa_r$bd_named %in% TRUE), nrow(sp_thr)))
save_t(bind_rows(t15b, spec, bd), "T15b_threats_overall")
num("8", "predicted species with IUCN threat information", sprintf("%d of %d", nrow(sp_thr), nrow(pa_r)))
area_thr <- pres_r |> inner_join(long_thr |> distinct(sci_name, l1), by = "sci_name", relationship = "many-to-many") |>
  count(area_code, l1, name = "species") |> group_by(area_code) |> slice_max(species, n = 1, with_ties = FALSE) |>
  ungroup() |> mutate(predominant = THREAT_L1[l1])
save_t(area_thr |> count(predominant, name = "areas") |> mutate(pct = pct(areas, n_areas)) |> arrange(desc(areas)), "T15_threats_by_area")
act <- pa_r |> filter(!is.na(conservation_actions), conservation_actions != "")
act_l <- trimws(unlist(strsplit(act$conservation_actions, ";")))
if (length(act_l)) num("8", "most cited conservation actions (species)",
                       paste(head(names(sort(table(act_l), decreasing = TRUE)), 5), head(sort(table(act_l), decreasing = TRUE), 5), collapse = "; "))

#### 11. NEW — new species, unmapped species, possibly extinct, chytrid ####
t16 <- pa_r |> filter(!is.na(year_described), year_described >= NEW_SPECIES_SINCE) |>
  select(sci_name, family, year_described, category, endemic, range_restricted) |>
  mutate(confirmed = sci_name %in% pa_o) |> arrange(desc(year_described))
save_t(t16, "T16_new_species")
num("NEW", sprintf("predicted species described since %d", NEW_SPECIES_SINCE), nrow(t16))
t17 <- data.frame(sci_name = setdiff(pa_o, pa_r$sci_name)) |>
  mutate(has_any_iucn_map = sci_name %in% spp$sci_name, year_described = bb$year_described[match(sci_name, bb$sci_name)],
         family = bb$family[match(sci_name, bb$sci_name)]) |>
  left_join(rec |> group_by(sci_name) |> summarise(records = n(), areas = n_distinct(area_code), .groups = "drop"), by = "sci_name") |>
  arrange(has_any_iucn_map, desc(year_described))
save_t(t17, "T17_confirmed_not_mapped")
num("NEW", "confirmed in NCI areas but with no IUCN map at all", sum(!t17$has_any_iucn_map))

# (v1.2: the possibly-extinct table T18 was removed — native, resident,
#  extant ranges only, your decision of 15 Oct 2026)
bd_sp <- pa_r$sci_name[pa_r$bd_named %in% TRUE]
t19 <- pres_r |> filter(sci_name %in% bd_sp) |> count(area_code, name = "species_with_chytrid_threat") |>
  left_join(area_info |> select(area_code, name, country), by = "area_code") |>
  arrange(desc(species_with_chytrid_threat)) |> slice_head(n = 15)
save_t(t19, "T19_chytrid_areas")
num("NEW", "predicted species with chytrid named as a threat / areas holding >= 1",
    sprintf("%d / %d of %d", length(bd_sp), n_distinct(pres_r$area_code[pres_r$sci_name %in% bd_sp]), n_areas))

#### 12. NUMBERS FILE ####
nums <- bind_rows(numbers)
data.table::fwrite(nums, file.path(OUT_DIR, "report_numbers.csv"))
message("\nKey numbers for the text:"); print(nums, row.names = FALSE)
message("\nDone. Tables in ", OUT_DIR)
