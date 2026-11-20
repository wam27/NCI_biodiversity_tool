#..............................................................................
#      NCI BIODIVERSITY ASSESSMENT — REPORT No. 04 (REPTILES): EXTRA TABLES
#                       build_report_extras_reptiles.R   (v1.0)
#..............................................................................
#
# WHAT THIS DOES (plain language)
#   Adds the analyses that the amphibian report (No. 05) has and the reptile
#   report did not, using ONLY outputs you already have (nothing spatial is
#   recomputed except reading the two range-restricted GeoTIFFs). ~1 minute.
#
#   NEW TABLES (Docs/Report_supp/Reptiles/report_tables/)
#   T18_threatened_not_seen.csv     threatened species recorded in NCI areas
#                                   but with NO dated record there since 2000,
#                                   and whether they were seen ELSEWHERE in the
#                                   five countries since 2000 (lost vs overlooked)
#   T19_survey_wanted_list.csv      threatened species the GARD maps place in
#                                   NCI areas that have NEVER been recorded in
#                                   any NCI area: the fieldwork "wanted list"
#   T19b_survey_priority_areas.csv  reserves ranked by how many predicted
#                                   threatened species are not yet recorded there
#   T20_elevation_bands.csv         predicted species by elevation band: share
#                                   threatened, range-restricted, decreasing
#   T21_rr_hotspots.csv             range-restricted map: hotspot cells (top 10%)
#                                   inside NCI areas against the baseline share
#   T21b_rr_by_country.csv          range-restricted species per country
#                                   (five countries) and per country in NCI areas
#   A1_annex_all_nci_areas.csv      one row per NCI area (all of them): headline numbers
#   M1_record_funnel.csv            Methods: GBIF records kept at each step
#   M3_country_decisions.csv        Methods: verdicts on out-of-country pairs
#   report_numbers_extra.csv        every number quoted from these tables
#
# RUN: after build_master_data_reptiles_v3.R, build_master_data_reptiles_occ_v1.R
#   (v1.6) and fig_reptiles_rr_map_v1.R. Edit only SECTION 0.
# PACKAGES: dplyr, data.table, sf, terra (arrow optional)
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
RR_DIR  <- "Docs/Report_supp/Reptiles/figures_rr/"
RDS_DIR <- "Data/RDS/"
OUT_DIR <- "Docs/Report_supp/Reptiles/report_tables/"
DECISIONS_FILE <- "Data/Lists/List of Reptiles/reptile_occ_country_review_decisions.csv"
BASIS       <- "gard"           # range basis for richness (GARD)
IBASIS      <- "iucn"           # 18 Nov 2026 FULL RULE: IUCN ranges for threatened, range-restricted, elevation-band threat
LAYER       <- "pa"
RECENT_YEAR <- 2000
THREATENED  <- c("CR", "EN", "VU")
ELEV_BANDS  <- c(-Inf, 500, 1500, 2500, 3500, Inf)      # same bands as the amphibian report
ELEV_LABELS <- c("Lowlands (< 500 m)", "Foothills (500-1,500 m)", "Montane (1,500-2,500 m)",
                 "Upper montane (2,500-3,500 m)", "Paramo / puna (> 3,500 m)")
HOTSPOT_QUANTILE <- 0.90        # hotspot = cells in the top 10% of overlap (as amphibians)
CRS_MAP <- "+proj=moll +lon_0=-80 +datum=WGS84 +units=m"   # the GeoTIFFs' projection
ISO_NAME <- c(EC = "Ecuador", PE = "Peru", CO = "Colombia", BO = "Bolivia", MX = "Mexico")
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

#### 1. LOAD ####
read_tab <- function(dir, name, cols = NULL, must = TRUE) {
  pq <- file.path(dir, paste0(name, ".parquet")); cv <- file.path(dir, paste0(name, ".csv"))
  if (requireNamespace("arrow", quietly = TRUE) && file.exists(pq)) {
    x <- if (is.null(cols)) arrow::read_parquet(pq) else arrow::read_parquet(pq, col_select = dplyr::all_of(cols))
    return(as.data.frame(x))
  }
  if (!file.exists(cv)) { if (must) stop("Missing: ", cv) else return(NULL) }
  as.data.frame(data.table::fread(cv, encoding = "UTF-8", select = cols, showProgress = FALSE))
}
spp   <- read_tab(IN_DIR, "rept_spp_master")
for (cl in intersect(c("category", "family", "family_report", "order", "threat_codes", "population_trend"), names(spp)))
  spp[[cl]] <- as.character(spp[[cl]])
pres  <- read_tab(IN_DIR, "reptile_species_by_area_long")
mets  <- read_tab(IN_DIR, "rept_metrics_combined")
rec_all <- read_tab(OCC_DIR, "occ_records_in_areas", c("layer", "area_code", "sci_name", "year"))
rec   <- rec_all[rec_all$layer == LAYER, ]
ctry_rec <- rec_all[rec_all$layer == "country", ]
rm(rec_all)
adeq  <- read_tab(OCC_DIR, "occ_adequacy_area_by_group")
ometr <- read_tab(OCC_DIR, "occ_metrics_by_area")
funnel <- read_tab(OCC_DIR, "occ_filter_funnel")
rr_area <- if (file.exists(file.path(RR_DIR, "rr_by_nci_area.csv")))
  as.data.frame(fread(file.path(RR_DIR, "rr_by_nci_area.csv"), encoding = "UTF-8")) else NULL

save_t <- function(df, name) { fwrite(as.data.frame(df), file.path(OUT_DIR, paste0(name, ".csv")))
  message(sprintf("  wrote %-32s (%d rows)", name, nrow(df))) }
numbers <- list()
num <- function(section, item, value) numbers[[length(numbers) + 1]] <<- data.frame(section = section, item = item, value = as.character(value))
pct <- function(a, b, d = 0) { out <- round(100 * a / b, d); out[!(rep_len(b, length(out)) > 0)] <- NA; out }

SMALL <- c("de", "del", "la", "las", "los", "el", "y", "e")
title_es <- function(x) vapply(strsplit(tolower(x), " "), function(w)
  paste(ifelse(seq_along(w) > 1 & w %in% SMALL, w, paste0(toupper(substr(w, 1, 1)), substring(w, 2))), collapse = " "), "")
fix_nm <- function(x) { x <- gsub("^Acus Provincial [Dd]e ", "ACUS Provincial de ", x)
  x <- gsub("^Acus ", "ACUS ", x); gsub("^Acmus ", "ACMUS ", x) }
areas <- mets |> filter(layer == LAYER) |> distinct(area_code, .keep_all = TRUE) |>
  transmute(area_code, nci_area = fix_nm(title_es(norm_name)), area_km2 = round(area_sqkm, 1)) |>
  left_join(pres |> filter(layer == LAYER) |> distinct(area_code, area_country), by = "area_code") |>
  mutate(country = unname(ISO_NAME[area_country]))
nm_of <- function(codes) areas$nci_area[match(codes, areas$area_code)]
pres_r <- pres |> filter(layer == LAYER, basis == BASIS)       # GARD
pres_i <- pres |> filter(layer == LAYER, basis == IBASIS)      # IUCN ranges
thr_pred <- spp |> filter(sci_name %in% pres_i$sci_name, category %in% THREATENED)   # threatened: IUCN range touches an NCI area
# last year each species was recorded ANYWHERE in the five countries
yr_max <- function(y) { y <- y[!is.na(y)]; if (length(y)) max(y) else NA_integer_ }
country_seen <- as.data.table(ctry_rec)[, .(last_year_5c = yr_max(year), records_5c = .N,
                                            records_since_2000_5c = sum(year >= RECENT_YEAR, na.rm = TRUE)), by = sci_name]

#### 2. T18 — THREATENED SPECIES NOT SEEN IN NCI AREAS SINCE 2000 ####
# "Lost or overlooked?" A species with no recent record in NCI areas but
# recent records elsewhere was probably just not searched for; one with no
# recent record anywhere needs a closer look.
last_pa <- as.data.table(rec)[, .(records = .N, last_year = yr_max(year), n_areas = uniqueN(area_code),
                                  areas = paste(sort(unique(nm_of(area_code))), collapse = "; ")), by = sci_name]
t18 <- as.data.frame(last_pa) |>
  left_join(spp |> select(sci_name, family = family_report, category, endemic, range_restricted), by = "sci_name") |>
  filter(category %in% THREATENED, is.na(last_year) | last_year < RECENT_YEAR) |>
  left_join(as.data.frame(country_seen), by = "sci_name") |>
  mutate(status = case_when(!is.na(last_year_5c) & last_year_5c >= RECENT_YEAR ~ "Overlooked: seen elsewhere since 2000",
                            is.na(last_year) & is.na(last_year_5c) ~ "No dated record anywhere",
                            TRUE ~ "Not seen anywhere in the five countries since 2000"),
         last_year = ifelse(is.na(last_year), "no date", as.character(last_year))) |>
  arrange(match(category, THREATENED), status, last_year) |>
  select(sci_name, family, category, last_year_in_nci = last_year, records_in_nci = records, n_areas, areas,
         last_year_anywhere_5c = last_year_5c, status, endemic, range_restricted)
save_t(t18, "T18_threatened_not_seen")
num("4.4", sprintf("threatened species recorded in NCI areas, none dated there since %d", RECENT_YEAR), nrow(t18))
for (s in unique(t18$status)) num("4.4", paste("  ...", s), sum(t18$status == s))

#### 3. T19 — THE FIELDWORK "WANTED LIST" ####
recorded_any <- unique(rec$sci_name)
t19 <- thr_pred |> filter(!sci_name %in% recorded_any) |>
  left_join(pres_i |> group_by(sci_name) |> summarise(n_nci_areas = n_distinct(area_code),
            nci_areas = paste(head(sort(unique(nm_of(area_code))), 6), collapse = "; "), .groups = "drop"), by = "sci_name") |>
  left_join(as.data.frame(country_seen), by = "sci_name") |>
  transmute(sci_name, family = family_report, category, endemic, range_restricted,
            n_nci_areas, nci_areas_first6 = nci_areas, last_year_anywhere_5c = last_year_5c,
            records_since_2000_5c = coalesce(records_since_2000_5c, 0L),
            note = case_when(is.na(last_year_5c) & is.na(records_5c) ~ "no GBIF record in the five countries at all",
                             is.na(last_year_5c) ~ "records in the five countries, none dated",
                             last_year_5c < RECENT_YEAR ~ "last seen anywhere before 2000",
                             TRUE ~ "seen elsewhere since 2000")) |>
  arrange(match(category, THREATENED), desc(n_nci_areas))
save_t(t19, "T19_survey_wanted_list")
num("4.4", "predicted threatened species never recorded in any NCI area (wanted list)",
    sprintf("%d of %d", nrow(t19), nrow(thr_pred)))
for (s in unique(t19$note)) num("4.4", paste("  ...", s), sum(t19$note == s))

ad_pa <- adeq |> filter(layer == LAYER) |> group_by(area_code) |>
  summarise(groups_adequate = sum(adequacy == "adequate"), .groups = "drop")
wanted_area <- pres_i |> filter(sci_name %in% thr_pred$sci_name) |> distinct(area_code, sci_name) |>
  mutate(recorded_here = paste(area_code, sci_name) %in% paste(rec$area_code, rec$sci_name)) |>
  group_by(area_code) |> summarise(threatened_predicted = n(), threatened_confirmed = sum(recorded_here),
                                   threatened_not_yet_found = sum(!recorded_here), .groups = "drop")
t19b <- areas |> select(area_code, nci_area, country, area_km2) |> inner_join(wanted_area, by = "area_code") |>
  left_join(as.data.frame(rec) |> count(area_code, name = "records"), by = "area_code") |>
  left_join(ad_pa, by = "area_code") |>
  mutate(records = coalesce(records, 0L), groups_adequate = coalesce(groups_adequate, 0L)) |>
  arrange(desc(threatened_not_yet_found), desc(threatened_predicted))
save_t(t19b, "T19b_survey_priority_areas")
num("4.4", "reserves where >= 8 predicted threatened species have never been recorded", sum(t19b$threatened_not_yet_found >= 8))
num("4.4", "reserves where >= 5 predicted threatened species have never been recorded", sum(t19b$threatened_not_yet_found >= 5))

#### 4. T20 — ELEVATION BANDS ####
pa_spp <- spp |> filter(sci_name %in% pres_i$sci_name) |>      # IUCN ranges (Red List metrics by band)
  mutate(elev_mid = ifelse(!is.na(elev_min) & !is.na(elev_max), (elev_min + elev_max) / 2, coalesce(elev_min, elev_max)),
         band = cut(elev_mid, ELEV_BANDS, labels = ELEV_LABELS, right = FALSE))
t20 <- pa_spp |> mutate(band = ifelse(is.na(band), "No elevation data", as.character(band))) |>
  group_by(band) |>
  summarise(species = n(), assessed = sum(!is.na(category) & !category %in% c("NE", "DD")),
            threatened = sum(category %in% THREATENED), range_restricted = sum(range_restricted %in% TRUE),
            decreasing = sum(population_trend %in% "Decreasing"), .groups = "drop") |>
  mutate(pct_threatened_of_assessed = pct(threatened, assessed), pct_range_restricted = pct(range_restricted, species),
         band = factor(band, levels = c(ELEV_LABELS, "No elevation data"))) |>
  arrange(band)
save_t(t20, "T20_elevation_bands")
for (i in seq_len(nrow(t20)))
  num("4.2", paste("elevation band:", t20$band[i]),
      sprintf("%d species; %d of %d assessed threatened (%s%%); %s%% range-restricted", t20$species[i], t20$threatened[i],
              t20$assessed[i], t20$pct_threatened_of_assessed[i], t20$pct_range_restricted[i]))

#### 5. T21 — RANGE-RESTRICTED HOTSPOTS INSIDE NCI AREAS ####
# A share means little without its baseline: if NCI areas hold 12% of the
# hotspot cells but only 4% of all cells with any range-restricted species,
# hotspots are 3x over-represented in NCI areas. NCI cells are those its
# polygons touch (touches = TRUE, as the map script), a small upward bias that
# affects numerator and baseline alike.
t21 <- NULL
if (requireNamespace("terra", quietly = TRUE)) {
  pa_m <- sf::st_transform(sf::st_make_valid(readRDS(file.path(RDS_DIR, "pa_sf.rds"))), CRS_MAP)
  ctry_m <- sf::st_transform(sf::st_make_valid(readRDS(file.path(RDS_DIR, "countries_sf.rds"))), CRS_MAP)
  for (v in c("nci", "five_countries")) {
    f <- list.files(RR_DIR, pattern = sprintf("^rr_richness_%s_1km\\.tif$", v), full.names = TRUE)
    if (!length(f)) { message("  (no 1-km GeoTIFF for ", v, ": skipped)"); next }
    ras <- terra::rast(f[1])
    pa_r <- terra::rasterize(terra::vect(pa_m), ras, field = 1, background = NA, touches = TRUE)
    land <- terra::rasterize(terra::vect(ctry_m), ras, field = 1, background = NA, touches = FALSE)
    vals <- terra::values(ras, mat = FALSE); inpa <- !is.na(terra::values(pa_r, mat = FALSE))
    island <- !is.na(terra::values(land, mat = FALSE))
    cov <- !is.na(vals) & vals > 0
    hot_cut <- unname(quantile(vals[cov], HOTSPOT_QUANTILE))
    hot <- cov & vals >= hot_cut
    t21 <- rbind(t21, data.frame(version = v,
      cells_covered = sum(cov), cells_covered_in_nci = sum(cov & inpa),
      hotspot_min_species = hot_cut, hotspot_cells = sum(hot), hotspot_cells_in_nci = sum(hot & inpa),
      pct_hotspot_in_nci = round(100 * sum(hot & inpa) / sum(hot), 1),
      pct_baseline_in_nci = round(100 * sum(cov & inpa) / sum(cov), 1),
      over_representation = round((sum(hot & inpa) / sum(hot)) / (sum(cov & inpa) / sum(cov)), 2),
      nci_share_of_land_pct = round(100 * sum(inpa & island) / sum(island), 2),
      pct_land_with_rr = round(100 * sum(cov & island) / sum(island), 1)))
  }
  if (!is.null(t21)) {
    save_t(t21, "T21_rr_hotspots")
    for (i in seq_len(nrow(t21))) num("9", sprintf("[%s] hotspots (>= %s species) inside NCI areas vs baseline", t21$version[i], t21$hotspot_min_species[i]),
      sprintf("%s%% of hotspot cells vs %s%% of all covered cells: %sx; NCI = %s%% of the land", t21$pct_hotspot_in_nci[i],
              t21$pct_baseline_in_nci[i], t21$over_representation[i], t21$nci_share_of_land_pct[i]))
  }
} else message("  (package terra not installed: T21 skipped)")

#### 6. T21b — RANGE-RESTRICTED SPECIES PER COUNTRY ####
rr_set <- spp$sci_name[spp$range_restricted %in% TRUE]
t21b <- pres |> filter(basis == IBASIS, sci_name %in% rr_set, layer %in% c("country", LAYER)) |>
  distinct(layer, area_country, sci_name) |> count(layer, area_country, name = "n") |>
  mutate(country = unname(ISO_NAME[area_country]))
t21b <- merge(t21b[t21b$layer == "country", c("country", "n")], t21b[t21b$layer == LAYER, c("country", "n")],
              by = "country", all = TRUE, suffixes = c("_five_countries", "_in_nci_areas"))
t21b[is.na(t21b)] <- 0
t21b <- t21b[order(-t21b$n_five_countries), ]
save_t(t21b, "T21b_rr_by_country")
num("9", "range-restricted species per country (five countries / in NCI areas)",
    paste(sprintf("%s %d / %d", t21b$country, t21b$n_five_countries, t21b$n_in_nci_areas), collapse = "; "))

#### 7. A1 — ANNEX: ONE ROW PER NCI AREA ####
gard_rich <- pres_r |> distinct(area_code, sci_name) |> count(area_code, name = "species_predicted_gard")
m_pa <- mets |> filter(layer == LAYER) |> distinct(area_code, .keep_all = TRUE)
o_pa <- ometr |> filter(layer == LAYER) |>
  select(area_code, species_recorded = n_recorded, predicted_and_recorded = n_both, recovery, records = n_records,
         year_last_record = year_last, pct_inaturalist, pct_specimens, groups_adequate = n_groups_adequate)
a1 <- areas |> select(area_code, nci_area, country, area_km2) |>
  left_join(gard_rich, by = "area_code") |>
  left_join(m_pa |> select(area_code, threatened = n_threatened, cr = n_cr, en = n_en, vu = n_vu,
                           data_deficient = n_dd, endemic = n_endemic, range_restricted = n_range_restricted, wege),
            by = "area_code") |>
  left_join(o_pa, by = "area_code") |>
  mutate(across(c(species_predicted_gard, species_recorded, predicted_and_recorded, records, groups_adequate),
                ~ coalesce(as.integer(.x), 0L)), wege = round(wege, 3))
if (!is.null(rr_area)) a1 <- a1 |> left_join(rr_area |> select(area_code, rr_max_overlap_1km = max_overlap), by = "area_code")
a1 <- a1 |> left_join(t19b |> select(area_code, threatened_not_yet_found), by = "area_code") |>
  mutate(threatened_not_yet_found = coalesce(threatened_not_yet_found, 0L)) |>
  arrange(country, desc(species_predicted_gard))
save_t(a1, "A1_annex_all_nci_areas")
num("A1", "note", "A1 (18 Nov 2026 full rule): species and endemic on GARD + IUCN-only species; threatened, range-restricted and WEGE on the IUCN ranges")

#### 8. METHODS TABLES ####
m1 <- funnel |> mutate(kept_pct_of_start = pct(records, records[1], 1), removed = c(0, -diff(records)))
save_t(m1, "M1_record_funnel")
num("M", "GBIF records: downloaded -> used", sprintf("%s -> %s (%s%%)", format(funnel$records[1], big.mark = ","),
    format(tail(funnel$records, 1), big.mark = ","), pct(tail(funnel$records, 1), funnel$records[1], 1)))
for (i in seq_len(nrow(funnel))) num("M", paste("funnel:", funnel$step[i]), format(funnel$records[i], big.mark = ","))
if (file.exists(DECISIONS_FILE)) {
  dec <- as.data.frame(fread(DECISIONS_FILE, encoding = "UTF-8"))
  dec$decision <- tolower(trimws(dec$decision))
  m3 <- dec |> count(decision, name = "species_country_pairs") |> arrange(desc(species_country_pairs))
  save_t(m3, "M3_country_decisions")
  num("M", "out-of-country human-observation pairs reviewed (decision: pairs)",
      paste(sprintf("%s %d", m3$decision, m3$species_country_pairs), collapse = "; "))
}

#### 9. NUMBERS FILE ####
nums <- bind_rows(numbers)
fwrite(nums, file.path(OUT_DIR, "report_numbers_extra.csv"))
message("\nKey numbers (extra):"); print(nums, row.names = FALSE)
message("\nDone. Tables in ", OUT_DIR)
