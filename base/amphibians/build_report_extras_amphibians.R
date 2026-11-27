#..............................................................................
#     NCI BIODIVERSITY ASSESSMENT — REPORT No. 05 (AMPHIBIANS): EXTRA TABLES
#                      build_report_extras_amphibians.R
#..............................................................................
#
# WHAT THIS DOES
#   Fills the gaps left after build_report_tables_amphibians.R (T01-T19) and
#   the figure scripts. Everything here is read from outputs you already
#   have; nothing spatial is recomputed. About 1 minute.
#
#   NEW TABLES (Docs/Report_supp/Amphibians/report_tables/)
#   T20_threatened_not_seen.csv     threatened species recorded in NCI areas
#                                   but with NO dated record there since 2000,
#                                   and whether they were seen ELSEWHERE in the
#                                   five countries since 2000 (lost vs overlooked)
#   T21_survey_wanted_list.csv      threatened species the maps place in NCI
#                                   areas that have NEVER been recorded there:
#                                   the fieldwork "wanted list"
#   T21b_survey_priority_areas.csv  reserves ranked by how many such species
#                                   they should hold and how well they are surveyed
#   T22_rediscovery_candidates.csv  species IUCN maps only as POSSIBLY EXTINCT
#                                   (or uncertain) that have GBIF records since
#                                   2000 — verify with the collections
#   T23_elevation_bands.csv         predicted species by elevation band: share
#                                   threatened, chytrid-named, range-restricted
#   T24_climate_threat.csv          species with climate change named as a
#                                   threat (IUCN 11.x), by group
#   A1_annex_all_nci_areas.csv      one row per NCI area (all of them): every
#                                   headline number, for the report annex
#   M1_record_funnel.csv            Methods: GBIF records kept at each step
#   M2_name_corrections.csv         Methods: names corrected (v1.2 rules)
#   M3_country_decisions.csv        Methods: verdicts on out-of-country pairs
#   report_numbers_extra.csv        every number quoted from these tables,
#                                   plus the range-restricted map numbers
#
# RUN: after the master, occurrence and figure scripts. Edit only SECTION 0.
# PACKAGES: dplyr, data.table (arrow optional); foreign for T22 categories.
#..............................................................................

library(dplyr)
library(data.table)

#### 0. SETTINGS ####
if (!exists("PROJECT_DIR") || !file.exists(file.path(PROJECT_DIR, "Data/RDS/pa_sf.rds"))) PROJECT_DIR <- "Z:/NCI_2026/"   # ignore a PROJECT_DIR left over from another script
setwd(PROJECT_DIR)
IN_DIR  <- "Data/Lists/List of Amphibians/output_v1/"
OCC_DIR <- "Data/Occurrences/AMPHIBIANS_GBIF/output/"
RR_DIR  <- "Docs/Report_supp/Amphibians/figures_rr/"
OUT_DIR <- "Docs/Report_supp/Amphibians/report_tables/"
DECISIONS_FILE <- "Data/Lists/List of Amphibians/amphibian_occ_country_review_decisions.csv"
if (!exists("IUCN_RANGE_DIR")) IUCN_RANGE_DIR <- "C:/AMPHIBIANS_IUCN/"   # only the .dbf files are read (for T22 categories); fine if missing
BASIS       <- "iucn"
LAYER       <- "pa"
RECENT_YEAR <- 2000
THREATENED  <- c("CR", "EN", "VU")
ELEV_BANDS  <- c(-Inf, 500, 1500, 2500, 3500, Inf)
ELEV_LABELS <- c("Lowlands (< 500 m)", "Foothills (500-1,500 m)", "Montane (1,500-2,500 m)",
                 "Upper montane (2,500-3,500 m)", "Paramo / puna (> 3,500 m)")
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
spp   <- read_tab(IN_DIR, "amph_spp_master")
for (cl in intersect(c("category", "family", "order", "threat_codes", "population_trend"), names(spp)))
  spp[[cl]] <- as.character(spp[[cl]])
pres  <- read_tab(IN_DIR, "amphibian_species_by_area_long")
mets  <- read_tab(IN_DIR, "amph_metrics_iucn")
gap   <- read_tab(IN_DIR, "aw_species_without_range_map")
xw    <- read_tab(IN_DIR, "amphibian_taxonomy_reconciliation", must = FALSE)
rec   <- read_tab(OCC_DIR, "occ_records_in_areas", c("layer", "area_code", "sci_name", "year"))
rec   <- rec[rec$layer == LAYER, ]
sbl   <- read_tab(OCC_DIR, "occ_species_by_layer")
adeq  <- read_tab(OCC_DIR, "occ_adequacy_area_by_group")
ometr <- read_tab(OCC_DIR, "occ_metrics_by_area")
funnel <- read_tab(OCC_DIR, "occ_filter_funnel")
nchg  <- read_tab(OCC_DIR, "occ_name_changes", must = FALSE)
rr_area <- if (file.exists(file.path(RR_DIR, "rr_by_nci_area.csv")))
  as.data.frame(fread(file.path(RR_DIR, "rr_by_nci_area.csv"), encoding = "UTF-8")) else NULL
rr_nums <- if (file.exists(file.path(RR_DIR, "rr_map_numbers.csv")))
  as.data.frame(fread(file.path(RR_DIR, "rr_map_numbers.csv"), encoding = "UTF-8")) else NULL

save_t <- function(df, name) { fwrite(as.data.frame(df), file.path(OUT_DIR, paste0(name, ".csv")))
  message(sprintf("  wrote %-32s (%d rows)", name, nrow(df))) }
numbers <- list()
num <- function(section, item, value) numbers[[length(numbers) + 1]] <<- data.frame(section = section, item = item, value = as.character(value))
pct <- function(a, b, d = 0) ifelse(b > 0, round(100 * a / b, d), NA)

SMALL <- c("de", "del", "la", "las", "los", "el", "y", "e")
title_es <- function(x) vapply(strsplit(tolower(x), " "), function(w)
  paste(ifelse(seq_along(w) > 1 & w %in% SMALL, w, paste0(toupper(substr(w, 1, 1)), substring(w, 2))), collapse = " "), "")
areas <- mets |> filter(layer == LAYER) |> distinct(area_code, .keep_all = TRUE) |>
  transmute(area_code, nci_area = title_es(norm_name), area_km2 = round(area_sqkm, 1)) |>
  left_join(pres |> filter(layer == LAYER) |> distinct(area_code, area_country), by = "area_code") |>
  mutate(country = unname(ISO_NAME[area_country]))
nm_of <- function(codes) areas$nci_area[match(codes, areas$area_code)]
grp_of <- function(order) case_when(order == "Caudata" ~ "Salamanders", order == "Gymnophiona" ~ "Caecilians", TRUE ~ "Frogs & toads")
spp$group <- grp_of(spp$order)
pres_r <- pres |> filter(layer == LAYER, basis == BASIS)
thr_pred <- spp |> filter(sci_name %in% pres_r$sci_name, category %in% THREATENED)
country_seen <- sbl |> filter(layer == "country") |> group_by(sci_name) |>
  summarise(last_year_5c = suppressWarnings(max(year_last, na.rm = TRUE)),
            records_since_2000_5c = sum(n_records_since_2000, na.rm = TRUE), records_5c = sum(n_records), .groups = "drop") |>
  mutate(last_year_5c = ifelse(is.finite(last_year_5c), last_year_5c, NA))

#### 2. T20 — THREATENED SPECIES NOT SEEN IN NCI AREAS SINCE 2000 ####
# "Lost or overlooked?" A species with no recent record in NCI areas but
# recent records elsewhere was probably just not searched for; one with no
# recent record anywhere may be declining (many Andean Atelopus, chytrid).
last_pa <- rec |> group_by(sci_name) |>
  summarise(records = n(), last_year = suppressWarnings(max(year, na.rm = TRUE)),
            areas = paste(sort(unique(nm_of(area_code))), collapse = "; "), n_areas = n_distinct(area_code), .groups = "drop") |>
  mutate(last_year = ifelse(is.finite(last_year), last_year, NA))
t20 <- last_pa |> left_join(spp |> select(sci_name, family, category, endemic, range_restricted, bd_named), by = "sci_name") |>
  filter(category %in% THREATENED, is.na(last_year) | last_year < RECENT_YEAR) |>
  left_join(country_seen, by = "sci_name") |>
  mutate(status = case_when(!is.na(last_year_5c) & last_year_5c >= RECENT_YEAR ~ "Overlooked: seen elsewhere since 2000",
                            is.na(last_year) & is.na(last_year_5c) ~ "No dated record anywhere",
                            TRUE ~ "Not seen anywhere in the five countries since 2000"),
         last_year = ifelse(is.na(last_year), "no date", as.character(last_year))) |>
  arrange(match(category, THREATENED), status, last_year) |>
  select(sci_name, family, category, last_year_in_nci = last_year, records_in_nci = records, n_areas, areas,
         last_year_anywhere_5c = last_year_5c, status, chytrid_named = bd_named, endemic, range_restricted)
save_t(t20, "T20_threatened_not_seen")
num("4.3", sprintf("threatened species recorded in NCI areas, none dated there since %d", RECENT_YEAR), nrow(t20))
for (s in unique(t20$status)) num("4.3", paste("  ...", s), sum(t20$status == s))

#### 3. T21 — THE FIELDWORK "WANTED LIST" ####
recorded_any <- unique(rec$sci_name)
t21 <- thr_pred |> filter(!sci_name %in% recorded_any) |>
  left_join(pres_r |> group_by(sci_name) |> summarise(n_nci_areas = n_distinct(area_code),
            nci_areas = paste(head(sort(unique(nm_of(area_code))), 6), collapse = "; "), .groups = "drop"), by = "sci_name") |>
  left_join(country_seen, by = "sci_name") |>
  transmute(sci_name, family, group, category, endemic, range_restricted, chytrid_named = bd_named,
            n_nci_areas, nci_areas_first6 = nci_areas, last_year_anywhere_5c = last_year_5c,
            records_since_2000_5c = coalesce(records_since_2000_5c, 0L),
            note = case_when(is.na(last_year_5c) ~ "no GBIF record in the five countries at all",
                             last_year_5c < RECENT_YEAR ~ "last seen anywhere before 2000",
                             TRUE ~ "seen elsewhere since 2000")) |>
  arrange(match(category, THREATENED), desc(n_nci_areas))
save_t(t21, "T21_survey_wanted_list")
num("4.3", "predicted threatened species never recorded in NCI areas (wanted list)",
    sprintf("%d of %d", nrow(t21), nrow(thr_pred)))
for (s in unique(t21$note)) num("4.3", paste("  ...", s), sum(t21$note == s))

ad_pa <- adeq |> filter(layer == LAYER) |> group_by(area_code) |> summarise(groups_adequate = sum(adequacy == "adequate"), .groups = "drop")
wanted_area <- pres_r |> filter(sci_name %in% thr_pred$sci_name) |> distinct(area_code, sci_name) |>
  mutate(recorded_here = paste(area_code, sci_name) %in% paste(rec$area_code, rec$sci_name)) |>
  group_by(area_code) |> summarise(threatened_predicted = n(), threatened_confirmed = sum(recorded_here),
                                   threatened_not_yet_found = sum(!recorded_here), .groups = "drop")
t21b <- areas |> select(area_code, nci_area, country, area_km2) |> inner_join(wanted_area, by = "area_code") |>
  left_join(rec |> count(area_code, name = "records"), by = "area_code") |>
  left_join(ad_pa, by = "area_code") |>
  mutate(records = coalesce(records, 0L), groups_adequate = coalesce(groups_adequate, 0L),
         priority = case_when(threatened_not_yet_found >= 10 & groups_adequate == 0 ~ "High: many species, poorly surveyed",
                              threatened_not_yet_found >= 10 ~ "Medium: many species, partly surveyed",
                              threatened_not_yet_found >= 3 & records < 100 ~ "Medium: few records",
                              TRUE ~ "Lower")) |>
  arrange(desc(threatened_not_yet_found))
save_t(t21b, "T21b_survey_priority_areas")
num("4.3", "reserves where >= 10 predicted threatened species have never been recorded", sum(t21b$threatened_not_yet_found >= 10))

#### 4. T22 — REDISCOVERY CANDIDATES ####
# Species left OUT of the range analysis because IUCN maps them only as
# possibly extinct / uncertain (your decision: native, extant polygons only),
# but which have GBIF records since 2000. Each one needs checking with the
# collection that holds the specimens before anything is said in public.
pe <- gap |> filter(grepl("possibly extinct|uncertain", gap_type)) |>
  select(sci_name, countries, family, gap_type) |>
  left_join(country_seen, by = "sci_name") |>
  left_join(last_pa |> select(sci_name, last_year_in_nci = last_year, nci_areas = areas), by = "sci_name")
dbfs <- list.files(IUCN_RANGE_DIR, pattern = "^AMPHIBIANS.*\\.dbf$", full.names = TRUE, ignore.case = TRUE)
dbfs <- dbfs[!grepl("^\\._", basename(dbfs))]
if (length(dbfs) && requireNamespace("foreign", quietly = TRUE) && !is.null(xw)) {
  att <- rbindlist(lapply(dbfs, function(f) as.data.table(foreign::read.dbf(f, as.is = TRUE))[, .(sci_name, presence, category)]))
  att[, sci_name := xw$sci_name[match(sci_name, xw$source_name)]]
  att <- att[!is.na(sci_name), .(iucn_category = category[1], presence_codes = paste(sort(unique(presence)), collapse = ",")), by = sci_name]
  pe <- pe |> left_join(as.data.frame(att), by = "sci_name")
} else { pe$iucn_category <- NA_character_; pe$presence_codes <- NA_character_
  message("  (IUCN .dbf files not found in IUCN_RANGE_DIR: T22 is written without Red List categories)") }
t22 <- pe |> filter(!is.na(last_year_5c), last_year_5c >= RECENT_YEAR) |>
  arrange(desc(last_year_5c)) |>
  select(sci_name, family, iucn_category, presence_codes, countries, last_year_anywhere_5c = last_year_5c,
         records_since_2000_5c, last_year_in_nci, nci_areas, gap_type)
save_t(t22, "T22_rediscovery_candidates")
num("6", "species mapped by IUCN only as possibly extinct/uncertain, with GBIF records since 2000", nrow(t22))
num("6", "  ... of which recorded inside NCI areas since 2000",
    sum(suppressWarnings(as.numeric(t22$last_year_in_nci)) >= RECENT_YEAR, na.rm = TRUE))

#### 5. T23 — ELEVATION BANDS ####
pa_spp <- spp |> filter(sci_name %in% pres_r$sci_name) |>
  mutate(elev_mid = ifelse(!is.na(elev_min) & !is.na(elev_max), (elev_min + elev_max) / 2, coalesce(elev_min, elev_max)),
         band = cut(elev_mid, ELEV_BANDS, labels = ELEV_LABELS, right = FALSE))
t23 <- pa_spp |> mutate(band = ifelse(is.na(band), "No elevation data", as.character(band))) |>
  group_by(band) |>
  summarise(species = n(), assessed = sum(!is.na(category) & !category %in% c("NE", "DD")),
            threatened = sum(category %in% THREATENED), chytrid_named = sum(bd_named %in% TRUE),
            range_restricted = sum(range_restricted %in% TRUE), climate_named = sum(climate_threat %in% TRUE),
            decreasing = sum(population_trend %in% "Decreasing"), .groups = "drop") |>
  mutate(pct_threatened_of_assessed = pct(threatened, assessed), pct_chytrid = pct(chytrid_named, species),
         pct_range_restricted = pct(range_restricted, species),
         band = factor(band, levels = c(ELEV_LABELS, "No elevation data"))) |>
  arrange(band)
save_t(t23, "T23_elevation_bands")
top_band <- t23 |> filter(band != "No elevation data") |> slice_max(pct_threatened_of_assessed, n = 1, with_ties = FALSE)
num("4.2", "elevation band with the highest share of threatened species",
    sprintf("%s: %s%% of assessed species threatened", top_band$band, top_band$pct_threatened_of_assessed))
lo <- t23 |> filter(band == ELEV_LABELS[1])
num("4.2", "lowland share threatened (for contrast)", sprintf("%s%%", lo$pct_threatened_of_assessed))

#### 6. T24 — CLIMATE CHANGE ####
t24 <- pa_spp |> group_by(group) |>
  summarise(species = n(), climate_named = sum(climate_threat %in% TRUE),
            climate_and_threatened = sum(climate_threat %in% TRUE & category %in% THREATENED), .groups = "drop") |>
  mutate(pct_climate = pct(climate_named, species))
save_t(t24, "T24_climate_threat")
num("8", "predicted species with climate change named as a threat (IUCN 11)",
    sprintf("%d of %d (%s%%)", sum(t24$climate_named), sum(t24$species), pct(sum(t24$climate_named), sum(t24$species))))

#### 7. A1 — ANNEX: ONE ROW PER NCI AREA ####
m_pa <- mets |> filter(layer == LAYER) |> distinct(area_code, .keep_all = TRUE)
o_pa <- ometr |> filter(layer == LAYER) |>
  select(area_code, species_recorded = n_recorded, predicted_and_recorded = n_both, recovery, records = n_records,
         year_last_record = year_last, pct_inaturalist, pct_specimens, groups_adequate = n_groups_adequate)
a1 <- areas |> select(area_code, nci_area, country, area_km2) |>
  left_join(m_pa |> select(area_code, species_predicted = richness, threatened = n_threatened, cr = n_cr, en = n_en,
                           vu = n_vu, data_deficient = n_dd, endemic = n_endemic, range_restricted = n_range_restricted,
                           chytrid_named = n_bd_threat, climate_named = n_climate_threat, wege,
                           wege_top_species = any_of("wege_top_species")), by = "area_code") |>
  left_join(o_pa, by = "area_code") |>
  mutate(across(c(species_recorded, predicted_and_recorded, records, groups_adequate), ~ coalesce(as.integer(.x), 0L)),
         wege = round(wege, 3))
if (!is.null(rr_area)) a1 <- a1 |> left_join(rr_area |> select(area_code, rr_max_overlap_1km = max_overlap), by = "area_code")
a1 <- a1 |> left_join(t21b |> select(area_code, threatened_not_yet_found), by = "area_code") |>
  mutate(threatened_not_yet_found = coalesce(threatened_not_yet_found, 0L)) |>
  arrange(country, desc(species_predicted))
save_t(a1, "A1_annex_all_nci_areas")

#### 8. METHODS TABLES ####
m1 <- funnel |> mutate(kept_pct_of_start = pct(records, records[1], 1), removed = c(0, -diff(records)))
save_t(m1, "M1_record_funnel")
num("M", "GBIF records: downloaded -> used", sprintf("%s -> %s (%s%%)", format(funnel$records[1], big.mark = ","),
    format(tail(funnel$records, 1), big.mark = ","), pct(tail(funnel$records, 1), funnel$records[1], 1)))
if (!is.null(nchg)) {
  m2 <- nchg |> group_by(rule) |> summarise(records = sum(records), name_pairs = n(),
                                            examples = paste(head(unique(paste(gbif_name, "->", counted_as)), 3), collapse = " | "),
                                            .groups = "drop") |> arrange(desc(records))
  save_t(m2, "M2_name_corrections")
  num("M", "records whose species name was corrected or set aside (v1.2 rules)", format(sum(m2$records), big.mark = ","))
}
if (file.exists(DECISIONS_FILE)) {
  dec <- as.data.frame(fread(DECISIONS_FILE, encoding = "UTF-8"))
  m3 <- dec |> count(decision, verdict = if ("verdict" %in% names(dec)) verdict else NA, name = "species_country_pairs") |>
    arrange(decision, desc(species_country_pairs))
  save_t(m3, "M3_country_decisions")
  num("M", "out-of-country pairs reviewed against ASW 6.2 (keep_all / reject)",
      sprintf("%d / %d", sum(dec$decision == "keep_all"), sum(dec$decision == "reject")))
}

#### 9. RANGE-RESTRICTED MAP NUMBERS -> one place ####
if (!is.null(rr_nums)) for (i in seq_len(nrow(rr_nums)))
  num("6.2 map", paste0("[", rr_nums$version[i], "] ", rr_nums$item[i]), rr_nums$value[i])

#### 10. NUMBERS FILE ####
nums <- bind_rows(numbers)
fwrite(nums, file.path(OUT_DIR, "report_numbers_extra.csv"))
message("\nKey numbers (extra):"); print(nums, row.names = FALSE)
message("\nDone. Tables in ", OUT_DIR)
