#..............................................................................
#                NCI BIODIVERSITY DASHBOARD - AMPHIBIAN DATABASES
#                   export_amphibian_species_area_v5.R   (25 Nov 2026)
#..............................................................................
#
# WHAT THIS SCRIPT DOES (plain language)
#   Writes the two amphibian Excel databases in the common v5 layout shared by
#   the four groups (see nci_datasheets_common_v5.R):
#     Data/Exports/NCI_Amphibian_SpeciesByArea_Ranges_v5_2026.xlsx
#     Data/Exports/NCI_Amphibian_SpeciesByArea_Occurrences_v5_2026.xlsx
#     Data/Exports/NCI_Areas_Master_v5_2026.xlsx
#   It replaces the Python exporter of October (export_amphibian_species_area_v1.py):
#   all four groups are now written by R scripts that share one helper file.
#
# WHAT CHANGED FROM v1 (27 Oct)
#   * New layers (190 NCI areas, 57 projected 2030, 3,605 official protected
#     areas); IUCN ranges filtered to native and extant parts (presence 1,
#     origin 1), as Report No. 05; three detection groups (frogs & toads,
#     salamanders, caecilians).
#   * WEGE exactly as Farooq et al. (2020), x100; common column names; every
#     area listed; Yes/No; one area naming (Simon's review, Nov 2026).
#
# RUN ORDER: after build_master_data_amphibians_v1.R and
#   build_master_data_amphibians_occ_v1.R (the 22 Nov versions).
# HOW TO RUN: RStudio -> open -> check SECTION 0 -> Source. 1-3 minutes.
#   Packages: data.table, openxlsx, stringi, sf, arrow
#..............................................................................

#### 0. SETTINGS ####
if (!exists("PROJECT_DIR") || !file.exists(file.path(PROJECT_DIR, "Scripts/Git/NCI_biodiversity_tool/base/nci_datasheets_common_v5.R")))
  PROJECT_DIR <- "Z:/NCI_2026/"   # ignore a PROJECT_DIR left over from another script
setwd(PROJECT_DIR)
source("Scripts/Git/NCI_biodiversity_tool/base/nci_datasheets_common_v5.R")

IN_DIR  <- "Data/Lists/List of Amphibians/output_v1/"
OCC_DIR <- "Data/Occurrences/AMPHIBIANS_GBIF/output/"
RDS_DIR <- "Data/RDS/"
OUT_DIR <- "Data/Exports/"
RR_KM2  <- 10000
G <- list(group = "amphibian", kind = "ranges", rr_km2 = RR_KM2,
  rr_rule = "KBA rule: lowest quartile of the range sizes of the amphibians of the five countries, with the KBA floor of 10,000 km2 (Report No. 05).",
  taxonomy = "Species name following Amphibian Species of the World / AmphibiaWeb as reconciled in Report No. 05 (IUCN map names were matched to it).",
  range_source = "IUCN Red List range map, native and extant parts only (presence 1, origin 1)",
  endemic_rule = "Yes when the species lives in a single country and it is one of the five NCI countries (IUCN country list, completed with AmphibiaWeb and the share of the range map in one country).",
  rich_map = "the IUCN Red List range maps, native and extant parts",
  basis_note = "For amphibians the richness map IS the IUCN map, so both columns are always Yes.",
  record_word = "GBIF", records_note = "Unique GBIF records (gbifID).", years_note = "Year of the record as given in GBIF.")
GROUP_LBL <- c(`frogs & toads` = "Frogs & toads", salamanders = "Salamanders", caecilians = "Caecilians")
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
DS_INPUTS <- c(file.path(IN_DIR, c("amph_spp_master.parquet", "amphibian_species_by_area_long.parquet", "taxonomy_backbone_amphibians.rds")),
               file.path(OCC_DIR, c("occ_records_in_areas.parquet", "occ_metrics_by_area.parquet", "occ_adequacy_area_by_group.parquet")),
               file.path(RDS_DIR, DS_LAYER_FILE))

#### 1. LOAD ####
ds_say("Loading the amphibian pipeline outputs ...")
areas <- ds_areas(RDS_DIR)
spp   <- ds_read(file.path(IN_DIR, "amph_spp_master.parquet"))
pres  <- ds_read(file.path(IN_DIR, "amphibian_species_by_area_long.parquet"), c("layer", "basis", "area_code", "sci_name"))
bb    <- as.data.table(readRDS(file.path(IN_DIR, "taxonomy_backbone_amphibians.rds"))$bb)
rec   <- ds_read(file.path(OCC_DIR, "occ_records_in_areas.parquet"), c("layer", "area_code", "gbifID", "sci_name", "year", "rec_class"))
omet  <- ds_read(file.path(OCC_DIR, "occ_metrics_by_area.parquet"))
adq   <- ds_read(file.path(OCC_DIR, "occ_adequacy_area_by_group.parquet"))
for (x in c("pres", "rec", "omet", "adq")) assign(x, get(x)[, area_code := as.character(area_code)])
if (!"frogs & toads" %in% adq$group) stop("occ_adequacy_area_by_group has the old five groups: run build_master_data_amphibians_occ_v1.R (Nov 2026) first.", call. = FALSE)
unk <- setdiff(unique(c(pres$area_code, rec$area_code)), areas$area_code)
if (length(unk)) stop("Area codes not in the layer files (old layers?): ", paste(head(unk), collapse = ", "), call. = FALSE)

#### 2. SPECIES ATTRIBUTES ####
grp_of <- function(ord) fcase(ord %in% "Gymnophiona", "caecilians", ord %in% "Caudata", "salamanders", default = "frogs & toads")
spp <- spp[!(extinct %in% TRUE) & !(category %in% DS_EXTINCT)]
A <- spp[, .(sci_name, comm_name = ds_trim(common_name), family = ds_trim(family_report), order = ds_title_taxon(order),
             category, trend = population_trend, endemic = endemic %in% TRUE, endemic_to = unname(DS_ISO[endemic_country]),
             range_km2 = as.numeric(range_area_km2), rr = as.logical(range_restricted),
             pe = possibly_extinct %in% TRUE, bd = bd_named %in% TRUE,
             elev_min = suppressWarnings(as.numeric(elev_min)), elev_max = suppressWarnings(as.numeric(elev_max)),
             year_described, has_map = TRUE)]
A[, endemic_to := fifelse(endemic, endemic_to, NA_character_)]
nomap <- setdiff(unique(rec$sci_name), A$sci_name)
if (length(nomap)) {
  i <- match(nomap, bb$sci_name)
  A <- rbind(A, data.table(sci_name = nomap, comm_name = ds_trim(bb$common_name[i]), family = bb$family[i],
                           order = ds_title_taxon(bb$order[i]), category = "NE", trend = "Not assessed", endemic = NA, rr = NA,
                           pe = FALSE, bd = FALSE, year_described = bb$year_described[i], has_map = FALSE), fill = TRUE)
}
A[, group := unname(GROUP_LBL[grp_of(order)])]
A[, trend := fifelse(category == "NE", "Not assessed", fifelse(is.na(trend) | trend == "", "Unknown", trend))]
A <- ds_prep_attr(A)
EXTRA <- c(pe = "Possibly Extinct (CR-PE)", bd = "Chytrid Named as Threat")
rich <- unique(pres[basis == "iucn" & sci_name %in% A$sci_name, .(layer, area_code, sci_name)])

#### 3. RANGES WORKBOOK ####
ds_say("Ranges workbook ...")
sp_r <- sort(unique(rich$sci_name)); a <- A[match(sp_r, sci_name)]
spl_r <- data.table(`Scientific Name` = a$sci_name, `Common Name` = a$comm_name, Family = a$family, Order = a$order,
  `Detection Group` = a$group, `IUCN Category` = a$category, `Threat Status` = ds_threat_status(a$category),
  `Population Trend` = a$trend, `Country Endemic` = ds_yn(a$endemic), `Endemic to` = a$endemic_to,
  `Global Range Area (km2)` = signif(a$range_km2, 8), `Range-Restricted` = ds_yn(a$rr),
  `Possibly Extinct (CR-PE)` = ds_yn(a$pe), `Chytrid Named as Threat` = ds_yn(a$bd),
  `Elevation Min (m)` = a$elev_min, `Elevation Max (m)` = a$elev_max, `Year Described` = a$year_described)
sxa_r <- ds_sxa_ranges(rich, NULL, areas)
am_r  <- ds_area_metrics(rich, A, areas, EXTRA)
am_r  <- rbindlist(list(am_r, ds_layer_totals(rich, A, areas, EXTRA)), fill = TRUE)
ds_check(sxa_r, spl_r, am_r, areas, what = "Amphibians - Ranges")

#### 4. OCCURRENCES WORKBOOK ####
ds_say("Occurrences workbook ...")
pred_key <- rich[, paste(layer, area_code, sci_name)]
so <- rec[, .(records = uniqueN(gbifID), spec = uniqueN(gbifID[grepl("^specimen", rec_class)]),
              fy = ds_minyr(year), ly = ds_maxyr(year)), by = .(layer, area_code, sci_name)]
sxa_o <- merge(so[layer %in% DS_LONG_LAYERS], areas[, .(area_code, country, lo)], by = "area_code")
setorder(sxa_o, lo, area_code, sci_name)
sxa_o <- sxa_o[, .(`Area Code` = area_code, `Scientific Name` = sci_name, `Layer Type` = unname(DS_LAYER_LBL[layer]),
                   Country = country, Records = as.integer(records), `First Year` = fy, `Last Year` = ly,
                   `Predicted by Range Map` = ds_yn(paste(layer, area_code, sci_name) %chin% pred_key),
                   `Museum Specimens` = as.integer(spec))]
pa_pred <- unique(rich[layer == "pa", sci_name]); pa_rec <- unique(rec[layer == "pa", sci_name])
u_ctry <- rec[layer == "country", .(n = uniqueN(gbifID), ly = ds_maxyr(year)), by = sci_name]
u_pa   <- rec[layer == "pa", .(n = uniqueN(gbifID), ly = ds_maxyr(year)), by = sci_name]
sp_o <- sort(unique(c(u_ctry$sci_name, pa_pred))); a <- A[match(sp_o, sci_name)]
good <- adq[layer == "pa" & adequacy == "adequate", paste(area_code, group)]
pa_areas <- rich[layer == "pa", .(areas = list(area_code)), by = sci_name]
grp_key <- grp_of(a$order)
verdict <- vapply(seq_along(sp_o), function(i) {
  sp <- sp_o[i]
  if (!sp %in% pa_pred) return("")
  if (sp %in% pa_rec) return("recorded in NCI areas")
  if (sp %in% u_ctry$sci_name) return("recorded elsewhere, not yet in an NCI area")
  ar <- pa_areas[sci_name == sp, areas][[1]]
  if (any(paste(ar, grp_key[i]) %in% good)) return("never recorded although its group is well surveyed in one of its areas")
  "never recorded; its group is not well surveyed where it is predicted"
}, character(1))
spl_o <- data.table(`Scientific Name` = a$sci_name, `Common Name` = a$comm_name, Family = a$family, Order = a$order,
  `Detection Group` = a$group, `IUCN Category` = a$category,
  `Threat Status` = fifelse(a$has_map, ds_threat_status(a$category), "Not linked (no range map)"),
  `Population Trend` = a$trend, `Country Endemic` = ds_yn(a$endemic), `Endemic to` = a$endemic_to,
  `Global Range Area (km2)` = signif(a$range_km2, 8), `Range-Restricted` = ds_yn(a$rr),
  `IUCN Range Map` = ds_yn(a$has_map),
  `Records (five countries)` = fcoalesce(u_ctry$n[match(sp_o, u_ctry$sci_name)], 0L),
  `Last Year Recorded (five countries)` = u_ctry$ly[match(sp_o, u_ctry$sci_name)],
  `Records in NCI Protected Areas` = fcoalesce(u_pa$n[match(sp_o, u_pa$sci_name)], 0L),
  `Last Year Recorded in NCI Protected Areas` = u_pa$ly[match(sp_o, u_pa$sci_name)],
  `Status in NCI Protected Areas` = ds_status(sp_o, pa_pred, pa_rec),
  `Documentation Verdict` = verdict)

occ_long <- unique(rec[, .(layer, area_code, sci_name)])
am_o <- ds_area_metrics(occ_long, A, areas, EXTRA)
am_o[, `Species in IUCN Range Maps` := NULL]
both  <- merge(occ_long, rich, by = c("layer", "area_code", "sci_name"))[, .(n_both = .N), by = .(layer, area_code)]
npred <- rich[, .(n_pred = .N), by = .(layer, area_code)]
eff   <- rec[, .(records = uniqueN(gbifID), fy = ds_minyr(year), ly = ds_maxyr(year)), by = .(layer, area_code)]
add <- Reduce(function(x, y) merge(x, y, by = c("layer", "area_code"), all.x = TRUE),
              list(areas[, .(layer, area_code)], eff, omet[, .(layer, area_code, cells = n_cells, n_rec_check = n_species_recorded)], both, npred))
for (v in c("records", "cells", "n_both", "n_pred")) add[is.na(get(v)), (v) := 0L]
am_o <- merge(am_o, add, by.x = c("layer", "Area Code"), by.y = c("layer", "area_code"), sort = FALSE)
bad <- am_o[!is.na(n_rec_check) & n_rec_check != `Total Species`]
if (nrow(bad)) stop(nrow(bad), " areas differ from occ_metrics_by_area (species recorded), e.g. ", bad$`Area Code`[1], call. = FALSE)
am_o[, `:=`(Records = as.integer(records), `Occupied 1-km Cells` = as.integer(cells), `Effort Class` = ds_effort(records),
            `First Year` = fy, `Last Year` = ly, `Species Predicted (range map)` = as.integer(n_pred),
            `Species Recorded and Predicted` = as.integer(n_both),
            Precision = fifelse(`Total Species` > 0, round(n_both / pmax(`Total Species`, 1), 3), NA_real_),
            Recovery = fifelse(n_pred > 0, round(n_both / pmax(n_pred, 1), 3), NA_real_))]
am_o[, c("records", "cells", "fy", "ly", "n_both", "n_pred", "n_rec_check") := NULL]
am_o[, `Groups Adequately Surveyed` := 0L]
for (gk in names(GROUP_LBL)) {
  q <- adq[group == gk, .(layer, `Area Code` = area_code, obs = as.integer(n_species_obs), chao = round(as.numeric(chao2), 1),
                          comp = round(as.numeric(completeness), 2), cov = round(as.numeric(coverage), 2), adeq = adequacy)]
  am_o <- merge(am_o, q, by = c("layer", "Area Code"), all.x = TRUE, sort = FALSE)
  am_o[, `Groups Adequately Surveyed` := `Groups Adequately Surveyed` + (adeq %in% "adequate")]
  setnames(am_o, c("obs", "chao", "comp", "cov", "adeq"),
           paste(GROUP_LBL[[gk]], c("Observed", "Chao2 Estimate", "Completeness", "Coverage", "Adequacy"), sep = " | "))
}
am_o[, ord := match(`Area Code`, areas$area_code)]; setorder(am_o, ord); am_o[, ord := NULL]
tot_o <- ds_layer_totals(occ_long, A, areas, EXTRA, name_fun = function(ly, lbl)
  sub(" units\\)$", sprintf(" units, %d with records)", uniqueN(occ_long[layer == ly, area_code])), lbl))
tot_o[, `Species in IUCN Range Maps` := NULL]
tot_o[, `:=`(Records = NA_integer_, `Species Predicted (range map)` = NA_integer_, `Species Recorded and Predicted` = NA_integer_)]
for (i in seq_len(nrow(tot_o))) {
  code <- tot_o$`Area Code`[i]; lid <- names(DS_TOTAL_LBL)[vapply(DS_TOTAL_LBL, `[`, "", 1) == code]
  codes <- if (length(lid)) areas[layer == lid, area_code] else areas[layer == "pa" & country == tot_o$Country[i], area_code]
  if (!length(lid)) lid <- "pa"
  r_ <- rec[layer == lid & area_code %in% codes]; s_ <- unique(r_$sci_name); p_ <- unique(rich[layer == lid & area_code %in% codes, sci_name])
  set(tot_o, i, "Records", uniqueN(r_$gbifID))
  set(tot_o, i, "Species Predicted (range map)", length(p_))
  set(tot_o, i, "Species Recorded and Predicted", length(intersect(s_, p_)))
}
am_o <- rbindlist(list(am_o, tot_o), fill = TRUE)
ds_check(sxa_o, spl_o, am_o, areas, what = "Amphibians - Occurrences")

#### 5. WRITE ####
T_R <- "NCI Amphibian Conservation  |  Species Ranges (IUCN Red List, native and extant)"
T_O <- "NCI Amphibian Conservation  |  Occurrence Records (GBIF, cleaned as in Report No. 05)"
meta_extra <- rbind(
  c("Detection Group", "Survey group of the adequacy analysis: Frogs & toads (visual encounter and call surveys), Salamanders, Caecilians (burrowing; almost never recorded).", "Species List"),
  c("Possibly Extinct (CR-PE)", "Yes when IUCN tags the species Critically Endangered (Possibly Extinct).", "Species List, Area Metrics"),
  c("Chytrid Named as Threat", "Yes when the IUCN assessment names the chytrid fungus (Batrachochytrium) as a threat.", "Species List, Area Metrics"),
  c("Elevation Min / Max (m)", "Elevation limits from the IUCN assessment (blank when not given).", "Species List"),
  c("Year Described", "Year of scientific description.", "Species List"))
wb <- openxlsx::createWorkbook()
ds_add_sheet(wb, "Species x Area", paste0(T_R, "  |  Species x Area"), sxa_r)
ds_add_sheet(wb, "Species List", paste0(T_R, "  |  Species List"), spl_r, ds_numfmt)
ds_add_sheet(wb, "Area Metrics", paste0(T_R, "  |  Area Metrics  (last rows: Layer Total = unions of species)"), am_r, ds_numfmt)
ds_add_meta(wb, paste0(T_R, "  |  Column Descriptions"), ds_usage("ranges"), rbind(ds_core_meta(G), meta_extra,
  c("BASIS OF THE FILE", "IUCN Red List range maps of amphibians (native and extant parts) and IUCN assessments; names reconciled with Amphibian Species of the World / AmphibiaWeb. See Report No. 05, Methods.", "all")))
ds_save(wb, file.path(OUT_DIR, sprintf("NCI_Amphibian_SpeciesByArea_Ranges_%s_%s.xlsx", DS_VERSION, DS_YEAR)))

G$kind <- "occurrences"
wb <- openxlsx::createWorkbook()
ds_add_sheet(wb, "Species x Area", paste0(T_O, "  |  Species x Area (species RECORDED in each area)"), sxa_o)
ds_add_sheet(wb, "Species List", paste0(T_O, "  |  Species List (species recorded in the five countries + species predicted for the NCI Protected Areas)"), spl_o, ds_numfmt)
ds_add_sheet(wb, "Area Metrics", paste0(T_O, "  |  Area Metrics  (right-hand blocks: Chao2 and coverage by detection group; last rows: Layer Total)"), am_o, ds_numfmt)
ds_add_meta(wb, paste0(T_O, "  |  Column Descriptions"), ds_usage("occurrences"), rbind(ds_core_meta(G), meta_extra[1:3, ],
  c("Museum Specimens", "Records of the species in the area that are preserved specimens or material samples.", "Species x Area"),
  c("IUCN Range Map", "No for species recorded by GBIF that have no IUCN range map (no Red List link either: category NE, Threat Status 'Not linked').", "Species List"),
  c("Documentation Verdict", "For species predicted for the NCI Protected Areas: recorded in NCI areas / recorded elsewhere, not yet in an NCI area / never recorded although its group is well surveyed in one of its areas / never recorded; its group is not well surveyed where it is predicted.", "Species List"),
  c("Records / Occupied 1-km Cells / Effort Class", "Unique records inside the area; 1-km cells (Equal Earth projection) with records; effort class (none, 1-9, 10-99, 100-999, 1000+).", "Area Metrics"),
  c("Species Predicted (range map) / Species Recorded and Predicted / Precision / Recovery", "Species predicted by the IUCN maps; recorded and predicted; Precision = recorded and predicted / recorded; Recovery = recorded and predicted / predicted.", "Area Metrics"),
  c("Groups Adequately Surveyed and '<group> | ...' blocks", "Per detection group: species observed, Chao2 estimated richness (iNEXT 3.0), completeness (observed / Chao2), sample coverage, and Adequacy (adequate = coverage >= 0.80 with at least 20 detections in at least 5 occupied 1-km cells). Report No. 05, Methods.", "Area Metrics"),
  c("BASIS OF THE FILE", "GBIF amphibian download (DOI 10.15468/dl.bf2456), cleaned as in Report No. 05 (species-level names, coordinate uncertainty <= 10 km, CoordinateCleaner, valid names, introduced and implausible-country records removed).", "all")))
ds_save(wb, file.path(OUT_DIR, sprintf("NCI_Amphibian_SpeciesByArea_Occurrences_%s_%s.xlsx", DS_VERSION, DS_YEAR)))
ds_write_area_master(areas, OUT_DIR)

#### 6. SUMMARY (compare with Report No. 05) ####
p <- function(am, code, col) am[`Area Code` == code][[col]]
ds_say("SUMMARY  NCI areas: predicted %d | threatened %d | endemic %d | range-restricted %d | recorded %d | confirmed %d | adequate inventories %d",
       p(am_r, "TOTAL_PA", "Total Species"), p(am_r, "TOTAL_PA", "Threatened Species (CR+EN+VU)"), p(am_r, "TOTAL_PA", "Endemic Species"),
       p(am_r, "TOTAL_PA", "Range-Restricted Species"), length(pa_rec), length(intersect(pa_pred, pa_rec)),
       sum(am_o[`Layer Type` == DS_LAYER_LBL[["pa"]], `Groups Adequately Surveyed`]))
top <- am_r[`Layer Type` == DS_LAYER_LBL[["pa"]]][order(-`WEGE (x100)`)][1]
ds_say("         highest WEGE (x100): %s %.1f (top species %s, %.0f%% of the score)", top$`Area Name`, top$`WEGE (x100)`,
       top$`WEGE Top Species`, top$`WEGE Top Species Share (%)`)
ds_say("DONE")
