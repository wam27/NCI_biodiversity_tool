#..............................................................................
#                 NCI BIODIVERSITY DASHBOARD - MAMMAL DATABASES
#                    export_mammal_species_area_v5.R   (25 Nov 2026)
#..............................................................................
#
# WHAT THIS SCRIPT DOES (plain language)
#   Writes the two mammal Excel databases in the common v5 layout shared by
#   the four groups (see nci_datasheets_common_v5.R):
#     Data/Exports/NCI_Mammal_SpeciesByArea_Ranges_v5_2026.xlsx
#     Data/Exports/NCI_Mammal_SpeciesByArea_Occurrences_v5_2026.xlsx
#     Data/Exports/NCI_Areas_Master_v5_2026.xlsx
#   It replaces mammal_v2_23_build_datasheets.R (v2 files, October).
#
# WHAT CHANGED FROM v2
#   * New layers (190 NCI areas, 57 projected 2030, 3,605 official protected
#     areas) and the full rule of Report No. 03 (18 Nov 2026):
#       - species richness and country endemism on the MDD v1.2 maps;
#       - every Red List measure (threatened, trends, Data Deficient,
#         range-restricted, WEGE, range rarity) on the IUCN ranges (native,
#         extant). Species x Area holds both, with In Richness Map / In IUCN
#         Range Map, so every Area Metrics number can be rebuilt from it.
#   * Simon's review: "Detection Group" column (the detection guild of every
#     species) in both Species Lists, plus the family/genus -> guild table in
#     Metadata; species without a guild are named in the console (Mexico 515/516).
#   * WEGE exactly as Farooq et al. (2020), x100; common column names; every
#     area listed; Yes/No; one area naming.
#
# RUN ORDER: after scripts 09, 10, 19, 11, 15, 16 and 17 (the November runs).
# HOW TO RUN: RStudio -> open -> check SECTION 0 -> Source. 2-5 minutes.
#   Packages: data.table, openxlsx, stringi, sf, arrow
#..............................................................................

#### 0. SETTINGS ####
if (!exists("PROJECT_DIR") || !file.exists(file.path(PROJECT_DIR, "Scripts/Git/NCI_biodiversity_tool/base/nci_datasheets_common_v5.R")))
  PROJECT_DIR <- "Z:/NCI_2026/"   # ignore a PROJECT_DIR left over from another script
setwd(PROJECT_DIR)
source("Scripts/Git/NCI_biodiversity_tool/base/nci_datasheets_common_v5.R")

IN      <- "Data/Lists/List of Mammals/v2/"
RDS_DIR <- "Data/RDS/"
OUT_DIR <- "Data/Exports/"
RR_KM2  <- 20000
G <- list(group = "mammal", kind = "ranges", rr_km2 = RR_KM2,
  rr_rule = "KBA rule: 25th percentile of the IUCN ranges of the world's non-marine mammals (16,925 km2), rounded up (Report No. 03). Measured on the IUCN range; blank for marine species and for species without an IUCN range.",
  taxonomy = "Species name in the Mammal Diversity Database (MDD) version 1.2, the reference taxonomy of Report No. 03.",
  range_source = "IUCN Red List range, native and extant parts",
  range_use = "Used for Range-Restricted, Range Rarity and WEGE (marine species are left out of these three). The MDD map area is in its own column.",
  endemic_rule = "Yes when the MDD country list of the species holds exactly ONE country and it is one of the five NCI countries.",
  rich_map = "MDD v1.2 range maps",
  basis_note = "Report No. 03 rule (18 Nov 2026): Total Species and Endemic Species count the MDD rows; the Red List columns count the IUCN rows.",
  record_word = "GBIF", records_note = "Cleaned GBIF records; a record inside two overlapping areas counts in both.",
  years_note = "Year of the record as given in GBIF.")
GUILD_LBL <- c(aquatic = "Aquatic", arboreal_cryptic = "Arboreal cryptic", conspicuous_terrestrial = "Conspicuous terrestrial",
               fossorial = "Fossorial", small_terrestrial = "Small terrestrial", volant = "Bats (volant)", unassigned = "Unassigned")
THREAT_ <- c("CR", "EN", "VU")
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
DS_INPUTS <- c(file.path(IN, c("mammal_v12_backbone.csv", "mammal_v12_iucn_link.csv", "mammal_v12_iucn_species.csv", "mammal_v12_species_area_long.csv",
                              "mammal_v12_iucn_area_long.csv", "mammal_v12_guild_assignment.csv", "mammal_v12_occ_adequacy_area_guild.csv",
                              "mammal_v12_occ_effort_by_area.csv", "mammal_v12_occ_species_documentation_pa.csv", "mammal_v12_occ_in_areas.parquet",
                              "mammal_v12_occ_clean.parquet")), file.path(RDS_DIR, DS_LAYER_FILE))

#### 1. LOAD ####
ds_say("Loading the mammal pipeline outputs ...")
areas <- ds_areas(RDS_DIR)
rdcsv <- function(f) { x <- fread(file.path(IN, f), encoding = "UTF-8", showProgress = FALSE); if ("area_code" %in% names(x)) x[, area_code := as.character(area_code)]; x }
b   <- rdcsv("mammal_v12_backbone.csv")
lk  <- rdcsv("mammal_v12_iucn_link.csv")
isp <- rdcsv("mammal_v12_iucn_species.csv")
lg  <- rdcsv("mammal_v12_species_area_long.csv")[, .(layer, area_code, id12)]
il  <- rdcsv("mammal_v12_iucn_area_long.csv")[, .(layer, area_code, id12)]
gd  <- rdcsv("mammal_v12_guild_assignment.csv")
adq <- rdcsv("mammal_v12_occ_adequacy_area_guild.csv")
eff <- rdcsv("mammal_v12_occ_effort_by_area.csv")
doc <- rdcsv("mammal_v12_occ_species_documentation_pa.csv")
ina <- ds_read(file.path(IN, "mammal_v12_occ_in_areas.parquet"), c("rid", "layer", "area_code"))[, area_code := as.character(area_code)]
rec <- ds_read(file.path(IN, "mammal_v12_occ_clean.parquet"), c("rid", "id12", "year", "basisOfRecord"))
unk <- setdiff(unique(c(lg$area_code, il$area_code, ina$area_code)), areas$area_code)
if (length(unk)) stop("Area codes not in the layer files (old layers?): ", paste(head(unk), collapse = ", "), call. = FALSE)

#### 2. SPECIES ATTRIBUTES (one row per MDD v1.2 species) ####
ids <- unique(c(lg$id12, il$id12, rec$id12))
sp <- b[id12 %in% ids]
j <- match(sp$id12, lk$id12); k <- match(sp$id12, isp$id12); g <- match(sp$id12, gd$id12)
sp[, `:=`(category = fifelse(lk$status_basis[j] %in% "not_linked" | is.na(lk$iucn_category[j]), "NE", lk$iucn_category[j]),
          trend_raw = tolower(as.character(lk$population_trend[j])), iucn_km2 = as.numeric(isp$iucn_range_km2[k]),
          guild = fcoalesce(gd$guild[g], "unassigned"), guild_method = gd$method[g])]
sp[, trend := fcase(category == "NE", "Not assessed", grepl("decreas", trend_raw), "Decreasing", grepl("increas", trend_raw), "Increasing",
                    grepl("stab", trend_raw), "Stable", default = "Unknown")]
sp <- sp[!(category %in% DS_EXTINCT) & !(extinct %in% 1)]
marine <- sp$realm_class %in% "marine"
A <- sp[, .(id12, sci_name = name12, comm_name = ds_trim(common_name), family = ds_title_taxon(family), order = ds_title_taxon(order),
            realm = ds_title_taxon(realm_class), category, trend, endemic = endemic_nci %in% TRUE,
            endemic_to = fifelse(endemic_nci %in% TRUE, as.character(endemic_country), NA_character_),
            range_km2 = iucn_km2, calc_range_km2 = fifelse(marine, NA_real_, iucn_km2), mdd_km2 = as.numeric(map_area_km2),
            rr = fifelse(marine | is.na(iucn_km2), NA, iucn_km2 <= RR_KM2),
            group = unname(GUILD_LBL[guild]), guild_method, map_conflict = !(in_nci_country %in% TRUE))]
if (anyDuplicated(A$sci_name)) stop("Two MDD ids share a name: ", paste(A$sci_name[duplicated(A$sci_name)], collapse = ", "), call. = FALSE)
A <- ds_prep_attr(A)
id2n <- setNames(A$sci_name, A$id12)
rich <- unique(lg[id12 %in% A$id12, .(layer, area_code, sci_name = unname(id2n[as.character(id12)]))])
iucn <- unique(il[id12 %in% A$id12, .(layer, area_code, sci_name = unname(id2n[as.character(id12)]))])

#### 3. RANGES WORKBOOK ####
ds_say("Ranges workbook ...")
sp_r <- sort(unique(c(rich$sci_name, iucn$sci_name))); a <- A[match(sp_r, sci_name)]
spl_cols <- function(a) data.table(`Scientific Name` = a$sci_name, `Common Name` = a$comm_name, Family = a$family, Order = a$order,
  `Detection Group` = a$group, `IUCN Category` = a$category, `Threat Status` = ds_threat_status(a$category),
  `Population Trend` = a$trend, `Country Endemic` = ds_yn(a$endemic), `Endemic to` = a$endemic_to,
  `Global Range Area (km2)` = signif(a$range_km2, 8), `Range-Restricted` = ds_yn(a$rr))
spl_r <- cbind(spl_cols(a), data.table(Realm = a$realm, `MDD Range Area (km2)` = round(a$mdd_km2),
                                       `Map Outside the Five Countries` = ds_yn(a$map_conflict), `MDD v1.2 ID` = a$id12))
sxa_r <- ds_sxa_ranges(rich, iucn, areas)
am_r  <- ds_area_metrics(rich, A, areas, long_iucn = iucn)
am_r  <- rbindlist(list(am_r, ds_layer_totals(rich, A, areas, long_iucn = iucn)), fill = TRUE)
ds_check(sxa_r, spl_r, am_r, areas, what = "Mammals - Ranges")

#### 4. OCCURRENCES WORKBOOK ####
ds_say("Occurrences workbook ...")
rec <- rec[id12 %in% A$id12]
rec[, `:=`(sci_name = unname(id2n[as.character(id12)]), spec = basisOfRecord %in% c("PRESERVED_SPECIMEN", "MATERIAL_CITATION", "MATERIAL_SAMPLE"),
           cam = basisOfRecord %in% "MACHINE_OBSERVATION")]
rp <- merge(ina, rec[, .(rid, sci_name, year, spec, cam)], by = "rid")
pred_key <- rich[, paste(layer, area_code, sci_name)]
so <- rp[, .(records = .N, fy = ds_minyr(year), ly = ds_maxyr(year), spec = sum(spec), cam = sum(cam)), by = .(layer, area_code, sci_name)]
sxa_o <- merge(so[layer %in% DS_LONG_LAYERS], areas[, .(area_code, country, lo)], by = "area_code")
setorder(sxa_o, lo, area_code, sci_name)
sxa_o <- sxa_o[, .(`Area Code` = area_code, `Scientific Name` = sci_name, `Layer Type` = unname(DS_LAYER_LBL[layer]),
                   Country = country, Records = as.integer(records), `First Year` = fy, `Last Year` = ly,
                   `Predicted by Range Map` = ds_yn(paste(layer, area_code, sci_name) %chin% pred_key),
                   `Museum Specimens` = as.integer(spec), `Camera-Trap Records` = as.integer(cam))]
pa_pred <- unique(rich[layer == "pa", sci_name]); pa_rec <- unique(rp[layer == "pa", sci_name])
u_ctry <- rp[layer == "country", .(n = uniqueN(rid), ly = ds_maxyr(year)), by = sci_name]
u_pa   <- rp[layer == "pa", .(n = uniqueN(rid), ly = ds_maxyr(year)), by = sci_name]
sp_o <- sort(unique(c(u_ctry$sci_name, pa_pred))); a <- A[match(sp_o, sci_name)]
verd <- doc$verdict[match(a$id12, doc$id12)]
spl_o <- cbind(spl_cols(a), data.table(
  `IUCN Range Map` = ds_yn(!is.na(a$range_km2)),
  `Records (five countries)` = fcoalesce(u_ctry$n[match(sp_o, u_ctry$sci_name)], 0L),
  `Last Year Recorded (five countries)` = u_ctry$ly[match(sp_o, u_ctry$sci_name)],
  `Records in NCI Protected Areas` = fcoalesce(u_pa$n[match(sp_o, u_pa$sci_name)], 0L),
  `Last Year Recorded in NCI Protected Areas` = u_pa$ly[match(sp_o, u_pa$sci_name)],
  `Status in NCI Protected Areas` = ds_status(sp_o, pa_pred, pa_rec),
  `Documentation Verdict` = fifelse(sp_o %in% pa_pred, fcoalesce(verd, ""), ""),
  Realm = a$realm, `MDD v1.2 ID` = a$id12))

occ_long <- unique(rp[, .(layer, area_code, sci_name)])
am_o <- ds_area_metrics(occ_long, A, areas)
am_o[, `Species in IUCN Range Maps` := NULL]
both  <- merge(occ_long, rich, by = c("layer", "area_code", "sci_name"))[, .(n_both = .N), by = .(layer, area_code)]
npred <- rich[, .(n_pred = .N), by = .(layer, area_code)]
ea    <- rp[, .(records = .N, fy = ds_minyr(year), ly = ds_maxyr(year)), by = .(layer, area_code)]
add <- Reduce(function(x, y) merge(x, y, by = c("layer", "area_code"), all.x = TRUE),
              list(areas[, .(layer, area_code)], ea, eff[, .(layer, area_code, cells = n_cells, n_rec_check = n_species_recorded)], both, npred))
for (v in c("records", "cells", "n_both", "n_pred")) add[is.na(get(v)), (v) := 0L]
am_o <- merge(am_o, add, by.x = c("layer", "Area Code"), by.y = c("layer", "area_code"), sort = FALSE)
bad <- am_o[!is.na(n_rec_check) & n_rec_check != `Total Species`]
if (nrow(bad)) ds_say("  NOTE: %d areas differ from mammal_v12_occ_effort_by_area (species recorded), e.g. %s (%d here vs %d there)",
                      nrow(bad), bad$`Area Code`[1], bad$`Total Species`[1], bad$n_rec_check[1])
am_o[, `:=`(Records = as.integer(records), `Occupied 1-km Cells` = as.integer(cells), `Effort Class` = ds_effort(records),
            `First Year` = fy, `Last Year` = ly, `Species Predicted (range map)` = as.integer(n_pred),
            `Species Recorded and Predicted` = as.integer(n_both),
            Precision = fifelse(`Total Species` > 0, round(n_both / pmax(`Total Species`, 1), 3), NA_real_),
            Recovery = fifelse(n_pred > 0, round(n_both / pmax(n_pred, 1), 3), NA_real_))]
am_o[, c("records", "cells", "fy", "ly", "n_both", "n_pred", "n_rec_check") := NULL]
am_o[, `Groups Adequately Surveyed` := 0L]
for (gk in setdiff(names(GUILD_LBL), "unassigned")) {
  q <- adq[guild == gk, .(layer, `Area Code` = area_code, obs = as.integer(n_species_obs), chao = round(as.numeric(n_species_est), 1),
                          comp = round(as.numeric(completeness), 2), cov = round(as.numeric(coverage), 2), adeq = adequacy)]
  am_o <- merge(am_o, q, by = c("layer", "Area Code"), all.x = TRUE, sort = FALSE)
  am_o[, `Groups Adequately Surveyed` := `Groups Adequately Surveyed` + (adeq %in% "adequate")]
  setnames(am_o, c("obs", "chao", "comp", "cov", "adeq"),
           paste(GUILD_LBL[[gk]], c("Observed", "Chao2 Estimate", "Completeness", "Coverage", "Adequacy"), sep = " | "))
}
# species recorded in an area but without a detection guild (Simon's point 12)
ung <- unique(merge(occ_long, A[group %in% "Unassigned", .(sci_name)], by = "sci_name"))
am_o[, `Species Without Detection Group` := 0L]
if (nrow(ung)) {
  cu <- ung[, .N, by = .(layer, area_code)]
  am_o[cu, `Species Without Detection Group` := i.N, on = c(layer = "layer", `Area Code` = "area_code")]
  ds_say("  recorded species without a detection guild: %s (areas: %d)", paste(unique(ung$sci_name), collapse = ", "), nrow(cu))
}
am_o[, ord := match(`Area Code`, areas$area_code)]; setorder(am_o, ord); am_o[, ord := NULL]
tot_o <- ds_layer_totals(occ_long, A, areas, name_fun = function(ly, lbl)
  sub(" units\\)$", sprintf(" units, %d with records)", uniqueN(occ_long[layer == ly, area_code])), lbl))
tot_o[, `Species in IUCN Range Maps` := NULL]
tot_o[, `:=`(Records = NA_integer_, `Species Predicted (range map)` = NA_integer_, `Species Recorded and Predicted` = NA_integer_)]
for (i in seq_len(nrow(tot_o))) {
  code <- tot_o$`Area Code`[i]; lid <- names(DS_TOTAL_LBL)[vapply(DS_TOTAL_LBL, `[`, "", 1) == code]
  codes <- if (length(lid)) areas[layer == lid, area_code] else areas[layer == "pa" & country == tot_o$Country[i], area_code]
  if (!length(lid)) lid <- "pa"
  r_ <- rp[layer == lid & area_code %in% codes]; s_ <- unique(r_$sci_name); p_ <- unique(rich[layer == lid & area_code %in% codes, sci_name])
  set(tot_o, i, "Records", uniqueN(r_$rid))
  set(tot_o, i, "Species Predicted (range map)", length(p_))
  set(tot_o, i, "Species Recorded and Predicted", length(intersect(s_, p_)))
}
am_o <- rbindlist(list(am_o, tot_o), fill = TRUE)
ds_check(sxa_o, spl_o, am_o, areas, what = "Mammals - Occurrences")

#### 5. THE DETECTION-GUILD TABLE (Simon's point 10) ####
# how each species got its guild: IUCN habitat lookup, a genus rule or a family rule
gt <- A[, .(Species = .N), by = .(Order = order, Family = family, `Detection Group` = group, Method = guild_method)]
gt[, Method := fcase(Method %in% "iucn_lookup", "IUCN habitat/system lookup of the species",
                     Method %in% "expert_rule", "expert rule (genus split after the IUCN lookup was made)",
                     Method %in% "genus_rule", "genus rule", Method %in% "family_rule", "family rule", default = "none (unassigned)")]
setorder(gt, Order, Family, `Detection Group`)
gr <- merge(gd[, .(id12, genus = sub(" .*", "", name12))], A[, .(id12, family, group)], by = "id12")
gr <- gr[, .(Groups = paste(sort(unique(group)), collapse = " / "), Species = .N), by = .(Family = family, Genus = genus)]
gr_mixed <- gr[grepl("/", Groups)]

#### 6. WRITE ####
T_R <- "NCI Mammal Conservation  |  Species Ranges (MDD v1.2 maps / IUCN Red List ranges)"
T_O <- "NCI Mammal Conservation  |  Occurrence Records (GBIF, cleaned as in Report No. 03)"
meta_extra <- rbind(
  c("Detection Group", "Detection guild used for the survey-adequacy analysis of Report No. 03: Aquatic, Arboreal cryptic, Conspicuous terrestrial, Fossorial, Small terrestrial, Bats (volant). Assigned per species from its IUCN habitat/system data, completed by genus and family rules and, for two genera split after the lookup (Tlacuatzin, Metachirus), by an expert rule (table at the bottom of Metadata). 'Unassigned' = no rule applied.", "Species List"),
  c("Realm", "Terrestrial, Freshwater or Marine (marine species are kept in richness but left out of range-restricted, WEGE and rarity).", "Species List"),
  c("MDD Range Area (km2) / Map Outside the Five Countries", "Area of the whole MDD v1.2 map; Yes when the MDD country list holds none of the five countries although the map touches them (older, broader species concept; flagged, kept).", "Species List"),
  c("MDD v1.2 ID", "Identifier of the species in the Mammal Diversity Database v1.2.", "Species List"))
wb <- openxlsx::createWorkbook()
ds_add_sheet(wb, "Species x Area", paste0(T_R, "  |  Species x Area"), sxa_r)
ds_add_sheet(wb, "Species List", paste0(T_R, "  |  Species List"), spl_r, c(ds_numfmt, list(`MDD Range Area (km2)` = "#,##0")))
ds_add_sheet(wb, "Area Metrics", paste0(T_R, "  |  Area Metrics  (last rows: Layer Total = unions of species)"), am_r, ds_numfmt)
ds_add_meta(wb, paste0(T_R, "  |  Column Descriptions"), ds_usage("ranges"), rbind(ds_core_meta(G), meta_extra,
  c("BASIS OF THE FILE", "Richness and endemism: MDD v1.2 range maps (overlap >= 0.01 km2; marine species by presence). Red List status, trends and IUCN ranges (native, extant): IUCN Red List. See Report No. 03, Methods.", "all")),
  list(list(title = "DETECTION GROUP ASSIGNMENT (species per family and method)", table = gt),
       list(title = "Genera whose species fall in more than one detection group", table = gr_mixed)))
ds_save(wb, file.path(OUT_DIR, sprintf("NCI_Mammal_SpeciesByArea_Ranges_%s_%s.xlsx", DS_VERSION, DS_YEAR)))

G$kind <- "occurrences"
wb <- openxlsx::createWorkbook()
ds_add_sheet(wb, "Species x Area", paste0(T_O, "  |  Species x Area (species RECORDED in each area)"), sxa_o)
ds_add_sheet(wb, "Species List", paste0(T_O, "  |  Species List (species recorded in the five countries + species predicted for the NCI Protected Areas)"), spl_o, ds_numfmt)
ds_add_sheet(wb, "Area Metrics", paste0(T_O, "  |  Area Metrics  (right-hand blocks: Chao2 and coverage by detection group; last rows: Layer Total)"), am_o, ds_numfmt)
ds_add_meta(wb, paste0(T_O, "  |  Column Descriptions"), ds_usage("occurrences"), rbind(ds_core_meta(G), meta_extra[c(1, 2, 4), ],
  c("Museum Specimens / Camera-Trap Records", "Records of the species in the area that are specimens (preserved, material citation or sample) / camera-trap (machine) observations.", "Species x Area"),
  c("IUCN Range Map", "No for species without an IUCN range (not assessed or not linked): no Global Range Area, Range-Restricted or WEGE value.", "Species List"),
  c("Documentation Verdict", "For species predicted for the NCI Protected Areas: recorded in NCI areas / recorded elsewhere, not yet in an NCI area / never recorded although its guild is well surveyed in one of its areas / never recorded; its guild is not well surveyed where it is predicted.", "Species List"),
  c("Records / Occupied 1-km Cells / Effort Class", "Records inside the area; 1-km cells with records; effort class (none, 1-9, 10-99, 100-999, 1000+).", "Area Metrics"),
  c("Species Predicted (range map) / Species Recorded and Predicted / Precision / Recovery", "Species predicted by the MDD maps; recorded and predicted; Precision = recorded and predicted / recorded; Recovery = recorded and predicted / predicted.", "Area Metrics"),
  c("Groups Adequately Surveyed and '<group> | ...' blocks", "Per detection guild: species observed, Chao2 estimated richness (iNEXT 3.0), completeness, sample coverage, and Adequacy (adequate = coverage >= 0.80 with at least 20 detections in at least 5 occupied 1-km cells). Report No. 03, Methods.", "Area Metrics"),
  c("Species Without Detection Group", "Recorded species of the area that have no detection guild; they are counted in Total Species but in none of the guild blocks (this is why a guild sum can be 1 lower than Total Species, e.g. Mexico).", "Area Metrics"),
  c("BASIS OF THE FILE", "GBIF download of 11 Aug 2026 (DOI 10.15468/dl.hp7xxg; 1,651,098 records), cleaned as in Report No. 03; names resolved to MDD v1.2; a record counts only where its species is expected in the country of the record.", "all")),
  list(list(title = "DETECTION GROUP ASSIGNMENT (species per family and method)", table = gt)))
ds_save(wb, file.path(OUT_DIR, sprintf("NCI_Mammal_SpeciesByArea_Occurrences_%s_%s.xlsx", DS_VERSION, DS_YEAR)))
ds_write_area_master(areas, OUT_DIR)

#### 7. SUMMARY (compare with Report No. 03) ####
p <- function(am, code, col) am[`Area Code` == code][[col]]
ds_say("SUMMARY  NCI areas: MDD species %d | IUCN species %d | threatened %d | endemic %d | range-restricted %d",
       p(am_r, "TOTAL_PA", "Total Species"), p(am_r, "TOTAL_PA", "Species in IUCN Range Maps"), p(am_r, "TOTAL_PA", "Threatened Species (CR+EN+VU)"),
       p(am_r, "TOTAL_PA", "Endemic Species"), p(am_r, "TOTAL_PA", "Range-Restricted Species"))
ds_say("         NCI areas: recorded %d | confirmed %d | records %s | adequate inventories %d",
       length(pa_rec), length(intersect(pa_pred, pa_rec)), format(p(am_o, "TOTAL_PA", "Records"), big.mark = ","),
       sum(am_o[`Layer Type` == DS_LAYER_LBL[["pa"]], `Groups Adequately Surveyed`]))
top <- am_r[`Layer Type` == DS_LAYER_LBL[["pa"]]][order(-`WEGE (x100)`)][1]
ds_say("         highest WEGE (x100): %s %.2f (top species %s, %.0f%%)", top$`Area Name`, top$`WEGE (x100)`, top$`WEGE Top Species`, top$`WEGE Top Species Share (%)`)
ds_say("DONE")
