#..............................................................................
#                 NCI BIODIVERSITY DASHBOARD - BIRD DATABASES
#                     export_bird_species_area_v5.R   (25 Nov 2026)
#..............................................................................
#
# WHAT THIS SCRIPT DOES (plain language)
#   Writes the two bird Excel databases in the common v5 layout shared by the
#   four groups (see nci_datasheets_common_v5.R):
#     Data/Exports/NCI_Bird_SpeciesByArea_Ranges_v5_2026.xlsx       (range maps)
#     Data/Exports/NCI_Bird_SpeciesByArea_Occurrences_v5_2026.xlsx  (eBird records)
#     Data/Exports/NCI_Areas_Master_v5_2026.xlsx                    (the areas)
#   The v4 files are not touched.
#
# WHAT CHANGED FROM v4 (Simon Quintero's review of 9 Nov 2026)
#   1  Species List complete in both files: every species of Species x Area is
#      in Species List (the script stops otherwise).
#   2  v3 attributes back (Family (English), Threat Status, Population Trend,
#      Migration Type, Boreal Migrant, Country Endemic + Endemic to, Global Range
#      Area, Range-Restricted Yes/No).
#   3  Endemism: ONE definition, used both for the species flag and for the
#      area counts (the v3/v4 area counts also counted species endemic to
#      countries outside the five, e.g. Brazilian endemics in Bolivia).
#   4  Extinct (EX) and Extinct in the Wild (EW) species removed everywhere.
#   5  Title-case family/order, Yes/No, no stray spaces.
#   6  Every area of the six layers in Area Metrics (0 when no records).
#   7  Occurrences: species are named with BirdLife/HBW taxonomy (as the
#      Ranges file), so recorded and predicted species can be crossed directly.
#      The eBird (Clements) name of every record is converted through the NCI
#      crosswalk; a fifth sheet lists the crosswalk.
#   8  Occurrences now has Records, First/Last Year, Predicted by Range Map,
#      Status in NCI Protected Areas, Recovery and Layer Total rows, like the
#      other groups.
#  11  WEGE recomputed exactly as Farooq et al. (2020).
#   +  New layers of 11 Nov 2026: 190 NCI areas, 57 projected 2030 areas,
#      3,605 official protected areas; the ten Programas Regionales.
#
# WHERE THE NUMBERS COME FROM
#   Ranges:  master_bird_ranges_3473_v3.parquet (species list of every area of
#            the six layers, refreshed for the new layers on 12 Nov 2026) and
#            spp_slim.parquet (species attributes, BirdLife / IUCN).
#   Records: Data/RDS/assess/points_birds.parquet = the cleaned eBird data of
#            Report No. 02, one row per species x location with the number of
#            records there (15.1 million rows). This script places every
#            location inside the areas of the six layers itself.
#   Years:   the cleaned eBird file has no dates. If the raw eBird store
#            (Data/RDS/occ_download/birds, built by build_ebird_raw_store.R)
#            exists, the first and last year of the observations of the same
#            species at the same location (~11 m) are taken from it
#            (USE_RAW_YEARS). The first run takes 20-60 min and saves a cache;
#            later runs take seconds.
#
# HOW TO RUN: RStudio -> open this file -> check SECTION 0 -> Source.
#   About 10-20 minutes (plus the one-time year cache).
#   Packages: data.table, openxlsx, stringi, sf, arrow
#   (install.packages(c("data.table","openxlsx","stringi","sf","arrow")))
#..............................................................................

#### 0. SETTINGS ####
if (!exists("PROJECT_DIR") || !file.exists(file.path(PROJECT_DIR, "Scripts/Git/NCI_biodiversity_tool/base/nci_datasheets_common_v5.R")))
  PROJECT_DIR <- "Z:/NCI_2026/"   # ignore a PROJECT_DIR left over from another script
setwd(PROJECT_DIR)
source("Scripts/Git/NCI_biodiversity_tool/base/nci_datasheets_common_v5.R")

RANGES_PQ  <- "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473_v3.parquet"
OCC_PQ     <- "Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_AOI_v2.parquet"   # only for a cross-check
SPP_SLIM   <- "Data/Lists/List of Birds/spp_slim.parquet"
OCC_SLIM   <- "Data/Occurrences/eBird/eBird_AOI/occ_spp_slim.parquet"
XWALK_CSV  <- "Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_Master_v2.csv"   # eBird (Clements) -> BirdLife
POINTS_PQ  <- "Data/RDS/assess/points_birds.parquet"
RAW_STORE  <- "Data/RDS/occ_download/birds"
YEARS_CACHE <- "Data/RDS/assess/points_birds_years.parquet"
RDS_DIR    <- "Data/RDS/"
OUT_DIR    <- "Data/Exports/"
USE_RAW_YEARS <- TRUE        # FALSE = leave First/Last Year empty (faster; no raw store needed)

RR_KM2    <- 50000           # range-restricted (BirdLife Endemic Bird Area threshold; Report No. 02)
SMALL_KM2 <- 100000          # "small range", kept from v3/v4 as an extra column
GRID_KM   <- 1               # occupied cells: 1-km cells of the Equal Earth projection, as the other groups
G <- list(group = "bird", kind = "ranges", rr_km2 = RR_KM2,
          rr_rule = "BirdLife Endemic Bird Area threshold (Report No. 02). Blank when no BirdLife range map was available.",
          taxonomy = "Species name following BirdLife International / HBW (Handbook of the Birds of the World and BirdLife Taxonomic Checklist v9.1), the taxonomy of the range maps.",
          range_source = "BirdLife International & HBW range maps (BOTW), breeding and resident range",
          endemic_rule = "Yes when the IUCN Red List (BirdLife) lists the species in ONE country only and that country is one of the five NCI countries.",
          record_word = "eBird", records_note = "", years_note = "",
          rich_map = "BirdLife International & HBW range maps", basis_note = "For birds the BirdLife maps ARE the IUCN Red List maps, so both columns are always Yes.")

dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
DS_INPUTS <- c(RANGES_PQ, SPP_SLIM, OCC_SLIM, XWALK_CSV, POINTS_PQ, YEARS_CACHE, OCC_PQ, file.path(RDS_DIR, DS_LAYER_FILE))

#### 1. AREAS ####
ds_say("Reading the six area layers ...")
areas <- ds_areas(RDS_DIR)
ds_say("  %s areas: %s", format(nrow(areas), big.mark = ","), paste(areas[, .N, by = layer][, paste(layer, N)], collapse = ", "))

#### 2. RANGES: species of every area ####
ds_say("Reading the range master ...")
explode <- function(x) {
  x <- as.data.table(x)[, .(layer, area_code = as.character(area_code), spp_list)]
  x <- x[!is.na(spp_list) & nzchar(trimws(spp_list))]
  x[, .(sci_name = trimws(unlist(strsplit(spp_list, ";", fixed = TRUE)))), by = .(layer, area_code)][nzchar(sci_name)]
}
rng_long <- unique(explode(ds_read(RANGES_PQ, c("layer", "area_code", "spp_list"))))
unk <- setdiff(unique(rng_long$area_code), areas$area_code)
if (length(unk)) stop("The range master holds areas that are not in the layer files (old layers?): ",
                      paste(head(unk), collapse = ", "), ". Run bird_layers_refresh_2611.R first.", call. = FALSE)

#### 3. SPECIES ATTRIBUTES (BirdLife names) ####
ds_say("Species attributes ...")
spp  <- ds_read(SPP_SLIM)
xw   <- fread(XWALK_CSV, encoding = "UTF-8", showProgress = FALSE,
              select = c("scientific_name", "sci_name", "comm_name", "family", "Family_English_name", "order",
                         "category", "endemic", "countries", "population_trend", "migration"))
oslim <- ds_read(OCC_SLIM, c("sci_name", "is_boreal", "is_endemic_ebird", "endemic_countries"))
pts  <- ds_read(POINTS_PQ)                                     # sci_name (BirdLife), ebird_name, lon, lat, n
setnames(pts, "n", "n_rec")

# a) species with a BirdLife range in the study region: spp_slim
A <- spp[, .(sci_name, comm_name, family, family_eng = family_english_name, order, category, countries,
             range_km2 = as.numeric(range_area_km2), migration, trend = population_trend,
             endemic_raw = as.logical(endemic), boreal = as.logical(is_boreal),
             ebird_end = as.logical(is_endemic_ebird), ebird_end_to = endemic_countries, has_map = TRUE)]
# b) species recorded by eBird but without a BirdLife range in the study region (vagrants, seabirds ...): crosswalk
extra_sp <- setdiff(unique(pts$sci_name), A$sci_name)
if (length(extra_sp)) {
  e <- unique(xw[sci_name %in% extra_sp], by = "sci_name")
  # boreal / eBird-endemic flags of occ_spp_slim are per eBird name: any() over the eBird names of the species
  eb <- unique(pts[sci_name %in% extra_sp, .(sci_name, ebird_name)])
  eb <- merge(eb, oslim, by.x = "ebird_name", by.y = "sci_name", all.x = TRUE)
  eb <- eb[, .(boreal = any(is_boreal %in% TRUE), ebird_end = any(is_endemic_ebird %in% TRUE),
               ebird_end_to = paste(unique(na.omit(endemic_countries[nzchar(endemic_countries)])), collapse = "; ")), by = sci_name]
  e <- merge(e, eb, by = "sci_name", all.x = TRUE)
  A <- rbind(A, e[, .(sci_name, comm_name, family, family_eng = Family_English_name, order, category, countries,
                      range_km2 = NA_real_, migration, trend = population_trend, endemic_raw = as.logical(endemic),
                      boreal, ebird_end, ebird_end_to, has_map = FALSE)], fill = TRUE)
}
A <- unique(A, by = "sci_name")
# One endemism rule (point 3): IUCN/BirdLife country list holds ONE country, and it is an NCI country
A[, countries := ds_trim(countries)]
A[, one_country := !is.na(countries) & !grepl(";", countries)]
A[, endemic := (endemic_raw %in% TRUE) & one_country & countries %in% names(DS_ISO)]
A[, endemic_to := fifelse(endemic, unname(DS_ISO[countries]), NA_character_)]
A[, rr := fifelse(is.na(range_km2), NA, range_km2 <= RR_KM2)]
A[, small := fifelse(is.na(range_km2), NA, range_km2 < SMALL_KM2)]
A[, category := fifelse(is.na(category) | category == "", "NE", category)]
A[, trend := fifelse(is.na(trend) | trend == "", fifelse(category == "NE", "Not assessed", "Unknown"), trend)]
A[, migration := fifelse(is.na(ds_trim(migration)), "Unknown", ds_trim(migration))]
A[, `:=`(mig = migration %in% c("Full Migrant", "Altitudinal Migrant", "Nomadic"), full = migration == "Full Migrant",
         alt = migration == "Altitudinal Migrant", nom = migration == "Nomadic", bor = boreal %in% TRUE,
         ebe = ebird_end %in% TRUE)]
A[, ebird_end_to := ds_trim(ebird_end_to)]
A[, `:=`(comm_name = ds_trim(comm_name), family = ds_title_taxon(family), order = ds_title_taxon(order),
         family_eng = ds_trim(family_eng))]

# Extinct species out (point 4)
ex <- A[category %in% DS_EXTINCT, sci_name]
ds_say("  extinct / extinct in the wild removed: %s", if (length(ex)) paste(ex, collapse = ", ") else "none")
A <- A[!category %in% DS_EXTINCT]
rng_long <- rng_long[!sci_name %in% ex]
pts <- pts[!sci_name %in% ex]
miss <- setdiff(unique(c(rng_long$sci_name, pts$sci_name)), A$sci_name)
# Species of the range master with no attributes AND outside the country layer: artefacts of the old full-BOTW
# intersections with border-crossing polygons (e.g. Phylloscartes flavovirens, a Panama endemic, only in the Los Katios
# KBA / official PA, whose polygons reach into Panama). They are not species of the five countries: removed.
art <- setdiff(miss, rng_long[layer == "country", sci_name])
if (length(art)) {
  ds_say("  removed (no attributes, not in any of the five countries): %s", paste(art, collapse = ", "))
  rng_long <- rng_long[!sci_name %in% art]; miss <- setdiff(miss, art)
}
if (length(miss)) {          # left: species of the five countries without attributes -> kept, blank
  ds_say("  NOTE: %d species have no attributes in spp_slim nor in the crosswalk (kept, attributes blank, category NE): %s",
         length(miss), paste(miss, collapse = ", "))
  A <- rbind(A, data.table(sci_name = miss, category = "NE", trend = "Not assessed", migration = "Unknown", has_map = TRUE,
                           endemic = FALSE, rr = NA, small = NA, mig = FALSE, full = FALSE, alt = FALSE, nom = FALSE,
                           bor = FALSE, ebe = FALSE), fill = TRUE)
}
A <- ds_prep_attr(A)
EXTRA <- c(mig = "Migratory Species", full = "Full Migrants", alt = "Altitudinal Migrants", nom = "Nomadic Species",
           bor = "Boreal Migrants", small = "Small-Range Species (<100k km2)", ebe = "eBird Country Endemics")

#### 4. eBIRD LOCATIONS INSIDE THE AREAS ####
ds_say("Placing %s eBird locations in the areas (6 layers) ...",
       format(nrow(unique(pts[, .(lon, lat)])), big.mark = ","))
pts[, loc := .GRP, by = .(lon, lat)]
locs <- unique(pts[, .(loc, lon, lat)])
lsf  <- sf::st_as_sf(as.data.frame(locs), coords = c("lon", "lat"), crs = 4326)
xy   <- sf::st_coordinates(sf::st_transform(lsf, "+proj=eqearth +datum=WGS84 +units=m"))
locs[, cell := paste(floor(xy[, 1] / (GRID_KM * 1000)), floor(xy[, 2] / (GRID_KM * 1000)))]
s2_old <- suppressMessages(sf::sf_use_s2(FALSE))  # planar point-in-polygon: the national layer has rings that s2 rejects
loc_area <- rbindlist(lapply(names(DS_LAYER_FILE), function(ly) {
  poly <- sf::st_make_valid(sf::st_transform(readRDS(file.path(RDS_DIR, DS_LAYER_FILE[[ly]])), 4326))
  hits <- suppressWarnings(suppressMessages(sf::st_intersects(lsf, poly)))
  idx  <- rep(seq_along(hits), lengths(hits))
  ds_say("  layer %-11s %s location-area pairs", ly, format(length(idx), big.mark = ","))
  data.table(loc = locs$loc[idx], layer = ly, area_code = as.character(poly$area_code[unlist(hits)]))
}))
suppressMessages(sf::sf_use_s2(s2_old)); rm(lsf, xy); invisible(gc())

#### 5. YEARS (optional, from the raw eBird store) ####
yrs <- NULL
if (USE_RAW_YEARS) {
  if (file.exists(YEARS_CACHE) || file.exists(sub("\\.parquet$", ".csv", YEARS_CACHE))) {
    yrs <- ds_read(YEARS_CACHE); ds_say("Years read from the cache %s", YEARS_CACHE)
  } else if (dir.exists(RAW_STORE) && requireNamespace("arrow", quietly = TRUE)) {
    ds_say("Years: reading the raw eBird store once, country by country (20-60 min) ...")
    ctry_dirs <- list.dirs(RAW_STORE, recursive = FALSE); ctry_dirs <- ctry_dirs[grepl("country=", ctry_dirs)]
    yrs <- rbindlist(lapply(ctry_dirs, function(d) {
      ds_say("  %s", basename(d))
      ds <- arrow::open_dataset(d, format = "parquet")
      q  <- dplyr::filter(ds, clean == TRUE, !is.na(year), year > 1800L)   # 1800 = undated historical checklist
      q  <- dplyr::transmute(q, ebird_name = scientific_name,
                             lonI = as.integer(round(decimalLongitude * 10000)),
                             latI = as.integer(round(decimalLatitude * 10000)), year = as.integer(year))
      q  <- dplyr::summarise(dplyr::group_by(q, ebird_name, lonI, latI), fy = min(year), ly = max(year))
      as.data.table(dplyr::collect(q))
    }))
    yrs <- yrs[, .(fy = min(fy), ly = max(ly)), by = .(ebird_name, lonI, latI)]
    arrow::write_parquet(yrs, YEARS_CACHE)
    ds_say("  year cache saved: %s (%s species x location keys)", YEARS_CACHE, format(nrow(yrs), big.mark = ","))
  } else ds_say("Years: raw eBird store not found (or arrow missing): First/Last Year left empty.")
}
if (!is.null(yrs)) {
  pts[, `:=`(lonI = as.integer(round(lon * 10000)), latI = as.integer(round(lat * 10000)))]
  pts[yrs, on = .(ebird_name, lonI, latI), `:=`(fy = i.fy, ly = i.ly)]
  # eBird stores historical checklists with an unknown date as the year 1800: that is "no date", not a record from 1800
  pts[fy <= 1800L, fy := NA_integer_]; pts[ly <= 1800L, ly := NA_integer_]
  ds_say("  %.1f%% of the species x location rows (%.1f%% of records) got years",
         100 * mean(!is.na(pts$fy)), 100 * sum(pts$n_rec[!is.na(pts$fy)]) / sum(pts$n_rec))
  pts[, c("lonI", "latI") := NULL]
} else pts[, `:=`(fy = NA_integer_, ly = NA_integer_)]

#### 6. RECORDS PER SPECIES AND AREA ####
ds_say("Records per species and area ...")
setkey(pts, loc)
rec_long <- rbindlist(lapply(names(DS_LAYER_FILE), function(lid) {
  la <- loc_area[layer == lid]
  x  <- merge(pts[, .(loc, sci_name, ebird_name, n_rec, fy, ly)], la, by = "loc", allow.cartesian = TRUE)
  x[, .(records = sum(n_rec), fy = ds_minyr(fy), ly = ds_maxyr(ly)), by = .(layer, area_code, sci_name)]
}))
area_eff <- merge(loc_area, locs[, .(loc, cell)], by = "loc")
area_rec <- merge(loc_area, pts[, .(loc, n_rec, fy, ly)], by = "loc", allow.cartesian = TRUE)[
  , .(records = sum(n_rec), fy = ds_minyr(fy), ly = ds_maxyr(ly)), by = .(layer, area_code)]
area_eff <- area_eff[, .(cells = uniqueN(cell)), by = .(layer, area_code)]

# cross-check with the area species lists of the dashboard (eBird names)
chk <- tryCatch({
  o <- explode(ds_read(OCC_PQ, c("layer", "area_code", "spp_list")))
  o <- o[!sci_name %in% xw[category %in% DS_EXTINCT, scientific_name]]
  mine <- merge(loc_area, unique(pts[, .(loc, ebird_name)]), by = "loc", allow.cartesian = TRUE)[
    , .(mine = uniqueN(ebird_name)), by = .(layer, area_code)]
  merge(o[, .(dash = uniqueN(sci_name)), by = .(layer, area_code)], mine, by = c("layer", "area_code"), all = TRUE)
}, error = function(e) NULL)
if (!is.null(chk)) {
  chk[is.na(dash), dash := 0L]; chk[is.na(mine), mine := 0L]
  ds_say("  cross-check with the dashboard species lists (eBird names): %d of %d areas identical; largest difference %d species",
         sum(chk$dash == chk$mine), nrow(chk), max(abs(chk$dash - chk$mine)))
  dd <- chk[dash != mine]
  if (nrow(dd)) {
    ds_say("  areas that differ, by layer: %s", paste(dd[, .N, by = layer][, paste(layer, N)], collapse = ", "))
    fwrite(merge(dd, areas[, .(area_code, area_name, country, area_sqkm)], by = "area_code")[order(-abs(dash - mine))],
           file.path(OUT_DIR, "NCI_Bird_v5_crosscheck_dashboard_lists.csv"))
  }
}

#### 7. RANGES WORKBOOK ####
ds_say("Ranges workbook ...")
sp_r <- sort(unique(rng_long$sci_name))
a_r  <- A[match(sp_r, sci_name)]
spl_cols <- function(a) data.table(
  `Scientific Name` = a$sci_name, `Common Name` = a$comm_name, Family = a$family, `Family (English)` = a$family_eng,
  Order = a$order, `IUCN Category` = a$category, `Threat Status` = ds_threat_status(a$category),
  `Population Trend` = a$trend, `Country Endemic` = ds_yn(a$endemic), `Endemic to` = a$endemic_to,
  `Global Range Area (km2)` = signif(a$range_km2, 8), `Range-Restricted` = ds_yn(a$rr),
  `Small-Range (<100k km2)` = ds_yn(a$small), `Migration Type` = a$migration, `Boreal Migrant` = ds_yn(a$bor),
  `eBird Country Endemic` = ds_yn(a$ebe), `eBird Endemic to` = a$ebird_end_to)
spl_r <- spl_cols(a_r)
sxa_r <- ds_sxa_ranges(rng_long, NULL, areas)
am_r  <- ds_area_metrics(rng_long, A, areas, EXTRA)
tot_r <- ds_layer_totals(rng_long, A, areas, EXTRA)
am_r  <- rbindlist(list(am_r, tot_r), fill = TRUE)
ds_check(sxa_r, spl_r, am_r, areas, what = "Birds - Ranges")

#### 8. OCCURRENCES WORKBOOK ####
ds_say("Occurrences workbook ...")
pred_key <- rng_long[, paste(layer, area_code, sci_name)]
sxa_o <- rec_long[layer %in% DS_LONG_LAYERS]
sxa_o <- merge(sxa_o, areas[, .(area_code, country, lo)], by = "area_code")
setorder(sxa_o, lo, area_code, sci_name)
sxa_o <- sxa_o[, .(`Area Code` = area_code, `Scientific Name` = sci_name, `Layer Type` = unname(DS_LAYER_LBL[layer]),
                   Country = country, Records = as.integer(records), `First Year` = fy, `Last Year` = ly,
                   `Predicted by Range Map` = ds_yn(paste(layer, area_code, sci_name) %chin% pred_key))]

pa_pred <- unique(rng_long[layer == "pa", sci_name])
pa_rec  <- unique(rec_long[layer == "pa", sci_name])
ctry_rec <- rec_long[layer == "country", .(records = sum(records), ly = ds_maxyr(ly)), by = sci_name]
pa_locs <- unique(loc_area[layer == "pa", .(loc)])
pa_spp  <- merge(pts[, .(loc, sci_name, n_rec, ly)], pa_locs, by = "loc")[, .(records = sum(n_rec), ly = ds_maxyr(ly)), by = sci_name]
sp_o <- sort(unique(c(ctry_rec$sci_name, pa_pred)))
a_o  <- A[match(sp_o, sci_name)]
eb_names <- unique(pts[, .(sci_name, ebird_name)])[order(ebird_name), .(eb = paste(ebird_name, collapse = "; ")), by = sci_name]
verdict <- fcase(!sp_o %in% pa_pred, "",
                 sp_o %in% pa_rec, "recorded in NCI areas",
                 sp_o %in% ctry_rec$sci_name, "recorded elsewhere in the five countries, not yet in an NCI area",
                 default = "no cleaned eBird record in the five countries")
spl_o <- cbind(spl_cols(a_o), data.table(
  `eBird (Clements) Name(s)` = eb_names$eb[match(sp_o, eb_names$sci_name)],
  `BirdLife Range Map in the Region` = ds_yn(a_o$has_map),
  `Records (five countries)` = fcoalesce(as.integer(ctry_rec$records[match(sp_o, ctry_rec$sci_name)]), 0L),
  `Last Year Recorded (five countries)` = ctry_rec$ly[match(sp_o, ctry_rec$sci_name)],
  `Records in NCI Protected Areas` = fcoalesce(as.integer(pa_spp$records[match(sp_o, pa_spp$sci_name)]), 0L),
  `Last Year Recorded in NCI Protected Areas` = pa_spp$ly[match(sp_o, pa_spp$sci_name)],
  `Status in NCI Protected Areas` = ds_status(sp_o, pa_pred, pa_rec),
  `Documentation Verdict` = verdict))

occ_long <- rec_long[, .(layer, area_code, sci_name)]
am_o <- ds_area_metrics(occ_long, A, areas, EXTRA)
am_o[, `Species in IUCN Range Maps` := NULL]
both  <- merge(occ_long, rng_long, by = c("layer", "area_code", "sci_name"))[, .(n_both = .N), by = .(layer, area_code)]
npred <- rng_long[, .(n_pred = .N), by = .(layer, area_code)]
add <- Reduce(function(a, b) merge(a, b, by = c("layer", "area_code"), all.x = TRUE),
              list(areas[, .(layer, area_code)], area_rec, area_eff, both, npred))
for (v in c("records", "cells", "n_both", "n_pred")) add[is.na(get(v)), (v) := 0L]
am_o <- merge(am_o, add, by.x = c("layer", "Area Code"), by.y = c("layer", "area_code"), sort = FALSE)
am_o[, `:=`(Records = as.integer(records), `Occupied 1-km Cells` = as.integer(cells), `Effort Class` = ds_effort(records),
            `First Year` = fy, `Last Year` = ly, `Species Predicted (range map)` = as.integer(n_pred),
            `Species Recorded and Predicted` = as.integer(n_both),
            Precision = fifelse(`Total Species` > 0, round(n_both / pmax(`Total Species`, 1), 3), NA_real_),
            Recovery = fifelse(n_pred > 0, round(n_both / pmax(n_pred, 1), 3), NA_real_))]
am_o[, c("records", "cells", "fy", "ly", "n_both", "n_pred") := NULL]
am_o[, ord := match(`Area Code`, areas$area_code)]; setorder(am_o, ord); am_o[, ord := NULL]
tot_o <- ds_layer_totals(occ_long, A, areas, EXTRA, name_fun = function(ly, lbl)
  sub(" units\\)$", sprintf(" units, %d with records)", uniqueN(occ_long[layer == ly, area_code])), lbl))
tot_o[, `:=`(Records = NA_integer_, `Species Predicted (range map)` = NA_integer_, `Species Recorded and Predicted` = NA_integer_)]
for (i in seq_len(nrow(tot_o))) {
  code <- tot_o$`Area Code`[i]
  ly <- names(DS_TOTAL_LBL)[vapply(DS_TOTAL_LBL, `[`, "", 1) == code]
  if (length(ly)) { lid <- ly; lsel <- loc_area[layer == lid, unique(loc)]; s_ <- unique(occ_long[layer == lid, sci_name]); p_ <- unique(rng_long[layer == lid, sci_name]) }
  else { ct <- tot_o$Country[i]; codes <- areas[layer == "pa" & country == ct, area_code]
         lsel <- loc_area[layer == "pa" & area_code %in% codes, unique(loc)]
         s_ <- unique(occ_long[layer == "pa" & area_code %in% codes, sci_name]); p_ <- unique(rng_long[layer == "pa" & area_code %in% codes, sci_name]) }
  set(tot_o, i, "Records", as.integer(sum(pts[J(lsel), n_rec, nomatch = 0L])))
  set(tot_o, i, "Species Predicted (range map)", length(p_))
  set(tot_o, i, "Species Recorded and Predicted", length(intersect(s_, p_)))
}
tot_o[, `Species in IUCN Range Maps` := NULL]
am_o <- rbindlist(list(am_o, tot_o), fill = TRUE)
ds_check(sxa_o, spl_o, am_o, areas, what = "Birds - Occurrences")

# crosswalk sheet (eBird / Clements -> BirdLife)
xws <- unique(pts[, .(ebird_name, sci_name)])
nper <- xws[, .N, by = sci_name]
rec_e <- pts[, .(records = sum(n_rec)), by = ebird_name]
xws <- merge(xws, rec_e, by = "ebird_name")
xws[, relation := fcase(ebird_name == sci_name & nper$N[match(sci_name, nper$sci_name)] == 1, "same species, same name",
                        nper$N[match(sci_name, nper$sci_name)] > 1, "several eBird species = one BirdLife species (lumped by BirdLife)",
                        default = "same species, different name")]
xws <- xws[order(sci_name, ebird_name), .(`eBird (Clements 2024) Name` = ebird_name, `BirdLife / HBW Name` = sci_name,
                                          Relation = relation, `Cleaned eBird Records (study region)` = records)]

#### 9. WRITE ####
T_R <- "NCI Bird Conservation  |  Species Ranges (BirdLife International & HBW range maps)"
T_O <- "NCI Bird Conservation  |  Occurrence Records (eBird, cleaned as in Report No. 02)"
meta_extra <- rbind(
  c("Family (English)", "English name of the family (BirdLife).", "Species List"),
  c("Small-Range (<100k km2) / Small-Range Species (<100k km2)", "Range smaller than 100,000 km2 (kept from earlier versions).", "Species List, Area Metrics"),
  c("Migration Type / Migratory Species / Full Migrants / Altitudinal Migrants / Nomadic Species", "Movement strategy (BirdLife): Not a Migrant, Full Migrant, Altitudinal Migrant, Nomadic, Unknown. Migratory Species = Full + Altitudinal + Nomadic.", "Species List, Area Metrics"),
  c("Boreal Migrant / Boreal Migrants", "Yes for Nearctic-Neotropical migrants (breed in North America, winter in the Neotropics).", "Species List, Area Metrics"),
  c("eBird Country Endemic / eBird Endemic to / eBird Country Endemics", "Endemic according to the official national checklists published through eBird (a second opinion; national lists follow other taxonomies, so the two endemic flags differ for some species).", "Species List, Area Metrics"))
wb <- openxlsx::createWorkbook()
ds_add_sheet(wb, "Species x Area", paste0(T_R, "  |  Species x Area"), sxa_r)
ds_add_sheet(wb, "Species List", paste0(T_R, "  |  Species List"), spl_r, ds_numfmt)
ds_add_sheet(wb, "Area Metrics", paste0(T_R, "  |  Area Metrics  (last rows: Layer Total = unions of species)"), am_r, ds_numfmt)
ds_add_meta(wb, paste0(T_R, "  |  Column Descriptions"), ds_usage("ranges"), rbind(ds_core_meta(G), meta_extra,
  c("BASIS OF THE FILE", "BirdLife International & Handbook of the Birds of the World (2024) range maps (breeding and resident ranges) intersected with the six layers; attributes from the IUCN Red List (BirdLife). See Report No. 02, Methods.", "all")))
ds_save(wb, file.path(OUT_DIR, sprintf("NCI_Bird_SpeciesByArea_Ranges_%s_%s.xlsx", DS_VERSION, DS_YEAR)))

G$kind <- "occurrences"
G$records_note <- "Counted from the cleaned eBird file of Report No. 02, which holds one row per species and location with the number of records at that location; a location inside two overlapping areas counts in both."
G$years_note <- if (!is.null(yrs)) "Taken from the raw eBird observations of the same species at the same location (~11 m) that passed the cleaning; blank when no dated observation could be matched. eBird files historical checklists of unknown date under the year 1800: those count as undated." else "Not available in this version: the cleaned eBird file has no dates."
wb <- openxlsx::createWorkbook()
ds_add_sheet(wb, "Species x Area", paste0(T_O, "  |  Species x Area (species RECORDED in each area)"), sxa_o)
ds_add_sheet(wb, "Species List", paste0(T_O, "  |  Species List (species recorded in the five countries + species predicted for the NCI Protected Areas)"), spl_o, ds_numfmt)
ds_add_sheet(wb, "Area Metrics", paste0(T_O, "  |  Area Metrics  (last rows: Layer Total = unions of species)"), am_o, ds_numfmt)
ds_add_meta(wb, paste0(T_O, "  |  Column Descriptions"), ds_usage("occurrences"), rbind(ds_core_meta(G), meta_extra,
  c("eBird (Clements) Name(s)", "Name(s) under which eBird (Clements Checklist 2024) records the species. Where BirdLife lumps several eBird species into one, all are listed and their records are added up.", "Species List"),
  c("BirdLife Range Map in the Region", "No for species recorded by eBird that have no BirdLife range map in the study region (mostly vagrants and seabirds): they have no Global Range Area, Range-Restricted or WEGE value.", "Species List"),
  c("Documentation Verdict", "For species predicted for the NCI Protected Areas: recorded in NCI areas / recorded elsewhere in the five countries, not yet in an NCI area / no cleaned eBird record in the five countries.", "Species List"),
  c("Records / Occupied 1-km Cells / Effort Class", "Records inside the area; 1-km cells (Equal Earth projection) with at least one record; effort class by records (none, 1-9, 10-99, 100-999, 1000+).", "Area Metrics"),
  c("Species Predicted (range map) / Species Recorded and Predicted / Precision / Recovery", "Species predicted by the range maps in the area; species both recorded and predicted; Precision = recorded and predicted / recorded; Recovery = recorded and predicted / predicted (how much of the expected list eBird has documented).", "Area Metrics"),
  c("eBird-BirdLife Names (sheet 5)", "The crosswalk used: every eBird (Clements 2024) name in the cleaned data and the BirdLife / HBW name it was counted under.", "eBird-BirdLife Names"),
  c("BASIS OF THE FILE", "eBird Basic Dataset (Jan 2026 release), cleaned as in Report No. 02 (complete checklists and the other filters of the report), names converted to BirdLife / HBW taxonomy with the NCI crosswalk. Records follow Clements/eBird taxonomy; species in this file follow BirdLife/HBW, so they can be compared with the Ranges file.", "all")))
ds_add_sheet(wb, "eBird-BirdLife Names", paste0(T_O, "  |  eBird (Clements) -> BirdLife (HBW) names used"), xws,
             list(`Cleaned eBird Records (study region)` = "#,##0"))
ds_save(wb, file.path(OUT_DIR, sprintf("NCI_Bird_SpeciesByArea_Occurrences_%s_%s.xlsx", DS_VERSION, DS_YEAR)))
ds_write_area_master(areas, OUT_DIR)

#### 10. SUMMARY (compare with Report No. 02) ####
pa_tot <- function(am) am[`Area Code` == "TOTAL_PA"]
ds_say("SUMMARY")
ds_say("  Ranges:      %s species in the five countries; NCI areas %s species (%s threatened, %s endemic, %s range-restricted)",
       format(am_r[`Area Code` == "TOTAL_COUNTRY", `Total Species`], big.mark = ","), format(pa_tot(am_r)$`Total Species`, big.mark = ","),
       pa_tot(am_r)$`Threatened Species (CR+EN+VU)`, pa_tot(am_r)$`Endemic Species`, pa_tot(am_r)$`Range-Restricted Species`)
ds_say("  Occurrences: %s species recorded in the five countries; NCI areas %s recorded, %s confirmed (predicted and recorded in NCI areas)",
       format(am_o[`Area Code` == "TOTAL_COUNTRY", `Total Species`], big.mark = ","), format(pa_tot(am_o)$`Total Species`, big.mark = ","),
       format(length(intersect(pa_pred, pa_rec)), big.mark = ","))
ds_say("  NCI areas without eBird records: %d of %d; projected 2030 areas without records: %d of %d",
       am_o[`Layer Type` == DS_LAYER_LBL[["pa"]] & Records == 0, .N], sum(areas$layer == "pa"),
       am_o[`Layer Type` == DS_LAYER_LBL[["potenciales"]] & Records == 0, .N], sum(areas$layer == "potenciales"))
ds_say("  Country endemics by country (Ranges, country rows): %s",
       paste(am_r[`Layer Type` == "Country", paste(Country, `Endemic Species`)], collapse = ", "))
ds_say("DONE")
