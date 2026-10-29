#..............................................................................
#                 NCI BIODIVERSITY DASHBOARD — REPTILE PIPELINE
#                     export_reptile_species_area_v1.R
#..............................................................................
#
# WHAT THIS SCRIPT DOES (plain language)
#   Writes the two Excel workbooks that go with Report No. 04, in the same
#   layout as the mammal (v2) and amphibian (v1) workbooks:
#
#     NCI_Reptile_SpeciesByArea_Ranges_v1_2026.xlsx       (what the maps predict)
#     NCI_Reptile_SpeciesByArea_Occurrences_v1_2026.xlsx  (what GBIF records show)
#
#   Each workbook has 4 sheets:
#     Species x Area  one row per species and area (long format, for pivots)
#     Species List    one row per species, with its attributes
#     Area Metrics    one row per area of the 6 layers, plus "Layer Total"
#                     rows at the end (unions of species, NOT sums)
#     Metadata        what every column means
#
#   Reptile-specific choices (they follow the report):
#     * Ranges = GARD 1.7 (the report's richness basis). The IUCN range maps
#       are shown as an extra column ("In IUCN Range Map", "Species (IUCN maps)").
#     * WEGE comes from the combined basis (GARD + IUCN-only species), as in
#       Table 6 of the report; range rarity from the GARD maps.
#     * Range-restricted = range of 10,000 km2 or less (KBA floor).
#     * Extra reptile columns: "Targeted by Hunting/Collecting (IUCN 5.1.1)",
#       elevation limits, and four detection groups in the occurrence file
#       (fossorial, lizards, snakes, turtles & crocodilians).
#     * Area names keep their Spanish accents (taken from the layer files in
#       Data/RDS), e.g. "ACMUS Piñas", "Páramo de Vida Maitamá - Sonsón".
#
#   The script checks itself: if a count differs from the pipeline's own
#   tables (richness per area, 752 / 451 species, 22 adequate inventories)
#   it stops and says where.
#
# RUN ORDER: after build_master_data_reptiles_v3.R (v3.4) and
#   build_master_data_reptiles_occ_v1.R (v1.7). It does not need the report
#   table scripts.
#
# HOW TO RUN: open in RStudio, check SECTION 0, press "Source". 1-3 minutes.
#   Needs the package openxlsx once:  install.packages("openxlsx")
#
# v1.0 (28 Oct 2026) — first version.
#..............................................................................

suppressPackageStartupMessages({
  library(dplyr)
  library(data.table)
})
for (p in c("openxlsx", "stringi", "sf")) if (!requireNamespace(p, quietly = TRUE))
  stop("Package '", p, "' is missing: run  install.packages(\"", p, "\")  once, then Source again.")

#### 0. SETTINGS ####
if (!exists("PROJECT_DIR")) PROJECT_DIR <- "Z:/NCI_2026/"
setwd(PROJECT_DIR)

IN_DIR  <- "Data/Lists/List of Reptiles/output_v3/"
OCC_DIR <- "Data/Occurrences/REPTILES_GBIF/output/"
RDS_DIR <- "Data/RDS/"
OUT_DIR <- "Docs/Report_supp/Reptiles/excel/"
VERSION <- "v1"
YEAR    <- "2026"

RR_KM2  <- 10000                       # range-restricted threshold (report §6.2)
GBIF_TEXT <- paste0("GBIF download of 8 Oct 2026 (DOI 10.15468/dl.y3q8gb; 1,026,465 records, ",
                    "1,082 datasets), cleaned as in Report No. 04, Methods 11.3")
# Expected report numbers: the script stops if the data disagree.
EXPECT_PA_PREDICTED <- 752
EXPECT_PA_RECORDED  <- 451
EXPECT_PA_ADEQUATE  <- 22

GREEN <- "#1B4332"
LAYER_LBL <- c(country = "Country", pa = "Protected Area (NCI)", programs = "NCI Program Area",
               potenciales = "Projected 2030 Area", wdpa = "WDPA Protected Area",
               kba = "Key Biodiversity Area")
LAYER_FILE <- c(country = "countries_sf.rds", pa = "pa_sf.rds", programs = "programs_sf.rds",
                potenciales = "potenciales_sf.rds", wdpa = "wdpa_sf.rds", kba = "kba_sf.rds")
LONG_LAYERS <- c("country", "pa", "programs", "potenciales")   # Species x Area sheets (as mammals)
TOTAL_LBL <- list(country = c("TOTAL_COUNTRY", "Five-country total"),
                  pa = c("TOTAL_PA", "All NCI Protected Areas"),
                  programs = c("TOTAL_PROGRAMS", "All NCI Programs"),
                  potenciales = c("TOTAL_POTENCIALES", "All Projected 2030 areas"),
                  wdpa = c("TOTAL_WDPA", "WDPA network"),
                  kba = c("TOTAL_KBA", "Key Biodiversity Areas"))
ISO_NAME <- c(CO = "Colombia", EC = "Ecuador", PE = "Peru", BO = "Bolivia", MX = "Mexico")
RR_LBL   <- "Range-Restricted (<=10k km2)"
HUNT_LBL <- "Targeted by Hunting/Collecting (IUCN 5.1.1)"
THREAT_STATUS <- c(CR = "Threatened (CR+EN+VU)", EN = "Threatened (CR+EN+VU)", VU = "Threatened (CR+EN+VU)",
                   NT = "Near Threatened (NT)", LC = "Least Concern (LC)", DD = "Data Deficient (DD)",
                   NE = "Not Evaluated (NE)")
GROUP_LBL <- c("fossorial" = "Fossorial (burrowing)", "lizards" = "Lizards", "snakes" = "Snakes",
               "turtles & crocodilians" = "Turtles & crocodilians")
# Detection groups: SAME definition as build_master_data_reptiles_occ_v1.R section 8
FOSSORIAL_FAMILIES <- c("Amphisbaenidae", "Typhlopidae", "Leptotyphlopidae", "Anomalepididae",
                        "Aniliidae", "Rhineuridae")
FOSSORIAL_GENERA   <- c("Atractus", "Geophis", "Adelphicos", "Bachia", "Calyptommatus",
                        "Ninia", "Tantilla", "Stenorrhina")
ORDER_LBL <- c(Sauria = "Sauria (lizards and worm lizards)", Serpentes = "Serpentes (snakes)",
               Testudines = "Testudines (turtles)", Crocodylia = "Crocodylia (crocodilians)")

dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
t0 <- Sys.time()
say <- function(...) message(sprintf("[%5.0fs] ", as.numeric(difftime(Sys.time(), t0, units = "secs"))), sprintf(...))
yn  <- function(x) ifelse(is.na(x), NA_character_, ifelse(as.logical(x), "Yes", "No"))

#### 1. LOAD ####
read_tab <- function(dir, name, cols = NULL) {
  pq <- file.path(dir, paste0(name, ".parquet"))
  if (requireNamespace("arrow", quietly = TRUE) && file.exists(pq)) {
    x <- if (is.null(cols)) arrow::read_parquet(pq) else arrow::read_parquet(pq, col_select = dplyr::all_of(cols))
    return(as.data.table(x))
  }
  data.table::fread(file.path(dir, paste0(name, ".csv")), encoding = "UTF-8", select = cols, showProgress = FALSE)
}
say("Loading pipeline outputs ...")
spp    <- read_tab(IN_DIR, "rept_spp_master")
pres   <- read_tab(IN_DIR, "reptile_species_by_area_long", c("layer", "basis", "area_code", "sci_name"))
mets   <- read_tab(IN_DIR, "rept_metrics_all_bases",
                   c("layer", "area_code", "basis", "norm_name", "pais", "area_sqkm", "richness", "wege", "range_rarity"))
rdb    <- as.data.table(readRDS(file.path(IN_DIR, "taxonomy_backbone.rds"))$rdb)
rec    <- read_tab(OCC_DIR, "occ_records_in_areas", c("layer", "area_code", "gbifID", "sci_name", "year", "rec_class"))
omet   <- read_tab(OCC_DIR, "occ_metrics_by_area")
adq    <- read_tab(OCC_DIR, "occ_adequacy_area_by_group")
sbl    <- read_tab(OCC_DIR, "occ_species_by_layer")
funnel <- read_tab(OCC_DIR, "occ_filter_funnel")

# guards: the inputs must be the v3.4 / v1.7 outputs
if (!"chao2" %in% names(adq)) stop("occ_adequacy_area_by_group has no chao2 column: run build_master_data_reptiles_occ_v1.R (v1.6 or later) first.")
if (!any(pres$sci_name == "Phrynonax sexcarinatus" & pres$basis == "gard"))
  stop("The range master output is older than v3.4 (no GARD 'Phrynonax sexcarinatus'). Run build_master_data_reptiles_v3.R v3.4 first.")
if (!all(startsWith(unique(mets[layer == "programs", area_code]), "PRG_")))
  stop("The programs layer is not the new Programas Regionales (PRG_ codes). Re-run the range master.")

#### 2. AREA TABLE (names with accents) ####
# The pipeline stores names without accents (norm_name). The layer files keep
# the original spelling: find, for each layer, the text column that matches
# norm_name once accents are removed, and copy the accents back letter by letter
# (the capitalisation of norm_name is kept).
restore_accents <- function(norm, orig) {
  out <- norm
  ok  <- !is.na(norm) & !is.na(orig) & nchar(norm) == nchar(orig) &
         tolower(stringi::stri_trans_general(orig, "Latin-ASCII")) == tolower(norm)
  for (i in which(ok)) {
    nc <- strsplit(norm[i], "")[[1]]; oc <- strsplit(orig[i], "")[[1]]
    up <- nc != tolower(nc)
    oc <- ifelse(up, stringi::stri_trans_toupper(oc), stringi::stri_trans_tolower(oc))
    keep <- !grepl("[[:alpha:]]", nc)            # punctuation and digits as in norm_name
    oc[keep] <- nc[keep]
    out[i] <- paste(oc, collapse = "")
  }
  out
}
area <- unique(mets[basis == "gard", .(layer, area_code, norm_name, pais, area_sqkm)])
for (ly in names(LAYER_FILE)) {
  f <- file.path(RDS_DIR, LAYER_FILE[[ly]])
  if (!file.exists(f)) { say("  (no %s: names of layer %s left without accents)", f, ly); next }
  x <- as.data.frame(sf::st_drop_geometry(readRDS(f)))
  if (!"area_code" %in% names(x)) next
  idx  <- match(area[layer == ly, area_code], x$area_code)
  nn   <- area[layer == ly, norm_name]
  cand <- setdiff(names(x)[vapply(x, is.character, logical(1))], c("area_code", "norm_name", "pais"))
  best <- NULL; best_n <- 0
  for (cc in cand) {
    v <- enc2utf8(as.character(x[[cc]][idx]))
    n <- sum(!is.na(v) & tolower(stringi::stri_trans_general(v, "Latin-ASCII")) == tolower(nn), na.rm = TRUE)
    if (n > best_n) { best <- v; best_n <- n }
  }
  if (!is.null(best)) area[layer == ly, norm_name := restore_accents(nn, best)]
}
# Names written all in capitals (most Ecuadorian units) -> title case, as on the
# report tables: "ACMUS EL CHACO" -> "ACMUS El Chaco".
SMALL <- c("de", "del", "la", "las", "los", "el", "y", "e", "para")
title_es <- function(x) vapply(strsplit(stringi::stri_trans_tolower(x), " "), function(w)
  paste(ifelse(seq_along(w) > 1 & w %in% SMALL, w,
               paste0(stringi::stri_trans_toupper(stringi::stri_sub(w, 1, 1)), stringi::stri_sub(w, 2))),
        collapse = " "), "")
core <- sub(" ext$", "", area$norm_name)                  # "CERRO PLATEADO ext" counts as capitals
caps <- !is.na(core) & core == stringi::stri_trans_toupper(core) & grepl("[A-Z]{3}", core)
area[caps, norm_name := paste0(title_es(sub(" ext$", "", norm_name)), ifelse(grepl(" ext$", norm_name), " ext", ""))]
area[caps, norm_name := gsub("-([[:lower:]])", "-\\U\\1", norm_name, perl = TRUE)]   # "El Airo-Tundurama"
area[, norm_name := gsub("^Acus ", "ACUS ", gsub("^Acmus ", "ACMUS ", gsub("^Spacus ", "SPACUS ", norm_name)))]
for (w in c("el", "la", "las", "los"))        # article that is part of the name: "ACMUS El Chaco"
  area[, norm_name := sub(paste0("^(ACMUS|ACUS|SPACUS) ", w, " "), paste0("\\1 ", stringi::stri_trans_totitle(w), " "), norm_name)]
area[, norm_name := gsub("^ACUS Provincial De ", "ACUS Provincial de ", norm_name)]
area[, lo := match(layer, names(LAYER_LBL))]
area[, `Layer Type` := LAYER_LBL[layer]]
setorder(area, lo, pais, norm_name)
area_country <- setNames(area$pais, area$area_code)

#### 3. SPECIES ATTRIBUTES ####
spp[, category := fifelse(is.na(category) | category == "", "NE", category)]
spp[, hunted := grepl("(^|;\\s*)5_1_1($|;)", fifelse(is.na(threat_codes), "", threat_codes))]
spp[, trend := fifelse(category == "NE", "Not assessed",
                       fifelse(is.na(population_trend) | population_trend == "", "Unknown", population_trend))]
spp[, rr := as.logical(range_restricted)]
spp[, endemic := as.logical(endemic)]
spp[, possibly_extinct := as.logical(possibly_extinct)]
rdb[, genus := sub(" .*", "", sci_name)]
grp_of <- function(sci) {
  i <- match(sci, rdb$sci_name); fam <- rdb$rdb_family[i]; ord <- rdb$rdb_order[i]
  genus <- sub(" .*", "", sci)
  fcase(fam %in% FOSSORIAL_FAMILIES | genus %in% FOSSORIAL_GENERA, "fossorial",
        ord %in% c("Testudines", "Crocodylia"), "turtles & crocodilians",
        ord %in% "Serpentes", "snakes",
        default = "lizards")
}
attr_cols <- c("sci_name", "category", "trend", "endemic", "rr", "possibly_extinct", "hunted", "population_trend")
A <- spp[, ..attr_cols]

# indicator counts for any set of (area, species) rows
count_block <- function(dt, by) {
  d <- merge(dt, A, by = "sci_name", all.x = TRUE)
  d[, .(n = uniqueN(sci_name),
        thr = sum(category %in% c("CR", "EN", "VU")),
        end = sum(endemic %in% TRUE),
        rr  = sum(rr %in% TRUE),
        dec = sum(population_trend %in% "Decreasing"),
        sta = sum(population_trend %in% "Stable"),
        inc = sum(population_trend %in% "Increasing"),
        pe  = sum(possibly_extinct %in% TRUE),
        hun = sum(hunted %in% TRUE),
        dd  = sum(category %in% "DD"),
        ne  = sum(category %in% "NE" | is.na(category))), by = by]
}

#### 4. RANGES WORKBOOK ####
say("Ranges workbook ...")
g  <- unique(pres[basis == "gard", .(layer, area_code, sci_name)])
iu <- unique(pres[basis == "iucn", .(layer, area_code, sci_name)])

# 4a Species x Area (GARD presences of the 4 main layers)
sxa <- g[layer %in% LONG_LAYERS]
sxa[, in_iucn := paste(layer, area_code, sci_name) %chin% iu[, paste(layer, area_code, sci_name)]]
sxa[, lo := match(layer, names(LAYER_LBL))]
setorder(sxa, lo, area_code, sci_name)
sxa_r <- data.table(`Area Code` = sxa$area_code, `Scientific Name` = sxa$sci_name,
                    `Layer Type` = LAYER_LBL[sxa$layer], Country = area_country[sxa$area_code],
                    `In IUCN Range Map` = yn(sxa$in_iucn))

# 4b Species List (every species with a range map in the five countries)
s <- copy(spp)[order(sci_name)]
spl_r <- data.table(
  `Scientific Name` = s$sci_name,
  Family = s$family_report,
  `Family (Reptile Database 2026)` = s$family,
  Order = unname(ORDER_LBL[s$order]),
  `Detection Group` = unname(GROUP_LBL[grp_of(s$sci_name)]),
  `IUCN Category` = s$category,
  `Threat Status` = unname(THREAT_STATUS[s$category]),
  `Population Trend` = s$trend,
  `Possibly Extinct (CR-PE)` = yn(fifelse(is.na(s$possibly_extinct), FALSE, s$possibly_extinct)),
  `Country Endemic` = yn(s$endemic),
  `Endemic to` = unname(ISO_NAME[fifelse(s$endemic %in% TRUE, s$endemic_country, NA_character_)]),
  `GARD Range Area (km2)` = round(as.numeric(s$range_area_gard_km2)),
  `IUCN Range Area (km2)` = round(as.numeric(s$range_area_iucn_km2)),
  `Range Area Used (km2)` = round(as.numeric(s$range_area_km2)),
  RR = yn(s$rr),
  HUNT = yn(s$hunted),
  `Elevation Min (m)` = suppressWarnings(as.numeric(s$elev_min)),
  `Elevation Max (m)` = suppressWarnings(as.numeric(s$elev_max)),
  `Range Maps` = fcase(s$in_gard %in% TRUE & s$in_iucn_map %in% TRUE, "GARD and IUCN",
                       s$in_gard %in% TRUE, "GARD only", default = "IUCN only"),
  Marine = yn(s$is_marine_only),
  `Year Described` = s$year_described)
setnames(spl_r, c("RR", "HUNT"), c(RR_LBL, HUNT_LBL))

# 4c Area Metrics
cb  <- count_block(g, c("layer", "area_code"))
ciu <- iu[, .(n_iucn = uniqueN(sci_name)), by = .(layer, area_code)]
mw  <- mets[basis == "combined", .(layer, area_code, wege)]
mr  <- mets[basis == "gard", .(layer, area_code, range_rarity, richness)]
am  <- Reduce(function(a, b) merge(a, b, by = c("layer", "area_code"), all.x = TRUE),
              list(area[, .(layer, area_code, `Layer Type`, pais, norm_name, area_sqkm, lo)], cb, ciu, mw, mr))
for (v in c("n", "thr", "end", "rr", "dec", "sta", "inc", "pe", "hun", "dd", "ne", "n_iucn")) am[is.na(get(v)), (v) := 0L]
bad <- am[n != fcoalesce(as.integer(richness), 0L)]
if (nrow(bad)) stop(nrow(bad), " areas differ from rept_metrics_all_bases (gard richness), e.g. ", bad$area_code[1])
setorder(am, lo, pais, norm_name)
am_r <- am[, .(`Area Code` = area_code, `Layer Type`, Country = pais, `Area Name` = norm_name,
               `Area (km2)` = round(area_sqkm, 2), `Total Species` = n,
               `Species per km2` = round(n / area_sqkm, 4),
               `Threatened Species (CR+EN+VU)` = thr, `% Threatened` = round(100 * thr / pmax(n, 1), 1),
               `Endemic Species` = end, RR = rr, `Decreasing Species` = dec, `Stable Species` = sta,
               `Increasing Species` = inc, `Possibly Extinct (CR-PE)` = pe, HUNT = hun,
               `Data Deficient` = dd, `Not Evaluated (NE)` = ne, `Species (IUCN maps)` = n_iucn,
               WEGE = round(wege, 4), `Range Rarity` = round(range_rarity, 6))]
# Layer Total rows (unions)
tot_row <- function(code, lbl, ctry, dt_g, dt_i) {
  c1 <- count_block(dt_g[, .(sci_name, k = 1L)], "k")
  data.table(`Area Code` = code, `Layer Type` = "Layer Total (union of species)", Country = ctry,
             `Area Name` = lbl, `Total Species` = c1$n, `Threatened Species (CR+EN+VU)` = c1$thr,
             `% Threatened` = round(100 * c1$thr / max(c1$n, 1), 1), `Endemic Species` = c1$end, RR = c1$rr,
             `Decreasing Species` = c1$dec, `Stable Species` = c1$sta, `Increasing Species` = c1$inc,
             `Possibly Extinct (CR-PE)` = c1$pe, HUNT = c1$hun, `Data Deficient` = c1$dd,
             `Not Evaluated (NE)` = c1$ne, `Species (IUCN maps)` = uniqueN(dt_i$sci_name))
}
tots <- list()
for (ly in names(LAYER_LBL)) {
  tots[[ly]] <- tot_row(TOTAL_LBL[[ly]][1], sprintf("%s (%d units)", TOTAL_LBL[[ly]][2], sum(area$layer == ly)),
                        "All", unique(g[layer == ly, .(sci_name)]), unique(iu[layer == ly, .(sci_name)]))
}
for (ct in sort(unique(area[layer == "pa", pais]))) {
  codes <- area[layer == "pa" & pais == ct, area_code]
  tots[[ct]] <- tot_row(paste0("TOTAL_PA_", toupper(ct)), sprintf("NCI Protected Areas - %s (%d units)", ct, length(codes)),
                        ct, unique(g[layer == "pa" & area_code %in% codes, .(sci_name)]),
                        unique(iu[layer == "pa" & area_code %in% codes, .(sci_name)]))
}
am_r <- rbindlist(c(list(am_r), tots), fill = TRUE)
setnames(am_r, c("RR", "HUNT"), c(RR_LBL, HUNT_LBL))
n_pa <- am_r[`Area Code` == "TOTAL_PA", `Total Species`]
if (n_pa != EXPECT_PA_PREDICTED) stop("NCI Protected Areas hold ", n_pa, " GARD species, the report says ", EXPECT_PA_PREDICTED)

#### 5. OCCURRENCES WORKBOOK ####
say("Occurrences workbook ...")
pred_key <- g[, paste(layer, area_code, sci_name)]
# 5a Species x Area (species RECORDED in each area)
r4 <- rec[layer %in% LONG_LAYERS]
so <- r4[, .(Records = .N, Specimens = sum(grepl("^specimen", rec_class)),
             fy = suppressWarnings(min(as.numeric(year), na.rm = TRUE)), ly = suppressWarnings(max(as.numeric(year), na.rm = TRUE))),
         by = .(layer, area_code, sci_name)]
so[!is.finite(fy), fy := NA]; so[!is.finite(ly), ly := NA]
so[, lo := match(layer, names(LAYER_LBL))]
setorder(so, lo, area_code, sci_name)
sxa_o <- data.table(`Area Code` = so$area_code, `Scientific Name` = so$sci_name, `Layer Type` = LAYER_LBL[so$layer],
                    Country = area_country[so$area_code], Records = so$Records,
                    `Museum Specimens` = so$Specimens,
                    `First Year` = as.integer(so$fy), `Last Year` = as.integer(so$ly),
                    `Predicted by Range Map` = yn(so[, paste(layer, area_code, sci_name)] %chin% pred_key))

# 5b Species List: recorded in the five countries + predicted for the NCI PAs
ctry   <- sbl[layer == "country"]; pa_sb <- sbl[layer == "pa"]
u_ctry <- unique(rec[layer == "country", .(gbifID, sci_name)])[, .N, by = sci_name]
u_pa   <- unique(rec[layer == "pa", .(gbifID, sci_name)])[, .N, by = sci_name]
pa_pred <- unique(g[layer == "pa", sci_name]); pa_rec <- unique(rec[layer == "pa", sci_name])
allsp  <- sort(unique(c(ctry$sci_name, pa_pred)))
grp_all <- setNames(grp_of(allsp), allsp)
good <- adq[layer == "pa" & adequacy == "adequate", paste(area_code, group)]
pa_areas <- g[layer == "pa", .(areas = list(area_code)), by = sci_name]
si <- match(allsp, spp$sci_name); ri <- match(allsp, rdb$sci_name)
has_map <- !is.na(si)
cat_o <- fifelse(has_map, spp$category[si], "NE")
status <- fcase(allsp %in% pa_pred & allsp %in% pa_rec, "Predicted and recorded in NCI Protected Areas (confirmed)",
                allsp %in% pa_rec,                       "Recorded in NCI Protected Areas, not predicted for any of them",
                allsp %in% pa_pred,                      "Predicted for NCI Protected Areas, not recorded in them",
                default =                                "Recorded only outside the NCI Protected Areas")
verdict <- vapply(seq_along(allsp), function(i) {
  sp <- allsp[i]
  if (!sp %in% pa_pred) return("")
  if (sp %in% pa_rec) return("recorded in NCI areas")
  if (sp %in% ctry$sci_name) return("recorded elsewhere, not yet in an NCI area")
  ar <- pa_areas[sci_name == sp, areas][[1]]
  if (any(paste(ar, grp_all[[sp]]) %in% good)) return("never recorded although its group is well surveyed in one of its areas")
  "never recorded; its group is not well surveyed where it is predicted"
}, character(1))
spl_o <- data.table(
  `Scientific Name` = allsp,
  Family = fifelse(has_map, spp$family_report[si], rdb$rdb_family[ri]),
  Order = unname(ORDER_LBL[fifelse(has_map, spp$order[si], rdb$rdb_order[ri])]),
  `Detection Group` = unname(GROUP_LBL[grp_all]),
  `IUCN Category` = cat_o,
  `Threat Status` = fifelse(has_map, unname(THREAT_STATUS[cat_o]), "Not linked (no range map)"),
  `Population Trend` = fifelse(has_map, spp$trend[si], "Not linked (no range map)"),
  `Country Endemic` = fifelse(has_map, yn(spp$endemic[si]), "Unknown (no range map)"),
  RR = fifelse(has_map, yn(spp$rr[si]), "Unknown (no range map)"),
  `Range Map (GARD or IUCN)` = yn(has_map),
  `Records (five countries)` = fcoalesce(u_ctry$N[match(allsp, u_ctry$sci_name)], 0L),
  `Last Year Recorded (five countries)` = as.integer(ctry$year_last[match(allsp, ctry$sci_name)]),
  `Records in NCI Protected Areas` = fcoalesce(u_pa$N[match(allsp, u_pa$sci_name)], 0L),
  `Last Year Recorded in NCI Protected Areas` = as.integer(pa_sb$year_last[match(allsp, pa_sb$sci_name)]),
  `Year Described` = rdb$year_described[ri],
  `Status in NCI Protected Areas` = status,
  `Documentation Verdict` = verdict)
setnames(spl_o, "RR", sub("Range-Restricted", "Range-Restricted", RR_LBL))
if (length(pa_rec) != EXPECT_PA_RECORDED) stop("Species recorded in NCI Protected Areas: ", length(pa_rec), ", the report says ", EXPECT_PA_RECORDED)

# 5c Area Metrics (all areas of the six layers, also those without records)
ro  <- unique(rec[, .(layer, area_code, sci_name)])
cbo <- count_block(ro, c("layer", "area_code"))
yrs <- rec[, .(fy = suppressWarnings(min(as.numeric(year), na.rm = TRUE)), ly = suppressWarnings(max(as.numeric(year), na.rm = TRUE))), by = .(layer, area_code)]
yrs[!is.finite(fy), fy := NA]; yrs[!is.finite(ly), ly := NA]
both <- merge(ro, g, by = c("layer", "area_code", "sci_name"))[, .(n_both = .N), by = .(layer, area_code)]
npred <- g[, .(n_pred = .N), by = .(layer, area_code)]
ao <- Reduce(function(a, b) merge(a, b, by = c("layer", "area_code"), all.x = TRUE),
             list(area[, .(layer, area_code, `Layer Type`, pais, norm_name, area_sqkm, lo)], cbo, yrs, both, npred,
                  omet[, .(layer, area_code, n_records, n_cells, n_species_recorded)]))
for (v in c("n", "thr", "end", "rr", "dec", "sta", "inc", "n_both", "n_pred", "n_records", "n_cells")) ao[is.na(get(v)), (v) := 0L]
bad <- ao[!is.na(n_species_recorded) & n != n_species_recorded]
if (nrow(bad)) stop(nrow(bad), " areas differ from occ_metrics_by_area (species recorded), e.g. ", bad$area_code[1])
eff <- function(n) fcase(n == 0, "none", n < 10, "1-9", n < 100, "10-99", n < 1000, "100-999", default = "1000+")
setorder(ao, lo, pais, norm_name)
am_o <- ao[, .(`Area Code` = area_code, `Layer Type`, Country = pais, `Area Name` = norm_name,
               `Area (km2)` = round(area_sqkm, 2), `Total Species Recorded` = n,
               `Species per km2` = round(n / area_sqkm, 4),
               `Threatened Species Recorded (CR+EN+VU)` = thr,
               `% Threatened` = fifelse(n > 0, round(100 * thr / pmax(n, 1), 1), NA_real_),
               `Endemic Species Recorded` = end, `Range-Restricted Recorded (<=10k km2)` = rr,
               `Decreasing Species` = dec, `Stable Species` = sta, `Increasing Species` = inc,
               Records = as.integer(n_records), `Occupied 1-km Cells` = as.integer(n_cells),
               `Effort Class` = eff(n_records), `First Year` = as.integer(fy), `Last Year` = as.integer(ly),
               `Species Predicted (range map)` = n_pred, `Species Recorded and Predicted` = n_both,
               Precision = fifelse(n > 0, round(n_both / pmax(n, 1), 3), NA_real_),
               Recovery = fifelse(n_pred > 0, round(n_both / pmax(n_pred, 1), 3), NA_real_),
               layer)]
# group blocks (Chao2 / coverage / adequacy)
am_o[, `Groups Adequately Surveyed` := 0L]
for (gk in names(GROUP_LBL)) {
  gl <- GROUP_LBL[[gk]]
  q  <- adq[group == gk, .(layer, `Area Code` = area_code, obs = as.integer(n_species_obs),
                           chao = round(as.numeric(chao2), 1), comp = round(as.numeric(completeness), 2),
                           cov = round(as.numeric(coverage), 2), adeq = adequacy)]
  am_o <- merge(am_o, q, by = c("layer", "Area Code"), all.x = TRUE, sort = FALSE)
  am_o[, `Groups Adequately Surveyed` := `Groups Adequately Surveyed` + (adeq %in% "adequate")]
  setnames(am_o, c("obs", "chao", "comp", "cov", "adeq"),
           paste(gl, c("Observed", "Chao2 Estimate", "Completeness", "Coverage", "Adequacy"), sep = " | "))
}
am_o[, ord := match(`Area Code`, area$area_code)]; setorder(am_o, ord); am_o[, c("ord", "layer") := NULL]
grp_cols <- grep(" \\| ", names(am_o), value = TRUE)
setcolorder(am_o, c(setdiff(names(am_o), c("Groups Adequately Surveyed", grp_cols)), "Groups Adequately Surveyed", grp_cols))
n_adq <- sum(am_o[`Layer Type` == LAYER_LBL[["pa"]], `Groups Adequately Surveyed`])
if (n_adq != EXPECT_PA_ADEQUATE) stop("Adequate inventories in NCI Protected Areas: ", n_adq, ", the report says ", EXPECT_PA_ADEQUATE)
tot_o <- rbindlist(lapply(names(LAYER_LBL), function(ly) {
  s_ <- unique(rec[layer == ly, sci_name]); p_ <- unique(g[layer == ly, sci_name])
  c1 <- count_block(data.table(sci_name = s_, k = 1L), "k")
  data.table(`Area Code` = TOTAL_LBL[[ly]][1], `Layer Type` = "Layer Total (union of species)", Country = "All",
             `Area Name` = sprintf("%s (%d units, %d with records)", TOTAL_LBL[[ly]][2], sum(area$layer == ly),
                                   uniqueN(rec[layer == ly, area_code])),
             `Total Species Recorded` = length(s_), `Threatened Species Recorded (CR+EN+VU)` = c1$thr,
             `Endemic Species Recorded` = c1$end, `Range-Restricted Recorded (<=10k km2)` = c1$rr,
             Records = uniqueN(rec[layer == ly, gbifID]),
             `Species Predicted (range map)` = length(p_), `Species Recorded and Predicted` = length(intersect(s_, p_)))
}))
am_o <- rbindlist(list(am_o, tot_o), fill = TRUE)

#### 6. EXCEL WRITER ####
hs <- openxlsx::createStyle(fontColour = "#FFFFFF", fgFill = GREEN, textDecoration = "bold", halign = "left")
ts <- openxlsx::createStyle(fontColour = GREEN, textDecoration = "bold")
ws_ <- openxlsx::createStyle(wrapText = TRUE, valign = "top")
add_sheet <- function(wb, name, title, df, numfmt = list()) {
  openxlsx::addWorksheet(wb, name)
  openxlsx::writeData(wb, name, title, startRow = 1, startCol = 1)
  openxlsx::addStyle(wb, name, ts, rows = 1, cols = 1)
  openxlsx::writeData(wb, name, as.data.frame(df), startRow = 2, headerStyle = hs, keepNA = FALSE)
  openxlsx::freezePane(wb, name, firstActiveRow = 3)
  openxlsx::addFilter(wb, name, rows = 2, cols = seq_len(ncol(df)))
  w <- vapply(names(df), function(cn) {
    v <- head(as.character(df[[cn]]), 500); min(60, max(nchar(cn), nchar(v), na.rm = TRUE) + 2)
  }, numeric(1))
  openxlsx::setColWidths(wb, name, cols = seq_len(ncol(df)), widths = w)
  for (cn in names(numfmt)) {
    j <- match(cn, names(df)); if (is.na(j)) next
    openxlsx::addStyle(wb, name, openxlsx::createStyle(numFmt = numfmt[[cn]]),
                       rows = 3:(nrow(df) + 2), cols = j, gridExpand = TRUE, stack = TRUE)
  }
}
add_meta <- function(wb, title, usage, rows, extra = NULL) {
  nm <- "Metadata"; openxlsx::addWorksheet(wb, nm)
  openxlsx::writeData(wb, nm, title, startRow = 1); openxlsx::addStyle(wb, nm, ts, rows = 1, cols = 1)
  openxlsx::mergeCells(wb, nm, cols = 1:3, rows = 2)
  openxlsx::writeData(wb, nm, usage, startRow = 2); openxlsx::addStyle(wb, nm, ws_, rows = 2, cols = 1)
  openxlsx::setRowHeights(wb, nm, rows = 2, heights = 75)
  m <- data.frame(Column = rows[, 1], Description = rows[, 2], Sheet = rows[, 3], check.names = FALSE)
  openxlsx::writeData(wb, nm, m, startRow = 3, headerStyle = hs)
  openxlsx::addStyle(wb, nm, ws_, rows = 4:(nrow(m) + 3), cols = 1:3, gridExpand = TRUE)
  if (!is.null(extra)) {
    r0 <- nrow(m) + 6
    openxlsx::writeData(wb, nm, extra$title, startRow = r0); openxlsx::addStyle(wb, nm, ts, rows = r0, cols = 1)
    openxlsx::writeData(wb, nm, extra$table, startRow = r0 + 1, headerStyle = openxlsx::createStyle(textDecoration = "bold"))
  }
  openxlsx::setColWidths(wb, nm, cols = 1:3, widths = c(34.7, 110.7, 26.7))
  openxlsx::freezePane(wb, nm, firstActiveRow = 4)
}
M <- function(...) matrix(c(...), ncol = 3, byrow = TRUE)

#### 7. WRITE: RANGES ####
T_R <- "NCI Reptile Conservation  |  Species Ranges (GARD 1.7 / IUCN Red List / Reptile Database 2026)"
wb <- openxlsx::createWorkbook()
add_sheet(wb, "Species x Area", paste0(T_R, "  |  Species x Area"), sxa_r)
add_sheet(wb, "Species List", paste0(T_R, "  |  Species List"), spl_r,
          list(`GARD Range Area (km2)` = "#,##0", `IUCN Range Area (km2)` = "#,##0", `Range Area Used (km2)` = "#,##0"))
add_sheet(wb, "Area Metrics", paste0(T_R, "  |  Area Metrics  (last rows: Layer Total = unions of species)"), am_r,
          list(`Area (km2)` = "#,##0.00", `Species per km2` = "0.0000", WEGE = "0.0000", `Range Rarity` = "0.000000"))
add_meta(wb, paste0(T_R, "  |  Column Descriptions"),
  paste("USAGE: 'Species x Area' is in long format: each row is one species predicted in one area (its GARD 1.7 range map overlaps the area).",
        "To enrich rows with species attributes, use VLOOKUP on Scientific Name against the Species List sheet; for area attributes, use VLOOKUP",
        "on Area Code against the Area Metrics sheet. In Excel: Insert > PivotTable for instant summaries by area, family or threat status.",
        "The last rows of Area Metrics (Layer Type = Layer Total) hold unions of species per layer and per country for the Protected Areas;",
        "use them instead of summing areas, and filter them out before summing."),
  M("Area Code", "Unique identifier of each area. Join to Area Metrics on this column. NCI Programs are the ten Programas Regionales (PRG_0001-PRG_0010, October 2026).", "Species x Area, Area Metrics",
    "Scientific Name", "Species name following The Reptile Database (June 2026). GARD and IUCN names were reconciled to it (Report No. 04, Methods 11.2). Join to Species List on this column.", "Species x Area, Species List",
    "Layer Type", "Country, Protected Area (NCI), NCI Program Area, Projected 2030 Area, WDPA Protected Area, Key Biodiversity Area. Species x Area holds the first four; Area Metrics holds all six.", "all",
    "Country", "Country of the area (Mexico, Colombia, Ecuador, Peru, Bolivia). For the Country layer it is the country itself.", "Species x Area, Area Metrics",
    "In IUCN Range Map", "Yes when the IUCN Red List range map of the species also overlaps the same area. The report counts species on the GARD maps; the IUCN maps are a second opinion (Table 1, IUCN column).", "Species x Area",
    "Family / Family (Reptile Database 2026)", "Family as used in the report (as GARD and IUCN give it, e.g. Dipsadidae separate from Colubridae) and family in The Reptile Database 2026 (which merges Dipsadidae into Colubridae).", "Species List",
    "Order / Detection Group", "Order (Sauria includes the worm lizards, Amphisbaenia). Detection Group: survey group used for the adequacy analysis (fossorial = worm lizards, blind and thread snakes, and burrowing genera such as Atractus, Geophis, Tantilla; turtles & crocodilians; snakes; lizards).", "Species List",
    "IUCN Category / Threat Status", "IUCN Red List category (CR, EN, VU, NT, LC, DD); NE = no IUCN assessment found. Threat Status groups CR+EN+VU as Threatened.", "Species List",
    "Population Trend", "Global trend from the IUCN assessment: Decreasing, Stable, Increasing, Unknown (assessed, trend unknown), Not assessed.", "Species List",
    "Possibly Extinct (CR-PE)", "Yes when IUCN tags the species Critically Endangered (Possibly Extinct). It is still counted where its range map overlaps the area.", "Species List, Area Metrics",
    "Country Endemic / Endemic to", "Yes when the species lives in a single country and it is one of the five NCI countries (IUCN country list; for species not assessed, at least 98% of the GARD range in one country). Endemic to = that country.", "Species List",
    "GARD / IUCN Range Area (km2)", "Area of the whole GARD 1.7 range map and of the IUCN native, extant range map of the species (equal-area projection).", "Species List",
    "Range Area Used (km2)", "Range size used for range restriction, range rarity and WEGE: GARD where it exists, otherwise IUCN.", "Species List",
    RR_LBL, "Yes when the range is 10,000 km2 or less. KBA rule: lowest quartile of the range sizes of the reptiles of the five countries (2,534 km2), with the KBA floor of 10,000 km2 applied.", "Species List, Area Metrics",
    HUNT_LBL, "Yes when IUCN lists threat 5.1.1 (hunting and collecting, species intentionally targeted: pet trade, meat, skins, eggs).", "Species List, Area Metrics",
    "Elevation Min / Max (m)", "Elevation limits of the species from the IUCN assessment (blank when not given).", "Species List",
    "Range Maps / Marine", "Which range maps exist for the species (GARD and IUCN, GARD only, IUCN only) and whether it is a marine species (absent from GARD).", "Species List",
    "Year Described", "Year the species was scientifically described (The Reptile Database).", "Species List",
    "Area Name / Area (km2)", "Name as supplied by NCI (accents as in the original layer) and size of the area (equal-area projection).", "Area Metrics",
    "Total Species", "Number of distinct species whose GARD 1.7 range overlaps the area.", "Area Metrics",
    "Species per km2", "Total Species divided by area. Dominated by area size; use with care.", "Area Metrics",
    "Threatened Species (CR+EN+VU) / % Threatened", "Species in IUCN category CR, EN or VU, and their share of Total Species.", "Area Metrics",
    "Endemic Species", "Species endemic to a single NCI country (see Country Endemic).", "Area Metrics",
    "Decreasing / Stable / Increasing Species", "Species by IUCN global population trend. Species with unknown trend or no assessment are not counted in these three columns.", "Area Metrics",
    "Data Deficient / Not Evaluated (NE)", "Species in IUCN category DD / without an IUCN assessment.", "Area Metrics",
    "Species (IUCN maps)", "Number of distinct species whose IUCN range map overlaps the area (the IUCN column of Table 1 in the report).", "Area Metrics",
    "WEGE", "Weighted Endemism and Global Endangerment (Farooq et al. 2020): sum over CR, EN and VU species of sqrt(fraction of the species' whole range inside the area) x extinction weight (CR 0.9688, EN 0.4276, VU 0.0513). Includes threatened species mapped only by IUCN (e.g. sea turtles), as in Table 6 of the report. Only for Protected Areas, Programs and Projected 2030.", "Area Metrics",
    "Range Rarity", "Sum over species of 1 / whole-range area (km2): high where many small-range species meet.", "Area Metrics",
    "Layer Total rows (end of Area Metrics)", "Rows with Layer Type = Layer Total (union of species): counts are UNIONS over all areas of the layer (a species in many areas counts once), also for the NCI Protected Areas of each country. Filter these rows out before summing or pivoting areas. Area, WEGE and rarity are blank in these rows.", "Area Metrics",
    "Map corrections", "GARD 1.7 draws the American crocodile (Crocodylus acutus) across Amazonian and Andean Ecuador: it is counted only where its IUCN map also reaches. GARD's Phrynonax poecilonotus in Colombia, Ecuador, Peru and Bolivia is P. sexcarinatus (Reptile Database 2026).", "all",
    "BASIS OF THE FILE", "GARD 1.7 range maps (Roll et al. 2017; Caetano et al. 2022) harmonised to The Reptile Database (June 2026). Status, trend, threats and elevation: IUCN Red List. See Report No. 04, Methods 11.1, 11.2 and 11.5.", "all"))
f_r <- file.path(OUT_DIR, sprintf("NCI_Reptile_SpeciesByArea_Ranges_%s_%s.xlsx", VERSION, YEAR))
openxlsx::saveWorkbook(wb, f_r, overwrite = TRUE)
say("  saved %s", f_r)

#### 8. WRITE: OCCURRENCES ####
T_O <- "NCI Reptile Conservation  |  Occurrence Records (GBIF)"
fun <- data.frame(Step = sub(" .*", "", funnel$step), `Cleaning step` = sub("^\\S+ ", "", funnel$step),
                  `Records remaining` = as.integer(funnel$records), check.names = FALSE)
fun <- rbind(fun, data.frame(Step = "6", `Cleaning step` = paste("inside at least one of the 185 NCI Protected Areas",
              "(unique records; a record in 2-3 overlapping units is counted once)"),
              `Records remaining` = uniqueN(rec[layer == "pa", gbifID]), check.names = FALSE))
wb <- openxlsx::createWorkbook()
add_sheet(wb, "Species x Area", paste0(T_O, "  |  Species x Area (species RECORDED in each area)"), sxa_o)
add_sheet(wb, "Species List", paste0(T_O, "  |  Species List (species recorded + species predicted for the NCI Protected Areas)"), spl_o)
add_sheet(wb, "Area Metrics", paste0(T_O, "  |  Area Metrics  (right-hand blocks: Chao2 and coverage by detection group; last rows: Layer Total = unions of species)"),
          am_o, list(`Area (km2)` = "#,##0.00", `Species per km2` = "0.0000", Precision = "0.000", Recovery = "0.000"))
add_meta(wb, paste0(T_O, "  |  Column Descriptions"),
  paste("USAGE: 'Species x Area' is in long format: each row is one species recorded in one area. Use VLOOKUP on Scientific Name against Species List,",
        "and on Area Code against Area Metrics. Area Metrics also holds the Chao2 / coverage / adequacy columns by detection group and, in its last rows,",
        "the Layer Totals (filter them out before summing). A species recorded in an area is not necessarily predicted there (see Predicted by Range Map)."),
  M("Area Code / Scientific Name / Layer Type / Country", "As in the Ranges workbook. Here Species x Area lists the species RECORDED (at least one cleaned GBIF record inside the area), not predicted.", "Species x Area",
    "Records", "Cleaned GBIF records of the species inside the area. A record inside two overlapping areas is counted in each area. In the Layer Total rows, Records are unique records.", "Species x Area, Area Metrics",
    "Museum Specimens", "Of the Records, those that are museum specimens, tissue samples or literature citations of specimens (the rest are field observations, mostly iNaturalist).", "Species x Area",
    "First Year / Last Year", "Earliest and latest year of the records (records without a year are ignored).", "Species x Area, Area Metrics",
    "Predicted by Range Map", "Yes when the GARD 1.7 range map of the species also overlaps the same area; No = recorded where the map does not reach (or the species has no map).", "Species x Area",
    "Species List: attributes", "Same species attributes as the Ranges workbook. The list holds every species recorded in the five countries and every species predicted for the NCI Protected Areas (recorded or not).", "Species List",
    "Detection Group", "Survey group used for the adequacy analysis: fossorial (worm lizards, blind and thread snakes, and burrowing genera such as Atractus, Geophis, Tantilla), lizards, snakes, turtles & crocodilians.", "Species List",
    "Range Map (GARD or IUCN)", "Yes when the species has a GARD or IUCN range map; No = known only from records (mostly species described or re-recognised after the maps were drawn, Report Section 10). Species without a map have no IUCN category linked (NE), endemism or range size here; some of them are assessed by IUCN.", "Species List",
    "Records (five countries) / Records in NCI Protected Areas", "Unique cleaned records of the species in the five countries / inside at least one of the 185 NCI Protected Areas (a record in two overlapping areas counts once here, but once in each area in Species x Area).", "Species List",
    "Last Year Recorded", "Most recent year with a dated record, in the five countries and in the NCI Protected Areas (Report Section 4.4: species not seen since 2000).", "Species List",
    "Status in NCI Protected Areas", "Predicted and recorded in NCI Protected Areas (confirmed) / Recorded in NCI Protected Areas, not predicted for any of them / Predicted for NCI Protected Areas, not recorded in them / Recorded only outside the NCI Protected Areas.", "Species List",
    "Documentation Verdict", "For the species predicted in the NCI Protected Areas, one of: 'recorded in NCI areas'; 'recorded elsewhere, not yet in an NCI area'; 'never recorded although its group is well surveyed in one of its areas'; 'never recorded; its group is not well surveyed where it is predicted'. Blank for other species.", "Species List",
    "Total Species Recorded / Threatened / Endemic / Range-Restricted / trends", "Counts of the species recorded in the area (not predicted). Threatened = CR+EN+VU of the IUCN link.", "Area Metrics",
    "Occupied 1-km Cells", "Number of 1-km grid cells holding at least one record: the sampling unit of the Chao2 and coverage analysis.", "Area Metrics",
    "Effort Class", "Class by number of records in the area: none, 1-9, 10-99, 100-999, 1000+.", "Area Metrics",
    "Species Predicted / Recorded and Predicted", "Species whose GARD 1.7 range map overlaps the area / species both recorded and predicted there.", "Area Metrics",
    "Precision", "Share of the species recorded in an area that were also predicted for it.", "Area Metrics",
    "Recovery", "Share of the species predicted for an area that were recorded in it. It rises with effort: it measures how much fieldwork has been done, not how many species occur.", "Area Metrics",
    "Groups Adequately Surveyed", "Number of detection groups meeting the adequacy standard in the area.", "Area Metrics",
    "<Group> | ... (four blocks of columns)", "Right-hand columns of Area Metrics: one block per detection group. Blank = no records of that group in the area.", "Area Metrics",
    "<Group> | Observed", "Species of the group recorded in the area.", "Area Metrics",
    "<Group> | Chao2 Estimate", "Chao2 incidence-based estimate of species richness of the group (a lower bound), computed with the R package iNEXT 3.0.2 (ChaoRichness, incidence_freq) from presence per 1-km cell (Chao et al. 2014; Hsieh et al. 2016).", "Area Metrics",
    "<Group> | Completeness", "Observed divided by the Chao2 estimate. It can be low even when coverage is high: read both.", "Area Metrics",
    "<Group> | Coverage", "Incidence-based sample coverage computed with iNEXT (DataInfo; Chao and Jost 2012): the estimated probability that the next detection is of a species already recorded. Blank when only one cell is occupied (not defined).", "Area Metrics",
    "<Group> | Adequacy", sprintf("adequate = coverage >= 0.80 with >= 20 detections in >= 5 cells; partial = >= 20 detections but the standard is not met; insufficient = fewer than 20 detections. The %d adequate inventories of the report are the 'adequate' cells in the rows of Layer Type = Protected Area (NCI).", EXPECT_PA_ADEQUATE), "Area Metrics",
    "Layer Total rows (end of Area Metrics)", "Rows with Layer Type = 'Layer Total (union of species)': unions of species over all areas of a layer, not sums. EXCLUDE them (filter Layer Type) before summing or pivoting the areas.", "Area Metrics",
    "BASIS OF THE FILE", paste0(GBIF_TEXT, " (cleaning funnel at the bottom of this sheet). Names resolved to The Reptile Database (June 2026); South American records of Phrynonax poecilonotus are P. sexcarinatus. A record counts only where its species is expected in the country of the record, or as a human observation not rejected after review."), "all"),
  extra = list(title = "RECORD CLEANING FUNNEL (GBIF download to analysis set)", table = fun))
f_o <- file.path(OUT_DIR, sprintf("NCI_Reptile_SpeciesByArea_Occurrences_%s_%s.xlsx", VERSION, YEAR))
openxlsx::saveWorkbook(wb, f_o, overwrite = TRUE)
say("  saved %s", f_o)

#### 9. SUMMARY ####
cat("\nRANGES       Species x Area", nrow(sxa_r), "| Species List", nrow(spl_r), "| Area Metrics", nrow(am_r), "\n")
print(as.data.frame(am_r[`Layer Type` == "Layer Total (union of species)",
                         c("Area Code", "Total Species", "Threatened Species (CR+EN+VU)", "Endemic Species", RR_LBL, "Species (IUCN maps)"),
                         with = FALSE]))
cat("\nOCCURRENCES  Species x Area", nrow(sxa_o), "| Species List", nrow(spl_o), "| Area Metrics", nrow(am_o), "\n")
print(as.data.frame(am_o[`Layer Type` == "Layer Total (union of species)",
                         .(`Area Code`, `Total Species Recorded`, Records, `Species Recorded and Predicted`)]))
print(table(spl_o$`Status in NCI Protected Areas`))
say("DONE. Workbooks in %s", OUT_DIR)
