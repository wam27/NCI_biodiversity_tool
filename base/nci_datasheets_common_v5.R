#..............................................................................
#              NCI BIODIVERSITY - SHARED CODE FOR THE v5 DATABASES
#                     nci_datasheets_common_v5.R   (25 Nov 2026)
#..............................................................................
#
# WHAT THIS FILE IS (plain language)
#   The eight Excel databases NCI_<Group>_SpeciesByArea_{Ranges,Occurrences}
#   (birds, mammals, reptiles, amphibians) are written by four small
#   "exporter" scripts, one per group. This file holds everything the four
#   share, so that the eight files have ONE layout (Simon's review, Nov 2026):
#
#     * one master table of areas (code, official name, display name, country,
#       layer, designation, km2) -> the same area names in all eight files
#     * one list of column names and one set of descriptions (Metadata sheet)
#     * one WEGE formula (Farooq et al. 2020, exactly as their R package)
#     * Area Metrics are COUNTED HERE from "Species x Area" + "Species List",
#       never copied from older tables, so anyone can reproduce every number
#       of Area Metrics from the two other sheets with a pivot table
#     * every area of every layer appears in Area Metrics, with 0 when the
#       group has no species / no records there
#     * Yes/No (never TRUE/FALSE), family and order in "Title case",
#       no leading or trailing spaces
#     * checks that stop the script when something is inconsistent
#
#   You do not run this file yourself: each exporter "sources" it.
#   It needs the packages data.table, openxlsx, stringi, sf
#   (and arrow to read .parquet files; without arrow it reads a .csv copy).
#..............................................................................

suppressPackageStartupMessages({ library(data.table) })
for (p in c("openxlsx", "stringi", "sf")) if (!requireNamespace(p, quietly = TRUE))
  stop("Package '", p, "' is missing: run  install.packages(\"", p, "\")  once, then Source again.")

DS_VERSION <- "v5"
DS_YEAR    <- "2026"
DS_GREEN   <- "#1B4332"
DS_NCI_COUNTRIES <- c("Colombia", "Ecuador", "Peru", "Bolivia", "Mexico")
DS_ISO <- c(CO = "Colombia", EC = "Ecuador", PE = "Peru", BO = "Bolivia", MX = "Mexico")

# Layers: internal id -> label shown in the files (same order everywhere).
# "wdpa" keeps its internal id and WDPA_ codes, but since 11 Nov 2026 it holds
# the OFFICIAL national lists of protected areas (3,605 areas), not the WDPA.
DS_LAYER_LBL <- c(country = "Country", pa = "Protected Area (NCI)", programs = "NCI Program Area",
                  potenciales = "Projected 2030 Area", wdpa = "Official Protected Area",
                  kba = "Key Biodiversity Area")
DS_LAYER_FILE <- c(country = "countries_sf.rds", pa = "pa_sf.rds", programs = "programs_sf.rds",
                   potenciales = "potenciales_sf.rds", wdpa = "wdpa_sf.rds", kba = "kba_sf.rds")
# column of each layer file that holds the official name, and the designation
DS_NAME_COL  <- c(country = "norm_name", pa = "nombre_1", programs = "nombre", potenciales = "nombre",
                  wdpa = "name", kba = "natname")
DS_DESIG_COL <- c(country = NA, pa = "categoria", programs = "tipo", potenciales = NA, wdpa = "desig", kba = "kbaclass")
DS_LEVEL_COL <- c(country = NA, pa = "nivel_de_d", programs = NA, potenciales = NA, wdpa = "level", kba = NA)
DS_LONG_LAYERS <- c("country", "pa", "programs", "potenciales")   # layers written in Species x Area
DS_TOTAL_LBL <- list(country = c("TOTAL_COUNTRY", "Five-country total"),
                     pa = c("TOTAL_PA", "All NCI Protected Areas"),
                     programs = c("TOTAL_PROGRAMS", "All NCI Programs"),
                     potenciales = c("TOTAL_POTENCIALES", "All Projected 2030 areas"),
                     wdpa = c("TOTAL_OFFICIAL_PA", "All official protected areas"),
                     kba = c("TOTAL_KBA", "All Key Biodiversity Areas"))
DS_TOTAL_TYPE <- "Layer Total (union of species)"

DS_THREAT_STATUS <- c(CR = "Threatened (CR+EN+VU)", EN = "Threatened (CR+EN+VU)", VU = "Threatened (CR+EN+VU)",
                      NT = "Near Threatened (NT)", LC = "Least Concern (LC)", DD = "Data Deficient (DD)",
                      NE = "Not Evaluated (NE)")
DS_EXTINCT <- c("EX", "EW")              # never in the databases

# WEGE (Farooq et al. 2020; WEGE R package, function get_wege):
#   WEGE of an area = sum over the species present of  sqrt(WE) x ER
#   WE = 1 / global range size (km2) of the species;  ER = extinction risk weight
#   of its IUCN category (Mooers et al. 2008, 50-year horizon, as in the package).
#   Data Deficient takes the VU weight, as the authors do; NE species are left out.
#   The files show WEGE x 100 (all four groups, as in the reports' tables).
DS_EP_WEGE  <- c(LC = 0.0009, NT = 0.0071, VU = 0.0513, EN = 0.4276, CR = 0.9688, DD = 0.0513)
DS_WEGE_SCALE <- 100

ds_t0 <- Sys.time()
ds_say <- function(...) message(sprintf("[%5.0fs] ", as.numeric(difftime(Sys.time(), ds_t0, units = "secs"))), sprintf(...))

#### 1. SMALL HELPERS ####
ds_yn <- function(x) { x <- as.logical(x); ifelse(is.na(x), NA_character_, ifelse(x, "Yes", "No")) }
ds_trim <- function(x) { x <- trimws(gsub("[[:space:]]+", " ", enc2utf8(as.character(x)))); x[x %in% ""] <- NA_character_; x }
ds_title_taxon <- function(x) {          # "TROCHILIDAE" -> "Trochilidae"; keeps NA
  x <- ds_trim(x); ok <- !is.na(x)
  x[ok] <- paste0(toupper(substr(x[ok], 1, 1)), tolower(substr(x[ok], 2, nchar(x[ok])))); x
}
ds_threat_status <- function(cat) unname(ifelse(cat %in% names(DS_THREAT_STATUS), DS_THREAT_STATUS[cat], "Not Evaluated (NE)"))
ds_wege_w <- function(category, range_km2) {
  w <- sqrt(1 / as.numeric(range_km2)) * unname(DS_EP_WEGE[category])
  w[is.na(w) | !is.finite(w) | !(as.numeric(range_km2) > 0)] <- 0
  w
}
ds_effort <- function(n) fcase(n == 0, "none", n < 10, "1-9", n < 100, "10-99", n < 1000, "100-999", default = "1000+")
ds_minyr <- function(y) { y <- suppressWarnings(as.integer(y)); if (all(is.na(y))) NA_integer_ else min(y, na.rm = TRUE) }
ds_maxyr <- function(y) { y <- suppressWarnings(as.integer(y)); if (all(is.na(y))) NA_integer_ else max(y, na.rm = TRUE) }

# read a table: .parquet with arrow, otherwise the .csv with the same name
ds_read <- function(path, cols = NULL) {
  stem <- sub("\\.(parquet|csv)$", "", path)
  pq <- paste0(stem, ".parquet"); cs <- paste0(stem, ".csv")
  if (file.exists(pq) && requireNamespace("arrow", quietly = TRUE)) {
    x <- if (is.null(cols)) arrow::read_parquet(pq) else arrow::read_parquet(pq, col_select = dplyr::all_of(cols))
    return(as.data.table(x))
  }
  if (file.exists(cs)) return(fread(cs, encoding = "UTF-8", select = cols, showProgress = FALSE))
  if (file.exists(pq)) stop("Package 'arrow' is needed to read ", pq, ": install.packages(\"arrow\")", call. = FALSE)
  stop("File not found: ", pq, " (nor a .csv copy)", call. = FALSE)
}

#### 2. MASTER TABLE OF AREAS ####
# Display name rules (same as the report tables):
#   * the official name as in the NCI / national layer file (accents kept)
#   * names written all in capitals (most Ecuadorian units) -> title case,
#     keeping the prefixes ACMUS / ACUS / SPACUS in capitals:
#     "ACMUS EL CHACO" -> "ACMUS El Chaco", "RÍO GARRAPATA" -> "Río Garrapata"
DS_SMALL <- c("de", "del", "la", "las", "los", "el", "y", "e", "para", "en")
DS_ACRONYMS <- c("ACMUS", "ACUS", "SPACUS", "AIH", "APH", "ACR", "ACP", "AECM", "APC", "GAD", "GADM", "RVS", "ANMI", "DRMI", "RNSC")
ds_title_es <- function(x) vapply(strsplit(stringi::stri_trans_tolower(x), " "), function(w)
  paste(ifelse(seq_along(w) > 1 & w %in% DS_SMALL, w,
               paste0(stringi::stri_trans_toupper(stringi::stri_sub(w, 1, 1)), stringi::stri_sub(w, 2))),
        collapse = " "), "")
ds_display_name <- function(x) {
  x <- ds_trim(x)
  core <- sub(" ext$", "", x, ignore.case = TRUE)
  caps <- !is.na(core) & core == stringi::stri_trans_toupper(core) & grepl("[[:upper:]]{3}", core)
  y <- x
  y[caps] <- paste0(ds_title_es(core[caps]), ifelse(grepl(" ext$", x[caps], ignore.case = TRUE), " ext", ""))
  y[caps] <- gsub("-([[:lower:]])", "-\\U\\1", y[caps], perl = TRUE)            # "El Airo-Tundurama"
  y[caps] <- gsub("/([[:lower:]])", "/\\U\\1", y[caps], perl = TRUE)              # "Chillayacu/Abañin"
  for (ac in DS_ACRONYMS)                                                        # acronyms stay in capitals
    y[caps] <- gsub(paste0("\\b", stringi::stri_trans_totitle(ac), "\\b"), ac, y[caps], perl = TRUE)
  for (w in c("el", "la", "las", "los"))                                         # article starting the name
    y[caps] <- sub(paste0("^(ACMUS|ACUS|SPACUS) ", w, " "), paste0("\\1 ", stringi::stri_trans_totitle(w), " "), y[caps])
  y <- gsub("^ACUS Provincial De ", "ACUS Provincial de ", y)
  y
}
ds_areas <- function(rds_dir = "Data/RDS/") {
  out <- list()
  for (ly in names(DS_LAYER_FILE)) {
    f <- file.path(rds_dir, DS_LAYER_FILE[[ly]])
    if (!file.exists(f)) stop("Layer file not found: ", f, call. = FALSE)
    x <- as.data.frame(sf::st_drop_geometry(readRDS(f)))
    nmcol <- if (DS_NAME_COL[[ly]] %in% names(x)) DS_NAME_COL[[ly]] else "norm_name"
    get_ <- function(col) if (!is.na(col) && col %in% names(x)) ds_trim(x[[col]]) else rep(NA_character_, nrow(x))
    out[[ly]] <- data.table(area_code = as.character(x$area_code), layer = ly,
                            country = as.character(x$pais),
                            official_name = get_(nmcol),
                            designation = get_(DS_DESIG_COL[[ly]]),
                            level = get_(DS_LEVEL_COL[[ly]]),
                            area_sqkm = round(as.numeric(x$area_sqkm), 2))
  }
  a <- rbindlist(out)
  a[is.na(official_name), official_name := area_code]
  a[, area_name := ds_display_name(official_name)]
  a[layer == "country", area_name := country]
  if (anyDuplicated(a$area_code)) stop("Duplicated area codes in the layer files: ",
                                       paste(head(a$area_code[duplicated(a$area_code)]), collapse = ", "), call. = FALSE)
  a[, layer_type := unname(DS_LAYER_LBL[layer])]
  a[, lo := match(layer, names(DS_LAYER_LBL))]
  setorder(a, lo, country, area_name, area_code)
  a[]
}
ds_area_master_table <- function(areas) areas[, .(`Area Code` = area_code, `Layer Type` = layer_type, Country = country,
  `Area Name` = area_name, `Official Name (as in the layer file)` = official_name, Designation = designation,
  `Level of Declaration` = level, `Area (km2)` = area_sqkm)]

#### 3. COUNTING (Area Metrics from Species x Area + Species List) ####
# `A` = one row per species with the STANDARD attribute columns:
#   sci_name, category (CR EN VU NT LC DD NE), trend (Decreasing Stable Increasing Unknown ...),
#   endemic (TRUE/FALSE/NA), rr (TRUE/FALSE/NA), range_km2 (number or NA; shown in Species List)
#   optional calc_range_km2 = range used for WEGE and range rarity (NA = species left out, e.g. marine-only);
#   defaults to range_km2
#   + optional extra logical columns whose names are in `extra` (named: column -> label)
# TWO MAP BASES (rule of Reports 03 and 04): species richness and endemism are counted on the
# "richness map" (birds BirdLife, mammals MDD, reptiles GARD, amphibians IUCN); every Red List measure
# (threatened, trends, Data Deficient, range-restricted, WEGE, range rarity) on the IUCN range maps.
# `long` = richness presences, `long_iucn` = IUCN presences (NULL = the same as long).
ds_prep_attr <- function(A) {
  A <- as.data.table(A)
  A[, category := fifelse(is.na(category) | category == "", "NE", as.character(category))]
  if (!"calc_range_km2" %in% names(A)) A[, calc_range_km2 := range_km2]
  A[, w_wege := ds_wege_w(category, calc_range_km2)]
  A[, inv_range := fifelse(!is.na(calc_range_km2) & calc_range_km2 > 0, 1 / as.numeric(calc_range_km2), 0)]
  A[]
}
ds_count <- function(long, A, by, extra = character(0), long_iucn = NULL, extra_iucn = character(0)) {
  if (is.null(long_iucn)) long_iucn <- long
  d  <- merge(unique(long[, c(by, "sci_name"), with = FALSE]), A, by = "sci_name", all.x = TRUE)
  di <- merge(unique(long_iucn[, c(by, "sci_name"), with = FALSE]), A, by = "sci_name", all.x = TRUE)
  r1 <- d[, .(n = uniqueN(sci_name), end = sum(endemic %in% TRUE)), by = by]
  r2 <- di[, .(n_iucn = uniqueN(sci_name),
               thr = sum(category %in% c("CR", "EN", "VU")),
               rr  = sum(rr %in% TRUE),
               dec = sum(trend %in% "Decreasing"),
               sta = sum(trend %in% "Stable"),
               inc = sum(trend %in% "Increasing"),
               dd  = sum(category %in% "DD"),
               wege = DS_WEGE_SCALE * sum(w_wege, na.rm = TRUE),
               wege_top = if (any(w_wege > 0, na.rm = TRUE)) sci_name[which.max(w_wege)] else NA_character_,
               wege_top_pct = if (sum(w_wege, na.rm = TRUE) > 0) round(100 * max(w_wege, na.rm = TRUE) / sum(w_wege, na.rm = TRUE), 1) else NA_real_,
               rarity = sum(inv_range, na.rm = TRUE)), by = by]
  r <- merge(r1, r2, by = by, all = TRUE)
  for (x in names(extra)) {
    src <- if (x %in% extra_iucn) di else d
    e <- src[, .(v = sum(get(x) %in% TRUE)), by = by]; setnames(e, "v", x)
    r <- merge(r, e, by = by, all.x = TRUE)
  }
  r
}
# core block for every area of `areas`; long = data.table(layer, area_code, sci_name)
ds_area_metrics <- function(long, A, areas, extra = character(0), long_iucn = NULL, extra_iucn = character(0)) {
  cb <- ds_count(long, A, c("layer", "area_code"), extra, long_iucn, extra_iucn)
  am <- merge(areas[, .(layer, area_code, layer_type, country, area_name, area_sqkm, lo)], cb,
              by = c("layer", "area_code"), all.x = TRUE)
  for (v in c("n", "n_iucn", "thr", "end", "rr", "dec", "sta", "inc", "dd", names(extra))) am[is.na(get(v)), (v) := 0L]
  for (v in c("wege", "rarity")) am[is.na(get(v)), (v) := 0]
  setorder(am, lo, country, area_name, area_code)
  out <- am[, .(layer, `Area Code` = area_code, `Layer Type` = layer_type, Country = country, `Area Name` = area_name,
                `Area (km2)` = area_sqkm, `Total Species` = as.integer(n),
                `Species per km2` = fifelse(area_sqkm > 0, round(n / area_sqkm, 4), NA_real_),
                `Species in IUCN Range Maps` = as.integer(n_iucn),
                `Threatened Species (CR+EN+VU)` = as.integer(thr),
                `% Threatened` = fifelse(n_iucn > 0, round(100 * thr / pmax(n_iucn, 1), 1), NA_real_),
                `Endemic Species` = as.integer(end), `Range-Restricted Species` = as.integer(rr),
                `Decreasing Species` = as.integer(dec), `Stable Species` = as.integer(sta),
                `Increasing Species` = as.integer(inc), `Data Deficient Species` = as.integer(dd),
                `WEGE (x100)` = round(wege, 4), `WEGE Top Species` = wege_top, `WEGE Top Species Share (%)` = wege_top_pct,
                `Range Rarity` = signif(rarity, 6))]
  for (x in names(extra)) out[, (extra[[x]]) := as.integer(am[[x]])]
  out
}
# Layer Total rows: unions of species per layer, and per country for the NCI Protected Areas
ds_layer_totals <- function(long, A, areas, extra = character(0), name_fun = NULL, long_iucn = NULL, extra_iucn = character(0)) {
  if (is.null(long_iucn)) long_iucn <- long
  rows <- list()
  one <- function(code, lbl, ctry, sp, spi) {
    c1 <- ds_count(data.table(k = 1L, sci_name = unique(sp)), A, "k", extra,
                   data.table(k = 1L, sci_name = unique(spi)), extra_iucn)
    z <- function(v) if (length(v) && !is.na(v)) as.integer(v) else 0L
    r <- data.table(layer = NA_character_, `Area Code` = code, `Layer Type` = DS_TOTAL_TYPE, Country = ctry, `Area Name` = lbl,
                    `Total Species` = z(c1$n), `Species in IUCN Range Maps` = z(c1$n_iucn),
                    `Threatened Species (CR+EN+VU)` = z(c1$thr),
                    `% Threatened` = if (z(c1$n_iucn) > 0) round(100 * z(c1$thr) / z(c1$n_iucn), 1) else NA_real_,
                    `Endemic Species` = z(c1$end), `Range-Restricted Species` = z(c1$rr),
                    `Decreasing Species` = z(c1$dec), `Stable Species` = z(c1$sta),
                    `Increasing Species` = z(c1$inc), `Data Deficient Species` = z(c1$dd))
    for (x in names(extra)) r[, (extra[[x]]) := z(if (x %in% names(c1)) c1[[x]] else 0L)]
    r
  }
  for (ly in names(DS_LAYER_LBL)) {
    codes <- areas[layer == ly, area_code]
    lbl <- sprintf("%s (%d units)", DS_TOTAL_LBL[[ly]][2], length(codes))
    if (!is.null(name_fun)) lbl <- name_fun(ly, lbl)
    rows[[ly]] <- one(DS_TOTAL_LBL[[ly]][1], lbl, "All", long[layer == ly, sci_name], long_iucn[layer == ly, sci_name])
  }
  for (ct in DS_NCI_COUNTRIES) {
    codes <- areas[layer == "pa" & country == ct, area_code]
    if (!length(codes)) next
    rows[[ct]] <- one(paste0("TOTAL_PA_", toupper(ct)), sprintf("NCI Protected Areas - %s (%d units)", ct, length(codes)),
                      ct, long[layer == "pa" & area_code %in% codes, sci_name], long_iucn[layer == "pa" & area_code %in% codes, sci_name])
  }
  rbindlist(rows, fill = TRUE)
}
# Species x Area of a Ranges file: union of the richness and IUCN presences of the four long layers
ds_sxa_ranges <- function(long, long_iucn, areas) {
  if (is.null(long_iucn)) long_iucn <- long
  k <- unique(rbind(long[layer %in% DS_LONG_LAYERS, .(layer, area_code, sci_name)],
                    long_iucn[layer %in% DS_LONG_LAYERS, .(layer, area_code, sci_name)]))
  k[, rich := paste(layer, area_code, sci_name) %chin% long[, paste(layer, area_code, sci_name)]]
  k[, iucn := paste(layer, area_code, sci_name) %chin% long_iucn[, paste(layer, area_code, sci_name)]]
  k <- merge(k, areas[, .(area_code, country, lo)], by = "area_code")
  setorder(k, lo, area_code, sci_name)
  k[, .(`Area Code` = area_code, `Scientific Name` = sci_name, `Layer Type` = unname(DS_LAYER_LBL[layer]), Country = country,
        `In Richness Map` = ds_yn(rich), `In IUCN Range Map` = ds_yn(iucn))]
}

#### 4. STATUS OF A SPECIES IN THE NCI PROTECTED AREAS (occurrence files) ####
DS_STATUS <- c(both = "Predicted and recorded in NCI Protected Areas (confirmed)",
               rec  = "Recorded in NCI Protected Areas, not predicted for any of them",
               pred = "Predicted for NCI Protected Areas, not recorded in them",
               out  = "Recorded only outside the NCI Protected Areas")
ds_status <- function(sp, pa_pred, pa_rec) fcase(sp %in% pa_pred & sp %in% pa_rec, DS_STATUS[["both"]],
                                                  sp %in% pa_rec, DS_STATUS[["rec"]],
                                                  sp %in% pa_pred, DS_STATUS[["pred"]],
                                                  default = DS_STATUS[["out"]])

#### 5. CHECKS ####
ds_check <- function(sxa, spl, am, areas, A = NULL, what = "") {
  miss <- setdiff(unique(sxa$`Scientific Name`), spl$`Scientific Name`)
  if (length(miss)) stop(what, ": ", length(miss), " species of Species x Area are missing from Species List, e.g. ",
                         paste(head(miss, 5), collapse = ", "), call. = FALSE)
  if (anyDuplicated(spl$`Scientific Name`)) stop(what, ": duplicated names in Species List: ",
                         paste(head(spl$`Scientific Name`[duplicated(spl$`Scientific Name`)]), collapse = ", "), call. = FALSE)
  if ("IUCN Category" %in% names(spl) && any(spl$`IUCN Category` %in% DS_EXTINCT))
    stop(what, ": extinct (EX/EW) species in Species List: ",
         paste(spl$`Scientific Name`[spl$`IUCN Category` %in% DS_EXTINCT], collapse = ", "), call. = FALSE)
  am_areas <- am[`Layer Type` != DS_TOTAL_TYPE, `Area Code`]
  if (!setequal(am_areas, areas$area_code)) stop(what, ": Area Metrics does not hold exactly the ", nrow(areas),
                                                 " areas of the six layers", call. = FALSE)
  bad_area <- setdiff(unique(sxa$`Area Code`), areas$area_code)
  if (length(bad_area)) stop(what, ": unknown area codes in Species x Area: ", paste(head(bad_area), collapse = ", "), call. = FALSE)
  # every count of the long layers must be reproducible from Species x Area
  s1 <- if ("In Richness Map" %in% names(sxa)) sxa[`In Richness Map` %in% "Yes"] else sxa
  n1 <- s1[, .(n = uniqueN(`Scientific Name`)), by = `Area Code`]
  chk <- merge(am[`Layer Type` %in% DS_LAYER_LBL[DS_LONG_LAYERS], .(`Area Code`, `Total Species`)], n1, by = "Area Code", all.x = TRUE)
  chk[is.na(n), n := 0L]
  if (nrow(chk[n != `Total Species`])) stop(what, ": Total Species differs from Species x Area in ", nrow(chk[n != `Total Species`]),
                                            " areas, e.g. ", chk[n != `Total Species`, `Area Code`][1], call. = FALSE)
  for (cn in c("Family", "Order")) if (cn %in% names(spl)) {
    v <- na.omit(spl[[cn]]); if (any(v == toupper(v) & nchar(v) > 3)) stop(what, ": ", cn, " written in capitals", call. = FALSE)
  }
  chr <- names(spl)[vapply(spl, is.character, logical(1))]
  for (cn in chr) if (any(grepl("^\\s|\\s$", na.omit(spl[[cn]])))) stop(what, ": leading/trailing spaces in ", cn, call. = FALSE)
  if (any(vapply(spl, is.logical, logical(1))) || any(vapply(am, is.logical, logical(1)) & vapply(am, function(v) any(!is.na(v)), logical(1))))
    warning(what, ": a TRUE/FALSE column is left; it should be Yes/No")
  ds_say("  checks passed: %s (%s species-area rows, %s species, %s areas + %s total rows)", what,
         format(nrow(sxa), big.mark = ","), format(nrow(spl), big.mark = ","), format(length(am_areas), big.mark = ","),
         sum(am$`Layer Type` == DS_TOTAL_TYPE))
  invisible(TRUE)
}

#### 6. DESCRIPTIONS OF THE STANDARD COLUMNS (Metadata sheet) ####
# g = list(group = "bird", rr_km2 = 50000, rr_rule = "...", taxonomy = "...", range_source = "...",
#          endemic_rule = "...", kind = "ranges"/"occurrences", record_source = "...")
ds_core_meta <- function(g) {
  occ <- identical(g$kind, "occurrences")
  rr_txt <- sprintf("Range-restricted = global range of %s km2 or less. %s", format(g$rr_km2, big.mark = ","), g$rr_rule)
  M <- rbind(
    c("Area Code", "Unique identifier of each area, identical in the eight NCI databases and in NCI_Areas_Master (PA_ = NCI protected/conserved areas, PRG_ = the ten NCI Programas Regionales, POT_ = areas projected for 2030, WDPA_ = official protected areas of the national lists, KBA_ = Key Biodiversity Areas, CTR_ = countries). Join to Area Metrics on this column.", "Species x Area, Area Metrics"),
    c("Scientific Name", paste0(g$taxonomy, " Join to Species List on this column."), "Species x Area, Species List"),
    c("Layer Type", "Country, Protected Area (NCI) (190 areas), NCI Program Area (10), Projected 2030 Area (57), Official Protected Area (3,605 areas of the national lists of the five countries, Nov 2026), Key Biodiversity Area (889). Species x Area holds the first four layers; Area Metrics holds all six.", "all"),
    c("Country", "Country of the area. For the Country layer it is the country itself.", "Species x Area, Area Metrics"),
    if (!occ) c("In Richness Map / In IUCN Range Map", paste0("In Richness Map = Yes when the map used for species richness (", g$rich_map, ") overlaps the area. In IUCN Range Map = Yes when the IUCN Red List range map (native, extant) overlaps the area. ", g$basis_note), "Species x Area") else NULL,
    if (occ) c("Records", sprintf("Number of %s records of the species inside the area (cleaned set of the report). %s", g$record_word, g$records_note), "Species x Area, Area Metrics") else NULL,
    if (occ) c("First Year / Last Year", paste0("Earliest and latest year of those records. ", g$years_note), "Species x Area, Area Metrics") else NULL,
    if (occ) c("Predicted by Range Map", "Yes when the range map of the species (the one of the Ranges file) also overlaps the area. A recorded species that is not predicted points to a map gap, a vagrant or a doubtful record.", "Species x Area") else NULL,
    c("Common Name", "English common name.", "Species List"),
    c("Family / Order", "Family and order (written with an initial capital).", "Species List"),
    c("IUCN Category / Threat Status", "IUCN Red List category (CR, EN, VU, NT, LC, DD; NE = not evaluated). Extinct (EX) and Extinct in the Wild (EW) species are excluded from all files. Threat Status groups CR+EN+VU as Threatened.", "Species List"),
    c("Population Trend", "Global population trend of the IUCN assessment: Decreasing, Stable, Increasing, Unknown (assessed, trend unknown), Not assessed.", "Species List"),
    c("Country Endemic / Endemic to", paste0(g$endemic_rule, " Endemic to = that country. A country endemic can still appear in an area of a neighbouring country when its range map or its records cross the border slightly (map edges, taxonomic differences between sources); the flag follows the IUCN country list, not the map."), "Species List"),
    c("Global Range Area (km2)", paste0("Area of the whole range map of the species, also outside the five countries (", g$range_source, "). ",
                                       if (is.null(g$range_use)) "Used for Range-Restricted, Range Rarity and WEGE." else g$range_use), "Species List"),
    c("Range-Restricted", rr_txt, "Species List"),
    if (occ) c("Records (five countries) / Last Year Recorded (five countries)", "Records of the species in the five NCI countries and the latest year.", "Species List") else NULL,
    if (occ) c("Records in NCI Protected Areas / Last Year Recorded in NCI Protected Areas", "Records inside the 190 NCI areas (a record inside two overlapping areas counts once) and the latest year.", "Species List") else NULL,
    if (occ) c("Status in NCI Protected Areas", paste("One of:", paste(DS_STATUS, collapse = " | "), ". 'Confirmed' = predicted for at least one NCI area and recorded in at least one NCI area (not necessarily the same one)."), "Species List") else NULL,
    c("Area Name", "Name of the area, the same in the eight databases: the official name of the layer file with its accents; names written all in capitals are shown in title case (ACMUS, ACUS and SPACUS kept in capitals). The original spelling, designation and level are in NCI_Areas_Master.", "Area Metrics"),
    c("Area (km2)", "Size of the area (equal-area projection). Overlapping areas are not merged: do not add areas of different units without checking overlaps.", "Area Metrics"),
    c("Total Species", if (occ) "Number of distinct species RECORDED in the area (equals the number of rows of the area in Species x Area). 0 = no records: an information gap, not proof of absence." else "Number of distinct species whose range map overlaps the area (equals the number of rows of the area in Species x Area).", "Area Metrics"),
    c("Species per km2", "Total Species divided by Area. Dominated by area size (small areas get high values); use with care.", "Area Metrics"),
    if (!occ) c("Species in IUCN Range Maps", "Number of species whose IUCN range map overlaps the area (rows with In IUCN Range Map = Yes). The Red List columns that follow (threatened, % threatened, range-restricted, trends, Data Deficient, WEGE, range rarity) are counted over these species.", "Area Metrics") else NULL,
    c("Threatened Species (CR+EN+VU) / % Threatened", if (occ) "Recorded species in IUCN category CR, EN or VU, and their share of Total Species." else "Species in IUCN category CR, EN or VU among the species of the IUCN range maps, and their share of Species in IUCN Range Maps.", "Area Metrics"),
    c("Endemic Species", paste0("Species flagged Country Endemic in Species List (endemic to one of the five NCI countries)", if (occ) "." else ", counted on the richness map (In Richness Map = Yes)."), "Area Metrics"),
    c("Range-Restricted Species", "Species flagged Range-Restricted in Species List.", "Area Metrics"),
    c("Decreasing / Stable / Increasing Species", "Species by IUCN global population trend (unknown trends are not counted in these three columns).", "Area Metrics"),
    c("Data Deficient Species", "Species in IUCN category DD.", "Area Metrics"),
    c("WEGE (x100)", sprintf("Weighted Endemism including Global Endangerment (Farooq et al. 2020), computed exactly as in the authors' WEGE R package: sum over the species %s of sqrt(1 / global range in km2) x extinction-risk weight of its IUCN category (CR 0.9688, EN 0.4276, VU 0.0513, NT 0.0071, LC 0.0009; DD takes the VU weight; NE species are left out). Multiplied by 100 for readability, as in the reports. Comparable between areas of the same group, not between groups.", if (occ) "recorded in the area" else "predicted in the area"), "Area Metrics"),
    c("WEGE Top Species / WEGE Top Species Share (%)", "The species that contributes most to the WEGE of the area and its share of the score. A share above 50% means one species drives the area's rank.", "Area Metrics"),
    c("Range Rarity", "Sum over the species of 1 / global range (km2): high where many small-range species meet.", "Area Metrics"),
    c("Layer Total rows (end of Area Metrics)", "Rows with Layer Type = 'Layer Total (union of species)': counts are UNIONS over all areas of the layer (a species present in many areas counts once), and for the NCI Protected Areas of each country. Filter these rows out before summing or pivoting. Area, WEGE and rarity are blank in these rows.", "Area Metrics")
  )
  M[!duplicated(M[, 1]), , drop = FALSE]
}

#### 7. EXCEL WRITER ####
ds_hs <- function() openxlsx::createStyle(fontColour = "#FFFFFF", fgFill = DS_GREEN, textDecoration = "bold", halign = "left")
ds_ts <- function() openxlsx::createStyle(fontColour = DS_GREEN, textDecoration = "bold")
ds_add_sheet <- function(wb, name, title, df, numfmt = list()) {
  df <- as.data.frame(df, check.names = FALSE)
  if ("layer" %in% names(df)) df$layer <- NULL                     # internal column
  openxlsx::addWorksheet(wb, name)
  openxlsx::writeData(wb, name, title, startRow = 1, startCol = 1)
  openxlsx::addStyle(wb, name, ds_ts(), rows = 1, cols = 1)
  openxlsx::writeData(wb, name, df, startRow = 2, headerStyle = ds_hs(), keepNA = FALSE)
  openxlsx::freezePane(wb, name, firstActiveRow = 3)
  openxlsx::addFilter(wb, name, rows = 2, cols = seq_len(ncol(df)))
  w <- vapply(names(df), function(cn) {
    v <- head(as.character(df[[cn]]), 500); min(60, max(nchar(cn), nchar(v), na.rm = TRUE) + 2)
  }, numeric(1))
  openxlsx::setColWidths(wb, name, cols = seq_len(ncol(df)), widths = w)
  for (cn in names(numfmt)) {
    j <- match(cn, names(df)); if (is.na(j) || !nrow(df)) next
    openxlsx::addStyle(wb, name, openxlsx::createStyle(numFmt = numfmt[[cn]]),
                       rows = 3:(nrow(df) + 2), cols = j, gridExpand = TRUE, stack = TRUE)
  }
}
# version stamp: every input file with its date, so anyone can tell which pipeline run a database comes from.
# Each exporter sets DS_INPUTS <- c(...) (paths); ds_add_meta appends the table at the bottom of Metadata.
ds_stamp <- function(paths) {
  paths <- unique(gsub("/+", "/", paths))
  alt <- ifelse(file.exists(paths), paths, sub("\\.parquet$", ".csv", paths))
  fi <- file.info(alt)
  list(title = sprintf("VERSION STAMP: input files used (database written %s)", format(Sys.time(), "%d %b %Y %H:%M")),
       table = data.table(`Input File` = alt, `Last Modified` = ifelse(is.na(fi$mtime), "not found", format(fi$mtime, "%Y-%m-%d %H:%M")),
                          `Size (MB)` = round(fi$size / 1e6, 2)))
}
ds_add_meta <- function(wb, title, usage, rows, extra = list()) {
  if (exists("DS_INPUTS", envir = globalenv())) extra <- c(extra, list(ds_stamp(get("DS_INPUTS", envir = globalenv()))))
  nm <- "Metadata"; ws <- openxlsx::createStyle(wrapText = TRUE, valign = "top")
  openxlsx::addWorksheet(wb, nm)
  openxlsx::writeData(wb, nm, title, startRow = 1); openxlsx::addStyle(wb, nm, ds_ts(), rows = 1, cols = 1)
  openxlsx::mergeCells(wb, nm, cols = 1:3, rows = 2)
  openxlsx::writeData(wb, nm, usage, startRow = 2); openxlsx::addStyle(wb, nm, ws, rows = 2, cols = 1)
  openxlsx::setRowHeights(wb, nm, rows = 2, heights = 105)
  m <- data.frame(Column = rows[, 1], Description = rows[, 2], Sheet = rows[, 3], check.names = FALSE)
  openxlsx::writeData(wb, nm, m, startRow = 3, headerStyle = ds_hs())
  openxlsx::addStyle(wb, nm, ws, rows = 4:(nrow(m) + 3), cols = 1:3, gridExpand = TRUE)
  r0 <- nrow(m) + 6
  for (e in extra) {
    openxlsx::writeData(wb, nm, e$title, startRow = r0); openxlsx::addStyle(wb, nm, ds_ts(), rows = r0, cols = 1)
    openxlsx::writeData(wb, nm, as.data.frame(e$table, check.names = FALSE), startRow = r0 + 1,
                        headerStyle = openxlsx::createStyle(textDecoration = "bold"))
    r0 <- r0 + nrow(e$table) + 4
  }
  openxlsx::setColWidths(wb, nm, cols = 1:3, widths = c(36, 110, 28))
  openxlsx::freezePane(wb, nm, firstActiveRow = 4)
}
ds_usage <- function(kind) paste(
  if (kind == "ranges") "USAGE: 'Species x Area' is in long format: each row is one species whose range map overlaps one area (layers Country, NCI Protected Areas, NCI Programs, Projected 2030)."
  else "USAGE: 'Species x Area' is in long format: each row is one species RECORDED in one area, with its number of records and years (layers Country, NCI Protected Areas, NCI Programs, Projected 2030).",
  "Join on Scientific Name to 'Species List' (species attributes) and on Area Code to 'Area Metrics' (area attributes).",
  "Every count of Area Metrics is computed from these two sheets, so a pivot table of Species x Area + Species List reproduces it.",
  "Area Metrics lists EVERY area of the six layers, with 0 where the group has no species or no records; its last rows (Layer Type = 'Layer Total (union of species)') hold unions of species per layer, and per country for the NCI Protected Areas: filter them out before summing.",
  "The same area codes, area names and column names are used in the eight NCI databases (birds, mammals, reptiles, amphibians; Ranges and Occurrences).",
  sprintf("Version %s (%s).", DS_VERSION, format(Sys.Date(), "%d %b %Y")))
ds_numfmt <- list(`Area (km2)` = "#,##0.00", `Species per km2` = "0.0000", `WEGE (x100)` = "0.0000", `Range Rarity` = "0.000000",
                  `Global Range Area (km2)` = "#,##0.00")
ds_save <- function(wb, path) { openxlsx::saveWorkbook(wb, path, overwrite = TRUE); ds_say("  saved %s", path) }

# the master table of areas as its own small workbook (written by every exporter; identical each time)
ds_write_area_master <- function(areas, out_dir) {
  f <- file.path(out_dir, sprintf("NCI_Areas_Master_%s_%s.xlsx", DS_VERSION, DS_YEAR))
  wb <- openxlsx::createWorkbook()
  ds_add_sheet(wb, "Areas", "NCI Biodiversity  |  Master table of areas (the same codes and names in the eight NCI databases)",
               ds_area_master_table(areas), list(`Area (km2)` = "#,##0.00"))
  cnt <- areas[, .(Areas = .N, `Area (km2), simple sum` = round(sum(area_sqkm, na.rm = TRUE), 1)), by = .(Layer = layer_type, Country = country)]
  ds_add_meta(wb, "NCI Biodiversity  |  Master table of areas  |  Column Descriptions",
    paste("One row per area of the six layers used by the NCI databases and the dashboard.",
          "Area Name is the name shown in all databases; Official Name is the spelling of the layer file.",
          "Simple sums of km2 double-count overlapping areas (e.g. the two Cazaderos units in Ecuador share 49 km2)."),
    rbind(c("Area Code", "Identifier used in all databases.", "Areas"),
          c("Layer Type", paste(DS_LAYER_LBL, collapse = ", "), "Areas"),
          c("Area Name", "Display name (see the databases' Metadata).", "Areas"),
          c("Official Name (as in the layer file)", "Name exactly as delivered by NCI or by the national protected-area agency.", "Areas"),
          c("Designation / Level of Declaration", "Category of the area (e.g. Area de Conservacion y Uso Sostenible) and level (Nacional, Subnacional, Privada) where the layer gives them.", "Areas"),
          c("Area (km2)", "Area in an equal-area projection, measured on the full-detail shapes.", "Areas")),
    list(list(title = "Number of areas per layer and country", table = cnt)))
  ds_save(wb, f)
  invisible(f)
}
