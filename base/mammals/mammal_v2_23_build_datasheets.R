# =============================================================================
# mammal_v2_23_build_datasheets.R
# Builds the two Excel datasheets for MAMMALS with the SAME FOUR TABS as the bird datasheets
# (Species x Area | Species List | Area Metrics | Metadata) and puts everything that exists for
# mammals and not for birds INSIDE those four tabs: Chao2 estimates and coverage by detection guild
# (extra columns of Area Metrics), layer totals (extra rows 'Layer Total' at the end of Area Metrics),
# range-restricted flag, MDD v2.3 names, documentation verdict (extra columns of Species List),
# and the record-cleaning funnel (table at the bottom of Metadata).
#
# HOW TO RUN (RStudio):  open this file, press Ctrl+Shift+S (Source). Takes 2-6 minutes.
#   Needs packages: data.table, openxlsx, arrow   (install.packages(c("data.table","openxlsx","arrow")))
#   It only READS the v2 files; nothing is overwritten except the two new .xlsx files.
#
# WRITES (Docs/Report_supp/Mammals/datasheets/):
#   NCI_Mammal_SpeciesByArea_Ranges_v2_2026.xlsx
#   NCI_Mammal_SpeciesByArea_Occurrences_v2_2026.xlsx
#   (the v1 files in the same folder are NOT touched)
#
# RUN ORDER BEFORE THIS: scripts 09, 10, 11, 15, 16, 18f (and 20 for the Programs layer).
# The numbers are checked at the end against the report values (815 species, 77 threatened,
# 67 range-restricted, 16,771 records, 382 recorded species, 23 adequate inventories).
# =============================================================================
suppressPackageStartupMessages({ library(data.table); library(openxlsx) })

#### SECTION 0: SETTINGS (edit only here) ####
IN     <- Sys.getenv("MAM_IN",  "Z:/NCI_2026/Data/Lists/List of Mammals/v2/")
TABLES <- Sys.getenv("MAM_TAB", "Z:/NCI_2026/Docs/Report_supp/Mammals/report_tables_v2/")
RR_CSV <- Sys.getenv("MAM_RR",  "Z:/NCI_2026/Docs/Report_supp/Mammals/figures_v2/rr_iucn_species.csv")
OUTDIR <- Sys.getenv("MAM_OUT", "Z:/NCI_2026/Docs/Report_supp/Mammals/datasheets/")
VERSION <- "v2"; YEAR <- "2026"
# FALSE = the long Species x Area sheets hold Country, Protected Areas, Programs and Projected 2030
#         (like the bird files). The WDPA (3,474 units) and KBA (889) layers stay in Area Metrics.
# TRUE  = also add WDPA and KBA rows (about 600,000 more rows; file around 40 MB; slow to open).
INCLUDE_WDPA_KBA_LONG <- FALSE

THREAT   <- c("CR", "EN", "VU")
SPEC     <- c("PRESERVED_SPECIMEN", "MATERIAL_CITATION", "MATERIAL_SAMPLE")
INAT_KEY <- "50c9509d-22c7-4a22-a47d-8c48425ef4a7"
LAYER_ORDER <- c("country", "pa", "programs", "potenciales", "wdpa", "kba")
LAYER_LAB <- c(country = "Country", pa = "Protected Area (NCI)", programs = "NCI Program Area",
               potenciales = "Projected 2030 Area", wdpa = "WDPA Protected Area", kba = "Key Biodiversity Area")
LONG_LAYERS <- c("country", "pa", "programs", "potenciales", if (INCLUDE_WDPA_KBA_LONG) c("wdpa", "kba"))
NCI_COUNTRIES <- c("Colombia", "Ecuador", "Peru", "Bolivia", "Mexico")
GREEN <- "#1B4332"; LIGHT <- "#E8F5E9"

#### SECTION 1: HELPERS ####
say <- function(...) cat(sprintf(...), "\n", sep = "")
rd  <- function(f, dir = IN) { p <- file.path(dir, f); if (!file.exists(p)) stop("File not found: ", p, call. = FALSE)
  x <- fread(p, encoding = "UTF-8", showProgress = FALSE, data.table = TRUE)
  if ("area_code" %in% names(x)) x[, area_code := as.character(area_code)]; x }
rd_opt <- function(f, dir = IN) { p <- file.path(dir, f); if (!file.exists(p)) { say("   (optional file not found, sheet skipped: %s)", f); return(NULL) }; rd(f, dir) }
read_tbl <- function(stem, cols = NULL) {          # parquet first (needs arrow), csv as a fallback
  pq <- file.path(IN, paste0(stem, ".parquet")); cs <- file.path(IN, paste0(stem, ".csv"))
  x <- if (file.exists(pq)) { if (is.null(cols)) arrow::read_parquet(pq) else arrow::read_parquet(pq, col_select = cols) }
       else if (file.exists(cs)) as.data.frame(fread(cs, encoding = "UTF-8", showProgress = FALSE))
       else stop("Neither ", pq, " nor ", cs, " exists", call. = FALSE)
  x <- as.data.table(x); if ("area_code" %in% names(x)) x[, area_code := as.character(area_code)]; x }
yr_min <- function(y) if (all(is.na(y))) NA_integer_ else as.integer(min(y, na.rm = TRUE))
yr_max <- function(y) if (all(is.na(y))) NA_integer_ else as.integer(max(y, na.rm = TRUE))
SMALL <- c("de", "del", "la", "las", "los", "el", "y", "e")
title_es <- function(x) vapply(strsplit(tolower(x), " "), function(w)
  gsub("\\(([a-z])", "(\\U\\1", paste(ifelse(seq_along(w) > 1 & w %in% SMALL, w, paste0(toupper(substr(w, 1, 1)), substring(w, 2))), collapse = " "), perl = TRUE), "")
nice_area <- function(x) { y <- title_es(ifelse(is.na(x), "", x)); y <- gsub("^Acus Provincial [Dd]e ", "ACUS Provincial de ", y)
  y <- gsub("^Acus ", "ACUS ", y); gsub("^Acmus ", "ACMUS ", y) }
cap <- function(x) { x <- tolower(x); paste0(toupper(substr(x, 1, 1)), substring(x, 2)) }
yesno <- function(x) ifelse(is.na(x), NA_character_, ifelse(x, "Yes", "No"))
parse_countries <- function(s) if (is.na(s) || !nzchar(s)) character(0) else unique(trimws(gsub("\\?", "", unlist(strsplit(s, "\\|")))))
guild_lab <- function(g) { y <- gsub("_", " ", g); y <- paste0(toupper(substr(y, 1, 1)), substring(y, 2)); y[g == "volant"] <- "Bats (volant)"; y }
rn <- function(dt, old, new) { dt <- copy(dt); k <- old %in% names(dt); setnames(dt, old[k], new[k]); dt }
THREAT_LAB <- c(CR = "Threatened (CR+EN+VU)", EN = "Threatened (CR+EN+VU)", VU = "Threatened (CR+EN+VU)",
                NT = "Near Threatened (NT)", LC = "Least Concern (LC)", DD = "Data Deficient (DD)", NE = "Not Evaluated (NE)")
chk_log <- character(0)
chk <- function(label, got, want) { ok <- isTRUE(all.equal(as.numeric(got), as.numeric(want)))
  chk_log <<- c(chk_log, sprintf("%-62s %s   (got %s, expected %s)", label, if (ok) "OK" else "** CHECK **", format(got, big.mark = ","), format(want, big.mark = ","))) }

#### SECTION 2: EXCEL STYLE HELPERS (same look as the bird files: dark green header) ####
STY_TITLE <- createStyle(fontName = "Calibri", fontSize = 11, fontColour = GREEN, textDecoration = "bold")
STY_HEAD  <- createStyle(fontName = "Calibri", fontSize = 11, fontColour = "#FFFFFF", fgFill = GREEN, textDecoration = "bold", halign = "left")
STY_KEY   <- createStyle(fontName = "Calibri", fontSize = 11, fontColour = "#000000", fgFill = LIGHT, textDecoration = "bold", valign = "top")
STY_WRAP  <- createStyle(fontName = "Calibri", fontSize = 11, wrapText = TRUE, valign = "top")
col_widths <- function(dt) vapply(seq_along(dt), function(i) {
  v <- head(dt[[i]], 300); w <- max(nchar(names(dt)[i]) + 3, nchar(as.character(v)), na.rm = TRUE); min(max(w + 2, 9), 48) }, 1)
add_sheet <- function(wb, name, title, dt) {
  dt <- as.data.frame(dt); addWorksheet(wb, name)
  writeData(wb, name, title, startRow = 1, startCol = 1); addStyle(wb, name, STY_TITLE, rows = 1, cols = 1)
  writeData(wb, name, dt, startRow = 2, startCol = 1, headerStyle = STY_HEAD, withFilter = TRUE)
  freezePane(wb, name, firstActiveRow = 3)
  setColWidths(wb, name, cols = seq_len(ncol(dt)), widths = col_widths(dt))
  say("   sheet %-26s %9s rows x %2d columns", name, format(nrow(dt), big.mark = ","), ncol(dt)) }
add_meta <- function(wb, title, usage, meta, extra = NULL, extra_title = NULL) {
  addWorksheet(wb, "Metadata"); writeData(wb, "Metadata", title, startRow = 1); addStyle(wb, "Metadata", STY_TITLE, rows = 1, cols = 1)
  writeData(wb, "Metadata", usage, startRow = 2); addStyle(wb, "Metadata", STY_WRAP, rows = 2, cols = 1)
  mergeCells(wb, "Metadata", cols = 1:3, rows = 2); setRowHeights(wb, "Metadata", rows = 2, heights = 62)
  writeData(wb, "Metadata", as.data.frame(meta), startRow = 3, startCol = 1, headerStyle = STY_HEAD)
  n <- nrow(meta); addStyle(wb, "Metadata", STY_KEY, rows = 4:(3 + n), cols = 1, gridExpand = TRUE)
  addStyle(wb, "Metadata", STY_WRAP, rows = 4:(3 + n), cols = 2:3, gridExpand = TRUE)
  setColWidths(wb, "Metadata", cols = 1:3, widths = c(34, 110, 26)); freezePane(wb, "Metadata", firstActiveRow = 4)
  if (!is.null(extra)) { r0 <- 3 + n + 3
    writeData(wb, "Metadata", extra_title, startRow = r0, startCol = 1); addStyle(wb, "Metadata", STY_TITLE, rows = r0, cols = 1)
    writeData(wb, "Metadata", as.data.frame(extra), startRow = r0 + 1, startCol = 1, headerStyle = STY_HEAD)
    addStyle(wb, "Metadata", STY_WRAP, rows = (r0 + 2):(r0 + 1 + nrow(extra)), cols = 2, gridExpand = TRUE) } }

#### SECTION 3: READ THE v2 FILES ####
cat("\n===== Reading the v2 files =====\n")
b    <- rd("mammal_v12_backbone.csv")
lk   <- rd("mammal_v12_iucn_link.csv")
lg   <- rd("mammal_v12_species_area_long.csv")
met  <- rd("mammal_v12_metrics_by_area.csv")
mlay <- rd("mammal_v12_metrics_by_layer.csv")
mctr <- rd_opt("mammal_v12_metrics_pa_by_country.csv")
gd   <- rd_opt("mammal_v12_guild_assignment.csv")
rrl  <- fread(RR_CSV, encoding = "UTF-8", showProgress = FALSE)
irich <- rd_opt("iucn_richness_by_area.csv", TABLES)
rec <- read_tbl("mammal_v12_occ_clean", c("rid", "id12", "year", "basisOfRecord", "dataset"))
say("species x area rows %s | areas in metrics %s", format(nrow(lg), big.mark = ","), format(nrow(met), big.mark = ","))

#### SECTION 4: SPECIES TABLE (one row per species that touches any layer) ####
rrl[, rr := rr_iucn_20k %in% c(TRUE, "TRUE", 1)]
lg_ids <- unique(lg$id12)
sp <- b[id12 %in% union(lg_ids, unique(rec$id12))]   # species with a map OR a record (the 19 recorded-never-predicted species too)
j  <- match(sp$id12, lk$id12)
sp[, `:=`(category = lk$iucn_category[j], status_basis = lk$status_basis[j], iucn_name = lk$iucn_name[j])]
for (cc in c("population_trend", "year_published", "min_elev", "max_elev"))
  set(sp, j = cc, value = if (cc %in% names(lk)) lk[[cc]][j] else rep(NA, nrow(sp)))
sp[, cat_group := ifelse(status_basis %in% "not_linked", "NE", category)]
sp[is.na(cat_group), cat_group := "NE"]
sp[, threatened := cat_group %in% THREAT]
sp[, threat_status := ifelse(cat_group %in% names(THREAT_LAB), THREAT_LAB[cat_group], cat_group)]
tr <- tolower(as.character(sp$population_trend))
sp[, trend_grp := ifelse(cat_group == "NE", "Not assessed (NE)", ifelse(grepl("decreas", tr), "Decreasing",
                  ifelse(grepl("increas", tr), "Increasing", ifelse(grepl("stab", tr), "Stable", "Unknown"))))]
cl <- lapply(sp$countryDistribution, parse_countries)
sp[, endemic_flag := endemic_nci %in% TRUE]
sp[, endemic_to := ifelse(endemic_flag, vapply(cl, function(v) if (length(v)) v[1] else NA_character_, ""), NA_character_)]
sp[, endemic_regional := vapply(cl, function(v) length(v) > 0 && all(v %in% NCI_COUNTRIES), TRUE)]
sp[, map_conflict := !(in_nci_country %in% TRUE)]
nonmarine_ids <- sp$id12[sp$realm_class != "marine"]
rr_ids <- intersect(rrl$id12[rrl$rr], nonmarine_ids)
sp[, iucn_range_km2 := rrl$iucn_range_km2[match(id12, rrl$id12)]]
sp[, no_iucn_range := rrl$no_iucn_range[match(id12, rrl$id12)] %in% c(TRUE, "TRUE", 1)]
sp[, restricted := ifelse(realm_class == "marine", "Not applicable (marine)",
                   ifelse(id12 %in% rr_ids, "Yes", ifelse(no_iucn_range | is.na(iucn_range_km2), "Unknown (no IUCN range)", "No")))]
if (!is.null(gd)) { g <- match(sp$id12, gd$id12); sp[, `:=`(guild = gd$guild[g], guild_method = gd$method[g])] } else sp[, `:=`(guild = NA_character_, guild_method = NA_character_)]
npa <- lg[layer == "pa", .(n_pa = uniqueN(area_code)), by = id12]
sp[, n_pa_predicted := npa$n_pa[match(id12, npa$id12)]]; sp[is.na(n_pa_predicted), n_pa_predicted := 0L]
say("species in the table: %d | restricted (IUCN, <= 20,000 km2): %d", nrow(sp), length(rr_ids))

#### SECTION 5: AREA TABLE (names, countries, layer order) ####
ar <- met[, intersect(c("layer", "area_code", "norm_name", "pais", "area_km2"), names(met)), with = FALSE]
ar[, area_name := nice_area(norm_name)]
ar[, country := ifelse(is.na(pais) | pais == "", area_name, pais)]
ar[, layer_type := LAYER_LAB[layer]]
ar[, lo := match(layer, LAYER_ORDER)]
sort_layer <- function(d) d[order(match(layer, LAYER_ORDER), area_code)]

#### SECTION 6: RANGES WORKBOOK ####
cat("\n===== Ranges workbook =====\n")
# 6a. Species x Area (long)
sxa_r <- lg[layer %in% LONG_LAYERS, .(layer, area_code, id12)]
sxa_r[, `:=`(sci = sp$name12[match(id12, sp$id12)], ar_i = match(paste(layer, area_code), paste(ar$layer, ar$area_code)))]
sxa_r[, `:=`(layer_type = LAYER_LAB[layer], country = ar$country[ar_i])]
sxa_r <- sort_layer(sxa_r)[order(match(layer, LAYER_ORDER), area_code, sci)]
sxa_r_out <- sxa_r[, .(`Area Code` = area_code, `Scientific Name` = sci, `Layer Type` = layer_type, Country = country)]

# 6b. Species List
sp_r <- sp[id12 %in% lg_ids, .(`Scientific Name` = name12, `Common Name` = common_name, Family = cap(family), Order = cap(order),
               Realm = cap(realm_class), `IUCN Category` = cat_group, `Threat Status` = threat_status,
               `Population Trend` = ifelse(trend_grp %in% c("Decreasing", "Stable", "Increasing"), trend_grp,
                                    ifelse(trend_grp == "Not assessed (NE)", "Not assessed", "Unknown")),
               `Country Endemic` = yesno(endemic_flag),
               `MDD Range Area (km2)` = round(map_area_km2), `IUCN Range Area (km2)` = round(iucn_range_km2),
               `Range-Restricted (<=20k km2)` = restricted)][order(`Scientific Name`)]

# 6c. Area Metrics (all six layers)
m <- copy(met)
# range-restricted on the IUCN basis (decision 21 Oct 2026), exactly as script 17 does
lg_rr <- lg[id12 %in% rr_ids]
cnt <- lg_rr[, .(k = uniqueN(id12)), by = .(layer, area_code)]
m[, n_range_restricted_mdd := if ("n_range_restricted" %in% names(m)) n_range_restricted else NA_integer_]
m[, n_range_restricted := 0L]; m[cnt, n_range_restricted := i.k, on = c("layer", "area_code")]
tcnt <- merge(lg[, .(layer, area_code, id12)], sp[, .(id12, trend_grp)], by = "id12")
tcnt <- dcast(tcnt, layer + area_code ~ trend_grp, fun.aggregate = length, value.var = "id12")
for (cc in c("Decreasing", "Stable", "Increasing", "Unknown", "Not assessed (NE)")) if (!cc %in% names(tcnt)) tcnt[[cc]] <- 0L
m <- merge(m, tcnt[, .(layer, area_code, Decreasing, Stable, Increasing, Unknown, `Not assessed (NE)`)], by = c("layer", "area_code"), all.x = TRUE)
if (!is.null(irich)) m <- merge(m, irich[, .(layer, area_code, n_species_iucn)], by = c("layer", "area_code"), all.x = TRUE) else m[, n_species_iucn := NA_integer_]
m[, `:=`(area_name = nice_area(norm_name))]
m[, country := ifelse(is.na(pais) | pais == "", area_name, pais)]
m <- m[order(match(layer, LAYER_ORDER), area_code)]
metrics_r <- m[, .(`Area Code` = area_code, `Layer Type` = LAYER_LAB[layer], Country = country, `Area Name` = area_name,
  `Area (km2)` = round(area_km2, 2), `Total Species` = richness, `Species per km2` = round(richness / area_km2, 4),
  `Threatened Species (CR+EN+VU)` = n_threatened, `% Threatened` = round(100 * n_threatened / pmax(richness, 1), 1),
  `Endemic Species` = n_endemic_country, `Range-Restricted (<=20k km2)` = n_range_restricted,
  `Decreasing Species` = Decreasing, `Stable Species` = Stable, `Increasing Species` = Increasing,
  WEGE = if ("wege" %in% names(m)) ifelse(layer %in% c("pa", "programs", "potenciales"), round(wege, 5), NA_real_) else NA_real_,
  `Range Rarity` = range_rarity)]

# 6d. LAYER TOTAL rows (unions of species, never sums) added at the END of Area Metrics
tot_row <- function(ids, code, ctry, name) {
  s <- sp[id12 %in% ids]; n <- nrow(s)
  data.table(`Area Code` = code, `Layer Type` = "Layer Total (union of species)", Country = ctry, `Area Name` = name, `Area (km2)` = NA_real_,
    `Total Species` = n, `Species per km2` = NA_real_,
    `Threatened Species (CR+EN+VU)` = sum(s$threatened), `% Threatened` = round(100 * sum(s$threatened) / max(n, 1), 1),
    `Endemic Species` = sum(s$endemic_flag), `Range-Restricted (<=20k km2)` = sum(s$id12 %in% rr_ids),
    `Decreasing Species` = sum(s$trend_grp == "Decreasing"), `Stable Species` = sum(s$trend_grp == "Stable"), `Increasing Species` = sum(s$trend_grp == "Increasing"),
    WEGE = NA_real_, `Range Rarity` = NA_real_) }
LAYER_NAME <- c(country = "Five-country total", pa = "All NCI Protected Areas", programs = "All NCI Programs", potenciales = "All Projected 2030 areas",
                wdpa = "WDPA network", kba = "Key Biodiversity Areas")
tot_list <- list()
for (L in LAYER_ORDER) { ids <- unique(lg[layer == L, id12]); if (length(ids)) tot_list[[L]] <- tot_row(ids, paste0("TOTAL_", toupper(L)), "All", LAYER_NAME[[L]]) }
pa_c <- merge(unique(lg[layer == "pa", .(area_code, id12)]), met[layer == "pa", .(area_code, pais)], by = "area_code")
for (cty in sort(unique(pa_c$pais))) tot_list[[paste0("PA_", cty)]] <- tot_row(unique(pa_c[pais == cty, id12]), paste0("TOTAL_PA_", toupper(cty)), cty, paste("NCI Protected Areas -", cty))
metrics_r <- rbind(metrics_r, rbindlist(tot_list), fill = TRUE)
tot_pa <- tot_list[["pa"]]

# 6e. Range-restricted species in the NCI Protected Areas (for the check only; the flag lives in Species List)
pa_ids <- unique(lg[layer == "pa", id12])

wb <- createWorkbook()
add_sheet(wb, "Species x Area", "NCI Mammal Conservation  |  Species Ranges (MDD v1.2 / IUCN Red List)  |  Species x Area", sxa_r_out)
add_sheet(wb, "Species List", "NCI Mammal Conservation  |  Species Ranges (MDD v1.2 / IUCN Red List)  |  Species List", sp_r)
add_sheet(wb, "Area Metrics", "NCI Mammal Conservation  |  Species Ranges (MDD v1.2 / IUCN Red List)  |  Area Metrics  (last rows: Layer Total = unions of species)", metrics_r)


meta_r <- rbind(
 data.frame(Column = "Area Code", Description = "Unique identifier of each area. Join to Area Metrics on this column.", Sheet = "Species x Area, Area Metrics"),
 data.frame(Column = "Scientific Name", Description = "Species name in the Mammal Diversity Database (MDD) version 1.2, the reference taxonomy of the report. Join to Species List on this column.", Sheet = "Species x Area, Species List"),
 data.frame(Column = "Layer Type", Description = "Country, Protected Area (NCI), NCI Program Area, Projected 2030 Area, WDPA Protected Area, Key Biodiversity Area. Species x Area holds the first four (set INCLUDE_WDPA_KBA_LONG in the script for all six); Area Metrics holds all six.", Sheet = "all"),
 data.frame(Column = "Country", Description = "Country of the area (Mexico, Colombia, Ecuador, Peru, Bolivia). For the Country layer it is the country itself.", Sheet = "Species x Area, Area Metrics"),
 data.frame(Column = "Common Name / Family / Order / Realm", Description = "MDD main common name, family and order. Realm: Terrestrial, Freshwater or Marine.", Sheet = "Species List"),
 data.frame(Column = "IUCN Category / Threat Status", Description = "IUCN Red List category (CR, EN, VU, NT, LC, DD); NE = no IUCN assessment found. Threat Status groups CR+EN+VU as Threatened.", Sheet = "Species List"),
 data.frame(Column = "Population Trend", Description = "Global trend from the IUCN assessment: Decreasing, Stable, Increasing, Unknown (assessed, trend unknown), Not assessed.", Sheet = "Species List"),
 data.frame(Column = "Country Endemic", Description = "Yes when the species occurs in a single country and it is one of the five NCI countries (MDD country list).", Sheet = "Species List"),
 data.frame(Column = "MDD Range Area (km2)", Description = "Area of the whole MDD v1.2 range map (equal-area projection). Used for range rarity and WEGE.", Sheet = "Species List"),
 data.frame(Column = "IUCN Range Area (km2)", Description = "Area of the IUCN native, extant range polygons (equal-area projection). Used to define range-restricted species.", Sheet = "Species List"),
 data.frame(Column = "Range-Restricted (<=20k km2)", Description = "Yes when the IUCN native extant range is 20,000 km2 or less (KBA rule: 25th percentile of world non-marine mammals = 16,925 km2, rounded up). Unknown = no IUCN range found; marine species are not classified.", Sheet = "Species List, Area Metrics"),
 data.frame(Column = "Area Name / Area (km2)", Description = "Name and size of the area (equal-area projection).", Sheet = "Area Metrics"),
 data.frame(Column = "Total Species", Description = "Number of distinct MDD v1.2 species whose range overlaps the area (marine species included).", Sheet = "Area Metrics"),
 data.frame(Column = "Species per km2", Description = "Total Species divided by area. Dominated by area size; use with care.", Sheet = "Area Metrics"),
 data.frame(Column = "Threatened Species (CR+EN+VU) / % Threatened", Description = "Species in IUCN category CR, EN or VU, and their share of Total Species.", Sheet = "Area Metrics"),
 data.frame(Column = "Endemic Species", Description = "Species endemic to a single NCI country (see Country Endemic).", Sheet = "Area Metrics"),
 data.frame(Column = "Decreasing / Stable / Increasing Species", Description = "Species by IUCN global population trend. Species with unknown trend or no assessment are not counted in these three columns.", Sheet = "Area Metrics"),
 data.frame(Column = "WEGE", Description = "Weighted Endemism and Global Endangerment (Farooq et al. 2020): sum over threatened non-marine species of sqrt(fraction of the species' whole range inside the area) x extinction weight (CR 0.9688, EN 0.4276, VU 0.0513). Only for Protected Areas, Programs and Projected 2030; MDD ranges.", Sheet = "Area Metrics"),
 data.frame(Column = "Range Rarity", Description = "Sum over non-marine species of 1 / whole-range area (km2) of the MDD map: high where many small-range species meet.", Sheet = "Area Metrics"),
 data.frame(Column = "Layer Total rows (end of Area Metrics)", Description = "Rows with Layer Type = Layer Total (union of species): counts are UNIONS over all areas of the layer (a species in many areas counts once), also for the NCI Protected Areas of each country. Filter these rows out before summing or pivoting areas. Area, WEGE and rarity are blank in these rows.", Sheet = "Area Metrics"),
 data.frame(Column = "BASIS OF THE FILE", Description = "Richness, range rarity and WEGE: MDD v1.2 range maps. Status and trend: IUCN Red List. Range size for range restriction: IUCN native extant polygons. See Report No. 03, Methods 9.2, 9.3, 9.7 and 9.8.", Sheet = "all"))
add_meta(wb, "NCI Mammal Conservation  |  Species Ranges (MDD v1.2 / IUCN Red List)  |  Column Descriptions",
  "USAGE: 'Species x Area' is in long format: each row is one species in one area. To enrich rows with species attributes, use VLOOKUP on Scientific Name against the Species List sheet; for area attributes, use VLOOKUP on Area Code against the Area Metrics sheet. In Excel: Insert > PivotTable for instant summaries by area, family or threat status. The last rows of Area Metrics (Layer Type = Layer Total) hold unions of species per layer and per country for the Protected Areas; use them instead of summing areas, and filter them out before summing.",
  meta_r)
dir.create(OUTDIR, recursive = TRUE, showWarnings = FALSE)
f_ranges <- file.path(OUTDIR, sprintf("NCI_Mammal_SpeciesByArea_Ranges_%s_%s.xlsx", VERSION, YEAR))
saveWorkbook(wb, f_ranges, overwrite = TRUE); say("saved %s", f_ranges)

#### SECTION 7: OCCURRENCES WORKBOOK ####
cat("\n===== Occurrences workbook =====\n")
ina <- read_tbl("mammal_v12_occ_in_areas")[, .(rid, layer, area_code)]
adq <- rd("mammal_v12_occ_adequacy_area_guild.csv")
prr <- rd("mammal_v12_occ_pred_vs_rec_by_area.csv")
otot <- rd_opt("mammal_v12_occ_layer_totals.csv")
doc  <- rd_opt("mammal_v12_occ_species_documentation_pa.csv")
rnpp <- rd_opt("mammal_v12_occ_recorded_not_predicted_pa.csv")
rnpc <- rd_opt("mammal_v12_occ_recorded_not_predicted_country.csv")
fun  <- rd_opt("mammal_v12_occ_funnel.csv")
rec[, src := ifelse(basisOfRecord %in% SPEC, "spec", ifelse(basisOfRecord == "MACHINE_OBSERVATION", "cam", ifelse(dataset == INAT_KEY, "inat", "other")))]
rp <- merge(ina, rec, by = "rid")
# one row per layer x area x species
sx <- rp[, .(records = .N, first_year = yr_min(year), last_year = yr_max(year),
             n_spec = sum(src == "spec"), n_cam = sum(src == "cam"), n_inat = sum(src == "inat"), n_other = sum(src == "other")),
         by = .(layer, area_code, id12)]
pred <- unique(lg[, .(layer, area_code, id12)])[, predicted := TRUE]
sx <- merge(sx, pred, by = c("layer", "area_code", "id12"), all.x = TRUE); sx[is.na(predicted), predicted := FALSE]
sx[, `:=`(sci = sp$name12[match(id12, sp$id12)], ar_i = match(paste(layer, area_code), paste(ar$layer, ar$area_code)))]
sx[, `:=`(layer_type = LAYER_LAB[layer], country = ar$country[ar_i])]
sx_long <- sx[layer %in% LONG_LAYERS][order(match(layer, LAYER_ORDER), area_code, sci)]
sxa_o <- sx_long[, .(`Area Code` = area_code, `Scientific Name` = sci, `Layer Type` = layer_type, Country = country,
                     Records = records, `First Year` = first_year, `Last Year` = last_year, `Predicted by Range Map` = yesno(predicted))]

# ---- Species List (species recorded anywhere + species predicted in the NCI Protected Areas)
rec_ids_all <- unique(sx$id12)
pa_rec_ids <- unique(sx[layer == "pa", id12])
rall <- rec[, .(n_five = .N), by = id12]
rpa  <- sx[layer == "pa", .(n_records_pa = sum(records)), by = id12]
sl <- sp[id12 %in% union(rec_ids_all, pa_ids)]
sl <- merge(sl, rall, by = "id12", all.x = TRUE); sl <- merge(sl, rpa, by = "id12", all.x = TRUE)
sl[, status_pa := ifelse(id12 %in% pa_rec_ids & id12 %in% pa_ids, "Predicted and recorded in NCI Protected Areas (confirmed)",
                  ifelse(id12 %in% pa_rec_ids, "Recorded in NCI Protected Areas, not predicted for any of them",
                  ifelse(id12 %in% pa_ids, "Predicted for NCI Protected Areas, not recorded in them", "Recorded only outside the NCI Protected Areas")))]
sl[, verdict := if (!is.null(doc)) doc$verdict[match(id12, doc$id12)] else NA_character_]
z0 <- function(x) ifelse(is.na(x), 0L, x)
sl_o <- sl[, .(`Scientific Name` = name12, `Common Name` = common_name, Family = cap(family), Order = cap(order), Realm = cap(realm_class),
               `IUCN Category` = cat_group, `Threat Status` = threat_status,
               `Population Trend` = ifelse(trend_grp %in% c("Decreasing", "Stable", "Increasing"), trend_grp, ifelse(trend_grp == "Not assessed (NE)", "Not assessed", "Unknown")),
               `Country Endemic` = yesno(endemic_flag), `Range-Restricted (<=20k km2)` = restricted,
               `Records (five countries)` = z0(n_five), `Records in NCI Protected Areas` = z0(n_records_pa),
               `Status in NCI Protected Areas` = status_pa, `Documentation Verdict` = verdict)][order(`Scientific Name`)]

# ---- Area Metrics: effort + predicted vs recorded + Chao2 by detection guild + layer totals
sxs <- merge(unique(sx[, .(layer, area_code, id12)]), sp[, .(id12, threatened, endemic_flag, trend_grp)], by = "id12")
comp <- sxs[, .(rec_threatened = sum(threatened), rec_endemic = sum(endemic_flag),
                rec_decreasing = sum(trend_grp == "Decreasing"), rec_stable = sum(trend_grp == "Stable"), rec_increasing = sum(trend_grp == "Increasing")), by = .(layer, area_code)]
pm <- merge(prr, comp, by = c("layer", "area_code"), all.x = TRUE)
for (cc in c("rec_threatened", "rec_endemic", "rec_decreasing", "rec_stable", "rec_increasing")) set(pm, which(is.na(pm[[cc]])), cc, 0L)
pm[, `:=`(area_name = nice_area(norm_name))]; pm[, country := ifelse(is.na(pais) | pais == "", area_name, pais)]
pm <- pm[order(match(layer, LAYER_ORDER), area_code)]
g <- function(x) if (x %in% names(pm)) pm[[x]] else rep(NA, nrow(pm))
am_o <- data.table(`Area Code` = pm$area_code, `Layer Type` = LAYER_LAB[pm$layer], Country = pm$country, `Area Name` = pm$area_name,
  `Area (km2)` = round(g("area_km2"), 2), `Total Species Recorded` = g("n_species_recorded"), `Species per km2` = round(g("n_species_recorded") / g("area_km2"), 4),
  `Threatened Species Recorded (CR+EN+VU)` = pm$rec_threatened, `% Threatened` = round(100 * pm$rec_threatened / pmax(g("n_species_recorded"), 1), 1),
  `Endemic Species Recorded` = pm$rec_endemic,
  `Decreasing Species` = pm$rec_decreasing, `Stable Species` = pm$rec_stable, `Increasing Species` = pm$rec_increasing,
  Records = g("n_records"), `Occupied 1-km Cells` = g("n_cells"), `Effort Class` = as.character(g("effort_class")),
  `First Year` = g("year_first"), `Last Year` = g("year_last"),
  `Species Predicted (range map)` = g("n_predicted"), `Species Recorded and Predicted` = g("n_both"),
  Precision = g("precision"), Recovery = g("recovery"), `Guilds Adequately Surveyed` = g("n_guilds_adequate"))
# Chao2 / coverage / adequacy: one block of columns per detection guild
FLD <- c(n_species_obs = "Observed", n_species_est = "Chao2 Estimate", completeness = "Completeness", coverage = "Coverage", adequacy = "Adequacy")
guilds <- sort(unique(adq$guild))
adw <- dcast(adq, layer + area_code ~ guild, value.var = names(FLD), fun.aggregate = function(x) x[1])
wide_cols <- unlist(lapply(guilds, function(gg) paste0(names(FLD), "_", gg)))
wide_cols <- wide_cols[wide_cols %in% names(adw)]
idx <- match(paste(pm$layer, pm$area_code), paste(adw$layer, adw$area_code))
wide <- adw[idx, wide_cols, with = FALSE]
setnames(wide, wide_cols, vapply(wide_cols, function(cn) { f <- names(FLD)[startsWith(cn, paste0(names(FLD), "_"))][1]; gg <- substring(cn, nchar(f) + 2)
                                                           paste0(guild_lab(gg), " | ", FLD[[f]]) }, ""))
am_o <- cbind(am_o, wide)
# layer-total rows (unions) at the end
if (!is.null(otot)) {
  o <- otot[order(match(layer, LAYER_ORDER))]
  gt <- function(x) if (x %in% names(o)) o[[x]] else rep(NA, nrow(o))
  tr <- data.table(`Area Code` = paste0("TOTAL_", toupper(o$layer)), `Layer Type` = "Layer Total (union of species)", Country = "All",
    `Area Name` = paste0(LAYER_NAME[o$layer], " (", gt("areas"), " units, ", gt("areas_with_records"), " with records)"),
    `Total Species Recorded` = gt("species_recorded"), `Threatened Species Recorded (CR+EN+VU)` = gt("threatened_recorded"),
    Records = gt("records"), `Species Predicted (range map)` = gt("species_predicted"),
    `Species Recorded and Predicted` = gt("species_both"), Precision = gt("precision"), Recovery = gt("recovery"))
  am_o <- rbind(am_o, tr, fill = TRUE) }

funnel_o <- NULL
if (!is.null(fun)) funnel_o <- data.frame(`Step` = seq_len(nrow(fun) + 1),
  `Cleaning step` = c("GBIF download of 11 Aug 2026 (DOI 10.15468/dl.hp7xxg), 1,225 datasets", fun$step), `Records remaining` = c(1651098, fun$records), check.names = FALSE)

wb2 <- createWorkbook()
T0 <- "NCI Mammal Conservation  |  Occurrence Records (GBIF)  |  "
add_sheet(wb2, "Species x Area", paste0(T0, "Species x Area (species RECORDED in each area)"), sxa_o)
add_sheet(wb2, "Species List", paste0(T0, "Species List (species recorded + species predicted for the NCI Protected Areas)"), sl_o)
add_sheet(wb2, "Area Metrics", paste0(T0, "Area Metrics  (right-hand blocks: Chao2 and coverage by detection guild; last rows: Layer Total = unions of species)"), am_o)

meta_o <- rbind(
 data.frame(Column = "Area Code / Scientific Name / Layer Type / Country", Description = "As in the Ranges workbook. Here Species x Area lists the species RECORDED (at least one cleaned GBIF record inside the area), not predicted.", Sheet = "Species x Area"),
 data.frame(Column = "Records", Description = "Cleaned GBIF records of the species inside the area. A record inside two overlapping areas is counted in each area.", Sheet = "Species x Area, Area Metrics"),
 data.frame(Column = "First Year / Last Year", Description = "Earliest and latest year of the records (records without a year are ignored).", Sheet = "Species x Area, Area Metrics"),
 data.frame(Column = "Predicted by Range Map", Description = "Yes when the MDD v1.2 range map of the species also overlaps the same area; No = recorded where the map does not reach.", Sheet = "Species x Area"),
 data.frame(Column = "Species List: attributes", Description = "Same species attributes as the Ranges workbook (IUCN category, trend, endemism, range restriction). The list holds every species recorded in any area and every species predicted for the NCI Protected Areas (recorded or not).", Sheet = "Species List"),
 data.frame(Column = "Records (five countries) / Records in NCI Protected Areas", Description = "All cleaned records of the species in the five countries / record-by-area pairs inside the 185 NCI Protected Areas (a record that falls in two overlapping areas counts twice).", Sheet = "Species List"),
 data.frame(Column = "Status in NCI Protected Areas", Description = "Predicted and recorded in NCI Protected Areas (confirmed) / Recorded in NCI Protected Areas, not predicted for any of them / Predicted for NCI Protected Areas, not recorded in them / Recorded only outside the NCI Protected Areas.", Sheet = "Species List"),
 data.frame(Column = "Documentation Verdict", Description = "For the species predicted in the NCI Protected Areas, one of: 'recorded in NCI areas'; 'recorded elsewhere, not yet in an NCI area'; 'never recorded although its guild is well surveyed in one of its areas'; 'never recorded; its guild is not well surveyed where it is predicted'. Blank for other species.", Sheet = "Species List"),
 data.frame(Column = "Total Species Recorded / Threatened / Endemic / trends", Description = "Counts of the species recorded in the area (not predicted). Threatened = CR+EN+VU of the IUCN link.", Sheet = "Area Metrics"),
 data.frame(Column = "Occupied 1-km Cells", Description = "Number of 1-km grid cells holding at least one record: the sampling unit of the Chao2 and coverage analysis.", Sheet = "Area Metrics"),
 data.frame(Column = "Effort Class", Description = "Class by number of records in the area: none, 1-9, 10-99, 100-999, 1000+.", Sheet = "Area Metrics"),
 data.frame(Column = "Species Predicted / Recorded and Predicted", Description = "Species whose MDD v1.2 range map overlaps the area / species both recorded and predicted there.", Sheet = "Area Metrics"),
 data.frame(Column = "Precision", Description = "Share of the species recorded in an area that were also predicted for it.", Sheet = "Area Metrics"),
 data.frame(Column = "Recovery", Description = "Share of the species predicted for an area that were recorded in it. It rises with effort: it measures how much fieldwork has been done, not how many species occur.", Sheet = "Area Metrics"),
 data.frame(Column = "Guilds Adequately Surveyed", Description = "Number of detection guilds meeting the adequacy standard in the area.", Sheet = "Area Metrics"),
 data.frame(Column = "<Guild> | ... (six blocks of columns)", Description = "Right-hand columns of Area Metrics: one block per detection guild (aquatic, arboreal cryptic, bats (volant), conspicuous terrestrial, fossorial, small terrestrial). Blank = no records of that guild in the area.", Sheet = "Area Metrics"),
 data.frame(Column = "<Guild> | Observed", Description = "Species of the guild recorded in the area.", Sheet = "Area Metrics"),
 data.frame(Column = "<Guild> | Chao2 Estimate", Description = "Chao2 incidence-based estimate of species richness of the guild (a lower bound), computed with the R package iNEXT (ChaoRichness, incidence_freq) from presence per 1-km cell (Chao et al. 2014; Hsieh et al. 2016).", Sheet = "Area Metrics"),
 data.frame(Column = "<Guild> | Completeness", Description = "Observed divided by the Chao2 estimate. It can be low even when coverage is high: read both.", Sheet = "Area Metrics"),
 data.frame(Column = "<Guild> | Coverage", Description = "Incidence-based sample coverage computed with iNEXT (DataInfo; Chao and Jost 2012): the estimated probability that the next detection is of a species already recorded.", Sheet = "Area Metrics"),
 data.frame(Column = "<Guild> | Adequacy", Description = "adequate = coverage >= 0.80 with >= 20 detections in >= 5 cells; partial = >= 20 detections but the standard is not met; insufficient = fewer than 20 detections; no_records = no records. The 23 adequate inventories of the report are the 'adequate' cells in the rows of Layer Type = Protected Area (NCI).", Sheet = "Area Metrics"),
 data.frame(Column = "Layer Total rows (end of Area Metrics)", Description = "Rows with Layer Type = 'Layer Total (union of species)': unions of species over all areas of a layer, not sums. EXCLUDE them (filter Layer Type) before summing or pivoting the areas.", Sheet = "Area Metrics"),
 data.frame(Column = "BASIS OF THE FILE", Description = "GBIF download of 11 Aug 2026 (DOI 10.15468/dl.hp7xxg; 1,651,098 records, 1,225 datasets), cleaned as in Report No. 03, Methods 9.4 (cleaning funnel at the bottom of this sheet). Names resolved to MDD v1.2. A record counts only where its species is expected in the country of the record.", Sheet = "all"))
add_meta(wb2, paste0(T0, "Column Descriptions"),
  "USAGE: 'Species x Area' is in long format: each row is one species recorded in one area. Use VLOOKUP on Scientific Name against Species List, and on Area Code against Area Metrics. Area Metrics also holds the Chao2 / coverage / adequacy columns by detection guild and, in its last rows, the Layer Totals (filter them out before summing). A species recorded in an area is not necessarily predicted there (see Predicted by Range Map).",
  meta_o, extra = funnel_o, extra_title = "RECORD CLEANING FUNNEL (GBIF download to analysis set)")
f_occ <- file.path(OUTDIR, sprintf("NCI_Mammal_SpeciesByArea_Occurrences_%s_%s.xlsx", VERSION, YEAR))
saveWorkbook(wb2, f_occ, overwrite = TRUE); say("saved %s", f_occ)


#### SECTION 8: CHECKS AGAINST THE REPORT ####
cat("\n===== Checks against the report values =====\n")
pa_sp <- sp[id12 %in% pa_ids]
chk("NCI Protected Areas: species predicted", nrow(pa_sp), 815)
chk("NCI Protected Areas: threatened (CR+EN+VU)", sum(pa_sp$threatened), 77)
chk("NCI Protected Areas: range-restricted (IUCN, <= 20,000 km2)", sum(pa_sp$id12 %in% rr_ids), 67)
chk("NCI Protected Areas: number of areas in Area Metrics", sum(m$layer == "pa"), 185)
chk("NCI Protected Areas: unique records inside the areas", uniqueN(rp[layer == "pa", rid]), 16771)
chk("NCI Protected Areas: record-by-area pairs", nrow(rp[layer == "pa"]), 18019)
chk("NCI Protected Areas: species recorded", length(pa_rec_ids), 382)
chk("NCI Protected Areas: endemic species (Table 1)", sum(pa_sp$endemic_flag), 143)
chk("NCI Programs: species predicted (Table 1)", uniqueN(lg[layer == "programs", id12]), 834)
chk("NCI Programs: threatened (Table 1)", sum(sp[id12 %in% lg[layer == "programs", id12], threatened]), 70)
chk("Area Metrics: has Layer Total rows for PAs", nrow(metrics_r[`Area Code` == "TOTAL_PA"]), 1)
chk("Layer Total PA species equals the union (815)", metrics_r[`Area Code` == "TOTAL_PA", `Total Species`], 815)
chk("NCI Protected Areas: adequate area x guild inventories", nrow(adq[layer == "pa" & adequacy == "adequate"]), 23)
chk("Area Metrics: IUCN groups add up to Total Species (areas off)", sum(m$richness != m$n_CR + m$n_EN + m$n_VU + m$n_NT + m$n_LC + m$n_DD + m$n_NE), 0)
cat(chk_log, sep = "\n")
cat("\nIf any line says ** CHECK **, send me this output before using the files.\nDone.\n")
