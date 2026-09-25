# =============================================================================
#  export_species_area_mammals.R
#  NCI Biodiversity Assessment — Report No. 03, Mammals
#
#  PURPOSE
#    Produce the mammal equivalents of
#      NCI_Bird_SpeciesByArea_Ranges_v3_2026.xlsx
#      NCI_Bird_SpeciesByArea_Occurrences_v3_2026.xlsx
#    with the same four sheets, the same styling, and the same usage pattern
#    (long Species x Area sheet + two lookup sheets, joined by VLOOKUP).
#
#  WHAT IS THE SAME AS THE BIRD WORKBOOKS
#    Sheet names, order and roles; the navy title banner; the header row at
#    row 2 with autofilter; frozen panes at C3; column widths and number
#    formats; the Metadata sheet describing every column.
#
#  WHAT DIFFERS, AND WHY
#    DROPPED — no mammal equivalent exists:
#      eBird Country Endemic, Endemic Species (eBird)   (no eBird for mammals)
#      Boreal Migrant, Boreal Migrants                  (a bird phenomenon)
#      Conservation Value                               (see note below)
#
#    CHANGED:
#      Range-Restricted threshold 50,000 -> 20,000 km2. The bird figure is the
#      BirdLife Endemic Bird Area convention and is landbird-specific. 20,000
#      is the smallest quartile of habitat area among mammals of the five NCI
#      countries, derived from these data.
#      Range restriction is applied to MEASURED Area of Habitat, not to range
#      polygon area, because AOH is the better estimate of where a species can
#      live and the two disagree for eleven species.
#      Scientific Name -> MDD Name plus IUCN Name. Mammals need both: richness
#      follows the Mammal Diversity Database, conservation attributes follow
#      the Red List, and 102 species in NCI areas have no IUCN counterpart.
#      WEGE is written to three decimals, not two. At two decimals the leader
#      (0.896) and the runner-up (0.451) both round to values that hide the
#      factor-of-two gap between them.
#
#    ADDED — central to the mammal assessment:
#      Detection Guild        which survey method can find the species
#      AOH Measured (km2)     habitat area measured from the Lumbierres rasters
#      Marine                 marine species are 28 of the 815 and must be
#                             separable, since they cannot appear in AOH work
#      Assessment Status      flags the species with no IUCN assessment
#      Mammal Records         records per area; for mammals survey effort is
#                             the dominant source of variation and the bird
#                             workbooks have no equivalent column
#      Predicted Species and % of Predicted Confirmed, on the occurrence side
#      Adequate Guilds        how many detection guilds meet the inventory
#                             standard in that area (0 to 6)
#
#  A NOTE ON CONSERVATION VALUE
#    Dropped deliberately. Area explains almost none of the variance in mammal
#    richness (R2 0.058 on ranges), so the metric reduces to a raw species
#    count on range data and to a measure of survey effort on occurrence data.
#    To restore it for parity with the birds, add "biodiv_surplus_std" to
#    AREA_COLS_RANGE below and a label to METRICS_LABELS.
#
#  A NOTE ON CATEGORY RESOLUTION
#    Red List categories are resolved exactly as fig_donut_815_v16.R resolves
#    them, including the nine manual synonyms. Skipping that step changes the
#    threatened count from 76 to 75 and the unassessed count from 102 to 111,
#    and the workbook would then disagree with the report. A guard stops the
#    script if the synonyms resolve nothing.
#
#  EXECUTION
#    source("export_species_area_mammals.R")
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(stringr)
  library(readr); library(arrow); library(terra); library(openxlsx)
})

PROJECT_ROOT <- "Z:/NCI_2026"
LST <- "Data/Lists/List of Mammals"
OCC <- "Data/Occurrences/MAMMALS_GBIF/output"
OUT <- "Docs/Report_supp/Mammals"
XLS <- file.path(OUT, "datasheets")
PA  <- "Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp"

if (!dir.exists(LST) && dir.exists(PROJECT_ROOT)) setwd(PROJECT_ROOT)
if (!dir.exists(LST))
  stop(sprintf("Working directory is '%s'; '%s' is not visible.", getwd(), LST),
       call. = FALSE)
dir.create(XLS, recursive = TRUE, showWarnings = FALSE)

say  <- function(...) cat(sprintf(...), "\n", sep = "")
hr   <- function(t) cat("\n", strrep("=", 78), "\n ", t, "\n", strrep("=", 78), "\n", sep = "")
sub_ <- function(t) cat("\n--- ", t, " ---\n", sep = "")
fk   <- function(x) format(round(x), big.mark = ",")
pr   <- function(d, n = Inf) print(as.data.frame(utils::head(d, n)), row.names = FALSE)

IN <- function(fname, required = TRUE) {
  base <- basename(fname)
  for (r in c(LST, file.path(LST, "cache"), file.path(LST, "MDD"), OCC, OUT,
              file.path(OUT, "report_tables"), ".", "Data", "Docs"))
    for (p in c(file.path(r, fname), file.path(r, base)))
      if (file.exists(p)) return(p)
  for (st in c("Data", "Docs")) {
    if (!dir.exists(st)) next
    f <- list.files(st, recursive = TRUE, full.names = TRUE)
    h <- f[basename(f) == base]; if (length(h)) return(h[1])
  }
  if (required) stop(sprintf("Could not locate '%s'.", base), call. = FALSE)
  NULL
}
norm_sp <- function(x) {
  x <- as.character(x); x[is.na(x)] <- ""
  x <- tolower(str_squish(gsub("[_]+", " ", x)))
  x <- gsub("[^a-z .-]", "", x)
  vapply(strsplit(x, " +"), function(p) {
    p <- p[nzchar(p)]; if (!length(p)) return("")
    paste(utils::head(p, 2), collapse = " ")
  }, character(1))
}
split_spp <- function(x) {
  s <- trimws(unlist(strsplit(paste(x, collapse = "; "), ";\\s*"))); s[nchar(s) > 0]
}
pick <- function(d, cands) { h <- intersect(cands, names(d)); if (length(h)) h[1] else NA_character_ }
titlecase <- function(x) {
  x <- tolower(as.character(x))
  paste0(toupper(substring(x, 1, 1)), substring(x, 2))
}

RESTRICTED_KM2 <- 20000     # mammal threshold, on measured AOH
SMALLRANGE_KM2 <- 100000    # second threshold, kept for parity with birds


# =============================================================================
# 1. LOAD
# =============================================================================
hr("1. LOAD")

## the 815 list, per area
A <- as_tibble(read_parquet(IN("mdd_richness_summary.parquet")))
say("MDD per-area summary: %d rows | layers: %s", nrow(A),
    paste(sort(unique(A$layer)), collapse = ", "))

## the metrics table carrying wege and the trend/threat columns
rng_p <- NULL
for (p in list.files(c("Data", "Docs"), pattern = "\\.parquet$",
                     recursive = TRUE, full.names = TRUE)) {
  nm <- try(names(arrow::open_dataset(p)), silent = TRUE)
  if (!inherits(nm, "try-error") && all(c("wege", "richness_mdd") %in% nm)) { rng_p <- p; break }
}
if (is.null(rng_p)) stop("No mammal range-metrics parquet found.", call. = FALSE)
rng <- as_tibble(read_parquet(rng_p))
say("metrics table: %s (%d rows)", rng_p, nrow(rng))

spp <- as_tibble(read_parquet(IN("mam_spp_slim.parquet")))
say("species backbone: %d species, %d columns", nrow(spp), ncol(spp))

res <- read_csv(IN("mammal_mdd_species_resolved.csv"), show_col_types = FALSE) %>%
  select(sci_name, cat_res = category)
xw  <- read_csv(IN("mammal_taxonomy_reconciliation.csv"), show_col_types = FALSE)
syn <- read_csv(IN("mammal_manual_synonyms.csv"), show_col_types = FALSE) %>%
  transmute(sci_name = trimws(sci_name_mdd), syn_iucn = trimws(sci_name_iucn))

occ <- data.table::fread(IN("occ_records_in_areas.csv.gz"), showProgress = FALSE) %>%
  as_tibble()
say("occurrence records: %s", fk(nrow(occ)))

## measured AOH areas, if the measurement run has been done
aoh_p <- IN("aoh_measured_areas.csv", required = FALSE)
aoh <- if (!is.null(aoh_p)) {
  d <- read_csv(aoh_p, show_col_types = FALSE)
  ac <- pick(d, c("aoh_meas_km2", "aoh_measured_km2"))
  bc <- pick(d, c("BINOMIAL", "binomial", "sci_name"))
  if (is.na(ac) || is.na(bc)) NULL
  else d %>% transmute(key = norm_sp(.data[[bc]]), aoh_km2 = .data[[ac]]) %>%
         filter(nzchar(key)) %>% distinct(key, .keep_all = TRUE)
} else NULL
say("measured AOH: %s", ifelse(is.null(aoh), "NOT FOUND - AOH columns omitted",
                               sprintf("%d species", nrow(aoh))))

## survey adequacy by area and guild
adq_p <- IN("occ_adequacy_area_by_guild.csv", required = FALSE)
adq <- if (!is.null(adq_p)) read_csv(adq_p, show_col_types = FALSE) else NULL
say("adequacy table: %s", ifelse(is.null(adq), "NOT FOUND", adq_p))

## conservation units
pav <- vect(PA); pdfr <- as.data.frame(pav)
hac <- intersect(c("Hectáreas", "Hectareas"), names(pdfr))
area_tbl <- tibble(
  area_code = sprintf("PA_%04d", seq_len(nrow(pdfr))),
  unit_name = as.character(pdfr[[intersect(c("Nombre_1","NOMBRE"), names(pdfr))[1]]]),
  country   = as.character(pdfr[[intersect(c("País","Pais"), names(pdfr))[1]]]),
  area_km2  = if (length(hac)) as.numeric(pdfr[[hac[1]]]) / 100 else NA_real_)
say("conservation units: %d", nrow(area_tbl))


# =============================================================================
# 2. RED LIST CATEGORY PER MDD SPECIES — THE v16 RESOLUTION
# =============================================================================
hr("2. RESOLVING CATEGORIES")

all_mdd <- tibble(sci_name = unique(split_spp(A$spp_list)))
say("distinct MDD names across all layers: %d", nrow(all_mdd))

lut <- all_mdd %>%
  left_join(res, by = "sci_name") %>%
  left_join(xw %>% select(sci_name = sci_name_mdd, sci_name_iucn), by = "sci_name") %>%
  left_join(syn, by = "sci_name") %>%
  mutate(iucn_name = coalesce(na_if(sci_name_iucn, ""), syn_iucn)) %>%
  left_join(spp, by = c("iucn_name" = "sci_name")) %>%
  mutate(
    ## v15 writes unmatched species as the literal "NE", not NA
    cat_res_clean = na_if(na_if(cat_res, ""), "NE"),
    category = coalesce(cat_res_clean, na_if(category, ""), "NE"),
    category = if_else(category %in% c("CR","EN","VU","NT","LC","DD"), category, "NE"),
    threatened = category %in% c("CR", "EN", "VU"),
    marine  = as.logical(is_marine_only) %in% TRUE,
    endemic = !is.na(n_countries) & n_countries == 1,
    trend   = if_else(population_trend %in% c("Decreasing","Increasing","Stable"),
                      population_trend, "Unknown"),
    via_synonym = is.na(cat_res_clean) & !is.na(syn_iucn) & !is.na(iucn_name),
    key = norm_sp(sci_name))

if (sum(lut$via_synonym) == 0)
  stop("No species resolved through a manual synonym. The 'NE'-as-string trap ",
       "has reappeared and this workbook would disagree with the report by ",
       "nine species. Inspect table(lut$cat_res, useNA='ifany').", call. = FALSE)
say("resolved through a manual synonym: %d", sum(lut$via_synonym))

## measured AOH, and range restriction on it
if (!is.null(aoh)) {
  lut <- lut %>% left_join(aoh, by = "key")
} else {
  lut$aoh_km2 <- NA_real_
}
lut <- lut %>%
  mutate(restricted = !is.na(aoh_km2) & aoh_km2 < RESTRICTED_KM2,
         small_range = !is.na(range_area_km2) & range_area_km2 < SMALLRANGE_KM2)

sub_("check against the report, pa layer")
pa_keys <- unique(split_spp(A$spp_list[A$layer == "pa"]))
chk <- lut %>% filter(sci_name %in% pa_keys)
say("  species        %d   [report: 815]", nrow(chk))
say("  terrestrial    %d   [report: 787]", sum(!chk$marine))
say("  threatened     %d   [report: 76]",  sum(chk$threatened))
say("  unassessed     %d   [report: 102]", sum(chk$category == "NE"))
say("  restricted     %d   [report: 104]", sum(chk$restricted))


# =============================================================================
# 3. DETECTION GUILD
# =============================================================================
hr("3. DETECTION GUILD")

## Prefer the assignment section8b made. Derive only if it cannot be found,
## and say so loudly, because a derived guild will not match the adequacy
## table and the two would silently disagree.
g_p <- NULL
for (cand in c("mammal_species_guilds.csv", "species_guilds.csv",
               "mammal_detection_guilds.csv", "occ_species_guild.csv"))
  if (is.null(g_p)) g_p <- IN(cand, required = FALSE)
if (is.null(g_p)) {
  f <- list.files(c("Data", "Docs"), pattern = "guild", recursive = TRUE,
                  full.names = TRUE, ignore.case = TRUE)
  f <- f[grepl("\\.csv$", f, ignore.case = TRUE) & !grepl("area", f, ignore.case = TRUE)]
  if (length(f)) g_p <- f[1]
}

if (!is.null(g_p)) {
  gtab <- read_csv(g_p, show_col_types = FALSE)
  gs <- pick(gtab, c("sci_name", "BINOMIAL", "binomial", "iucn_name", "species"))
  gg <- pick(gtab, c("guild", "detection_guild"))
  if (!is.na(gs) && !is.na(gg)) {
    say("guild source: %s", g_p)
    gmap <- gtab %>% transmute(key = norm_sp(.data[[gs]]), guild = .data[[gg]]) %>%
      filter(nzchar(key)) %>% distinct(key, .keep_all = TRUE)
    lut <- lut %>% left_join(gmap, by = "key")
  } else {
    say("guild file found but lacks usable columns; deriving instead.")
    g_p <- NULL
  }
}

if (is.null(g_p) || !"guild" %in% names(lut)) {
  say("")
  say("!! NO GUILD TABLE FOUND. Deriving from order and family using the")
  say("!! Voss & Emmons (1996) groupings. THIS MAY NOT MATCH the assignment")
  say("!! used by section8b_v8_survey_adequacy.R. Verify before publishing,")
  say("!! or point GUILD_FILE at the real table.")
  lut <- lut %>% mutate(guild = case_when(
    order == "CHIROPTERA"                                   ~ "volant",
    order %in% c("CETACEA", "SIRENIA")                      ~ "aquatic",
    family %in% c("Ctenomyidae", "Geomyidae", "Talpidae")   ~ "fossorial",
    family %in% c("Atelidae","Cebidae","Aotidae","Pitheciidae",
                  "Callitrichidae","Bradypodidae","Megalonychidae",
                  "Cyclopedidae")                            ~ "arboreal_cryptic",
    order %in% c("ARTIODACTYLA","PERISSODACTYLA","CARNIVORA",
                 "CINGULATA","LAGOMORPHA")                   ~ "conspicuous_terrestrial",
    family %in% c("Cuniculidae","Dasyproctidae","Caviidae",
                  "Erethizontidae")                          ~ "conspicuous_terrestrial",
    TRUE                                                     ~ "small_terrestrial"))
}
lut$guild <- ifelse(is.na(lut$guild) | lut$guild == "", "unassigned", lut$guild)
sub_("guild composition")
pr(lut %>% count(guild, sort = TRUE))


# =============================================================================
# 4. SPECIES LIST SHEET
# =============================================================================
hr("4. SPECIES LIST")

species_sheet <- function(keys, with_range_cols = TRUE) {
  d <- lut %>% filter(sci_name %in% keys) %>%
    transmute(
      `MDD Name`                 = sci_name,
      `IUCN Name`                = ifelse(is.na(iucn_name), "", iucn_name),
      `Common Name`              = ifelse(is.na(comm_name), "", comm_name),
      Family                     = ifelse(is.na(family), "", titlecase(family)),
      `Family (English)`         = ifelse(is.na(family_english_name), "", family_english_name),
      Order                      = ifelse(is.na(order), "", titlecase(order)),
      `IUCN Category`            = category,
      `Threat Status`            = case_when(
        category %in% c("CR","EN","VU") ~ "Threatened",
        category == "NT"                ~ "Near Threatened",
        category == "LC"                ~ "Least Concern",
        category == "DD"                ~ "Data Deficient",
        TRUE                            ~ "Not Assessed"),
      `Assessment Status`        = ifelse(category == "NE",
                                          "No IUCN counterpart", "Assessed"),
      `Country Endemic`          = ifelse(endemic, "Yes", "No"),
      `Detection Guild`          = guild,
      Marine                     = ifelse(marine, "Yes", "No"),
      `Global Range Area (km²)`  = range_area_km2,
      `AOH Measured (km²)`       = aoh_km2,
      `Range-Restricted (<20k km²)` = ifelse(restricted, "Yes", "No"),
      `Population Trend`         = trend) %>%
    arrange(match(`IUCN Category`, c("CR","EN","VU","NT","LC","DD","NE")), `MDD Name`)
  if (!with_range_cols)
    d <- d %>% select(-`Global Range Area (km²)`, -`AOH Measured (km²)`,
                      -`Range-Restricted (<20k km²)`)
  d
}


# =============================================================================
# 5. AREA METRICS
# =============================================================================
hr("5. AREA METRICS")

layer_label <- c(pa = "NCI Protected Area", programs = "NCI Program",
                 potenciales = "Projected 2030", kba = "Key Biodiversity Area",
                 wdpa = "WDPA Protected Area", country = "Country")

## -- adequacy: how many guilds meet the standard per area
adq_n <- if (!is.null(adq) && all(c("area_code","adequacy") %in% names(adq))) {
  adq %>% filter(adequacy == "adequate") %>%
    count(area_code, name = "adequate_guilds")
} else tibble(area_code = character(), adequate_guilds = integer())

## -- range side, computed from the MDD lists so the workbook agrees with the report
area_rng <- A %>% filter(!is.na(spp_list)) %>%
  transmute(area_code, layer, norm_name, s = lapply(spp_list, split_spp)) %>%
  unnest(s) %>%
  left_join(lut %>% select(sci_name, category, threatened, marine, endemic,
                           restricted, small_range, trend, range_area_km2),
            by = c("s" = "sci_name")) %>%
  group_by(area_code, layer, norm_name) %>%
  summarise(
    total        = n_distinct(s),
    terrestrial  = n_distinct(s[!marine]),
    marine_n     = n_distinct(s[marine]),
    threatened_n = n_distinct(s[threatened]),
    n_cr = n_distinct(s[category == "CR"]),
    n_en = n_distinct(s[category == "EN"]),
    n_vu = n_distinct(s[category == "VU"]),
    endemic_n    = n_distinct(s[endemic]),
    dd_n         = n_distinct(s[category == "DD"]),
    ne_n         = n_distinct(s[category == "NE"]),
    restricted_n = n_distinct(s[restricted]),
    small_n      = n_distinct(s[small_range]),
    rarity       = sum(1 / range_area_km2, na.rm = TRUE),
    dec_n = n_distinct(s[trend == "Decreasing"]),
    sta_n = n_distinct(s[trend == "Stable"]),
    inc_n = n_distinct(s[trend == "Increasing"]),
    unk_n = n_distinct(s[trend == "Unknown"]),
    .groups = "drop")

## -- occurrence side
occ_area <- occ %>% filter(!is.na(iucn_name), nzchar(iucn_name)) %>%
  mutate(key = norm_sp(iucn_name)) %>% filter(nzchar(key)) %>%
  left_join(spp %>% transmute(key = norm_sp(sci_name), category, n_countries,
                              population_trend) %>%
              distinct(key, .keep_all = TRUE), by = "key") %>%
  group_by(area_code, layer) %>%
  summarise(
    total        = n_distinct(key),
    records      = n(),
    threatened_n = n_distinct(key[category %in% c("CR","EN","VU")]),
    n_cr = n_distinct(key[category == "CR"]),
    n_en = n_distinct(key[category == "EN"]),
    n_vu = n_distinct(key[category == "VU"]),
    endemic_n    = n_distinct(key[!is.na(n_countries) & n_countries == 1]),
    dec_n = n_distinct(key[population_trend == "Decreasing"]),
    sta_n = n_distinct(key[population_trend == "Stable"]),
    inc_n = n_distinct(key[population_trend == "Increasing"]),
    unk_n = n_distinct(key[!population_trend %in% c("Decreasing","Stable","Increasing")]),
    .groups = "drop")

geo <- rng %>% select(area_code, layer, any_of(c("norm_name", "pais", "wege",
                                                 "area_sqkm", "area_ha")))

build_area_metrics <- function(side = c("ranges", "occ")) {
  side <- match.arg(side)
  base <- if (side == "ranges") area_rng else occ_area
  d <- base %>%
    left_join(geo %>% select(-any_of("norm_name")), by = c("area_code", "layer")) %>%
    left_join(area_tbl %>% select(area_code, unit_name, country, area_km2),
              by = "area_code") %>%
    left_join(adq_n, by = "area_code")

  ## Only the pa layer has rows in the conservation-unit shapefile, and only
  ## the range side carries norm_name. Guarantee every fallback column exists
  ## before coalescing, rather than testing inside mutate() where '.' is not
  ## in scope.
  for (cc in c("norm_name", "pais", "area_sqkm", "area_ha"))
    if (!cc %in% names(d)) d[[cc]] <- NA

  d <- d %>% mutate(
      area_km2  = coalesce(as.numeric(area_km2), as.numeric(area_sqkm),
                           as.numeric(area_ha) / 100),
      unit_name = coalesce(as.character(unit_name), as.character(norm_name)),
      country   = coalesce(as.character(country), as.character(pais)),
      adequate_guilds = ifelse(is.na(adequate_guilds), 0L, adequate_guilds))

  if (side == "ranges") {
    d %>% transmute(
      `Area Code` = area_code,
      `Layer Type` = unname(layer_label[layer]),
      Country = country,
      `Area Name` = unit_name,
      `Area (km²)` = area_km2,
      `Total Species (MDD)` = total,
      `Terrestrial Species` = terrestrial,
      `Marine Species` = marine_n,
      `Species per km²` = ifelse(area_km2 > 0, total / area_km2, NA_real_),
      `Threatened Species (CR+EN+VU)` = threatened_n,
      `% Threatened` = ifelse(total > 0, 100 * threatened_n / total, NA_real_),
      `Critically Endangered` = n_cr,
      Endangered = n_en,
      Vulnerable = n_vu,
      WEGE = wege,
      `Endemic Species` = endemic_n,
      `Data Deficient` = dd_n,
      `Not Assessed (no IUCN)` = ne_n,
      `Range Rarity` = rarity,
      `Range-Restricted (<20k km²)` = restricted_n,
      `Small-Range (<100k km²)` = small_n,
      `Decreasing Species` = dec_n,
      `Stable Species` = sta_n,
      `Increasing Species` = inc_n,
      `Unknown Trend` = unk_n) %>%
      arrange(`Layer Type`, Country, desc(`Total Species (MDD)`))
  } else {
    d %>%
      left_join(area_rng %>% select(area_code, layer, predicted = total),
                by = c("area_code", "layer")) %>%
      transmute(
        `Area Code` = area_code,
        `Layer Type` = unname(layer_label[layer]),
        Country = country,
        `Area Name` = unit_name,
        `Area (km²)` = area_km2,
        `Species Confirmed` = total,
        `Mammal Records` = records,
        `Predicted Species (MDD)` = predicted,
        `% of Predicted Confirmed` = ifelse(!is.na(predicted) & predicted > 0,
                                            100 * total / predicted, NA_real_),
        `Species per km²` = ifelse(area_km2 > 0, total / area_km2, NA_real_),
        `Threatened Confirmed` = threatened_n,
        `% Threatened` = ifelse(total > 0, 100 * threatened_n / total, NA_real_),
        `Critically Endangered` = n_cr,
        Endangered = n_en,
        Vulnerable = n_vu,
        `Endemic Confirmed` = endemic_n,
        `Adequate Guilds (0-6)` = adequate_guilds,
        `Decreasing Species` = dec_n,
        `Stable Species` = sta_n,
        `Increasing Species` = inc_n,
        `Unknown Trend` = unk_n) %>%
      arrange(`Layer Type`, Country, desc(`Species Confirmed`))
  }
}

am_rng <- build_area_metrics("ranges")
am_occ <- build_area_metrics("occ")
say("area metrics: ranges %d rows, occurrences %d rows", nrow(am_rng), nrow(am_occ))


# =============================================================================
# 6. SPECIES x AREA (LONG)
# =============================================================================
hr("6. SPECIES x AREA")

## Country comes from the shapefile where the unit is in it (the pa layer) and
## from the metrics table otherwise. add_country() guarantees both source
## columns exist before coalescing.
add_country <- function(d) {
  d <- d %>%
    left_join(area_tbl %>% select(area_code, country), by = "area_code") %>%
    left_join(geo %>% select(area_code, layer, any_of("pais")),
              by = c("area_code", "layer"))
  if (!"pais" %in% names(d))    d$pais    <- NA_character_
  if (!"country" %in% names(d)) d$country <- NA_character_
  d %>% mutate(Country = coalesce(as.character(country), as.character(pais)))
}

sxa_rng <- A %>% filter(!is.na(spp_list)) %>%
  transmute(area_code, layer, s = lapply(spp_list, split_spp)) %>%
  unnest(s) %>% add_country() %>%
  transmute(`Area Code` = area_code,
            `MDD Name`  = s,
            `Layer Type` = unname(layer_label[layer]),
            Country) %>%
  arrange(`Area Code`, `MDD Name`)

sxa_occ <- occ %>% filter(!is.na(iucn_name), nzchar(iucn_name)) %>%
  distinct(area_code, layer, iucn_name) %>% add_country() %>%
  transmute(`Area Code` = area_code,
            `IUCN Name` = iucn_name,
            `Layer Type` = unname(layer_label[layer]),
            Country) %>%
  arrange(`Area Code`, `IUCN Name`)

say("species x area: ranges %s rows, occurrences %s rows",
    fk(nrow(sxa_rng)), fk(nrow(sxa_occ)))


# =============================================================================
# 7. METADATA
# =============================================================================
USAGE <- paste0(
  "USAGE: The 'Species x Area' sheet is in long format — each row is one ",
  "species in one area. To enrich rows with full species attributes, use ",
  "VLOOKUP on MDD Name against the Species List sheet. To enrich with area ",
  "attributes, use VLOOKUP on Area Code against the Area Metrics sheet. ",
  "In Excel: Insert > PivotTable for instant summaries by area, family, ",
  "guild or threat status.")

META <- tribble(
  ~Column, ~Description,
  "MDD Name", "Species name in the Mammal Diversity Database v2.3, the taxonomy this assessment uses for richness. This is the join key of the Species x Area sheet.",
  "IUCN Name", "The Red List name the MDD name maps to, where one exists. Blank for the species with no IUCN counterpart.",
  "IUCN Category", "CR Critically Endangered, EN Endangered, VU Vulnerable, NT Near Threatened, LC Least Concern, DD Data Deficient, NE not assessed. Includes nine synonym corrections applied by hand.",
  "Assessment Status", "Flags species the Red List has not assessed. 102 of the 815 mammals in NCI Protected Areas have no IUCN counterpart; they carry no category, trend or threat data.",
  "Country Endemic", "Yes if the species' entire global range falls within a single country.",
  "Detection Guild", "The survey method that can detect the species: volant (mist net or acoustic), small terrestrial (trap), arboreal cryptic, fossorial, conspicuous terrestrial (camera trap), aquatic. Survey adequacy is assessed separately for each.",
  "Marine", "Yes for the 28 marine mammals, almost all cetaceans. They are included in range totals but cannot appear in the Area of Habitat columns, which are terrestrial.",
  "Global Range Area (km²)", "Range polygon area from the current Red List. Note that the AOH column derives from the 2019 Red List, so the two describe different editions and disagree for eleven species.",
  "AOH Measured (km²)", "Area of Habitat measured directly from the Lumbierres et al. (2022) 100 m rasters using latitude-corrected cell areas: the part of the range with suitable habitat and elevation.",
  "Range-Restricted (<20k km²)", "Species with less than 20,000 km² of measured habitat worldwide — the smallest quartile among mammals of the five NCI countries. The bird workbooks use 50,000 km², a landbird convention that does not transfer.",
  "Population Trend", "Global population trend from the Red List. Unknown for 41% of mammals confirmed in NCI areas, against 3% of birds.",
  "Area Code", "Identifier of the conservation unit or spatial layer feature.",
  "Layer Type", "Which spatial layer the row belongs to: NCI Protected Area, NCI Program, Projected 2030, Key Biodiversity Area, WDPA Protected Area or Country.",
  "Area (km²)", "Area of the unit.",
  "Total Species (MDD)", "Species predicted present by range maps. Marine-inclusive.",
  "Terrestrial Species", "Total species less the marine component.",
  "Marine Species", "Marine mammals whose range overlaps the unit.",
  "Species Confirmed", "Species documented by field records. Not an independent richness estimate — it measures survey effort as much as diversity.",
  "Mammal Records", "Number of occurrence records in the unit. The median NCI Protected Area holds one.",
  "Predicted Species (MDD)", "Species the range maps predict for the same unit, for comparison with the confirmed count.",
  "% of Predicted Confirmed", "Species confirmed as a percentage of species predicted. Across the network this is about one in five.",
  "Threatened Species (CR+EN+VU)", "Count of Critically Endangered, Endangered and Vulnerable species.",
  "% Threatened", "Threatened species as a percentage of the unit's total.",
  "WEGE", "Weighted Endemism and Global Endangerment (Farooq et al. 2020). Sums sqrt(range fraction x extinction probability) across CR, EN and VU species only. Higher = higher conservation priority. It is not a richness measure: the richest unit in the network ranks fourth.",
  "Endemic Species", "Species whose entire global range falls within one country.",
  "Data Deficient", "Species the Red List has assessed but cannot categorise.",
  "Not Assessed (no IUCN)", "Species MDD recognises that the Red List has not assessed.",
  "Range Rarity", "Sum of the inverse of global range area across species present. Higher = the unit holds more narrowly distributed species.",
  "Small-Range (<100k km²)", "Second, wider range threshold, retained for comparability with the bird workbooks.",
  "Adequate Guilds (0-6)", "How many detection guilds meet the inventory standard in this unit (sample coverage 0.80, at least 20 detections across 5 cells). Only one unit in the network reaches more than one; no unit in the network has an adequate bat inventory.",
  "Decreasing / Stable / Increasing / Unknown", "Species counts by global population trend.")

say("metadata rows: %d", nrow(META))


# =============================================================================
# 8. WRITE THE WORKBOOKS — BIRD STYLING, REPRODUCED
# =============================================================================
hr("8. WRITING WORKBOOKS")

NAVY <- "#1A2A4A"
TITLE_ST <- createStyle(fontName = "Arial", fontSize = 13, textDecoration = "bold",
                        fontColour = "#FFFFFF", fgFill = NAVY,
                        halign = "left", valign = "center")
HDR_ST   <- createStyle(fontName = "Arial", fontSize = 10, textDecoration = "bold",
                        fontColour = "#FFFFFF", fgFill = NAVY,
                        halign = "left", valign = "center", wrapText = FALSE)
BODY_ST  <- createStyle(fontName = "Arial", fontSize = 10)
META_HDR <- createStyle(fontName = "Arial", fontSize = 8, fontColour = "#555555",
                        fgFill = "#FFF3CD", textDecoration = "bold")
META_BODY<- createStyle(fontName = "Arial", fontSize = 9, wrapText = TRUE,
                        valign = "top")
INT_ST   <- createStyle(numFmt = "#,##0")
DP2_ST   <- createStyle(numFmt = "0.00")
DP1_ST   <- createStyle(numFmt = "0.0")
DP3_ST   <- createStyle(numFmt = "0.000")
DP6_ST   <- createStyle(numFmt = "0.000000")

add_sheet <- function(wb, name, df, title, widths = NULL) {
  addWorksheet(wb, name)
  n <- ncol(df)
  writeData(wb, name, title, startRow = 1, startCol = 1, colNames = FALSE)
  mergeCells(wb, name, cols = 1:max(n, 2), rows = 1)
  addStyle(wb, name, TITLE_ST, rows = 1, cols = 1:max(n, 2), gridExpand = TRUE)
  setRowHeights(wb, name, rows = 1, heights = 22)

  writeData(wb, name, df, startRow = 2, headerStyle = HDR_ST)
  addStyle(wb, name, BODY_ST, rows = 3:(nrow(df) + 2), cols = 1:n,
           gridExpand = TRUE, stack = TRUE)
  addFilter(wb, name, rows = 2, cols = 1:n)
  freezePane(wb, name, firstActiveRow = 3, firstActiveCol = 3)

  ## number formats, driven by column name so the two workbooks stay in step
  rows <- 3:(nrow(df) + 2)
  fmt <- function(cols, st) {
    cols <- which(names(df) %in% cols)
    if (length(cols)) addStyle(wb, name, st, rows = rows, cols = cols,
                               gridExpand = TRUE, stack = TRUE)
  }
  int_cols <- grep("^(Total|Terrestrial|Marine Sp|Species Conf|Mammal Rec|Predicted|Threatened|Critically|Endangered|Vulnerable|Endemic|Data Def|Not Assessed|Range-Restr|Small-Range|Decreasing|Stable|Increasing|Unknown|Adequate)",
                   names(df), value = TRUE)
  fmt(int_cols, INT_ST)
  fmt(c("Area (km²)", "Global Range Area (km²)", "AOH Measured (km²)"), INT_ST)
  fmt(c("Species per km²"), DP2_ST)
  fmt(c("% Threatened", "% of Predicted Confirmed"), DP1_ST)
  fmt("WEGE", DP3_ST)
  fmt("Range Rarity", DP6_ST)

  if (is.null(widths)) {
    w <- pmax(11, pmin(34, nchar(names(df)) + 4))
  } else w <- widths
  setColWidths(wb, name, cols = 1:n, widths = w)
  invisible(wb)
}

add_meta <- function(wb, title) {
  addWorksheet(wb, "Metadata")
  writeData(wb, "Metadata", title, startRow = 1, startCol = 1, colNames = FALSE)
  mergeCells(wb, "Metadata", cols = 1:2, rows = 1)
  addStyle(wb, "Metadata", TITLE_ST, rows = 1, cols = 1:2, gridExpand = TRUE)
  setRowHeights(wb, "Metadata", rows = 1, heights = 22)

  writeData(wb, "Metadata", USAGE, startRow = 2, startCol = 1, colNames = FALSE)
  mergeCells(wb, "Metadata", cols = 1:2, rows = 2)
  addStyle(wb, "Metadata", META_HDR, rows = 2, cols = 1:2, gridExpand = TRUE)
  setRowHeights(wb, "Metadata", rows = 2, heights = 46)

  writeData(wb, "Metadata", META, startRow = 3, headerStyle = HDR_ST)
  addStyle(wb, "Metadata", META_BODY, rows = 4:(nrow(META) + 3), cols = 1:2,
           gridExpand = TRUE, stack = TRUE)
  freezePane(wb, "Metadata", firstActiveRow = 4, firstActiveCol = 1)
  setColWidths(wb, "Metadata", cols = 1:2, widths = c(36.7, 80.7))
  invisible(wb)
}

BRAND_R <- "NCI Mammal Conservation  |  Species Ranges (IUCN / Mammal Diversity Database)  |  "
BRAND_O <- "NCI Mammal Conservation  |  Occurrence Records (GBIF)  |  "

## ---- ranges workbook
wb <- createWorkbook()
add_sheet(wb, "Species x Area", sxa_rng, paste0(BRAND_R, "Species x Area"),
          widths = c(18.7, 28.7, 22.7, 16))
add_sheet(wb, "Species List", species_sheet(all_mdd$sci_name, TRUE),
          paste0(BRAND_R, "Species List"))
add_sheet(wb, "Area Metrics", am_rng, paste0(BRAND_R, "Area Metrics"))
add_meta(wb, paste0(BRAND_R, "Column Descriptions"))
f1 <- file.path(XLS, "NCI_Mammal_SpeciesByArea_Ranges_v1_2026.xlsx")
saveWorkbook(wb, f1, overwrite = TRUE)
say("wrote %s", f1)

## ---- occurrences workbook
occ_keys <- lut$sci_name[lut$iucn_name %in% unique(occ$iucn_name)]
wb <- createWorkbook()
add_sheet(wb, "Species x Area", sxa_occ, paste0(BRAND_O, "Species x Area"),
          widths = c(18.7, 28.7, 22.7, 16))
add_sheet(wb, "Species List", species_sheet(occ_keys, FALSE),
          paste0(BRAND_O, "Species List"))
add_sheet(wb, "Area Metrics", am_occ, paste0(BRAND_O, "Area Metrics"))
add_meta(wb, paste0(BRAND_O, "Column Descriptions"))
f2 <- file.path(XLS, "NCI_Mammal_SpeciesByArea_Occurrences_v1_2026.xlsx")
saveWorkbook(wb, f2, overwrite = TRUE)
say("wrote %s", f2)


hr("DONE")
say("Both workbooks in %s", XLS)
say("")
say("BEFORE CIRCULATING, CHECK:")
say("  1. Section 2 reproduced 815 / 787 / 76 / 102 / 104. If not, the")
say("     workbook disagrees with the report and neither should be sent.")
say("  2. Section 3 did not fall back to a derived guild. A derived guild")
say("     will not match the adequacy table.")
say("  3. The pa row count in Area Metrics is 185.")
