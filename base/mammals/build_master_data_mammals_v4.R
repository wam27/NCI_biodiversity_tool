# =============================================================================
# build_master_data_mammals_v4.R
# NCI Biodiversity Tool — MAMMAL Master Data Pipeline  (RANGE DATA ONLY)
# =============================================================================
# ARCHITECTURE
#   IUCN Red List = ANALYTICAL BACKBONE
#     range polygons  -> richness, range area, WEGE, spatial intersections
#     rredlist API    -> category, endemism, elevation, threats, actions,
#                        use & trade, population trend, assessment currency
#   MDD = REPORTING ONLY
#     a second richness figure (sensitivity band) + the assessment gap
#
#   Occurrences (GBIF) are NOT handled here — separate script.
#
# WHAT CHANGED FROM v3
#   - Section 6 (SPATIAL ENDEMISM) DELETED. Endemism now comes from the IUCN
#     assessment's own country list, filtered to Native + Extant. This removes
#     the dependency on national boundary quality that was the single biggest
#     caveat in every previous version, matches how the bird pipeline works,
#     and cuts ~20 min of terra::intersect.
#   - Section 8 replaced by two calls into iucn_fetch_v3.R. Per-species fields
#     go from 5 to ~40 at the SAME API cost, and the class-level index means
#     category/criteria/year arrive for every mammal at no per-species cost.
#   - EDGE2 defaulted OFF (set edge2_file to re-enable; all blocks are inert).
#   - New area-level metrics: threat profile, conservation actions needed,
#     hunting pressure, forest dependence, assessment currency.
#
# MIGRATION — READ THIS
#   IUCN's movement_patterns field is EMPTY for mammals (verified live on 6
#   species; see iucn_fetch_v3.R header). Mammal migration is therefore derived
#   from the `seasonal` codes on the range polygons, which catches migratory
#   bats and little else. n_altitudinal_migrant / n_nomadic / n_boreal will be
#   0 — hide that selector in mod_endemic.R for the mammal tab.
#   The pipeline prints a coverage report so this can be re-checked at scale.
#
# RUNTIME
#   First run  : ~45 min (index ~5 min, detail fetch ~20 min, ranges ~15 min)
#   Later runs : ~15 min (index and detail both cached)
# =============================================================================

setwd("Z:/NCI_2026")

require(stringr); require(stringi); require(dplyr); require(tidyr)
require(purrr);  require(tibble);  require(data.table)
library(arrow);  library(terra);   library(tictoc)

# --- Shared helpers, reused UNCHANGED from the bird pipeline -----------------
source("Scripts/Git/NCI_biodiversity_tool/base/complete_scripts/multi_ranges_fun6.R")
source("Scripts/Git/NCI_biodiversity_tool/base/birds/compute_metrics_v3.R")
source("Scripts/Git/NCI_biodiversity_tool/base/birds/enrich_richness_summary_v3.R")
source("Scripts/Git/NCI_biodiversity_tool/base/birds/compute_intersections_v3.R")

# --- IUCN API module (validated against rredlist 1.1.1 / API 2026-1) --------
source("Scripts/Git/NCI_biodiversity_tool/base/mammals/iucn_fetch_v3.R")


# =============================================================================
# 0. CONFIGURATION — the only block you should need to edit
# =============================================================================
CFG <- list(
  iucn_part1   = "Data/Ranges/MAMMALS_IUCN/MAMMALS_PART1.shp",
  iucn_part2   = "Data/Ranges/MAMMALS_IUCN/MAMMALS_PART2.shp",
  mdd_ranges   = "Data/Ranges/MAMMALS_MDD/MDD_ALL_spatial.gpkg",
  mdd_list     = "Data/Lists/List of Mammals/MDD/MDD_v2.3_6836species.csv",

  out_list_dir  = "Data/Lists/List of Mammals",
  out_range_dir = "Data/Ranges/MAMMALS_IUCN/output_ranges",
  cache_dir     = "Data/Lists/List of Mammals/cache",

  traits_file  = NA_character_,   # COMBINE / EltonTraits — optional
  edge2_file   = NA_character_,   # EDGE2 OFF. Set a path to re-enable.
  edge2_sheet  = 1,
  edge2_topn   = 100,

  nci_countries        = c("CO", "EC", "PE", "BO", "MX"),
  drop_marine          = TRUE,
  api_sleep            = 0.6,     # seconds between rl_assessment() calls
  assessment_stale_yrs = 10,      # older than this = "outdated"
  force_recompute      = FALSE
)

for (d in c(CFG$out_list_dir, CFG$out_range_dir, CFG$cache_dir,
            file.path(CFG$out_range_dir, "intersections")))
  dir.create(d, recursive = TRUE, showWarnings = FALSE)

say <- function(...) cat(sprintf(...), "\n", sep = "")
`%||%` <- function(a, b) if (is.null(a)) b else a

say("\n============================================================")
say(" NCI MAMMAL PIPELINE v4 (ranges) — %s", format(Sys.time(), "%Y-%m-%d %H:%M"))
say("============================================================")


# =============================================================================
# 1. AOI LAYERS
# =============================================================================
AOI1 <- vect("Data/CountryBoundaries/MCEPB_clean.gpkg")
AOI2 <- vect("Data/Protected_Areas/NCI_CA/202510_NCI_UdC_clean.gpkg")
AOI3 <- vect("Data/Protected_Areas/Programas/Programas_clean.gpkg")
AOI4 <- vect("Data/Protected_Areas/Potenciales/Potenciales_2026_2030_clean.gpkg")
AOI5 <- vect("Data/Protected_Areas/WDPA/WDPA_MCEPB_clean.gpkg")
AOI6 <- vect("Data/Protected_Areas/KBAsGlobal_2025_September_02/KBAsMCEPB_2025_clean.gpkg")

layers <- list(country = AOI1, pa = AOI2, programs = AOI3,
               potenciales = AOI4, wdpa = AOI5, kba = AOI6)
say("\n1. AOI layers loaded (%d)", length(layers))


# =============================================================================
# 2. IUCN RANGE POLYGONS
# =============================================================================
pick_field <- function(v, candidates, required = TRUE, label = NULL) {
  nm <- names(v); hit <- candidates[tolower(candidates) %in% tolower(nm)]
  if (length(hit) == 0) {
    if (required) stop(sprintf("Field not found for '%s'. Tried: %s.\nAvailable: %s",
                               label %||% candidates[1], paste(candidates, collapse = ", "),
                               paste(nm, collapse = ", ")))
    return(NA_character_)
  }
  nm[tolower(nm) == tolower(hit[1])][1]
}

say("\n2. Loading IUCN mammal ranges (several minutes)...")
tic("IUCN load")
r1 <- vect(CFG$iucn_part1); r2 <- vect(CFG$iucn_part2)
iucn_ranges <- rbind(r1, r2); rm(r1, r2); gc()
toc()
say("   Polygons: %s", format(nrow(iucn_ranges), big.mark = ","))

F_sci  <- pick_field(iucn_ranges, c("sci_name","binomial"),      TRUE,  "scientific name")
F_cat  <- pick_field(iucn_ranges, c("category"),                 TRUE,  "category")
F_fam  <- pick_field(iucn_ranges, c("family"),                   TRUE,  "family")
F_ord  <- pick_field(iucn_ranges, c("order_","order","orderr"),  TRUE,  "order")
F_pres <- pick_field(iucn_ranges, c("presence"),                 TRUE,  "presence")
F_orig <- pick_field(iucn_ranges, c("origin"),                   TRUE,  "origin")
F_seas <- pick_field(iucn_ranges, c("seasonal"),                 TRUE,  "seasonal")
F_mar  <- pick_field(iucn_ranges, c("marine"),                   FALSE, "marine")
F_ter  <- pick_field(iucn_ranges, c("terrestial","terrestrial"), FALSE, "terrestrial")

ok <- iucn_ranges[[F_orig]][,1] == 1 & iucn_ranges[[F_pres]][,1] == 1 &
      iucn_ranges[[F_seas]][,1] <= 3
ok[is.na(ok)] <- FALSE
iucn_n <- iucn_ranges[ok, ]
say("   After extant/native/seasonal filter: %s polygons, %s species",
    format(nrow(iucn_n), big.mark = ","),
    format(length(unique(iucn_n[[F_sci]][,1])), big.mark = ","))

if (CFG$drop_marine && !is.na(F_mar)) {
  is_true <- function(x) toupper(as.character(x)) %in% c("TRUE","T","YES","Y","1")
  mar <- is_true(iucn_n[[F_mar]][,1])
  ter <- if (!is.na(F_ter)) is_true(iucn_n[[F_ter]][,1]) else rep(TRUE, nrow(iucn_n))
  keep <- !(mar & !ter); keep[is.na(keep)] <- TRUE
  say("   Dropping strictly marine: %s polygons", format(sum(!keep), big.mark = ","))
  iucn_n <- iucn_n[keep, ]
}

# --- Species backbone from the shapefile attribute table --------------------
# MIGRATION: seasonal 1 = resident, 2 = breeding, 3 = non-breeding. Any
# non-resident polygon => migratory. This is the ONLY migration signal
# available for mammals (IUCN's movement_patterns field is empty for them).
iucn_backbone <- as.data.frame(iucn_n[, c(F_sci, F_cat, F_fam, F_ord, F_seas)]) |>
  setNames(c("sci_name","category_shp","family","order","seasonal")) |>
  mutate(sci_name     = stri_trans_general(trimws(sci_name), "Latin-ASCII"),
         family       = str_to_title(trimws(family)),
         order        = str_to_title(trimws(order)),
         category_shp = toupper(trimws(category_shp))) |>
  group_by(sci_name) |>
  summarise(category_shp = first(na.omit(category_shp)),
            family       = first(na.omit(family)),
            order        = first(na.omit(order)),
            is_migratory = any(seasonal %in% c(2, 3), na.rm = TRUE),
            .groups = "drop")

say("   Backbone: %s species | %d migratory (from seasonal codes) | %d families",
    format(nrow(iucn_backbone), big.mark = ","),
    sum(iucn_backbone$is_migratory), n_distinct(iucn_backbone$family))

gc() 

# =============================================================================
# 3. MDD  (richness reporting + common names only)
# =============================================================================
say("\n3. Loading MDD...")
mdd_ranges <- vect(CFG$mdd_ranges)
M_sci <- pick_field(mdd_ranges, c("sciname","sci_name","binomial"), TRUE, "MDD name")
mdd_ranges$sci_name <- stri_trans_general(
  gsub("_", " ", trimws(as.character(mdd_ranges[[M_sci]][,1]))), "Latin-ASCII")

mdd_list <- read.csv(CFG$mdd_list, encoding = "UTF-8", stringsAsFactors = FALSE)
names(mdd_list) <- tolower(names(mdd_list))
col_or_na <- function(df, nm)
  if (nm %in% names(df)) as.character(df[[nm]]) else rep(NA_character_, nrow(df))

mdd_checklist <- tibble(
    sci_name  = stri_trans_general(gsub("_"," ",trimws(col_or_na(mdd_list,"sciname"))), "Latin-ASCII"),
    family    = str_to_title(col_or_na(mdd_list, "family")),
    order     = str_to_title(col_or_na(mdd_list, "order")),
    comm_name = col_or_na(mdd_list, "maincommonname")) |>
  filter(!is.na(sci_name), sci_name != "") |>
  distinct(sci_name, .keep_all = TRUE)

mdd_spatial_names <- unique(mdd_ranges$sci_name)
cov_pct <- 100 * length(intersect(mdd_spatial_names, mdd_checklist$sci_name)) /
                 nrow(mdd_checklist)
say("   Checklist %s spp | polygons %s spp (%.1f%% coverage)",
    format(nrow(mdd_checklist), big.mark = ","),
    format(length(mdd_spatial_names), big.mark = ","), cov_pct)
if (cov_pct < 90)
  warning(sprintf("MDD coverage only %.1f%% — MDD richness will UNDERCOUNT.", cov_pct))


# =============================================================================
# 4. MDD <-> IUCN CROSSWALK
# =============================================================================
normalize_common <- function(x)
  x |> stri_trans_general("Latin-ASCII") |> str_to_lower() |>
    str_replace_all("[^a-z ]", " ") |> str_squish()

iucn_names <- iucn_backbone$sci_name

comm_dict <- iucn_backbone |> select(sci_name) |>
  inner_join(mdd_checklist |> select(sci_name, comm_name), by = "sci_name") |>
  mutate(comm_norm = normalize_common(comm_name)) |>
  filter(!is.na(comm_norm), comm_norm != "") |>
  distinct(comm_norm, .keep_all = TRUE) |>
  select(comm_norm, sci_name_iucn = sci_name)

xwalk <- tibble(sci_name_mdd = mdd_spatial_names) |>
  left_join(mdd_checklist |> select(sci_name_mdd = sci_name, comm_name, family, order),
            by = "sci_name_mdd") |>
  mutate(exact = sci_name_mdd %in% iucn_names,
         comm_norm = normalize_common(comm_name)) |>
  left_join(comm_dict, by = "comm_norm") |>
  mutate(sci_name_iucn = if_else(exact, sci_name_mdd, sci_name_iucn),
         match_type = case_when(exact ~ "exact_name",
                                !is.na(sci_name_iucn) ~ "common_name",
                                TRUE ~ "mdd_only")) |>
  select(sci_name_mdd, sci_name_iucn, comm_name, family, order, match_type)

say("\n4. MDD -> IUCN crosswalk:")
print(as.data.frame(count(xwalk, match_type, name = "n_species")))
say("   IUCN species with no MDD polygon: %s",
    format(length(setdiff(iucn_names, na.omit(xwalk$sci_name_iucn))), big.mark = ","))
write.csv(xwalk, file.path(CFG$out_list_dir, "mammal_taxonomy_reconciliation.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

comm_lookup <- bind_rows(
    mdd_checklist |> select(sci_name, comm_name),
    xwalk |> filter(!is.na(sci_name_iucn)) |> select(sci_name = sci_name_iucn, comm_name)) |>
  filter(!is.na(comm_name), comm_name != "") |>
  distinct(sci_name, .keep_all = TRUE)

gc()

# =============================================================================
# 5. GLOBAL RANGE AREA  (cached) — feeds WEGE and range-restriction
# =============================================================================
area_cache <- file.path(CFG$cache_dir, "mammal_global_range_area.parquet")
if (!file.exists(area_cache) || CFG$force_recompute) {
  say("\n5. Computing global range areas (SLOW — first run only)...")
  tic("global areas")
  a  <- terra::expanse(iucn_n, unit = "km", transform = TRUE)
  nm <- stri_trans_general(trimws(as.character(iucn_n[[F_sci]][,1])), "Latin-ASCII")
  area_iucn <- data.frame(sci_name = nm, area_km2 = a) |>
    group_by(sci_name) |>
    summarise(range_area_km2 = sum(area_km2, na.rm = TRUE), .groups = "drop")
  arrow::write_parquet(area_iucn, area_cache); toc()
} else {
  say("\n5. Global range areas from cache")
  area_iucn <- arrow::read_parquet(area_cache)
}
say("   Median global range %s km2 | %d species < 50,000 km2",
    format(round(median(area_iucn$range_area_km2, na.rm = TRUE)), big.mark = ","),
    sum(area_iucn$range_area_km2 < 50000, na.rm = TRUE))


# =============================================================================
# 6. IUCN ASSESSMENT DATA  (replaces BOTH the old API loop AND spatial endemism)
# =============================================================================
# STAGE 1 — one paginated pass gives category / criteria / year / assessment_id
#           for EVERY mammal, at no per-species cost.
# STAGE 2 — one rl_assessment() call per species that occurs in the study
#           region, giving countries, threats, habitats, actions, use & trade.
# -----------------------------------------------------------------------------
say("\n6. IUCN assessment data")

iucn_index <- iucn_build_index(
  class_name = "Mammalia",
  cache_file = file.path(CFG$cache_dir, "iucn_mammal_index.parquet"),
  force      = CFG$force_recompute)

region_species <- unique(stri_trans_general(trimws(as.character(
  terra::intersect(iucn_n, AOI1)[[F_sci]][,1])), "Latin-ASCII"))
say("   Species intersecting the study region: %s",
    format(length(region_species), big.mark = ","))

iucn_detail <- iucn_fetch_species(
  sci_names  = region_species,
  index      = iucn_index,
  cache_file = file.path(CFG$cache_dir, "iucn_detail_cache.rds"),
  sleep      = CFG$api_sleep,
  force      = CFG$force_recompute)

# Which fields are actually usable? Read this before trusting any new metric.
iucn_coverage_report(iucn_detail)

gc()

# =============================================================================
# 7. ENGLISH FAMILY NAMES, TRAITS, EDGE2 (optional)
# =============================================================================
FAM_EN <- c(
  Didelphidae="Opossums", Caenolestidae="Shrew opossums",
  Myrmecophagidae="Anteaters", Cyclopedidae="Silky anteaters",
  Bradypodidae="Three-toed sloths", Choloepodidae="Two-toed sloths",
  Megalonychidae="Two-toed sloths", Dasypodidae="Long-nosed armadillos",
  Chlamyphoridae="Armadillos", Cebidae="Capuchin and squirrel monkeys",
  Aotidae="Night monkeys", Pitheciidae="Titis, sakis and uakaris",
  Atelidae="Howler and spider monkeys", Callitrichidae="Marmosets and tamarins",
  Sciuridae="Squirrels", Cricetidae="New World rats and mice",
  Muridae="Old World rats and mice", Heteromyidae="Pocket mice",
  Geomyidae="Pocket gophers", Castoridae="Beavers",
  Erethizontidae="New World porcupines", Caviidae="Cavies and capybaras",
  Dasyproctidae="Agoutis and acouchis", Cuniculidae="Pacas",
  Chinchillidae="Chinchillas and viscachas", Abrocomidae="Chinchilla rats",
  Echimyidae="Spiny rats", Octodontidae="Degus", Ctenomyidae="Tuco-tucos",
  Dinomyidae="Pacarana", Capromyidae="Hutias", Leporidae="Rabbits and hares",
  Soricidae="Shrews", Talpidae="Moles", Emballonuridae="Sac-winged bats",
  Noctilionidae="Bulldog bats", Mormoopidae="Ghost-faced bats",
  Phyllostomidae="Leaf-nosed bats", Furipteridae="Smoky bats",
  Thyropteridae="Disk-winged bats", Natalidae="Funnel-eared bats",
  Molossidae="Free-tailed bats", Vespertilionidae="Vesper bats",
  Felidae="Cats", Canidae="Dogs and foxes", Ursidae="Bears",
  Procyonidae="Raccoons and coatis", Mustelidae="Weasels and otters",
  Mephitidae="Skunks", Otariidae="Eared seals", Phocidae="True seals",
  Tapiridae="Tapirs", Tayassuidae="Peccaries", Cervidae="Deer",
  Camelidae="Camels and llamas", Bovidae="Cattle and antelope",
  Suidae="Pigs", Equidae="Horses", Antilocapridae="Pronghorn",
  Trichechidae="Manatees", Delphinidae="Dolphins", Iniidae="River dolphins",
  Physeteridae="Sperm whales", Balaenopteridae="Rorquals", Ziphiidae="Beaked whales")

add_family_en <- function(df)
  df |> mutate(family_english_name = unname(FAM_EN[family]),
               family_english_name = if_else(is.na(family_english_name), family,
                                             family_english_name))

traits <- NULL
if (!is.na(CFG$traits_file) && file.exists(CFG$traits_file)) {
  traits <- read.csv(CFG$traits_file, stringsAsFactors = FALSE) |>
    mutate(sci_name = stri_trans_general(gsub("_"," ",trimws(sci_name)), "Latin-ASCII")) |>
    select(sci_name, body_mass_g, trophic_level) |> distinct(sci_name, .keep_all = TRUE)
  say("\n7. Traits loaded: %s species", format(nrow(traits), big.mark = ","))
} else say("\n7. No trait table — body mass / trophic metrics skipped.")

add_traits <- function(df) {
  if (is.null(traits))
    df |> mutate(body_mass_g = NA_real_, trophic_level = NA_character_,
                 is_large_mammal = FALSE, is_frugivore = FALSE)
  else df |> left_join(traits, by = "sci_name") |>
    mutate(is_large_mammal = !is.na(body_mass_g) & body_mass_g >= 10000,
           is_frugivore    = !is.na(trophic_level) &
                             grepl("herb|frug|plant", trophic_level, ignore.case = TRUE))
}

# EDGE2 is OFF by default (CFG$edge2_file = NA). To re-enable, download S1 Data
# from https://doi.org/10.1371/journal.pbio.3001991 and set the path.
edge2 <- NULL
if (!is.na(CFG$edge2_file) && file.exists(CFG$edge2_file)) {
  if (!requireNamespace("readxl", quietly = TRUE)) stop("install.packages('readxl')")
  er <- as.data.frame(readxl::read_excel(CFG$edge2_file, sheet = CFG$edge2_sheet))
  say("   EDGE2 file loaded, columns: %s", paste(names(er), collapse = " | "))
  say("   >>> EDGE2 re-enabled: check the column detection before trusting it.")
} else say("   EDGE2: off (CFG$edge2_file is NA)")


gc()

# =============================================================================
# 8. BUILD spp_slim  (bird-compatible column contract)
# =============================================================================
# Bird contract: sci_name, comm_name, family, family_english_name, order,
#   category, countries, range_area_km2, migration, population_trend, endemic,
#   iucn_group, is_boreal, is_endemic_ebird
#
# CATEGORY PRECEDENCE: detail fetch > class index > shapefile.
#   The shapefile is frozen at its release date; the API is live.
# ENDEMISM: n_countries == 1 after filtering locations to Native + Extant,
#   cross-checked against IUCN's own per-location is_endemic flag.
# `countries` holds the SINGLE country code when endemic (bird semantics);
#   `countries_all` holds the full list.
# -----------------------------------------------------------------------------
this_year <- as.integer(format(Sys.Date(), "%Y"))

spp_slim <- iucn_backbone |>
  left_join(comm_lookup, by = "sci_name") |>
  left_join(area_iucn,   by = "sci_name") |>
  left_join(iucn_index |> select(sci_name, cat_index = category,
                                 criteria, year_idx = year_published,
                                 possibly_extinct),
            by = "sci_name") |>
  left_join(iucn_detail |> select(-any_of(c("criteria","possibly_extinct"))),
            by = "sci_name") |>
  add_family_en() |>
  add_traits() |>
  mutate(
    category = coalesce(na_if(category, ""), na_if(cat_index, ""), na_if(category_shp, "")),
    category = case_when(category == "LR/LC" ~ "LC",
                         category %in% c("LR/NT","LR/CD") ~ "NT",
                         TRUE ~ category),
    category = if_else(is.na(category), "NE", category),
    iucn_group = case_when(
      category %in% c("CR","EN","VU") ~ "Threatened",
      category == "NT"                ~ "Near Threatened",
      category == "LC"                ~ "Least Concern",
      category == "DD"                ~ "Data Deficient",
      TRUE                            ~ "Unknown"),

    # ---- endemism (from the assessment, not from geometry) -----------------
    countries_all = countries,
    countries     = if_else(n_countries %in% 1L, countries_all, NA_character_),
    endemic       = !is.na(countries) & countries %in% CFG$nci_countries,

    # ---- migration (seasonal codes; movement_patterns is empty for mammals)
    migration = if_else(is_migratory %in% TRUE, "full migrant", "not a migrant"),
    is_boreal = FALSE,
    is_endemic_ebird = endemic,     # deliberate no-op: keeps global.R unchanged

    range_area_km2   = as.numeric(range_area_km2),
    population_trend = if_else(is.na(population_trend) | population_trend == "",
                               "Unknown", population_trend),
    comm_name = if_else(is.na(comm_name) | comm_name == "", sci_name, comm_name),

    # ---- assessment currency ------------------------------------------------
    year_published = coalesce(year_published, year_idx),
    assessment_age = this_year - year_published,
    is_outdated    = !is.na(assessment_age) & assessment_age > CFG$assessment_stale_yrs,

    # ---- normalise the logical flags so sums never hit NA -------------------
    across(c(starts_with("thr_"), starts_with("needs_"), starts_with("used_"),
             starts_with("use_"), is_forest_dependent, possibly_extinct),
           ~ replace_na(as.logical(.x), FALSE))
  )

# --- endemism cross-check ---------------------------------------------------
xchk <- spp_slim |> filter(!is.na(endemic_iucn_flag), !is.na(endemic_iucn)) |>
  summarise(n = n(), agree = sum(endemic_iucn == endemic_iucn_flag))
say("\n8. Endemism cross-check: %d of %d species agree between the country count",
    xchk$agree, xchk$n)
say("   and IUCN's own is_endemic flag (%.1f%%)", 100 * xchk$agree / max(xchk$n, 1))
if (xchk$n > 0 && xchk$agree / xchk$n < 0.95)
  warning("Endemism methods disagree on >5% of species — inspect before publishing.")

spp_slim <- spp_slim |>
  select(sci_name, comm_name, family, family_english_name, order, category,
         countries, range_area_km2, migration, population_trend,
         endemic, iucn_group, is_boreal, is_endemic_ebird,
         countries_all, n_countries, criteria, year_published, assessment_age,
         is_outdated, possibly_extinct,
         min_elev, max_elev, systems, eoo_km2, aoo_km2, generation_length,
         n_habitats, is_forest_dependent,
         n_threats, threat_max_impact,
         thr_development, thr_agriculture, thr_energy_mining, thr_transport,
         thr_hunting, thr_logging, thr_disturbance, thr_natsys_mod,
         thr_invasive, thr_pollution, thr_climate,
         needs_site_protection, needs_habitat_protect, needs_any_protection,
         needs_harvest_mgmt, needs_species_mgmt, needs_law_policy,
         used_food, used_medicine, used_pets, used_any, use_international,
         body_mass_g, trophic_level, is_large_mammal, is_frugivore)

arrow::write_parquet(spp_slim, file.path(CFG$out_list_dir, "mam_spp_slim.parquet"))

say("   spp_slim: %s species | %d threatened | %d endemic | %d migratory",
    format(nrow(spp_slim), big.mark = ","),
    sum(spp_slim$iucn_group == "Threatened"), sum(spp_slim$endemic),
    sum(spp_slim$migration == "full migrant"))
say("   %d need site protection | %d hunted for food | %d outdated assessments",
    sum(spp_slim$needs_site_protection), sum(spp_slim$used_food),
    sum(spp_slim$is_outdated, na.rm = TRUE))


# =============================================================================
# 9. RANGES — INTERSECTION, ENRICH, WEGE, METRICS
# =============================================================================
BIRD_INTERSECT <- "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/intersections/intersections_all_layers.csv"
BIRD_BACKUP    <- paste0(BIRD_INTERSECT, ".birdbackup")
MAM_INTERSECT  <- file.path(CFG$out_range_dir, "intersections", "intersections_mammals.csv")
if (file.exists(BIRD_INTERSECT) && !file.exists(BIRD_BACKUP))
  file.copy(BIRD_INTERSECT, BIRD_BACKUP)

say("\n9. Spatial intersection...")
tic("RANGES_MULTI")
out_iucn <- RANGES_MULTI(
  ranges   = iucn_n,
  spp_name = stri_trans_general(trimws(as.character(iucn_n[[F_sci]][,1])), "Latin-ASCII"),
  layers   = layers)
rsum <- out_iucn$richness_summary
toc()

rsum_enriched <- enrich_richness_summary(rsum = rsum, spp_db = spp_slim)

compute_intersections(rsum_enriched = rsum_enriched, ranges = iucn_n,
                      layers = list(pa = AOI2, programs = AOI3, potenciales = AOI4,
                                    wdpa = AOI5, kba = AOI6))
if (file.exists(BIRD_INTERSECT)) file.copy(BIRD_INTERSECT, MAM_INTERSECT, overwrite = TRUE)
if (file.exists(BIRD_BACKUP))    file.copy(BIRD_BACKUP, BIRD_INTERSECT, overwrite = TRUE)

metrics <- compute_metrics(rsum_enriched, intersections_file = MAM_INTERSECT)


# =============================================================================
# 9b. AREA-LEVEL ECOLOGY  (threats, actions, use, currency)
# =============================================================================
# Generic aggregator: every column except sci_name is summed over the species
# present in each area. Logicals become counts.
# -----------------------------------------------------------------------------
summarise_over_spp_list <- function(metrics_dt, lookup) {
  val_cols <- setdiff(names(lookup), "sci_name")
  pmap_dfr(list(metrics_dt$area_code, metrics_dt$layer, metrics_dt$spp_list),
    function(ac, lyr, sl) {
      spp <- trimws(unlist(strsplit(as.character(sl), ";\\s*")))
      spp <- spp[nchar(spp) > 0]
      sub <- lookup[lookup$sci_name %in% spp, val_cols, drop = FALSE]
      sums <- if (nrow(sub) == 0) setNames(as.list(rep(0, length(val_cols))), val_cols)
              else lapply(sub, function(v) sum(as.numeric(v), na.rm = TRUE))
      as_tibble(c(list(area_code = ac, layer = lyr), sums))
    })
}

eco_lookup <- spp_slim |>
  transmute(sci_name,
    n_threat_development  = thr_development,
    n_threat_agriculture  = thr_agriculture,
    n_threat_mining       = thr_energy_mining,
    n_threat_transport    = thr_transport,
    n_threat_hunting      = thr_hunting,
    n_threat_logging      = thr_logging,
    n_threat_disturbance  = thr_disturbance,
    n_threat_invasive     = thr_invasive,
    n_threat_pollution    = thr_pollution,
    n_threat_climate      = thr_climate,
    n_needs_protection    = needs_any_protection,
    n_needs_site_protect  = needs_site_protection,
    n_needs_harvest_mgmt  = needs_harvest_mgmt,
    n_hunted              = used_food,
    n_traded_intl         = use_international,
    n_forest_dependent    = is_forest_dependent,
    n_outdated_assessment = replace_na(is_outdated, FALSE),
    n_data_deficient      = category == "DD",
    n_possibly_extinct    = possibly_extinct)

say("\n9b. Aggregating ecology to areas...")
eco_area <- if ("spp_list" %in% names(metrics))
  summarise_over_spp_list(metrics, eco_lookup) else NULL
if (!is.null(eco_area))
  say("    %s area x layer rows", format(nrow(eco_area), big.mark = ","))

gc()

# =============================================================================
# 10. MDD RICHNESS PASS + ASSESSMENT GAP
# =============================================================================
say("\n10. MDD richness pass (reporting only)...")

mdd_stub_full <- tibble(sci_name = mdd_spatial_names) |>
  left_join(mdd_checklist |> select(sci_name, comm_name, family, order), by = "sci_name") |>
  left_join(xwalk |> select(sci_name = sci_name_mdd, sci_name_iucn, match_type),
            by = "sci_name") |>
  left_join(spp_slim |> select(sci_name_iucn = sci_name, category), by = "sci_name_iucn") |>
  mutate(
    family    = str_to_title(replace_na(family, "Unknown")),
    order     = str_to_title(replace_na(order,  "Unknown")),
    comm_name = if_else(is.na(comm_name) | comm_name == "", sci_name, comm_name),
    is_mdd_only = match_type == "mdd_only" | is.na(category),
    is_dd       = !is.na(category) & category == "DD",
    category    = replace_na(category, "NE"),
    iucn_group = case_when(
      category %in% c("CR","EN","VU") ~ "Threatened",
      category == "NT" ~ "Near Threatened", category == "LC" ~ "Least Concern",
      category == "DD" ~ "Data Deficient",  TRUE ~ "Unknown"),
    endemic = FALSE, is_endemic_ebird = FALSE, is_boreal = FALSE,
    migration = "not a migrant", population_trend = "Unknown") |>
  add_family_en()

mdd_stub <- mdd_stub_full |>
  select(sci_name, comm_name, family, family_english_name, order, category,
         endemic, migration, population_trend, iucn_group, is_boreal, is_endemic_ebird)

gap_lookup <- mdd_stub_full |>
  transmute(sci_name, n_mdd_only = is_mdd_only, n_mdd_dd = is_dd,
            n_assessment_gap = is_mdd_only | is_dd)

tic("RANGES_MULTI MDD")
out_mdd  <- RANGES_MULTI(ranges = mdd_ranges, spp_name = mdd_ranges$sci_name, layers = layers)
rsum_mdd <- out_mdd$richness_summary
toc()

mdd_metrics <- compute_metrics(enrich_richness_summary(rsum = rsum_mdd, spp_db = mdd_stub))
mdd_richness <- mdd_metrics |>
  select(area_code, layer, richness_mdd = richness, n_threatened_mdd = n_threatened)

gap_area <- if ("spp_list" %in% names(mdd_metrics))
  summarise_over_spp_list(mdd_metrics, gap_lookup) else NULL

region_mdd_spp <- unique(trimws(unlist(strsplit(
  paste(mdd_metrics$spp_list, collapse = "; "), ";\\s*"))))
region_mdd_spp <- region_mdd_spp[nchar(region_mdd_spp) > 0]

gap_species <- mdd_stub_full |>
  filter(sci_name %in% region_mdd_spp, is_mdd_only | is_dd) |>
  transmute(sci_name, comm_name, family, family_english_name, order,
            gap_type = if_else(is_mdd_only, "Never assessed (MDD-only taxon)", "Data Deficient")) |>
  arrange(order, family, sci_name)

write.csv(gap_species, file.path(CFG$out_list_dir, "mammal_assessment_gap_species.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
say("    Assessment gap in NCI layers: %d never assessed, %d Data Deficient",
    sum(gap_species$gap_type != "Data Deficient"),
    sum(gap_species$gap_type == "Data Deficient"))

gc()

# =============================================================================
# 11. MERGE AND SAVE
# =============================================================================
list_cols <- c("sci_names_list","comm_name_list","category_list","family_list",
               "family_eng_list","order_list","migration_list","trend_list",
               "range_km2_list","endemic_list","boreal_list","endemic_ebird_list")

metrics_save <- metrics |>
  left_join(mdd_richness, by = c("area_code","layer")) |>
  { \(x) if (!is.null(gap_area)) left_join(x, gap_area, by = c("area_code","layer")) else x }() |>
  { \(x) if (!is.null(eco_area)) left_join(x, eco_area, by = c("area_code","layer")) else x }() |>
  mutate(across(any_of(c("richness_mdd","n_threatened_mdd","n_mdd_only","n_mdd_dd",
                         "n_assessment_gap", grep("^n_threat_|^n_needs_|^n_hunted|^n_traded|^n_forest|^n_outdated|^n_data_def|^n_possibly",
                                                  names(eco_lookup), value = TRUE))),
                ~ replace_na(.x, 0)),
         richness_delta = richness_mdd - richness,
         pct_delta      = round(100 * richness_delta / pmax(richness, 1), 1),
         richness_band  = paste0(pmin(richness, richness_mdd), "-",
                                 pmax(richness, richness_mdd))) |>
  select(-any_of(list_cols))

# --- dominant threat label ---------------------------------------------------
tcols <- grep("^n_threat_", names(metrics_save), value = TRUE)
if (length(tcols)) {
  m <- as.matrix(metrics_save[, tcols])
  best <- max.col(m, ties.method = "first")
  metrics_save$dominant_threat <- ifelse(rowSums(m) == 0, NA_character_,
    sub("^n_threat_", "", tcols[best]))
  metrics_save$dominant_threat_n <- ifelse(rowSums(m) == 0, 0L, m[cbind(seq_len(nrow(m)), best)])
}

out_parquet <- file.path(CFG$out_range_dir, "master_mammal_ranges_iucn.parquet")
arrow::write_parquet(metrics_save, out_parquet)
say("\n11. Metrics saved: %s (%d rows, %d cols)", out_parquet,
    nrow(metrics_save), ncol(metrics_save))
say("    Columns: %s", paste(names(metrics_save), collapse = ", "))

gc()

# =============================================================================
# 12. REPORTS
# =============================================================================
band <- metrics_save |> filter(layer == "pa") |>
  select(area_code, norm_name, richness, richness_mdd, richness_band,
         richness_delta, pct_delta, n_threatened, n_endemic,
         any_of(c("n_assessment_gap","n_mdd_only","n_mdd_dd",
                  "n_needs_protection","n_needs_site_protect","n_hunted",
                  "n_forest_dependent","n_outdated_assessment",
                  "dominant_threat","dominant_threat_n","wege"))) |>
  arrange(desc(richness))

write.csv(band, file.path(CFG$out_list_dir, "mammal_area_report.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

say("\n12. Area report: %d NCI protected areas", nrow(band))
say("    Median taxonomic inflation (MDD - IUCN): %+.0f spp (%+.1f%%)",
    median(band$richness_delta, na.rm = TRUE), median(band$pct_delta, na.rm = TRUE))

if ("n_needs_protection" %in% names(band)) {
  say("\n--- CONSERVATION SIGNAL ---")
  say("  Median species per area with site/habitat protection listed as a")
  say("  conservation NEED: %.0f", median(band$n_needs_protection, na.rm = TRUE))
  say("  Highest: %d (%s)", max(band$n_needs_protection, na.rm = TRUE),
      band$norm_name[which.max(band$n_needs_protection)])
  say("  NOTE: assessments with an empty actions list count as FALSE, so this")
  say("  is a FLOOR. Phrase as 'listed as a need for at least N species here'.")
}
if ("dominant_threat" %in% names(band)) {
  say("\n  Dominant threat across NCI protected areas:")
  print(as.data.frame(count(filter(band, !is.na(dominant_threat)),
                           dominant_threat, name = "n_areas") |> arrange(desc(n_areas))))
}
if ("n_assessment_gap" %in% names(band)) {
  say("\n--- ASSESSMENT GAP ---")
  say("  Median per area: %.0f species of unknown status",
      median(band$n_assessment_gap, na.rm = TRUE))
  say("  Network total  : %d never assessed + %d Data Deficient",
      sum(gap_species$gap_type != "Data Deficient"),
      sum(gap_species$gap_type == "Data Deficient"))
}

say("\n=== MAMMAL RANGE PIPELINE COMPLETE ===")
say("Backbone   : IUCN (%s species)", format(nrow(spp_slim), big.mark = ","))
say("Overlay    : MDD  (%s species with polygons)",
    format(length(mdd_spatial_names), big.mark = ","))
say("Next step  : GBIF occurrence pipeline (separate script)")
say("Finished %s", format(Sys.time(), "%Y-%m-%d %H:%M"))
