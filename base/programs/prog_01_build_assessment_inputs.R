#..............................................................................
#      NCI BIODIVERSITY — INPUTS FOR THE POLYGON ASSESSMENT ENGINE
#                   prog_01_build_assessment_inputs.R
#..............................................................................
#
# WHAT THIS DOES (plain language)
#   The engine (modules/nci_assess_engine.R) needs, for each group, two small
#   standard files in Data/RDS/assess/:
#     species_<group>.rds  one row per species: IUCN category, endemic,
#                          range-restricted, global range size ... copied
#                          from the OFFICIAL outputs of each group's pipeline
#                          (so the definitions are exactly the reports')
#     points_<group>.rds   the CLEANED occurrence records (name, lon, lat,
#                          year, type) - the same records the reports count
#   This script builds them for mammals, amphibians and reptiles, and the
#   bird species table. (Bird records = eBird, too big: prog_02 does those.)
#
#   Re-run it whenever a group's pipeline is re-run (new IUCN categories,
#   new GBIF download...). ~2-4 minutes. Needs: sf, data.table, arrow.
#
# CHECKED: the points were tested against the official record counts: the
#   same number of records and species in all 14 old programs and all 185
#   protected areas, for the three groups.
#..............................................................................

library(data.table)

#### 0. SETTINGS ####
if (!exists("PROJECT_DIR")) PROJECT_DIR <- "Z:/NCI_2026/"
setwd(PROJECT_DIR)
OUT_DIR <- "Data/RDS/assess/"

# Official outputs read by this script (latest versions as of 22 Oct 2026)
AMPH_MASTER  <- "Data/Lists/List of Amphibians/output_v1/amph_spp_master.parquet"
AMPH_CLEAN   <- "Data/Occurrences/AMPHIBIANS_GBIF/output/cache_clean_records_v3.rds"
REPT_MASTER  <- "Data/Lists/List of Reptiles/output_v3/rept_spp_master.parquet"
REPT_CLEAN   <- "Data/Occurrences/REPTILES_GBIF/output/cache_clean_records_v4.rds"
MAM_DIR      <- "Data/Lists/List of Mammals/v2/"
MAM_RR_LIST  <- "Docs/Report_supp/Mammals/figures_v2/rr_iucn_species.csv"     # script 18f (report definition)
BIRD_SLIM    <- "Data/Lists/List of Birds/spp_slim.parquet"
BIRD_RR_KM2  <- 50000     # Report No. 02: range-restricted = global range < 50,000 km2

dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
say <- function(...) message(sprintf(...))

# reads a .parquet with arrow, or the .csv twin if arrow is missing
read_tab <- function(p) {
  if (grepl("\\.parquet$", p) && requireNamespace("arrow", quietly = TRUE) && file.exists(p))
    return(as.data.table(arrow::read_parquet(p)))
  csv <- sub("\\.parquet$", ".csv", p)
  if (file.exists(csv)) return(fread(csv, encoding = "UTF-8"))
  stop("Cannot read ", p, " (install the 'arrow' package, or provide the .csv version).")
}
as_lgl <- function(x) x %in% c(TRUE, "TRUE", "True", "true", 1, "1")
std_cols <- c("sci_name", "common_name", "order", "family", "category", "endemic", "endemic_country",
              "range_restricted", "range_km2", "marine", "population_trend")
finish <- function(d, name) {
  for (cl in setdiff(std_cols, names(d))) d[, (cl) := NA]
  d <- unique(d[, ..std_cols], by = "sci_name")
  d[is.na(category) | category == "", category := "NE"]
  saveRDS(d, file.path(OUT_DIR, paste0("species_", name, ".rds")))
  say("  species_%s.rds: %d species | threatened %d | endemic %d | range-restricted %d", name, nrow(d),
      sum(d$category %in% c("CR", "EN", "VU")), sum(d$endemic %in% TRUE), sum(d$range_restricted %in% TRUE))
  invisible(d)
}
save_points <- function(p, name) {
  p <- p[!is.na(lon) & !is.na(lat) & !is.na(sci_name)]
  saveRDS(p, file.path(OUT_DIR, paste0("points_", name, ".rds")))
  say("  points_%s.rds: %s records, %d species", name, format(nrow(p), big.mark = ","), uniqueN(p$sci_name))
}

#### 1. AMPHIBIANS ####
say("AMPHIBIANS")
a <- read_tab(AMPH_MASTER)
a <- a[!as_lgl(extinct)]
finish(a[, .(sci_name, common_name, order, family, category, endemic = as_lgl(endemic), endemic_country,
             range_restricted = as_lgl(range_restricted), range_km2 = as.numeric(range_area_km2),
             marine = as_lgl(is_marine_only), population_trend)], "amphibians")
o <- readRDS(AMPH_CLEAN)$occ    # the cache already holds only the records the report counts (SPECIMEN_MODE "all")
save_points(o[, .(sci_name, lon = decimalLongitude, lat = decimalLatitude, year = as.integer(year), basis = basisOfRecord)],
            "amphibians")

#### 2. REPTILES ####
say("REPTILES")
r <- read_tab(REPT_MASTER)
r <- r[!as_lgl(extinct)]
finish(r[, .(sci_name, order, family, category, endemic = as_lgl(endemic), endemic_country,
             range_restricted = as_lgl(range_restricted), range_km2 = as.numeric(range_area_km2),
             marine = as_lgl(is_marine_only), population_trend)], "reptiles")
o <- readRDS(REPT_CLEAN)$occ
save_points(o[, .(sci_name, lon = decimalLongitude, lat = decimalLatitude, year = as.integer(year), basis = basisOfRecord)],
            "reptiles")

#### 3. MAMMALS (MDD v1.2 basis, as Report No. 03) ####
say("MAMMALS")
b  <- fread(file.path(MAM_DIR, "mammal_v12_backbone.csv"), encoding = "UTF-8")
lk <- fread(file.path(MAM_DIR, "mammal_v12_iucn_link.csv"), encoding = "UTF-8")
lg <- fread(file.path(MAM_DIR, "mammal_v12_species_area_long.csv"), encoding = "UTF-8", select = c("layer", "id12"))
occ <- read_tab(file.path(MAM_DIR, "mammal_v12_occ_clean.parquet"))
ids <- unique(c(lg[layer == "country", id12], occ$id12))          # five-country species + any recorded species
m <- b[id12 %in% ids & !(extinct %in% 1) & !(domestic %in% 1)]
m[, category := lk$iucn_category[match(id12, lk$id12)]]
m[, status_basis := lk$status_basis[match(id12, lk$id12)]]
m[status_basis %in% "not_linked" | is.na(category), category := "NE"]   # same rule as script 17
m[, population_trend := lk$population_trend[match(id12, lk$id12)]]
rr <- if (file.exists(MAM_RR_LIST)) fread(MAM_RR_LIST, encoding = "UTF-8") else NULL
if (is.null(rr)) warning("rr_iucn_species.csv not found: mammal range-restricted flags left empty.")
m[, range_restricted := if (is.null(rr)) NA else id12 %in% rr$id12[as_lgl(rr$rr_iucn_20k)]]
m[realm_class == "marine", range_restricted := FALSE]
tc <- function(x) ifelse(is.na(x), NA, paste0(substr(x, 1, 1), tolower(substring(x, 2))))
finish(m[, .(sci_name = name12, common_name, order = tc(order), family = tc(family), category,
             endemic = as_lgl(endemic_nci), endemic_country, range_restricted,
             range_km2 = as.numeric(map_area_km2), marine = realm_class == "marine", population_trend)], "mammals")
save_points(occ[, .(sci_name = name12, lon, lat, year = as.integer(year), basis = basisOfRecord)], "mammals")

#### 4. BIRDS (species table only; records come from prog_02) ####
say("BIRDS")
s <- read_tab(BIRD_SLIM)
finish(s[, .(sci_name, common_name = comm_name, order, family, category, endemic = as_lgl(endemic),
             endemic_country = ifelse(as_lgl(endemic), countries, NA_character_),
             range_restricted = as.numeric(range_area_km2) < BIRD_RR_KM2,
             range_km2 = as.numeric(range_area_km2), marine = FALSE, population_trend)], "birds")

say("\nDONE. Files in %s", OUT_DIR)
