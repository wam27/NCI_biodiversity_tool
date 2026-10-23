#..............................................................................
#        NCI BIODIVERSITY — ASSESS ANY POLYGON(S) IN THE FIVE COUNTRIES
#                     prog_10_assess_any_polygon.R
#..............................................................................
#
# WHAT THIS DOES (plain language)
#   Give it ANY polygon file (a new reserve, a municipality, a watershed, a
#   whole program layer...). For every polygon it lists the birds, mammals,
#   amphibians and reptiles that are
#     - PREDICTED there (their range map touches the polygon), and/or
#     - RECORDED there (a cleaned GBIF/eBird record falls inside),
#   with IUCN category, endemic and range-restricted flags, and it adds up
#   the same indicators as the dashboard (richness, threatened, endemic,
#   range-restricted, range rarity, WEGE, survey effort).
#
#   It uses modules/nci_assess_engine.R - the SAME code as the dashboard tab
#   "Assess an area", so both always give the same numbers.
#
# OUTPUT (in OUT_DIR):
#   <prefix>_summary.csv          one row per polygon x group
#   <prefix>_species.csv          one row per polygon x species
#   <prefix>_README_columns.csv   what every column means
#   <prefix>_README.txt           sources, warnings, how to read the results
#   (The CSVs open directly in Excel with accents shown correctly.)
#
# HOW TO RUN
#   1. Edit SECTION 0 only: the polygon file, which column holds the name,
#      and where to write.
#   2. Click "Source". Typical times: one reserve < 1 minute; the 10 regional
#      programs with range shares ~10-30 minutes (birds in the two huge
#      programs are the slow part). Set RANGE_SHARE <- FALSE for a fast run
#      without WEGE / % of global range.
#
# BEFORE THE FIRST RUN: run prog_01_build_assessment_inputs.R once (and
#   prog_02 / prog_03 for complete bird records and mammal maps; until then
#   the README says what is missing).
#..............................................................................

#### 0. SETTINGS - edit these ####
if (!exists("PROJECT_DIR")) PROJECT_DIR <- "Z:/NCI_2026/"
setwd(PROJECT_DIR)

# Default = the 10 Programas Regionales as prepared by prog_00 (ids PRG_0001... = the same codes
# the dashboard and the taxon pipelines use). For any other file, e.g. a new reserve:
#   POLYGON_FILE <- "C:/Users/me/Desktop/new_reserve.shp"; ID_COLUMN <- NULL; NAME_COLUMN <- "Name"
POLYGON_FILE <- "Data/Protected_Areas/Programas/Programas_Regionales_clean.gpkg"  # .shp, .gpkg, .geojson, .kml
POLYGON_LAYER <- NULL          # only for a .gpkg with several layers (else NULL)
ID_COLUMN    <- "area_code"    # column with a unique id per polygon (NULL = POLY_001, POLY_002...)
NAME_COLUMN  <- "nombre"       # column with the polygon name (NULL = use the id)
DISSOLVE     <- FALSE          # TRUE = treat all polygons as ONE area
ADD_ALL_ROW  <- TRUE           # TRUE = add a row "ALL" (all polygons together, union of species)
TAXA         <- c("birds", "mammals", "amphibians", "reptiles")
RANGE_SHARE  <- TRUE           # TRUE = measure % of each species' range inside (needed for WEGE)
OUT_DIR      <- "Docs/Report_supp/Programs_2026/assessment/"
OUT_PREFIX   <- "programas_regionales"

#### 1. RUN ####
source("modules/nci_assess_engine.R")
sf::sf_use_s2(FALSE)

message("Reading ", POLYGON_FILE)
polys_raw <- if (is.null(POLYGON_LAYER)) sf::st_read(POLYGON_FILE, quiet = TRUE) else
  sf::st_read(POLYGON_FILE, layer = POLYGON_LAYER, quiet = TRUE)
message(sprintf("  %d features; columns: %s", nrow(polys_raw), paste(setdiff(names(polys_raw), attr(polys_raw, "sf_column")), collapse = ", ")))
if (!is.null(NAME_COLUMN) && !NAME_COLUMN %in% names(polys_raw)) stop("NAME_COLUMN '", NAME_COLUMN, "' is not a column of the file (see the list above).")
if (!is.null(ID_COLUMN)   && !ID_COLUMN   %in% names(polys_raw)) stop("ID_COLUMN '", ID_COLUMN, "' is not a column of the file (see the list above).")

polys <- assess_prepare_polygons(polys_raw, id_col = ID_COLUMN, name_col = NAME_COLUMN, dissolve = DISSOLVE)
polys$countries <- assess_polygon_countries(polys, readRDS("Data/RDS/countries_sf.rds"))
print(sf::st_drop_geometry(polys), row.names = FALSE)
if (any(grepl("OUTSIDE", polys$countries))) warning("Some polygons lie outside the five NCI countries: their results will be incomplete.")

message("\nLoading data for: ", paste(TAXA, collapse = ", "))
dat <- assess_load(TAXA, project_dir = ".")

message("\nAssessing ...")
res <- assess_polygons(polys, dat, range_share = RANGE_SHARE, combined = ADD_ALL_ROW)
res$summary <- merge(res$summary, data.table::data.table(poly_id = polys$poly_id, countries = polys$countries),
                     by = "poly_id", all.x = TRUE)

files <- assess_write(res, OUT_DIR, OUT_PREFIX)
message("\nWritten:\n  ", paste(files, collapse = "\n  "))

message("\nSUMMARY (species predicted / recorded, threatened predicted):")
print(res$summary[, .(poly_name = substr(poly_name, 1, 40), taxon, species_predicted, species_recorded,
                      threatened_predicted, endemic_predicted, range_restricted_predicted, wege)], nrows = 200)
