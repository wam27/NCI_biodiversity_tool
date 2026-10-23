#..............................................................................
#     NCI BIODIVERSITY — NEW "PROGRAMS" LAYER (Programas Regionales, Oct 2026)
#                   prog_00_make_programs_regionales.R
#..............................................................................
#
# WHAT THIS DOES (plain language)
#   The dashboard and every taxon pipeline read the Programs layer from ONE
#   file: Data/RDS/programs_sf.rds. This script rebuilds that file from the
#   new shapefile Programas_Regionales.shp (10 regional programs), which
#   REPLACES the old 14 mosaics + supermosaics.
#
#   1. Reads Data/Protected_Areas/Programas/Programas_Regionales.shp
#   2. Gives each program a NEW code PRG_0001 ... PRG_0010 (ordered by the
#      shapefile's "No" column). New prefix on purpose: the old codes were
#      PRO_0001...PRO_0014 and pointed to DIFFERENT polygons. A new prefix
#      makes it impossible to mix old and new results by accident.
#   3. Measures each area in an equal-area projection (km2 and ha).
#   4. Finds the country of each program (pais = country holding most of it)
#      and lists every country it touches (paises), because some programs
#      cross borders (e.g. the Andes-Amazon corridor, Ecuador/Peru).
#   5. BACKS UP the old file to programs_sf_2025_mosaicos_BACKUP.rds (only
#      the first time; it never overwrites an existing backup).
#   6. Writes the new Data/RDS/programs_sf.rds
#   7. Writes Programas_Regionales_clean.gpkg (the bird pipeline reads
#      layers from .gpkg files, not from the RDS)
#   8. Writes a table that says how much of each OLD program falls inside
#      each NEW program — useful for the report ("Loreto-Wampis is now part
#      of the Peruvian North Amazon Corridor").
#
# HOW TO RUN: open in RStudio, click "Source". ~30 seconds.
# AFTER THIS: the Programs tab of the dashboard will show EMPTY numbers until
#   the taxon pipelines are re-run (see PROGRAMS_UPDATE_RUN_GUIDE.md), because
#   the old results use the old PRO_ codes. That is expected.
# TO UNDO: copy programs_sf_2025_mosaicos_BACKUP.rds back over programs_sf.rds.
#
# PACKAGES: sf, dplyr, stringi
#..............................................................................

library(sf)
library(dplyr)

#### 0. SETTINGS ####
if (!exists("PROJECT_DIR")) PROJECT_DIR <- "Z:/NCI_2026/"
setwd(PROJECT_DIR)

NEW_SHP     <- "Data/Protected_Areas/Programas/Programas_Regionales.shp"
OLD_SHP     <- "Data/Protected_Areas/Programas/Programas.shp"     # only for the old->new table
RDS_OUT     <- "Data/RDS/programs_sf.rds"
RDS_BACKUP  <- "Data/RDS/programs_sf_2025_mosaicos_BACKUP.rds"
GPKG_OUT    <- "Data/Protected_Areas/Programas/Programas_Regionales_clean.gpkg"
TABLE_DIR   <- "Data/Protected_Areas/Programas/"
CODE_PREFIX <- "PRG_"
EQUAL_AREA  <- "+proj=eqearth +datum=WGS84 +units=m +no_defs"   # same as all taxon scripts
MIN_SHARE   <- 0.01   # a country is listed in "paises" if it holds >= 1% of the program

sf::sf_use_s2(FALSE)
ascii <- function(x) trimws(stringi::stri_trans_general(as.character(x), "Latin-ASCII"))

#### 1. READ ####
if (!file.exists(NEW_SHP)) stop("Cannot find ", NEW_SHP, ". Did you set PROJECT_DIR correctly?")
new <- sf::st_read(NEW_SHP, quiet = TRUE, options = "ENCODING=UTF-8")
message(sprintf("Read %d programs from %s", nrow(new), NEW_SHP))
need <- c("Tipo", "Ecorregion", "Nombre", "Name", "No")
if (length(setdiff(need, names(new)))) stop("Missing columns: ", paste(setdiff(need, names(new)), collapse = ", "))
if (anyDuplicated(new$No)) stop("The 'No' column has duplicates; it is used to number the programs.")

new <- sf::st_make_valid(sf::st_transform(new, 4326))
new <- new[order(new$No), ]

#### 2. CODES, NAMES, AREAS ####
new_ea <- sf::st_transform(new, EQUAL_AREA)
area_km2 <- as.numeric(sf::st_area(new_ea)) / 1e6

prog <- data.frame(
  tipo        = new$Tipo,
  programa    = "Regional",
  ecorregion  = new$Ecorregion,
  nombre      = new$Nombre,
  name_en     = new$Name,
  no_shp      = new$No,
  area_ha_shp = new$Area_ha,            # the value typed in the shapefile, kept for checking
  area_sqkm   = round(area_km2, 2),
  area_ha     = round(area_km2 * 100, 1),
  area_acres  = round(area_km2 * 247.105, 0),
  area_code   = sprintf("%s%04d", CODE_PREFIX, seq_len(nrow(new))),
  norm_name   = ascii(new$Nombre),
  stringsAsFactors = FALSE
)

#### 3. COUNTRY OF EACH PROGRAM ####
ctry <- readRDS("Data/RDS/countries_sf.rds")
ctry <- sf::st_make_valid(sf::st_transform(ctry, EQUAL_AREA))
shares <- lapply(seq_len(nrow(new_ea)), function(i) {
  g  <- sf::st_geometry(new_ea)[i]
  km <- vapply(seq_len(nrow(ctry)), function(j) {
    it <- suppressWarnings(sf::st_intersection(g, sf::st_geometry(ctry)[j]))
    if (!length(it)) 0 else sum(as.numeric(sf::st_area(it))) / 1e6
  }, numeric(1))
  data.frame(area_code = prog$area_code[i], pais = ctry$pais, km2 = km, share = km / area_km2[i])
})
shares <- do.call(rbind, shares)
dom <- shares |> group_by(area_code) |> slice_max(share, n = 1, with_ties = FALSE) |> ungroup()
lst <- shares |> filter(share >= MIN_SHARE) |> arrange(area_code, desc(share)) |>
  group_by(area_code) |>
  summarise(paises = paste(sprintf("%s (%.0f%%)", pais, 100 * share), collapse = "; "),
            share_in_5_countries = sum(share), .groups = "drop")
prog$pais   <- dom$pais[match(prog$area_code, dom$area_code)]
prog$paises <- lst$paises[match(prog$area_code, lst$area_code)]
prog$share_in_5_countries <- round(lst$share_in_5_countries[match(prog$area_code, lst$area_code)], 3)

out <- sf::st_sf(prog, geometry = sf::st_geometry(new))   # stored in WGS84 like the other layers

#### 4. PRINT FOR CHECKING ####
message("\nNEW PROGRAMS LAYER:")
print(sf::st_drop_geometry(out)[, c("area_code", "norm_name", "pais", "paises", "area_sqkm", "area_ha_shp")],
      row.names = FALSE)
dif <- abs(out$area_ha - out$area_ha_shp) / out$area_ha_shp
if (any(dif > 0.02, na.rm = TRUE))
  message("NOTE: measured area differs >2% from the shapefile's Area_ha for: ",
          paste(out$norm_name[dif > 0.02], collapse = "; "),
          " (the shapefile values were computed in local projections; small differences are normal).")
if (any(out$share_in_5_countries < 0.98))
  message("NOTE: programs with >2% of their area outside the five countries' boundaries (coast/border mismatch): ",
          paste(out$norm_name[out$share_in_5_countries < 0.98], collapse = "; "))

#### 5. BACKUP + WRITE ####
if (file.exists(RDS_OUT) && !file.exists(RDS_BACKUP)) {
  file.copy(RDS_OUT, RDS_BACKUP)
  message("\nOld layer backed up to ", RDS_BACKUP)
} else if (file.exists(RDS_BACKUP)) {
  message("\nBackup already exists (", RDS_BACKUP, ") — not overwritten.")
}
saveRDS(out, RDS_OUT)
message("Written: ", RDS_OUT, " (", nrow(out), " programs)")

if (file.exists(GPKG_OUT)) file.remove(GPKG_OUT)
sf::st_write(out, GPKG_OUT, layer = "programas_regionales", quiet = TRUE)
message("Written: ", GPKG_OUT)

#### 6. OLD -> NEW TABLE (for the report narrative) ####
if (file.exists(RDS_BACKUP)) {
  old <- sf::st_make_valid(sf::st_transform(readRDS(RDS_BACKUP), EQUAL_AREA))
  old$old_km2 <- as.numeric(sf::st_area(old)) / 1e6
  rows <- list()
  for (i in seq_len(nrow(old))) for (j in seq_len(nrow(new_ea))) {
    it <- suppressWarnings(sf::st_intersection(sf::st_geometry(old)[i], sf::st_geometry(new_ea)[j]))
    km <- if (!length(it)) 0 else sum(as.numeric(sf::st_area(it))) / 1e6
    if (km > 0.01) rows[[length(rows) + 1]] <- data.frame(
      old_code = old$area_code[i], old_name = ascii(old$nombre[i]), old_km2 = round(old$old_km2[i]),
      new_code = prog$area_code[j], new_name = prog$norm_name[j], new_km2 = round(area_km2[j]),
      overlap_km2 = round(km), pct_of_old = round(100 * km / old$old_km2[i], 1),
      pct_of_new = round(100 * km / area_km2[j], 1))
  }
  tab <- do.call(rbind, rows)
  gone <- setdiff(old$area_code, tab$old_code)
  if (length(gone)) tab <- rbind(tab, data.frame(old_code = gone, old_name = ascii(old$nombre[match(gone, old$area_code)]),
    old_km2 = round(old$old_km2[match(gone, old$area_code)]), new_code = NA, new_name = "(not in any new program)",
    new_km2 = NA, overlap_km2 = 0, pct_of_old = 0, pct_of_new = NA))
  # Plain-language status of each old -> new pair
  tab$status <- ifelse(is.na(tab$new_code), "dropped",
                ifelse(tab$pct_of_old >= 99.5 & tab$pct_of_new >= 99.5, "same polygon, new code/name",
                ifelse(tab$pct_of_old >= 99.5, "absorbed whole into a larger program",
                ifelse(tab$pct_of_old >= 1,    "partly inside the new program", "border touch only"))))
  newonly <- setdiff(prog$area_code, tab$new_code[tab$pct_of_new >= 1])
  write.csv(tab, file.path(TABLE_DIR, "programs_old_to_new_overlap.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  message("\nOLD (14) -> NEW (10) PROGRAMS (overlaps > 0.01 km2; % = share of the old / new polygon):")
  print(tab[, c("old_code", "old_name", "new_code", "new_name", "pct_of_old", "pct_of_new", "status")], row.names = FALSE)
  if (length(newonly)) message("New programs with (almost) no overlap with any old one (>99% new territory): ",
                               paste(prog$norm_name[match(newonly, prog$area_code)], collapse = "; "))
}
write.csv(sf::st_drop_geometry(out), file.path(TABLE_DIR, "programas_regionales_attributes.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
message("\nDONE. Next: see PROGRAMS_UPDATE_RUN_GUIDE.md")
