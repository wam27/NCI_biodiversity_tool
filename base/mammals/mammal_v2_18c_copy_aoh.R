# =============================================================================
# mammal_v2_18c_copy_aoh.R    Put the AOH rasters of the range-restricted mammals in ONE folder
#
# Needs rr_iucn_species_aoh_status.csv (made by mammal_v2_18g_rr_map_aoh_iucn.R).
# Copies every AOH raster found for the 236 range-restricted species of the five countries to
#     Z:/NCI_2026/Docs/Report_supp/Mammals/AOH_range_restricted_iucn/
# (the originals on the NAS are NOT touched) and writes an index table there:
#     AOH_range_restricted_index.csv   species, family, MDD range km2, IUCN name used,
#                                      in_nci_areas (TRUE/FALSE), file name, original path
# In ArcGIS Pro: Add Data > this folder. Filter the index by in_nci_areas = TRUE for the species of the NCI areas.
#
# NOTE: these are the ORIGINAL Lumbierres rasters (IUCN species concept, ~100 m), the same ones stacked in the map.
# The stacked 1-km richness rasters are in figures_v2/: rr_iucn_aoh_richness_<version>_1km_iucn20k.tif
# =============================================================================
PROJECT_DIR <- "Z:/NCI_2026/"
IN   <- "Data/Lists/List of Mammals/v2/"
FIG  <- "Docs/Report_supp/Mammals/figures_v2/"
DEST <- "Docs/Report_supp/Mammals/AOH_range_restricted_iucn/"

setwd(PROJECT_DIR)
dir.create(DEST, recursive = TRUE, showWarnings = FALSE)
st <- read.csv(file.path(FIG, "rr_iucn_species_aoh_status.csv"), stringsAsFactors = FALSE, encoding = "UTF-8")
lg <- read.csv(file.path(IN, "mammal_v12_species_area_long.csv"), stringsAsFactors = FALSE)
st$in_nci_areas <- st$id12 %in% lg$id12[lg$layer == "pa"]
has <- !is.na(st$tif) & nzchar(st$tif) & file.exists(st$tif)
cat(sprintf("range-restricted species (IUCN range <= 20,000 km2): %d | with an AOH raster file reachable now: %d | without: %d\n", nrow(st), sum(has), sum(!has)))
if (any(!is.na(st$tif) & nzchar(st$tif) & !has)) cat("WARNING: some paths are not reachable - is the NAS drive connected?\n")
cat(sprintf("total size to copy: %.2f GB\n", sum(file.size(st$tif[has])) / 1e9))

st$file <- ifelse(has, basename(st$tif), NA_character_)
ok <- file.copy(st$tif[has], file.path(DEST, st$file[has]), overwrite = FALSE)
cat(sprintf("copied %d files (%d already there or failed)\n", sum(ok), sum(!ok)))

idx <- st[, c("name12", "family", "iucn_range_km2", "iucn_first", "aoh_found_by", "in_nci_areas", "file", "tif")]
names(idx)[names(idx) == "tif"] <- "original_path"; idx <- idx[order(-idx$in_nci_areas, idx$iucn_range_km2), ]
write.csv(idx, file.path(DEST, "AOH_range_restricted_index.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat("index written: ", file.path(DEST, "AOH_range_restricted_index.csv"), "\n", sep = "")
cat("\nSpecies of the NCI areas WITHOUT an AOH raster:\n")
print(idx[idx$in_nci_areas & is.na(idx$file), c("name12", "family", "iucn_range_km2")], row.names = FALSE)
