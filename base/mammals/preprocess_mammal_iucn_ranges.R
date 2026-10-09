# preprocess_mammal_iucn_ranges.R
#
# ONE-TIME (or occasional) STEP -- run this yourself in RStudio, same rule
# as preprocess_mammal_species_ranges.R: don't run this over a remote
# connection -- there's no benefit and the IUCN source file below is still
# 600+ MB.
#
# WHAT IT DOES: Data/Ranges/MAMMALS_IUCN/IUCN_ALL_spatial.gpkg already
# holds IUCN's own official range-map polygons (a DIFFERENT source from
# the MDD-based range the app already shows) for a species list that
# looks like it was already narrowed down for NCI's region -- 1,409
# polygon ROWS, not species. IUCN splits one species into several rows
# when it has separate subspecies, seasonal ranges, or disjunct
# populations, so the real species count is lower than 1,409. This script
# collapses those multi-row species down to one polygon each -- the same
# idea as preprocess_mammal_species_ranges.R, just applied to a different
# source -- and simplifies them for the web map.
#
# WHY A SEPARATE SOURCE FROM THE MDD RANGE ALREADY IN THE APP: MDD and
# IUCN are two different, independently-maintained taxonomies and range
# datasets. They mostly agree but not always -- showing both side by side
# (via the new range-layer toggle in mod_species_explorer.R) lets a
# reviewer or donor see where they agree or disagree, which is itself
# useful, honest information rather than redundant clutter.
#
# FILTERING -- READ THIS, IT'S A REAL JUDGMENT CALL, NOT A FORMALITY:
# IUCN range files use standard numeric codes for three columns:
#   presence: 1=Extant, 2=Probably Extant, 3=Possibly Extant,
#             4=Possibly Extinct, 5=Extinct, 6=Presence Uncertain
#   origin:   1=Native, 2=Reintroduced, 3=Introduced, 4=Vagrant,
#             5=Origin Uncertain, 6=Assisted Colonisation
#   seasonal: 1=Resident, 2=Breeding Season, 3=Non-breeding Season,
#             4=Passage, 5=Seasonal Occurrence Uncertain
# This script keeps presence 1-2 (Extant / Probably Extant) and origin 1-2
# (Native / Reintroduced) -- i.e. "the species genuinely lives here now,
# not just historically, and not as an introduced population." It does
# NOT filter on `seasonal`, because almost every mammal in this dataset is
# a year-round resident (seasonal=1), and filtering on it would risk
# silently dropping a migratory species' only range row for no real gain.
#
# TEST THIS ONCE YOU SEE IT IN THE APP: pick a widespread species and a
# range-restricted one you know well and check their IUCN polygon (purple,
# dotted outline) looks sensible next to the MDD one (green, dashed). If a
# range looks clearly wrong -- missing, or covering somewhere the species
# shouldn't be -- tell me which species and I'll adjust the filter above.
#
# NO NEW PACKAGES NEEDED -- same sf + dplyr as preprocess_mammal_species_ranges.R.

library(sf)
library(dplyr)

# ── Settings ─────────────────────────────────────────────────────────────
GPKG_PATH    <- "Data/Ranges/MAMMALS_IUCN/IUCN_ALL_spatial.gpkg"
LAYER_NAME   <- "IUCN_ALL_spatial"
OUT_RDS      <- "Data/RDS/mammal_species_iucn_ranges_simplified.rds"

# Same convention as preprocess_mammal_species_ranges.R -- degrees, not
# meters (this file is WGS84/lat-lon). 0.01 deg =~ 1.1 km at the equator.
SIMPLIFY_TOL <- 0.01

# Rows per batch. This file is much lighter per-row than the MDD one (no
# ~12.7 MB/species average), so a bigger batch than the MDD script's 25 is
# fine. Lower this if your machine struggles.
BATCH_SIZE   <- 100

sf::sf_use_s2(FALSE)   # matches the setting global.R / the other
                        # preprocessing scripts already use

# ── 1. Species list only -- no geometry pulled yet ──────────────────────
species_tbl <- sf::st_read(
  GPKG_PATH,
  query = sprintf(
    "SELECT DISTINCT sci_name FROM %s WHERE presence IN (1,2) AND origin IN (1,2)",
    LAYER_NAME
  ),
  quiet = TRUE
)
all_species <- sort(species_tbl$sci_name[!is.na(species_tbl$sci_name) &
                                            nzchar(trimws(species_tbl$sci_name))])

message(sprintf("Found %d species (after the presence/origin filter) in %s",
                length(all_species), GPKG_PATH))

# ── 2. Batched read + per-species union + simplify ──────────────────────
batches     <- split(all_species, ceiling(seq_along(all_species) / BATCH_SIZE))
result_list <- vector("list", length(batches))
failed      <- character(0)

for (i in seq_along(batches)) {
  batch_names <- batches[[i]]
  names_sql   <- paste0("'", gsub("'", "''", batch_names, fixed = TRUE), "'",
                        collapse = ", ")
  query <- sprintf(
    "SELECT sci_name, geom FROM %s WHERE presence IN (1,2) AND origin IN (1,2) AND sci_name IN (%s)",
    LAYER_NAME, names_sql
  )

  batch_sf <- tryCatch(
    sf::st_read(GPKG_PATH, query = query, quiet = TRUE),
    error = function(e) { message("  batch read failed: ", e$message); NULL }
  )

  if (is.null(batch_sf) || nrow(batch_sf) == 0) {
    failed <- c(failed, batch_names)
    next
  }

  # Which column actually holds the geometry -- read dynamically rather
  # than assuming "geom" (what the gpkg schema calls it), in case your sf/
  # GDAL version renames it on read. Avoids a silent wrong-column error.
  geom_col <- attr(batch_sf, "sf_column")

  # Collapse multi-row species (subspecies/disjunct populations) down to
  # one polygon each BEFORE simplifying -- simplifying first would waste
  # time simplifying rows that just get unioned away a moment later.
  batch_sf <- batch_sf |>
    sf::st_make_valid() |>
    dplyr::group_by(sci_name) |>
    dplyr::summarise(geometry = sf::st_union(.data[[geom_col]]), .groups = "drop") |>
    sf::st_make_valid() |>
    sf::st_simplify(dTolerance = SIMPLIFY_TOL, preserveTopology = TRUE) |>
    sf::st_make_valid()

  empty <- sf::st_is_empty(batch_sf)
  if (any(empty)) {
    failed <- c(failed, batch_sf$sci_name[empty])
    batch_sf <- batch_sf[!empty, ]
  }

  result_list[[i]] <- batch_sf
  message(sprintf("  batch %d/%d done (%d species)", i, length(batches), nrow(batch_sf)))
}

iucn_ranges <- do.call(rbind, result_list[!sapply(result_list, is.null)])
sf::st_crs(iucn_ranges) <- 4326   # IUCN range files ship in WGS84; this
                                    # just makes it explicit, no reprojection happens

# ── 3. Save + sanity check ───────────────────────────────────────────────
dir.create(dirname(OUT_RDS), showWarnings = FALSE, recursive = TRUE)
saveRDS(iucn_ranges, OUT_RDS)

message(sprintf(
  "\nSaved %d species to %s  (%.1f MB)",
  nrow(iucn_ranges), OUT_RDS, file.size(OUT_RDS) / 1e6
))

if (length(failed) > 0) {
  message(sprintf(
    "\n%d species had no usable geometry after processing (shown below) --",
    length(failed)
  ))
  message("these will just show 'no IUCN range available' in the app, not a crash:")
  print(failed)
}

message(
  "\nFor reference: the app's 815-species universe is in mam_species_master",
  " (built by global_mammals.R) -- it's normal and expected for this IUCN",
  " file to NOT cover all 815 (IUCN's own taxonomy doesn't map 1:1 onto",
  " MDD's), so don't be alarmed if nrow(iucn_ranges) above is noticeably",
  " less than 815."
)
