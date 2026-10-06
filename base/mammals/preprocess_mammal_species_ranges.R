# preprocess_mammal_species_ranges.R
#
# ONE-TIME (or occasional) STEP — run this yourself in RStudio on your own
# machine. Do not try to run this against the NAS through a remote
# connection; the source file is 10.3 GB and even a plain directory listing
# of its folder timed out for me over that link.
#
# WHAT IT DOES: Mammals_NCI_CA.gpkg already contains exactly the right 815
# species (NCI's own "pa"-layer mammal list — the gpkg's row count matches
# that layer's species count exactly, which is why I'm confident this is
# the right source and not some unrelated extract). The problem isn't WHICH
# species are in it — it's that each species' polygon is stored at full
# field-survey vertex density, averaging ~12.7 MB per species. A browser
# can't be handed that, and loading all 815 at once risks exhausting RAM on
# a normal workstation. This script:
#   1. Gets the species list without touching any geometry yet.
#   2. Reads species in small batches (25 at a time) — never all 815 at
#      once — so peak memory stays low regardless of your machine's RAM.
#   3. Simplifies each polygon (fewer vertices, same recognizable shape).
#   4. Writes ONE combined file with all 815 simplified species.
#
# NO NEW PACKAGES NEEDED — this uses only `sf` and `dplyr`, both of which
# your app already depends on. Nothing to install.

library(sf)
library(dplyr)

# ── Settings — the only two things you might want to change ────────────────
GPKG_PATH    <- "Data/Ranges/MAMMALS_MDD/Mammals_NCI_CA.gpkg"
LAYER_NAME   <- "Mammals_NCI_CA"
OUT_RDS      <- "Data/RDS/mammal_species_ranges_simplified.rds"

# SIMPLIFY_TOL is in degrees (this file is WGS84/lat-lon, not meters).
# 0.01 degrees ≈ 1.1 km at the equator — a reasonable starting point for a
# country/regional-scale web map. If the output file is still too big,
# raise this (e.g. 0.02). If shapes look too blocky once you see them in
# the app, lower it (e.g. 0.005). You WILL need to eyeball this once —
# there's no way I can pick the "correct" number without seeing the result.
SIMPLIFY_TOL <- 0.01

BATCH_SIZE   <- 25   # species per batch read — keeps peak memory low; no need to change this

sf::sf_use_s2(FALSE)   # matches the setting global.R already uses

# ── 1. Species list only — no geometry pulled yet ───────────────────────────
species_tbl  <- sf::st_read(
  GPKG_PATH,
  query = sprintf("SELECT DISTINCT sciname FROM %s", LAYER_NAME),
  quiet = TRUE
)
all_species <- sort(species_tbl$sciname[!is.na(species_tbl$sciname) &
                                          nzchar(trimws(species_tbl$sciname))])

message(sprintf("Found %d species in %s", length(all_species), GPKG_PATH))

# ── 2. Batched read + simplify ───────────────────────────────────────────────
batches     <- split(all_species, ceiling(seq_along(all_species) / BATCH_SIZE))
result_list <- vector("list", length(batches))
failed      <- character(0)

for (i in seq_along(batches)) {
  batch_names <- batches[[i]]
  names_sql   <- paste0("'", gsub("'", "''", batch_names, fixed = TRUE), "'",
                        collapse = ", ")
  query <- sprintf("SELECT * FROM %s WHERE sciname IN (%s)", LAYER_NAME, names_sql)

  batch_sf <- tryCatch(
    sf::st_read(GPKG_PATH, query = query, quiet = TRUE),
    error = function(e) { message("  batch read failed: ", e$message); NULL }
  )

  if (is.null(batch_sf) || nrow(batch_sf) == 0) {
    failed <- c(failed, batch_names)
    next
  }

  batch_sf <- batch_sf |>
    sf::st_make_valid() |>
    sf::st_simplify(dTolerance = SIMPLIFY_TOL, preserveTopology = TRUE) |>
    sf::st_make_valid()   # re-check validity -- simplifying can occasionally
                          # create a tiny self-intersection; this fixes it

  # Drop any species that simplified away to nothing (rare, but possible for
  # a very small/sliver range at a coarse tolerance) rather than letting an
  # empty geometry through silently.
  empty <- sf::st_is_empty(batch_sf)
  if (any(empty)) {
    failed <- c(failed, batch_sf$sciname[empty])
    batch_sf <- batch_sf[!empty, ]
  }

  result_list[[i]] <- batch_sf
  message(sprintf("  batch %d/%d done (%d species)", i, length(batches), nrow(batch_sf)))
}

mammal_ranges <- do.call(rbind, result_list[!sapply(result_list, is.null)]) |>
  dplyr::rename(sci_name = sciname) |>
  dplyr::select(sci_name, order, family, author, year)   # geometry column is
                                                          # kept automatically

sf::st_crs(mammal_ranges) <- 4326   # already WGS84 in the source; this just
                                    # makes it explicit, no reprojection happens

# ── 3. Save + sanity check ───────────────────────────────────────────────────
dir.create(dirname(OUT_RDS), showWarnings = FALSE, recursive = TRUE)
saveRDS(mammal_ranges, OUT_RDS)

message(sprintf(
  "\nSaved %d species to %s  (%.1f MB)",
  nrow(mammal_ranges), OUT_RDS, file.size(OUT_RDS) / 1e6
))

if (length(failed) > 0) {
  message(sprintf(
    "\n%d species had no usable geometry after processing (shown below). ",
    length(failed)
  ))
  message("These will just show 'no range map available' in the app -- not a crash:")
  print(failed)
}

if (nrow(mammal_ranges) != 815) {
  warning(sprintf(
    "Expected 815 species (the pa-layer count) but got %d -- check the",
    " 'failed' list above before trusting this output.", nrow(mammal_ranges)
  ))
}
