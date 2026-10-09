# preprocess_mammal_aoh_ranges.R
#
# ONE-TIME (or occasional) STEP -- run this yourself in RStudio on your own
# machine, same rule as the other two preprocessing scripts in this
# folder: don't run this over a remote connection. Reading ~800 individual
# raster files one at a time over a slow network link would take a very
# long time for no benefit.
#
# WHAT THIS IS: AOH = "Area of Habitat" (Lumbierres et al. 2022) -- a
# refinement of a species' range map that ALSO excludes any part of that
# range sitting at the wrong elevation or outside the species' known
# habitat type (forest / open / wetland / etc, from a global land-cover
# layer). It's a tighter, more realistic footprint than a plain range
# polygon -- useful to show side by side with the MDD range already in
# the app, so a donor or reviewer can see the difference between "could
# theoretically be here" (range) and "actually has suitable habitat here"
# (AOH). aoh_measured_areas.csv (already used elsewhere in the app, for
# the numeric "Measured AOH" figure on the species card) is the NUMBER
# this produces for one species; this script produces the matching SHAPE.
#
# SOURCE DATA: individual per-species habitat-suitability RASTERS already
# on the NAS at:
#     Data/AOHs/Lumbierres_2022/Mammals/Mammals_<order>/<Genus>_<species>.tif
# (one .tif per species, named after the species, grouped into folders by
# taxonomic order -- e.g. Mammals_carnivora/Acinonyx_jubatus.tif). This is
# the FULL GLOBAL Lumbierres download; most of it is for species outside
# NCI's 815-species list and outside Latin America entirely, so this
# script only ever opens the files for species actually in
# mam_species_ranges_simplified.rds (the 815-species universe, with each
# species' taxonomic order already attached).
#
# COVERAGE WARNING, READ BEFORE RUNNING: aoh_measured_areas.csv lists
# roughly 650 species with a measured AOH value -- not all 815. That is
# the realistic ceiling on how many species this script can produce a
# polygon for. Expect somewhere around 150-170 "no raster file found"
# species in the message log below, and that is a CORRECT result, not a
# bug to go chasing -- those species simply weren't in Lumbierres' own
# global AOH run.
#
# WHAT THE RASTER CELLS MEAN -- A GUESS, PLEASE VERIFY: Lumbierres AOH
# rasters are typically a binary habitat mask: 1 (or any positive value)
# for "suitable habitat", NA for everything else. This script treats any
# cell that is NOT NA and NOT <= 0 as habitat. BEFORE trusting the output,
# open ONE of these .tif files directly in ArcGIS Pro (or QGIS) and check
# its value range -- if it's something else (e.g. a continuous 0-1
# suitability score where you'd want a threshold other than >0, or a
# 0/1 encoding where 0 is a real "not habitat" value rather than NA), tell
# me the actual value range you see and I'll adjust the one line marked
# below (the only place this assumption is used).
#
# NEW PACKAGE NEEDED: `terra` (for reading and polygonizing rasters).
# Install once with install.packages("terra") if you don't already have
# it -- R will tell you plainly if it's missing when you try to run this.

library(terra)
library(sf)
library(dplyr)

# ── Settings ─────────────────────────────────────────────────────────────
AOH_ROOT     <- "Data/AOHs/Lumbierres_2022/Mammals"

# Reuses the already-built MDD range file purely to get the 815-species
# list and each species' taxonomic order (needed to find the right
# Mammals_<order> subfolder) -- no MDD geometry is touched by this script.
SPECIES_RDS  <- "Data/RDS/mammal_species_ranges_simplified.rds"

OUT_RDS      <- "Data/RDS/mammal_species_aoh_simplified.rds"

# Same convention as the other two preprocessing scripts -- degrees, not
# meters (everything in this app is WGS84/lat-lon).
SIMPLIFY_TOL <- 0.01

sf::sf_use_s2(FALSE)

# ── 1. Species list + the file path each one's raster SHOULD be at ────────
if (!file.exists(SPECIES_RDS)) {
  stop(
    "Couldn't find ", SPECIES_RDS, " -- run preprocess_mammal_species_ranges.R ",
    "first (even though this script doesn't use its geometry, it needs the ",
    "species/order list that file carries)."
  )
}

mdd_ranges <- readRDS(SPECIES_RDS)

species_df <- mdd_ranges |>
  sf::st_drop_geometry() |>
  dplyr::distinct(sci_name, order) |>
  dplyr::mutate(
    aoh_name  = gsub(" ", "_", sci_name, fixed = TRUE),
    order_dir = paste0("Mammals_", tolower(order)),
    tif_path  = file.path(AOH_ROOT, order_dir, paste0(aoh_name, ".tif"))
  )

message(sprintf("Checking %d species for an AOH raster file...", nrow(species_df)))

species_df$has_file <- file.exists(species_df$tif_path)
message(sprintf("  %d of %d have a raster file on disk (the rest is expected -- see the coverage warning at the top of this script)",
                sum(species_df$has_file), nrow(species_df)))

# ── 2. Polygonize each available raster, one at a time ────────────────────
# Done one file at a time (not batched like the SQL-based MDD/IUCN
# scripts) because each raster is its own separate file on disk -- there's
# no query to batch here, and keeping only one raster in memory at a time
# is the safest approach regardless of how much RAM your machine has.
result_list <- list()
failed      <- character(0)

todo <- species_df |> dplyr::filter(has_file)

for (i in seq_len(nrow(todo))) {
  row <- todo[i, ]

  poly <- tryCatch({
    r <- terra::rast(row$tif_path)

    # THE ASSUMPTION FLAGGED ABOVE, APPLIED HERE: anything <= 0 (or NA
    # already) is treated as "not habitat". Change this one line if you
    # confirm the rasters use a different encoding.
    r[r <= 0] <- NA

    p <- terra::as.polygons(r, dissolve = TRUE, na.rm = TRUE)
    if (is.null(p) || nrow(p) == 0) return(NULL)

    p_sf <- sf::st_as_sf(p) |>
      sf::st_make_valid() |>
      dplyr::summarise(geometry = sf::st_union(geometry)) |>  # one row, whole-habitat footprint
      sf::st_simplify(dTolerance = SIMPLIFY_TOL, preserveTopology = TRUE) |>
      sf::st_make_valid() |>
      sf::st_transform(4326)   # Lumbierres rasters aren't guaranteed to be
                                # in plain WGS84 -- this actually reprojects
                                # if needed, rather than just relabeling

    if (nrow(p_sf) == 0 || any(sf::st_is_empty(p_sf))) return(NULL)
    p_sf
  }, error = function(e) {
    message(sprintf("  %s: FAILED (%s)", row$sci_name, e$message))
    NULL
  })

  if (is.null(poly)) {
    failed <- c(failed, row$sci_name)
  } else {
    poly$sci_name <- row$sci_name
    result_list[[length(result_list) + 1]] <- poly
  }

  if (i %% 50 == 0) message(sprintf("  ...%d/%d processed", i, nrow(todo)))
}

aoh_ranges <- do.call(rbind, result_list) |>
  dplyr::select(sci_name, geometry)

# ── 3. Save + sanity check ─────────────────────────────────────────────────
dir.create(dirname(OUT_RDS), showWarnings = FALSE, recursive = TRUE)
saveRDS(aoh_ranges, OUT_RDS)

message(sprintf(
  "\nSaved %d species to %s  (%.1f MB)",
  nrow(aoh_ranges), OUT_RDS, file.size(OUT_RDS) / 1e6
))

no_file <- species_df |> dplyr::filter(!has_file) |> dplyr::pull(sci_name)
message(sprintf(
  "\n%d species had no AOH raster file at all (expected -- see the coverage warning at the top of this script).",
  length(no_file)
))

if (length(failed) > 0) {
  message(sprintf(
    "\n%d species HAD a raster file but it failed to polygonize -- worth a closer look:",
    length(failed)
  ))
  print(failed)
}
