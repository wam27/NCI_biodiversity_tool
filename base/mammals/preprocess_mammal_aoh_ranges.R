# preprocess_mammal_aoh_ranges.R
#
# ONE-TIME (or occasional) STEP -- run this yourself in RStudio on your own
# machine, same rule as the other two preprocessing scripts in this
# folder: don't run this over a remote connection.
#
# WHAT THIS IS: AOH = "Area of Habitat" (Lumbierres et al. 2022) -- a
# refinement of a species' range map that ALSO excludes any part of the
# range at the wrong elevation or outside the species' known habitat type
# (forest / open / wetland / etc). It is a tighter, more realistic
# footprint than a plain range polygon, and the app shows it side by side
# with the MDD and IUCN ranges so a reviewer or donor can see the
# difference between "could theoretically be here" (range) and "actually
# has suitable habitat here" (AOH). aoh_measured_areas.csv (used elsewhere
# in the app for the numeric "Measured AOH" figure) is the NUMBER this
# produces for one species; this script produces the matching SHAPE.
#
# WHICH SPECIES, AND HOW MUCH OF EACH: the species list is the 815 mammals
# in mammal_species_ranges_simplified.rds (NCI's own protected-area
# universe); 633 of them have an AOH raster on disk. For each one, the
# script processes that species' WHOLE raster -- its entire range, even the
# parts outside NCI's five countries -- because the MDD and IUCN layers in
# the app also show the whole range, and the three should be comparable.
# (If you ever want the AOH layer clipped to the NCI region only, that is a
# deliberate design change, not a bug fix -- ask me and we'll discuss.)
#
# SOURCE DATA: one habitat raster per species, already on the NAS at
#     Data/AOHs/Lumbierres_2022/Mammals/Mammals_<order>/<Genus>_<species>.tif
# (the FULL GLOBAL Lumbierres download; this script only opens the
# files of species in our list).
#
# ─────────────────────────────────────────────────────────────────────────
# HISTORY OF THIS SCRIPT'S SPEED -- why it looks the way it does:
#   v1  polygonized every raster at its native ~100 m resolution, then ran
#       a redundant st_union() -> "taking days".
#   v2  coarsened each raster to ~1 km cells first (TARGET_CELL_M) and
#       capped the cell count before polygonizing (MAX_CELLS). That fixed
#       the runaway species (a continental-scale species went from "hours"
#       to ~10 min). Your v2 timings then showed the remaining cost is
#       almost perfectly proportional to the raster's NATIVE cell count
#       (~2 minutes per billion cells): the time was going into repeated
#       full passes over billions of cells, not into polygonizing.
#   v3  (this version)
#       - ONE pass over the big raster instead of ~5: the raster is
#         aggregated FIRST (terra's fast built-in max), and only then are
#         the "<= 0 means no habitat" and "set to 1" steps applied -- on
#         the small aggregated raster. The result is identical (a coarse
#         cell is habitat if ANY fine cell inside it was habitat).
#       - CHECKPOINTING: progress is saved every REPORT_EVERY species, and
#         re-running the script automatically RESUMES where it stopped. A
#         crash, a laptop sleep, or a Stop-button press no longer costs the
#         whole run.
#       - Smallest rasters first, and the time estimate now works from
#         cells remaining (not species remaining), so it is far more honest.
#       - The per-species work now lives in a function, so temporary raster
#         memory is released after every species, and the end-of-script
#         bind step can't trip over differing column names between species.
#
# RESUMING / STARTING OVER: if a checkpoint file exists
# (Data/RDS/mammal_species_aoh_checkpoint.rds) the script resumes from it.
# Delete that file to start from scratch -- do this if you change
# TARGET_CELL_M, MAX_CELLS or SIMPLIFY_TOL, so old and new results aren't
# mixed. The checkpoint is deleted automatically when the run finishes.
# ─────────────────────────────────────────────────────────────────────────
#
# WHAT THE RASTER CELLS MEAN -- A GUESS, PLEASE VERIFY: Lumbierres AOH
# rasters are typically a binary habitat mask: 1 (or any positive value)
# for "suitable habitat", NA or 0 for everything else. This script treats
# any cell that is NOT NA and NOT <= 0 as habitat. BEFORE trusting the
# output, open ONE of these .tif files in ArcGIS Pro (or QGIS) and check
# its value range -- if it is something else, tell me the actual values
# and I'll adjust the one line marked below.
#
# NEW PACKAGE NEEDED: `terra`. Install once with install.packages("terra")
# if you don't already have it.

library(terra)
library(sf)
library(dplyr)

# ── Settings ─────────────────────────────────────────────────────────────
AOH_ROOT       <- "Data/AOHs/Lumbierres_2022/Mammals"

# Reused ONLY to get the 815-species list and each species' taxonomic order
# (needed to find the right Mammals_<order> subfolder) -- no MDD geometry
# is touched by this script.
SPECIES_RDS    <- "Data/RDS/mammal_species_ranges_simplified.rds"

OUT_RDS        <- "Data/RDS/mammal_species_aoh_simplified.rds"
CHECKPOINT_RDS <- "Data/RDS/mammal_species_aoh_checkpoint.rds"

# Same convention as the other preprocessing scripts -- degrees, not meters
# (everything in this app is WGS84). 0.01 degrees is about 1.1 km.
SIMPLIFY_TOL   <- 0.01

# Target cell size (meters) each raster is coarsened to BEFORE polygonizing,
# roughly matching SIMPLIFY_TOL's ~1.1 km scale (finer detail is thrown away
# by st_simplify a few lines later anyway). Raise (e.g. 2000) for speed;
# lower (e.g. 500) only if shapes look too blocky in the app.
TARGET_CELL_M  <- 1000

# Hard cap on the number of cells going into the polygonizing step, on top
# of TARGET_CELL_M. Protects against continental-scale species.
MAX_CELLS      <- 2e6

# Any single species slower than this (seconds) gets an immediate named
# print, so we can see exactly which ones are the slow ones.
SLOW_SPECIES_SEC <- 30

# Print a progress line AND save a checkpoint every this-many species.
REPORT_EVERY   <- 10

sf::sf_use_s2(FALSE)
try(terra::terraOptions(progress = 0), silent = TRUE)  # hides terra's own
                                                        # "=====---|" bars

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
message(sprintf("  %d of %d have a raster file on disk (the rest is expected -- Lumbierres doesn't cover every species)",
                sum(species_df$has_file), nrow(species_df)))

# ── 2. Size up the workload (reads file HEADERS only -- no cell data) ─────
todo <- species_df |> dplyr::filter(has_file)

message("Reading raster headers to size up the workload (quick -- no cell data is loaded)...")
todo$ncell <- vapply(
  todo$tif_path,
  function(p) {
    tryCatch(as.numeric(terra::ncell(terra::rast(p))),
             error = function(e) NA_real_)
  },
  numeric(1),
  USE.NAMES = FALSE
)
todo$ncell[is.na(todo$ncell)] <- 0

# Smallest first: most species finish quickly, you get a trustworthy picture
# of progress early, and if you ever have to stop, the checkpoint already
# holds the bulk of the species.
todo <- todo |> dplyr::arrange(ncell)

total_gcells <- sum(todo$ncell) / 1e9
message(sprintf(
  "  %d rasters, %.1f billion native cells in total (largest single raster: %.1f billion).",
  nrow(todo), total_gcells, max(todo$ncell) / 1e9
))
message(sprintf(
  "  For scale: the previous version ran at roughly 120 s per billion cells, which would be ~%.1f hours. This version should be noticeably faster; the progress lines below will show the real speed.",
  total_gcells * 120 / 3600
))

# ── 3. The per-species work, as a function ────────────────────────────────
# Takes one raster path, returns list(poly = <1-row sf or NULL>, agg_fact = N).
# Being a function means every big temporary raster is released the moment
# it returns, and `return()` behaves normally.
polygonize_one <- function(tif_path, sci_name) {
  r <- terra::rast(tif_path)

  # How much to coarsen: whichever is larger of (a) what gets cells to
  # ~TARGET_CELL_M, computed from THIS file's own resolution and CRS (degrees
  # or meters), and (b) what keeps the total under MAX_CELLS.
  is_geo       <- terra::is.lonlat(r)
  native_res   <- terra::res(r)[1]
  native_res_m <- if (is_geo) native_res * 111320 else native_res
  agg_fact_res   <- max(1, round(TARGET_CELL_M / native_res_m))
  agg_fact_cells <- ceiling(sqrt(terra::ncell(r) / MAX_CELLS))
  agg_fact       <- max(agg_fact_res, agg_fact_cells)

  # THE ONE PASS OVER THE BIG RASTER. "max" with na.rm: a coarse cell keeps
  # the largest value found among its fine cells, so it is habitat if ANY
  # fine cell inside it was.
  if (agg_fact > 1) {
    r <- terra::aggregate(r, fact = agg_fact, fun = "max", na.rm = TRUE)
  }

  # Everything below now runs on the SMALL aggregated raster (<= ~MAX_CELLS).
  #
  # THE HABITAT-CELL ASSUMPTION FLAGGED IN THE HEADER, APPLIED HERE: anything
  # <= 0 (or NA already) is not habitat. Change this one line if you confirm
  # the rasters use a different encoding.
  r[r <= 0] <- NA
  # Collapse every surviving cell to the same value, so dissolve = TRUE
  # below hands back ONE merged polygon.
  r[!is.na(r)] <- 1

  p <- terra::as.polygons(r, dissolve = TRUE, na.rm = TRUE)
  if (is.null(p) || nrow(p) == 0) {
    return(list(poly = NULL, agg_fact = agg_fact))
  }

  # Keep ONLY the geometry (drops the raster-layer attribute column, whose
  # name differs from species to species and would break rbind later).
  g <- sf::st_geometry(sf::st_as_sf(p))
  g <- sf::st_make_valid(g)

  # Defensive fallback: should already be one row; union if it isn't.
  if (length(g) > 1) {
    g <- suppressWarnings(sf::st_union(g))
  }

  g <- g |>
    sf::st_simplify(dTolerance = SIMPLIFY_TOL, preserveTopology = TRUE) |>
    sf::st_make_valid() |>
    sf::st_transform(4326)   # actually reprojects if the raster isn't WGS84

  if (length(g) == 0 || any(sf::st_is_empty(g))) {
    return(list(poly = NULL, agg_fact = agg_fact))
  }

  list(
    poly     = sf::st_sf(sci_name = sci_name, geometry = g),
    agg_fact = agg_fact
  )
}

# ── 4. Resume from a checkpoint if one exists ─────────────────────────────
dir.create(dirname(OUT_RDS), showWarnings = FALSE, recursive = TRUE)

result_list <- list()
failed      <- character(0)

if (file.exists(CHECKPOINT_RDS)) {
  ck          <- readRDS(CHECKPOINT_RDS)
  result_list <- ck$result_list
  failed      <- ck$failed
  done_names  <- c(
    vapply(result_list, function(x) x$sci_name[1], character(1)),
    failed
  )
  todo <- todo |> dplyr::filter(!sci_name %in% done_names)
  message(sprintf(
    "RESUMING from %s: %d species already done, %d left. (Delete that file to start from scratch.)",
    CHECKPOINT_RDS, length(done_names), nrow(todo)
  ))
}

# ── 5. Main loop, one species at a time ───────────────────────────────────
t_start    <- proc.time()[["elapsed"]]
secs_done  <- 0
cells_done <- 0

for (i in seq_len(nrow(todo))) {
  row     <- todo[i, ]
  t_file0 <- proc.time()[["elapsed"]]

  res <- tryCatch(
    polygonize_one(row$tif_path, row$sci_name),
    error = function(e) {
      message(sprintf("  %s: FAILED (%s)", row$sci_name, conditionMessage(e)))
      NULL
    }
  )

  poly     <- if (is.null(res)) NULL else res$poly
  agg_used <- if (is.null(res)) NA_real_ else res$agg_fact

  t_this     <- proc.time()[["elapsed"]] - t_file0
  secs_done  <- secs_done + t_this
  cells_done <- cells_done + row$ncell

  if (t_this > SLOW_SPECIES_SEC) {
    message(sprintf(
      "  SLOW: %s took %.0fs (%.2f billion cells, coarsened by a factor of %s)",
      row$sci_name, t_this, row$ncell / 1e9, format(agg_used)
    ))
  }

  if (is.null(poly)) {
    failed <- c(failed, row$sci_name)
  } else {
    result_list[[length(result_list) + 1]] <- poly
  }

  # Release memory and delete terra's temporary files between species.
  invisible(gc(verbose = FALSE))
  suppressMessages(try(terra::tmpFiles(remove = TRUE), silent = TRUE))

  if (i %% REPORT_EVERY == 0 || i == nrow(todo)) {
    saveRDS(list(result_list = result_list, failed = failed), CHECKPOINT_RDS)

    rate_s_per_gcell <- secs_done / max(cells_done / 1e9, 1e-9)
    remaining_gcells <- if (i < nrow(todo)) {
      sum(todo$ncell[seq.int(i + 1, nrow(todo))]) / 1e9
    } else {
      0
    }
    eta_minutes <- rate_s_per_gcell * remaining_gcells / 60

    message(sprintf(
      "  ...%d/%d done (%.0f s per billion cells so far; ~%.0f min remaining; checkpoint saved)",
      i, nrow(todo), rate_s_per_gcell, eta_minutes
    ))
  }
}

# ── 6. Combine, save, report ──────────────────────────────────────────────
if (length(result_list) == 0) {
  stop("No species produced a polygon -- nothing to save. Check the messages above.")
}

aoh_ranges <- do.call(rbind, result_list) |>
  dplyr::select(sci_name, geometry)

elapsed_min <- (proc.time()[["elapsed"]] - t_start) / 60

saveRDS(aoh_ranges, OUT_RDS)
if (file.exists(CHECKPOINT_RDS)) file.remove(CHECKPOINT_RDS)

message(sprintf(
  "\nSaved %d species to %s  (%.1f MB; %.1f min in this session)",
  nrow(aoh_ranges), OUT_RDS, file.size(OUT_RDS) / 1e6, elapsed_min
))

no_file <- species_df |> dplyr::filter(!has_file) |> dplyr::pull(sci_name)
message(sprintf(
  "\n%d species had no AOH raster file at all (expected -- Lumbierres doesn't cover every species).",
  length(no_file)
))

if (length(failed) > 0) {
  message(sprintf(
    "\n%d species HAD a raster file but produced no polygon -- worth a closer look:",
    length(failed)
  ))
   print(failed)
}
