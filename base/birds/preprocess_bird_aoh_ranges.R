# preprocess_bird_aoh_ranges.R
#
# ONE-TIME (or occasional) STEP -- run this yourself in RStudio on your own
# machine (same rule as the mammal scripts: not over a remote connection).
# This one is LONG: plan for several hours. It saves its progress as it
# goes, so you can stop it and run it again later; it picks up where it left
# off (see "RESUMING" below).
#
# WHAT THIS DOES: builds the "AOH" layer of the bird Species Explorer.
# AOH = "Area of Habitat": the part of a species' range that also has the
# right habitat type and elevation. It is a tighter, more realistic footprint
# than the plain range map.
#
# WHICH AOH SOURCE EACH SPECIES GETS (your rule):
#     1. Huang et al. (2021) -- if a Huang AOH exists for the species.
#     2. Otherwise Lumbierres et al. (2022).
#     3. Otherwise no AOH (the app will say so for that species).
# The source used is saved with every species (column `aoh_source`), so the
# app can tell the reader "AOH source: Huang 2021" or "Lumbierres 2022".
# IMPORTANT FOR HONEST REPORTING: the two sources were produced with
# different methods, so a Huang shape and a Lumbierres shape are not
# strictly comparable species to species. Say that in the report.
#
# SPECIES LIST: the species in the bird IUCN-range file made by
# preprocess_bird_iucn_ranges.R (about 3,441 species) -- run that script
# FIRST. (It is also used to settle the few cases where two bird species
# share the same Huang short file name, see below.)
#
# SOURCE DATA (already on the NAS):
#   Huang   : Data/AOHs/Huang_2021/myapp/data/Polygons/Species AOH/
#             <Gen>_<epithet>_poly.shp  (vector polygons; the file name only
#             carries the first 3 letters of the genus, e.g. Aca_bairdi_poly)
#   Lumbierres: Data/AOHs/Lumbierres_2022/Birds/**/<Genus_species>.tif
#             (~100 m rasters). Migratory species come split into separate
#             rasters per season: <Genus_species>_B.tif (breeding),
#             _N.tif (non-breeding), _R.tif (resident). This script
#             polygonizes each season and merges them into one all-year AOH.
#
# SAME SPEED RECIPE AS THE MAMMAL v3 SCRIPT (it took 633 species in 198 min):
#   - raster is coarsened to ~1 km cells in ONE pass first, then polygonized;
#   - smallest rasters first, honest time estimate, progress every
#     REPORT_EVERY species;
#   - progress saved to a checkpoint file.
#
# RESUMING / STARTING OVER: if Data/RDS/bird_species_aoh_checkpoint.rds
# exists, the script resumes from it. Delete that file to start from scratch
# (do so if you change TARGET_CELL_M, MAX_CELLS or SIMPLIFY_TOL). It is
# deleted automatically when the run finishes.
#
# TRY IT FIRST: set TEST_N <- 15 below. The script then processes only 15
# Huang + 15 Lumbierres species and writes to a *_TEST.rds file, so you can
# check it works in a few minutes. Set TEST_N back to NULL for the real run.
#
# WHAT THE RASTER CELLS MEAN -- A GUESS, PLEASE VERIFY (same as for mammals):
# Lumbierres AOH rasters are treated as a binary mask: any cell that is not
# NA and not <= 0 counts as habitat. Open one bird .tif in ArcGIS Pro and
# check its values. If it is something else, tell Claude -- it is one line.
#
# NEW PACKAGE: `terra` (same as the mammal script). install.packages("terra")
# if needed.
#
# BEFORE YOU RUN: setwd("Z:/NCI_2026")

library(terra)
library(sf)
library(dplyr)

# ── Settings ─────────────────────────────────────────────────────────────
RANGES_RDS     <- "Data/RDS/bird_species_iucn_ranges_simplified.rds"
HUANG_ROOT     <- "Data/AOHs/Huang_2021/myapp/data/Polygons/Species AOH"
LUMB_ROOT      <- "Data/AOHs/Lumbierres_2022/Birds"

OUT_RDS        <- "Data/RDS/bird_species_aoh_simplified.rds"
CHECKPOINT_RDS <- "Data/RDS/bird_species_aoh_checkpoint.rds"
SOURCES_CSV    <- "Data/RDS/bird_species_aoh_sources.csv"

SIMPLIFY_TOL   <- 0.01   # degrees (~1.1 km), same as every other layer
TARGET_CELL_M  <- 1000   # Lumbierres rasters are coarsened to ~1 km first
MAX_CELLS      <- 2e6    # hard cap on cells going into polygonizing
SLOW_SPECIES_SEC <- 30   # print a named line for any species slower than this
REPORT_EVERY   <- 10     # progress line + checkpoint every N species

TEST_N         <- NULL   # e.g. 15 for a quick trial; NULL for the real run

sf::sf_use_s2(FALSE)
try(terra::terraOptions(progress = 0), silent = TRUE)

if (!is.null(TEST_N)) {
  OUT_RDS        <- sub("\\.rds$", "_TEST.rds", OUT_RDS)
  CHECKPOINT_RDS <- sub("\\.rds$", "_TEST.rds", CHECKPOINT_RDS)
  SOURCES_CSV    <- sub("\\.csv$", "_TEST.csv", SOURCES_CSV)
  message(sprintf("*** TEST MODE: only %d species per source; output goes to %s ***",
                  TEST_N, OUT_RDS))
}

# ── 1. Species universe ──────────────────────────────────────────────────
if (!file.exists(RANGES_RDS)) {
  stop("Couldn't find ", RANGES_RDS, " -- run preprocess_bird_iucn_ranges.R first, ",
       "and check you ran setwd(\"Z:/NCI_2026\").")
}
ranges   <- readRDS(RANGES_RDS)
universe <- sort(unique(ranges$sci_name))
message(sprintf("Species universe: %d species (from the bird IUCN range file).", length(universe)))

# ── 2. Index the Huang files and match them to species ───────────────────
# File name -> short key. "Aca_bairdi_poly.shp" -> "aca_bairdi".
huang_files <- list.files(HUANG_ROOT, pattern = "_poly\\.shp$",
                          recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
message(sprintf("Huang folder: %d species shapefiles found.", length(huang_files)))
if (length(huang_files) == 0) {
  warning("No Huang shapefiles found under ", HUANG_ROOT, " -- all species will fall back to Lumbierres.")
}
huang_df <- data.frame(
  path  = huang_files,
  short = tolower(sub("_poly\\.shp$", "", basename(huang_files), ignore.case = TRUE)),
  stringsAsFactors = FALSE
)
huang_df <- huang_df[!duplicated(huang_df$short), , drop = FALSE]

# Short key of each universe species: first 3 letters of genus + "_" + epithet.
short_key <- function(nm) {
  w <- strsplit(nm, " ", fixed = TRUE)
  vapply(w, function(x) {
    if (length(x) < 2) return(NA_character_)
    tolower(paste0(substr(x[1], 1, 3), "_", x[2]))
  }, character(1))
}
uni_df <- data.frame(sci_name = universe, short = short_key(universe),
                     stringsAsFactors = FALSE)

# ── 3. Huang vector -> one simplified WGS84 polygon ──────────────────────
huang_one <- function(shp_path, sci_name) {
  v <- sf::st_read(shp_path, quiet = TRUE)
  if (nrow(v) == 0) return(list(poly = NULL, agg_fact = NA_real_))
  g <- sf::st_zm(sf::st_geometry(v), drop = TRUE, what = "ZM")
  if (is.na(sf::st_crs(g))) stop("shapefile has no coordinate system")
  g <- sf::st_make_valid(g)
  g <- suppressWarnings(sf::st_union(g))                 # one merged shape
  g <- sf::st_transform(g, 4326)                         # to WGS84 first,
  g <- g |>                                              # then simplify in
    sf::st_simplify(dTolerance = SIMPLIFY_TOL,           # degrees (as always)
                    preserveTopology = TRUE) |>
    sf::st_make_valid()
  if (length(g) == 0 || any(sf::st_is_empty(g))) {
    return(list(poly = NULL, agg_fact = NA_real_))
  }
  list(poly = sf::st_sf(sci_name = sci_name, aoh_source = "Huang", geometry = g),
       agg_fact = NA_real_)
}

# A few Huang file names fit TWO bird species (same first-3-letters genus +
# epithet, e.g. Hel_gularis). Decide by which species' IUCN range overlaps
# the Huang shape most. Equal-area projection so areas are fair.
pick_by_overlap <- function(shp_path, candidates) {
  h <- huang_one(shp_path, "tmp")$poly
  if (is.null(h)) return(NA_character_)
  h_ea  <- sf::st_transform(sf::st_geometry(h), 6933)
  score <- vapply(candidates, function(cn) {
    r <- ranges[ranges$sci_name == cn, ]
    if (nrow(r) == 0) return(0)
    r_ea <- sf::st_transform(sf::st_geometry(r), 6933)
    tryCatch({
      inter <- suppressWarnings(sf::st_intersection(sf::st_make_valid(h_ea),
                                                    sf::st_make_valid(r_ea)))
      if (length(inter) == 0) 0 else as.numeric(sum(sf::st_area(inter)))
    }, error = function(e) 0)
  }, numeric(1))
  if (max(score) <= 0) NA_character_ else candidates[which.max(score)]
}

huang_jobs <- list()
n_ambiguous <- 0
for (k in seq_len(nrow(huang_df))) {
  cand <- uni_df$sci_name[!is.na(uni_df$short) & uni_df$short == huang_df$short[k]]
  if (length(cand) == 0) next                         # Huang species outside our list
  if (length(cand) > 1) {                             # shared short name
    n_ambiguous <- n_ambiguous + 1
    cand <- pick_by_overlap(huang_df$path[k], cand)
    if (is.na(cand)) {
      message(sprintf("  Huang file %s fits several species and could not be settled by range overlap -> skipped (those species fall back to Lumbierres).",
                      basename(huang_df$path[k])))
      next
    }
    message(sprintf("  Huang file %s fits several species -> assigned to %s (largest range overlap).",
                    basename(huang_df$path[k]), cand))
  }
  huang_jobs[[length(huang_jobs) + 1]] <- list(sci_name = cand,
                                               path = huang_df$path[k])
}
huang_jobs <- dplyr::tibble(
  sci_name = vapply(huang_jobs, function(x) x$sci_name, character(1)),
  source   = rep("Huang", length(huang_jobs)),
  work     = vapply(huang_jobs, function(x) file.size(x$path) / 1e6, numeric(1)),  # MB, a size proxy
  files    = lapply(huang_jobs, function(x) x$path)
)
message(sprintf("Huang AOH matched to %d of the %d universe species.",
                nrow(huang_jobs), length(universe)))

# ── 4. Index the Lumbierres rasters and match them to species ────────────
lumb_files <- list.files(LUMB_ROOT, pattern = "\\.tif$", recursive = TRUE,
                         full.names = TRUE, ignore.case = TRUE)
message(sprintf("Lumbierres bird folder: %d .tif files found.", length(lumb_files)))

base  <- tools::file_path_sans_ext(basename(lumb_files))
parts <- strsplit(base, "_", fixed = TRUE)
lumb_df <- data.frame(
  path    = lumb_files,
  species = vapply(parts, function(x) if (length(x) >= 2) paste(x[1], x[2]) else NA_character_, character(1)),
  season  = vapply(parts, function(x) {
    if (length(x) == 2) "" else if (length(x) == 3 && x[3] %in% c("B", "N", "R")) x[3] else NA_character_
  }, character(1)),
  stringsAsFactors = FALSE
)
n_unparsed <- sum(is.na(lumb_df$species) | is.na(lumb_df$season))
if (n_unparsed > 0) {
  message(sprintf("  %d .tif files have an unexpected name pattern and are ignored (e.g. %s).",
                  n_unparsed, basename(lumb_df$path[is.na(lumb_df$species) | is.na(lumb_df$season)][1])))
}
lumb_df <- lumb_df[!is.na(lumb_df$species) & !is.na(lumb_df$season), , drop = FALSE]

# Match Lumbierres names to our universe (ignoring upper/lower case).
lumb_df$sci_name <- universe[match(tolower(lumb_df$species), tolower(universe))]
lumb_df <- lumb_df[!is.na(lumb_df$sci_name), , drop = FALSE]

# If a species has a single merged file (season ""), use only that one.
lumb_df <- lumb_df |>
  dplyr::group_by(sci_name) |>
  dplyr::filter(if (any(season == "")) season == "" else TRUE) |>
  dplyr::ungroup()

message(sprintf("Lumbierres rasters matched to %d of the %d universe species.",
                dplyr::n_distinct(lumb_df$sci_name), length(universe)))

message("Reading raster headers to size up the workload (quick -- no cell data is loaded)...")
lumb_df$ncell <- vapply(
  lumb_df$path,
  function(p) tryCatch(as.numeric(terra::ncell(terra::rast(p))), error = function(e) NA_real_),
  numeric(1), USE.NAMES = FALSE
)
lumb_df$ncell[is.na(lumb_df$ncell)] <- 0

lumb_jobs <- lumb_df |>
  dplyr::group_by(sci_name) |>
  dplyr::summarise(files = list(path), work = sum(ncell), .groups = "drop") |>
  dplyr::mutate(source = "Lumbierres") |>
  dplyr::arrange(work)

message(sprintf("  %.1f billion native cells in total (largest species: %.1f billion).",
                sum(lumb_jobs$work) / 1e9, max(lumb_jobs$work) / 1e9))
message(sprintf("  For scale: the mammal run went at ~16 s per billion cells. Upper bound here (if every Lumbierres species were needed): ~%.1f hours. Species that have a Huang AOH are skipped, so the real run is shorter.",
                sum(lumb_jobs$work) / 1e9 * 16 / 3600))

# ── 5. Lumbierres raster -> simplified polygon (one raster) ──────────────
raster_to_geom <- function(tif_path) {
  r <- terra::rast(tif_path)
  is_geo       <- terra::is.lonlat(r)
  native_res   <- terra::res(r)[1]
  native_res_m <- if (is_geo) native_res * 111320 else native_res
  agg_fact <- max(max(1, round(TARGET_CELL_M / native_res_m)),
                  ceiling(sqrt(terra::ncell(r) / MAX_CELLS)))

  if (agg_fact > 1) {                       # the ONE pass over the big raster
    r <- terra::aggregate(r, fact = agg_fact, fun = "max", na.rm = TRUE)
  }
  r[r <= 0] <- NA          # <- habitat-encoding assumption (see header)
  r[!is.na(r)] <- 1

  p <- terra::as.polygons(r, dissolve = TRUE, na.rm = TRUE)
  if (is.null(p) || nrow(p) == 0) return(list(g = NULL, agg_fact = agg_fact))

  g <- sf::st_geometry(sf::st_as_sf(p)) |> sf::st_make_valid()
  if (length(g) > 1) g <- suppressWarnings(sf::st_union(g))
  g <- g |>
    sf::st_simplify(dTolerance = SIMPLIFY_TOL, preserveTopology = TRUE) |>
    sf::st_make_valid() |>
    sf::st_transform(4326)
  if (length(g) == 0 || any(sf::st_is_empty(g))) return(list(g = NULL, agg_fact = agg_fact))
  list(g = g, agg_fact = agg_fact)
}

# One species = 1 file (resident/non-migratory) or up to 3 (B/N/R) merged.
lumb_one <- function(tif_paths, sci_name) {
  geoms <- list()
  agg   <- NA_real_
  for (p in tif_paths) {
    out <- raster_to_geom(p)
    agg <- max(agg, out$agg_fact, na.rm = TRUE)
    if (!is.null(out$g)) geoms[[length(geoms) + 1]] <- out$g
  }
  if (length(geoms) == 0) return(list(poly = NULL, agg_fact = agg))
  g <- if (length(geoms) == 1) geoms[[1]] else
    suppressWarnings(sf::st_union(sf::st_make_valid(do.call(c, geoms))))
  g <- sf::st_make_valid(g)
  if (length(g) == 0 || any(sf::st_is_empty(g))) return(list(poly = NULL, agg_fact = agg))
  list(poly = sf::st_sf(sci_name = sci_name, aoh_source = "Lumbierres", geometry = g),
       agg_fact = agg)
}

# ── 6. State: resume from a checkpoint if there is one ───────────────────
dir.create(dirname(OUT_RDS), showWarnings = FALSE, recursive = TRUE)

st <- list(results = list(), failed = character(0))
if (file.exists(CHECKPOINT_RDS)) {
  st <- readRDS(CHECKPOINT_RDS)
  message(sprintf("RESUMING from %s: %d species already done, %d failed attempts recorded. (Delete that file to start from scratch.)",
                  CHECKPOINT_RDS, length(st$results), length(st$failed)))
}
job_key <- function(sci, src) paste(sci, src, sep = "|")
done_keys <- function(st) {
  c(vapply(st$results, function(x) job_key(x$sci_name[1], x$aoh_source[1]), character(1)),
    st$failed)
}

# ── 7. Generic loop (used for Huang, then for Lumbierres) ────────────────
run_phase <- function(jobs, worker, st, label, work_label, work_div) {
  if (nrow(jobs) == 0) {
    message(sprintf("[%s] nothing to do.", label))
    return(st)
  }
  message(sprintf("\n[%s] %d species to process...", label, nrow(jobs)))
  secs_done <- 0
  work_done <- 0
  for (i in seq_len(nrow(jobs))) {
    row <- jobs[i, ]
    t0  <- proc.time()[["elapsed"]]
    res <- tryCatch(
      worker(row$files[[1]], row$sci_name),
      error = function(e) {
        message(sprintf("  %s: FAILED (%s)", row$sci_name, conditionMessage(e)))
        NULL
      }
    )
    poly <- if (is.null(res)) NULL else res$poly
    t_this    <- proc.time()[["elapsed"]] - t0
    secs_done <- secs_done + t_this
    work_done <- work_done + row$work

    if (t_this > SLOW_SPECIES_SEC) {
      message(sprintf("  SLOW: %s took %.0fs (%.2f %s)", row$sci_name, t_this,
                      row$work / work_div, work_label))
    }
    if (is.null(poly)) {
      st$failed <- c(st$failed, job_key(row$sci_name, row$source))
    } else {
      st$results[[length(st$results) + 1]] <- poly
    }

    invisible(gc(verbose = FALSE))
    suppressMessages(try(terra::tmpFiles(remove = TRUE), silent = TRUE))

    if (i %% REPORT_EVERY == 0 || i == nrow(jobs)) {
      saveRDS(st, CHECKPOINT_RDS)
      rate <- secs_done / max(work_done / work_div, 1e-9)
      rem  <- if (i < nrow(jobs)) sum(jobs$work[seq.int(i + 1, nrow(jobs))]) / work_div else 0
      message(sprintf("  ...%d/%d done (%.1f s per %s so far; ~%.0f min remaining; checkpoint saved)",
                      i, nrow(jobs), rate, work_label, rate * rem / 60))
    }
  }
  st
}

t_start <- proc.time()[["elapsed"]]

# ── 8. Phase A: Huang (fast, vector) ─────────────────────────────────────
huang_todo <- huang_jobs |>
  dplyr::filter(!job_key(sci_name, source) %in% done_keys(st)) |>
  dplyr::arrange(work)
if (!is.null(TEST_N)) huang_todo <- head(huang_todo, TEST_N)
st <- run_phase(huang_todo,
                function(files, sci) huang_one(files[[1]], sci),
                st, "Huang", "MB of shapefile", 1)

# ── 9. Phase B: Lumbierres, only for species WITHOUT a Huang result ──────
have_huang <- vapply(st$results, function(x) x$aoh_source[1] == "Huang", logical(1))
huang_ok   <- if (length(have_huang)) vapply(st$results[have_huang], function(x) x$sci_name[1], character(1)) else character(0)

lumb_todo <- lumb_jobs |>
  dplyr::filter(!sci_name %in% huang_ok,
                !job_key(sci_name, source) %in% done_keys(st)) |>
  dplyr::arrange(work)
if (!is.null(TEST_N)) lumb_todo <- head(lumb_todo, TEST_N)
st <- run_phase(lumb_todo,
                function(files, sci) lumb_one(files, sci),
                st, "Lumbierres", "billion cells", 1e9)

# ── 10. Combine, save, report ────────────────────────────────────────────
if (length(st$results) == 0) stop("No species produced a polygon -- nothing to save. Check the messages above.")

aoh <- do.call(rbind, st$results) |>
  dplyr::select(sci_name, aoh_source, geometry)
aoh <- aoh[!duplicated(aoh$sci_name), ]          # safety: one row per species

saveRDS(aoh, OUT_RDS)

sources_tbl <- data.frame(sci_name = universe, stringsAsFactors = FALSE) |>
  dplyr::left_join(sf::st_drop_geometry(aoh), by = "sci_name") |>
  dplyr::mutate(aoh_source = ifelse(is.na(aoh_source), "none", aoh_source))
utils::write.csv(sources_tbl, SOURCES_CSV, row.names = FALSE)

if (file.exists(CHECKPOINT_RDS) && is.null(TEST_N)) file.remove(CHECKPOINT_RDS)

message(sprintf("\nSaved %d species to %s  (%.1f MB; %.1f min in this session)",
                nrow(aoh), OUT_RDS, file.size(OUT_RDS) / 1e6,
                (proc.time()[["elapsed"]] - t_start) / 60))
message("Species per AOH source:")
print(table(sources_tbl$aoh_source))
message("(Per-species source list saved to ", SOURCES_CSV, ")")

if (length(st$failed) > 0) {
  message(sprintf("\n%d attempts had a file but produced no polygon -- worth a closer look:",
                  length(st$failed)))
  print(st$failed)
}
