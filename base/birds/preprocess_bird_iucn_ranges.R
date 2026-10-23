# preprocess_bird_iucn_ranges.R
#
# ONE-TIME (or occasional) STEP -- run this yourself in RStudio on your own
# machine (same rule as the mammal preprocessing scripts: not over a remote
# connection). Expect roughly 20-60 minutes; it prints progress as it goes.
#
# WHAT THIS DOES: builds the "IUCN range" layer for the bird Species
# Explorer. For birds, the official range maps that the IUCN Red List uses
# come from BirdLife International / Handbook of the Birds of the World
# (HBW) -- IUCN itself does not publish a separate bird range file -- so
# "IUCN range" in the app means these BirdLife/HBW polygons. Your project
# already holds them as a GeoPackage cut down to the 3,441 species of the
# five NCI countries:
#     Data/Ranges/BIRDS_HBW_Birdlife/species/HBW_SPAT_MCEPB_ENM_3441.gpkg
# (the same 3,441-species universe as Birds_ENM_AOH_analysis.csv, so the
# range layer and the AOH layer line up species by species).
#
# FILTER (identical to the rule the NCI report itself used, section 11.1,
# so the map and the report's species counts agree):
#     presence = 1 (extant)   origin = 1 (native)   seasonal = 1, 2 or 3
#     (resident, breeding, non-breeding)
# Passage (4) and uncertain (5) seasons are left out. If your gpkg turns
# out to have been filtered already, this simply changes nothing.
#
# WHAT IT PRODUCES: one polygon per species -- the resident, breeding and
# non-breeding pieces merged ("all-year range") and simplified so the web
# map stays fast. Saved to:
#     Data/RDS/bird_species_iucn_ranges_simplified.rds
# IDEA FOR LATER (not done here): keep the seasons apart, so a migratory
# species could show a separate breeding and non-breeding range.
#
# NO NEW PACKAGES NEEDED -- sf + dplyr, same as the mammal scripts.
#
# BEFORE YOU RUN: set the working directory to the project root, e.g.
#     setwd("Z:/NCI_2026")

library(sf)
library(dplyr)

# ── Settings ─────────────────────────────────────────────────────────────
GPKG_PATH    <- "Data/Ranges/BIRDS_HBW_Birdlife/species/HBW_SPAT_MCEPB_ENM_3441.gpkg"
OUT_RDS      <- "Data/RDS/bird_species_iucn_ranges_simplified.rds"

# Same convention as the mammal scripts: degrees (0.01 is about 1.1 km).
SIMPLIFY_TOL <- 0.01

# Species read per batch. Bird polygons are heavier than the IUCN mammal
# ones; lower this (e.g. 40) if your machine struggles.
BATCH_SIZE   <- 100

sf::sf_use_s2(FALSE)   # matches global.R and the other preprocessing scripts

if (!file.exists(GPKG_PATH)) {
  stop("Couldn't find ", GPKG_PATH, ". Did you run setwd(\"Z:/NCI_2026\") first?")
}

# ── 0. Look at the file's structure first (so nothing is guessed) ─────────
layers     <- sf::st_layers(GPKG_PATH)
LAYER_NAME <- layers$name[1]
message(sprintf("GeoPackage layers found: %s  -> using '%s'",
                paste(layers$name, collapse = ", "), LAYER_NAME))

probe <- sf::st_read(
  GPKG_PATH,
  query = sprintf('SELECT * FROM "%s" LIMIT 1', LAYER_NAME),
  quiet = TRUE
)
nms      <- names(probe)
geom_col <- attr(probe, "sf_column")
message("Columns in the layer: ", paste(nms, collapse = ", "))

find_col <- function(candidates) {
  hit <- nms[tolower(nms) %in% candidates]
  if (length(hit) > 0) hit[1] else NA_character_
}
sci_col  <- find_col(c("sci_name", "sciname", "binomial", "scientific_name"))
pres_col <- find_col("presence")
orig_col <- find_col("origin")
seas_col <- find_col("seasonal")

if (is.na(sci_col)) {
  stop("Couldn't find a scientific-name column. Columns are: ",
       paste(nms, collapse = ", "), " -- tell Claude which one holds the species name.")
}
message(sprintf("  name column: %s | presence: %s | origin: %s | seasonal: %s",
                sci_col, pres_col, orig_col, seas_col))

# Helper: TRUE for rows that pass the presence / origin / seasonal filter.
# (Columns that don't exist are simply not applied.)
passes_filter <- function(df) {
  keep <- rep(TRUE, nrow(df))
  if (!is.na(pres_col)) keep <- keep & (suppressWarnings(as.integer(df[[pres_col]])) == 1)
  if (!is.na(orig_col)) keep <- keep & (suppressWarnings(as.integer(df[[orig_col]])) == 1)
  if (!is.na(seas_col)) {
    s <- suppressWarnings(as.integer(df[[seas_col]]))
    keep <- keep & (s %in% 1:3)
  }
  keep[is.na(keep)] <- FALSE
  keep
}

# ── 1. Species list (attributes only -- no geometry yet) ─────────────────
sel_cols <- c(sci_col, pres_col, orig_col, seas_col)
sel_cols <- sel_cols[!is.na(sel_cols)]
attrs <- sf::st_read(
  GPKG_PATH,
  query = sprintf('SELECT %s FROM "%s"',
                  paste0('"', sel_cols, '"', collapse = ", "), LAYER_NAME),
  quiet = TRUE
)
message(sprintf("The file has %d polygon rows in total.", nrow(attrs)))

ok_rows     <- passes_filter(attrs) & !is.na(attrs[[sci_col]]) & nzchar(trimws(attrs[[sci_col]]))
all_species <- sort(unique(attrs[[sci_col]][ok_rows]))
message(sprintf("%d polygon rows / %d species pass the presence-origin-seasonal filter.",
                sum(ok_rows), length(all_species)))

# ── 2. Batched read -> merge each species' pieces -> simplify ────────────
batches     <- split(all_species, ceiling(seq_along(all_species) / BATCH_SIZE))
result_list <- vector("list", length(batches))
failed      <- character(0)
t_start     <- proc.time()[["elapsed"]]

for (i in seq_along(batches)) {
  batch_names <- batches[[i]]
  names_sql   <- paste0("'", gsub("'", "''", batch_names, fixed = TRUE), "'",
                        collapse = ", ")
  cols_sql    <- paste0('"', c(sel_cols, geom_col), '"', collapse = ", ")
  query <- sprintf('SELECT %s FROM "%s" WHERE "%s" IN (%s)',
                   cols_sql, LAYER_NAME, sci_col, names_sql)

  batch_sf <- tryCatch(
    sf::st_read(GPKG_PATH, query = query, quiet = TRUE),
    error = function(e) { message("  batch read failed: ", e$message); NULL }
  )

  if (is.null(batch_sf) || nrow(batch_sf) == 0) {
    failed <- c(failed, batch_names)
    next
  }

  batch_sf <- batch_sf[passes_filter(batch_sf), ]
  if (nrow(batch_sf) == 0) {
    failed <- c(failed, batch_names)
    next
  }

  names(batch_sf)[names(batch_sf) == sci_col] <- "sci_name"
  gcol <- attr(batch_sf, "sf_column")

  # Merge each species' pieces BEFORE simplifying (simplifying first would
  # waste time on pieces that are merged away a moment later).
  batch_sf <- batch_sf |>
    sf::st_make_valid() |>
    dplyr::group_by(sci_name) |>
    dplyr::summarise(do_union = TRUE, .groups = "drop") |>
    sf::st_make_valid() |>
    sf::st_simplify(dTolerance = SIMPLIFY_TOL, preserveTopology = TRUE) |>
    sf::st_make_valid()

  empty <- sf::st_is_empty(batch_sf)
  if (any(empty)) {
    failed   <- c(failed, batch_sf$sci_name[empty])
    batch_sf <- batch_sf[!empty, ]
  }

  result_list[[i]] <- batch_sf

  elapsed_min <- (proc.time()[["elapsed"]] - t_start) / 60
  eta_min     <- elapsed_min / i * (length(batches) - i)
  message(sprintf("  batch %d/%d done (%d species)  [%.1f min elapsed, ~%.0f min remaining]",
                  i, length(batches), nrow(batch_sf), elapsed_min, eta_min))
}

bird_ranges <- do.call(rbind, result_list[!vapply(result_list, is.null, logical(1))])
sf::st_crs(bird_ranges) <- 4326   # BirdLife files are WGS84; makes it explicit

# ── 3. Save + report ─────────────────────────────────────────────────────
dir.create(dirname(OUT_RDS), showWarnings = FALSE, recursive = TRUE)
saveRDS(bird_ranges, OUT_RDS)

message(sprintf("\nSaved %d species to %s  (%.1f MB, %.1f min total)",
                nrow(bird_ranges), OUT_RDS, file.size(OUT_RDS) / 1e6,
                (proc.time()[["elapsed"]] - t_start) / 60))

if (length(failed) > 0) {
  message(sprintf("\n%d species ended with no usable range polygon (listed below).", length(failed)))
  message("In the app they will simply show 'no IUCN range available', not an error:")
  print(failed)
}

message("\nFor reference: Birds_ENM_AOH_analysis.csv lists 3,441 species. A few ",
        "dozen fewer here is normal if some species only have passage/uncertain ",
        "polygons; a big gap would be worth telling Claude about.")
