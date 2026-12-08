# spi_prep_aoh.R — OPTIONAL helper for computers with little memory (< 16 GB).
# Reads a large AOH file, stores each species' GLOBAL habitat area (R_km2) and
# keeps only the part of its map inside the five-country box. Works in chunks
# (CHUNK species per pass, each pass saved), so it can resume. When all chunks
# exist it writes <file>_spi_prep.rds, which spi_birds_mammals.R uses automatically.
suppressPackageStartupMessages({ library(sf) }); sf_use_s2(FALSE)
ROOT  <- Sys.getenv("NCI_ROOT", if (dir.exists("Data/RDS")) "." else "Z:/NCI_2026")
f     <- file.path(ROOT, "Data/RDS", Sys.getenv("AOH_FILE", "bird_species_aoh_simplified.rds"))
CHUNK <- as.integer(Sys.getenv("CHUNK", "400"))
PDIR  <- paste0(sub("\\.rds$", "", f), "_spi_parts"); dir.create(PDIR, showWarnings = FALSE)
BOX   <- st_as_sfc(st_bbox(c(xmin = -118.9, ymin = -23.4, xmax = -57.0, ymax = 33.2), crs = 4326))
x <- readRDS(f); n <- nrow(x); gcol <- attr(x, "sf_column")
starts <- seq(1, n, by = CHUNK)
todo <- starts[!file.exists(file.path(PDIR, sprintf("part_%05d.rds", starts)))]
for (s0 in todo[seq_len(min(length(todo), as.integer(Sys.getenv("MAX_PASSES", "999"))))]) {
  ids <- s0:min(n, s0 + CHUNK - 1); out <- vector("list", length(ids))
  for (k in seq_along(ids)) {
    i <- ids[k]; g <- st_geometry(x)[i]
    R <- sum(as.numeric(suppressWarnings(st_area(g)))) / 1e6           # global area (geodesic)
    keep <- NULL
    if (lengths(st_intersects(g, BOX)) > 0) {
      gc_ <- tryCatch(suppressWarnings(st_intersection(st_make_valid(g), BOX)), error = function(e) NULL)
      if (length(gc_) && !all(st_is_empty(gc_))) keep <- st_union(gc_)
    }
    if (!is.null(keep)) out[[k]] <- st_sf(sci_name = x$sci_name[i], R_km2 = R, geometry = keep)
  }
  part <- do.call(rbind, out[!vapply(out, is.null, logical(1))])
  saveRDS(part, file.path(PDIR, sprintf("part_%05d.rds", s0)))
  message(sprintf("%s  species %d-%d done (%d inside the box)", format(Sys.time(), "%H:%M"), min(ids), max(ids), if (is.null(part)) 0 else nrow(part)))
  rm(out, part); gc()
}
parts <- file.path(PDIR, sprintf("part_%05d.rds", starts))
if (all(file.exists(parts))) {
  res <- do.call(rbind, lapply(parts, readRDS))
  saveRDS(res, sub("\\.rds$", "_spi_prep.rds", f)); message("Saved ", nrow(res), " species to ", sub("\\.rds$", "_spi_prep.rds", f))
}
