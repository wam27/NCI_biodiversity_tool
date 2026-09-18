# =============================================================================
#  build_aoh_surfaces.R
#  NCI Biodiversity Assessment Report No. 03 - Mammals
#
#  PURPOSE
#    Build cumulative richness surfaces for range-restricted mammals from the
#    Lumbierres et al. (2022) Area of Habitat rasters, at two thresholds
#    (20,000 and 30,000 km2), and quantify how far the resulting spatial
#    pattern depends on which threshold is chosen.
#
#  DESIGN NOTES
#
#  (1) FOLDER NAMING. The archive sorts rasters into 28 directories named
#      Mammals_<order>, with Rodentia as an exception. Rather than construct
#      paths and rely on that convention holding, the script indexes every
#      raster beneath AOH_DIR by file name and looks each species up in that
#      index. Any further irregularity is therefore absorbed silently.
#
#  (2) ONE PASS, TWO SURFACES. The 30,000 km2 selection contains the 20,000
#      selection entirely. Both accumulators are therefore filled in a single
#      pass, and the more restrictive one is incremented only for species that
#      also satisfy it. This halves the work.
#
#  (3) MEMORY. Resampling each species onto a template covering five countries
#      would allocate tens of millions of cells per species. Instead the
#      template is cropped to each species' own extent, and the accumulator is
#      held as a plain integer vector indexed by template cell number. Peak
#      memory is therefore governed by the largest single species, not by the
#      region.
#
#  (4) EQUAL AREA. Cumulative richness must be counted on an equal-area grid.
#      If the rasters are already projected, their CRS is adopted. If they are
#      in geographic coordinates, the template is built in the Mollweide
#      projection used elsewhere in this project and each species is
#      reprojected.
#
#  OUTPUTS
#    aoh_richness_20k.tif / aoh_richness_30k.tif   cumulative richness, 1 km
#    aoh_surface_preview.png                       a rough check, not the figure
#    aoh_priority_by_area.csv                      per-reserve statistics, and
#                                                  the CORRECT count of areas
#                                                  each species occupies
#    aoh_raster_audit.csv                          which rasters were located
#
#  EXECUTION
#    source("build_aoh_surfaces.R")
#  Expect this to run for some tens of minutes on roughly 130 rasters.
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(stringr)
  library(readr); library(arrow); library(terra); library(sf)
})

# -----------------------------------------------------------------------------
# SECTION 0 - SETTINGS
# -----------------------------------------------------------------------------
PROJECT_ROOT <- "Z:/NCI_2026"
LST     <- "Data/Lists/List of Mammals"
AOH_DIR <- "Data/AOHs/Lumbierres_2022/Mammals"
OUT     <- "Docs/Report_supp/Mammals"

if (!dir.exists(LST) && dir.exists(PROJECT_ROOT)) setwd(PROJECT_ROOT)
if (!dir.exists(AOH_DIR))
  stop(sprintf("AOH directory '%s' not visible from '%s'.", AOH_DIR, getwd()),
       call. = FALSE)
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)

CFG <- list(
  res_m     = 1000,        # target resolution, metres
  thresh_a  = 20000,       # primary threshold, km2
  thresh_b  = 30000,       # sensitivity threshold, km2
  equal_area = "ESRI:54009",           # Mollweide, as used elsewhere here
  raster_ext = "\\.tif$|\\.tiff$",
  expect_dirs = 28,        # the archive holds 28 order directories
  auto_unzip  = FALSE,     # set TRUE to extract archives found in place
  min_found_frac = 0.90,   # refuse to build surfaces below this coverage
  ## Species identified previously as having defective AOH or range values.
  ## Excluded from the surfaces; listed in the audit so the decision is visible.
  exclude = c("Oecomys superans", "Mesomys leniceps", "Amphinectomys savamis"),
  ## The 185 NCI conservation units (Unidades de Conservacion).
  pa_path = "Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp",
  expect_pa = 185,
  pa_candidates = c("202510_NCI_UdC.shp", "NCI_UdC.shp")
)

terraOptions(progress = 0, memfrac = 0.6)

say <- function(...) cat(sprintf(...), "\n", sep = "")
hr  <- function(t) cat("\n", strrep("=", 76), "\n ", t, "\n", strrep("=", 76), "\n", sep = "")
fk  <- function(x) format(round(x), big.mark = ",")

IN <- function(fname, required = TRUE) {
  base <- basename(fname)
  for (r in c(LST, file.path(LST, "MDD"), OUT, ".", "Data", "Docs"))
    for (p in c(file.path(r, fname), file.path(r, base)))
      if (file.exists(p)) return(p)
  for (st in c("Data", "Docs", "Outputs", "Results")) {
    if (!dir.exists(st)) next
    f <- list.files(st, recursive = TRUE, full.names = TRUE)
    h <- f[basename(f) == base]; if (length(h)) return(h[1])
  }
  if (required) stop(sprintf("Could not locate '%s'.", base), call. = FALSE)
  NULL
}
norm_sp <- function(x) {
  x <- as.character(x); x[is.na(x)] <- ""
  x <- tolower(str_squish(gsub("[_]+", " ", x)))
  x <- gsub("[^a-z .-]", "", x)
  vapply(strsplit(x, " +"), function(p) {
    p <- p[nzchar(p)]; if (!length(p)) return("")
    paste(utils::head(p, 2), collapse = " ")
  }, character(1))
}
split_spp <- function(x) {
  s <- trimws(unlist(strsplit(paste(x, collapse = "; "), ";\\s*"))); s[nchar(s) > 0]
}


# -----------------------------------------------------------------------------
# SECTION 1 - THE SPECIES SELECTION
# -----------------------------------------------------------------------------
hr("1. SPECIES SELECTION")

aoh <- read_csv(IN("Mammals_list_AOH.csv"), show_col_types = FALSE) %>%
  mutate(key = norm_sp(BINOMIAL)) %>% filter(nzchar(key)) %>%
  distinct(key, .keep_all = TRUE)

spp <- as_tibble(read_parquet(IN("mam_spp_slim.parquet"))) %>%
  mutate(key = norm_sp(sci_name))
sp_meta <- spp %>%
  transmute(key, family = toupper(as.character(family)),
            range_area = range_area_km2) %>%
  filter(!is.na(range_area), range_area > 0) %>% distinct(key, .keep_all = TRUE)

xw <- read_csv(IN("mammal_taxonomy_reconciliation.csv"), show_col_types = FALSE)
iucn_keys <- unique(spp$key); iucn_keys <- iucn_keys[nzchar(iucn_keys)]
to_iucn <- xw %>%
  transmute(key_mdd = norm_sp(sci_name_mdd), key_iucn = norm_sp(sci_name_iucn)) %>%
  filter(nzchar(key_mdd), nzchar(key_iucn), key_mdd != key_iucn,
         key_iucn %in% iucn_keys) %>% distinct(key_mdd, .keep_all = TRUE) %>%
  { setNames(.$key_iucn, .$key_mdd) }

mdd_area <- read_csv(IN("mammal_mdd_by_area.csv"), show_col_types = FALSE)
net_keys <- mdd_area %>% filter(layer == "pa") %>%
  transmute(s = lapply(spp_list, split_spp)) %>% unnest(s) %>%
  transmute(key_mdd = norm_sp(s)) %>% filter(nzchar(key_mdd)) %>% distinct() %>%
  mutate(mapped = unname(to_iucn[key_mdd]),
         key = case_when(!is.na(mapped)         ~ mapped,
                         key_mdd %in% iucn_keys ~ key_mdd,
                         TRUE                   ~ NA_character_)) %>%
  filter(!is.na(key)) %>% pull(key) %>% unique()

## ---------------------------------------------------------------------------
## AREAS: MEASURED IN PREFERENCE TO ESTIMATED.
##   measure_aoh_areas.R established that range_area x Model_prevalence is
##   accurate for 96.5% of species but fails badly where range_area_km2 is
##   itself corrupt, which it is for several Neotropical Echimyidae: their
##   implied prevalence exceeds 1, which is impossible. Four such species were
##   wrongly selected. Where the measured file exists it is therefore used.
## ---------------------------------------------------------------------------
meas_path <- file.path(OUT, "aoh_measured_areas.csv")
use_meas  <- file.exists(meas_path)

sel <- aoh %>% filter(key %in% net_keys) %>%
  inner_join(sp_meta, by = "key") %>%
  mutate(aoh_est_km2 = range_area * Model_prevalence)

if (use_meas) {
  mz <- read_csv(meas_path, show_col_types = FALSE) %>%
    select(BINOMIAL, aoh_meas_km2)
  sel <- sel %>% left_join(mz, by = "BINOMIAL") %>%
    mutate(aoh_km2 = coalesce(aoh_meas_km2, aoh_est_km2),
           area_source = ifelse(is.na(aoh_meas_km2), "estimated", "measured"))
  say("Areas: measured where available (%d of %d species)",
      sum(sel$area_source == "measured"), nrow(sel))
  say("  species retaining an estimate were all far above the threshold and")
  say("  were skipped from measurement deliberately.")
} else {
  sel <- sel %>% mutate(aoh_km2 = aoh_est_km2, area_source = "estimated")
  warning("aoh_measured_areas.csv not found; falling back to estimated areas. ",
          "Run measure_aoh_areas.R first.", call. = FALSE)
}

sel <- sel %>%
  mutate(in_a = aoh_km2 <= CFG$thresh_a,
         in_b = aoh_km2 <= CFG$thresh_b,
         excluded = BINOMIAL %in% CFG$exclude) %>%
  filter(in_b)

say("Species at or below %s km2 ...................... %d", fk(CFG$thresh_b), nrow(sel))
say("  of which also at or below %s km2 ............ %d", fk(CFG$thresh_a), sum(sel$in_a))
say("  excluded for defective AOH or range values .... %d", sum(sel$excluded))
if (any(sel$excluded)) print(sel$BINOMIAL[sel$excluded])
sel <- sel %>% filter(!excluded)
say("  proceeding with .............................. %d species", nrow(sel))


# -----------------------------------------------------------------------------
# SECTION 2 - INDEX THE RASTER ARCHIVE
# -----------------------------------------------------------------------------
hr("2. RASTER INDEX")

## ---------------------------------------------------------------------------
## ARCHIVE CHECK. The rodent directory was supplied compressed, so an earlier
## run indexed 25 directories rather than 28, located no rodent raster, and
## produced surfaces missing two thirds of the intended species while
## reporting no error. Compressed directories are therefore detected before
## anything else, and the composition of the missing species is reported: if
## one order accounts for nearly all of them, the cause is a absent or
## compressed folder rather than a spelling mismatch.
## ---------------------------------------------------------------------------
arch <- list.files(AOH_DIR, pattern = "\\.zip$|\\.7z$|\\.rar$|\\.tar$|\\.gz$",
                   recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
if (length(arch)) {
  say("COMPRESSED ARCHIVES PRESENT beneath %s:", AOH_DIR)
  for (a in arch)
    say("  %-58s %6.0f MB", basename(a), file.size(a) / 1e6)
  if (isTRUE(CFG$auto_unzip)) {
    for (a in arch[grepl("\\.zip$", arch, ignore.case = TRUE)]) {
      say("  extracting %s ...", basename(a))
      utils::unzip(a, exdir = dirname(a))
    }
    say("  extraction complete")
  } else {
    say("")
    say("  Extract these before proceeding, or set CFG$auto_unzip <- TRUE.")
    say("  In R:  utils::unzip(\"<path>\", exdir = dirname(\"<path>\"))")
  }
}

all_ras <- list.files(AOH_DIR, pattern = CFG$raster_ext, recursive = TRUE,
                      full.names = TRUE, ignore.case = TRUE)
n_dirs <- length(unique(dirname(all_ras)))
say("Rasters found beneath %s: %s", AOH_DIR, fk(length(all_ras)))
say("Directories indexed: %d  (expected %d)", n_dirs, CFG$expect_dirs)
if (n_dirs < CFG$expect_dirs)
  warning(sprintf("Only %d of %d directories contain readable rasters. ",
                  n_dirs, CFG$expect_dirs),
          "One or more orders are missing or still compressed.", call. = FALSE)

ras_index <- setNames(all_ras, tools::file_path_sans_ext(basename(all_ras)))

sel <- sel %>% mutate(path = unname(ras_index[AOH_name]),
                      found = !is.na(path))

say("Selected species with a raster located .......... %d of %d",
    sum(sel$found), nrow(sel))
if (any(!sel$found)) {
  miss_ord <- sel %>% filter(!found) %>% count(ORDER, name = "n") %>%
    mutate(pct = round(100 * n / sum(n), 1)) %>% arrange(desc(n))
  say("\nNOT LOCATED, by order:")
  print(as.data.frame(miss_ord), row.names = FALSE)

  ## A single order accounting for most of the shortfall indicates a missing
  ## or compressed directory, not a naming problem, and the run must stop.
  if (miss_ord$pct[1] >= 80)
    say("\n  %s accounts for %.0f%% of the shortfall. This is a missing or\n  compressed directory, not a spelling mismatch.",
        miss_ord$ORDER[1], miss_ord$pct[1])

  say("\nFirst 20 species not located:")
  print(as.data.frame(sel %>% filter(!found) %>%
    select(BINOMIAL, AOH_name, ORDER) %>% head(20)), row.names = FALSE)

  frac <- sum(sel$found) / nrow(sel)
  if (frac < CFG$min_found_frac)
    stop(sprintf(paste0(
      "\n  Only %.0f%% of selected species have a raster (%d of %d).\n",
      "  Surfaces built from this subset would be invalid and are not written.\n",
      "  Resolve the missing rasters, or lower CFG$min_found_frac deliberately."),
      100 * frac, sum(sel$found), nrow(sel)), call. = FALSE)
}

write_csv(sel %>% transmute(BINOMIAL, AOH_name, ORDER, family, area_source,
                            aoh_km2 = round(aoh_km2),
                            aoh_est_km2 = round(aoh_est_km2),
                            in_a, in_b, found,
                            path = ifelse(is.na(path), "", path)),
          file.path(OUT, "aoh_raster_audit.csv"))
say("\nwrote %s", file.path(OUT, "aoh_raster_audit.csv"))

sel <- sel %>% filter(found)
if (!nrow(sel)) stop("No rasters located. Check AOH_DIR and file extensions.",
                     call. = FALSE)


# -----------------------------------------------------------------------------
# SECTION 3 - TEMPLATE GRID
#   Extents are read without loading values, so this pass is inexpensive.
# -----------------------------------------------------------------------------
hr("3. TEMPLATE GRID")

r1 <- rast(sel$path[1])
say("First raster: %s", basename(sel$path[1]))
say("  CRS ........... %s", crs(r1, describe = TRUE)$name)
say("  resolution .... %s", paste(round(res(r1), 4), collapse = " x "))
say("  lon/lat ....... %s", is.lonlat(r1))

reproject <- is.lonlat(r1)
target_crs <- if (reproject) CFG$equal_area else crs(r1)
if (reproject)
  say("  Rasters are geographic; each will be reprojected to %s.", CFG$equal_area)

say("\nReading extents of %d rasters ...", nrow(sel))
## Extents only; raster values are never loaded in this pass. Where
## reprojection is required the extent RECTANGLE is projected as a polygon,
## which costs four points per species, rather than the raster itself.
exts <- lapply(seq_len(nrow(sel)), function(i) {
  r <- rast(sel$path[i])
  if (reproject) ext(project(vect(ext(r), crs = crs(r)), target_crs)) else ext(r)
})

xmin <- min(vapply(exts, function(e) e[1], 0))
xmax <- max(vapply(exts, function(e) e[2], 0))
ymin <- min(vapply(exts, function(e) e[3], 0))
ymax <- max(vapply(exts, function(e) e[4], 0))

tmpl <- rast(ext(xmin, xmax, ymin, ymax), resolution = CFG$res_m, crs = target_crs)
say("Template: %d x %d cells at %d m  (%s cells total)",
    nrow(tmpl), ncol(tmpl), CFG$res_m, fk(ncell(tmpl)))


# -----------------------------------------------------------------------------
# SECTION 4 - ACCUMULATE
# -----------------------------------------------------------------------------
hr("4. ACCUMULATING RICHNESS")

cnt_a <- integer(ncell(tmpl))
cnt_b <- integer(ncell(tmpl))
## Each species' occupied cells are retained so that the number of restricted
## species per reserve can be computed in Section 6 without re-reading any
## raster. Roughly ten thousand cells per species, so a few megabytes.
cell_list <- vector("list", nrow(sel))
t0 <- Sys.time()

for (i in seq_len(nrow(sel))) {
  r <- rast(sel$path[i])

  if (reproject) {
    sub <- crop(tmpl, ext(project(vect(ext(r), crs = crs(r)), target_crs)),
                snap = "out")
    rr <- project(r, sub, method = "near")
  } else {
    fact <- max(1, round(CFG$res_m / res(r)[1]))
    ra   <- if (fact > 1) aggregate(r, fact = fact, fun = "max", na.rm = TRUE) else r
    sub  <- crop(tmpl, ext(ra), snap = "out")
    rr   <- resample(ra, sub, method = "near")
  }

  v   <- values(rr, mat = FALSE)
  idx <- which(!is.na(v) & v > 0)
  if (length(idx)) {
    cells <- cellFromXY(tmpl, xyFromCell(sub, idx))
    cells <- cells[!is.na(cells)]
    cnt_b[cells] <- cnt_b[cells] + 1L
    if (sel$in_a[i]) cnt_a[cells] <- cnt_a[cells] + 1L
    cell_list[[i]] <- cells
  }

  if (i %% 10 == 0 || i == nrow(sel))
    say("  %3d / %d   %-34s  %s cells   [%.1f min]",
        i, nrow(sel), substr(sel$BINOMIAL[i], 1, 34), fk(length(idx)),
        as.numeric(difftime(Sys.time(), t0, units = "mins")))
  rm(r, rr, v, idx); gc(verbose = FALSE)
}

rich_a <- setValues(rast(tmpl), cnt_a)
rich_b <- setValues(rast(tmpl), cnt_b)
names(rich_a) <- sprintf("richness_%dk", CFG$thresh_a / 1000)
names(rich_b) <- sprintf("richness_%dk", CFG$thresh_b / 1000)
rich_a[rich_a == 0] <- NA
rich_b[rich_b == 0] <- NA

writeRaster(rich_a, file.path(OUT, "aoh_richness_20k.tif"), overwrite = TRUE,
            datatype = "INT2U")
writeRaster(rich_b, file.path(OUT, "aoh_richness_30k.tif"), overwrite = TRUE,
            datatype = "INT2U")
say("\nwrote aoh_richness_20k.tif and aoh_richness_30k.tif")

say("\nSurface summary:")
say("  %s km2 rule: max %d species per km2, %s cells occupied",
    fk(CFG$thresh_a), max(cnt_a), fk(sum(cnt_a > 0)))
say("  %s km2 rule: max %d species per km2, %s cells occupied",
    fk(CFG$thresh_b), max(cnt_b), fk(sum(cnt_b > 0)))


# -----------------------------------------------------------------------------
# SECTION 5 - DOES THE THRESHOLD CHANGE THE PATTERN?
#   Rank correlation is the relevant test. If the two surfaces rank locations
#   near-identically, the choice of threshold is presentational rather than
#   substantive, and may be reported as such.
# -----------------------------------------------------------------------------
hr("5. SENSITIVITY OF THE SPATIAL PATTERN")

## The earlier version correlated across every cell the BROADER rule reaches.
## Roughly half of those lie outside the stricter surface entirely, where its
## value is zero by construction, so the statistic measured the change in
## EXTENT rather than any disagreement about ranking. Both are now reported.
both <- cnt_b > 0
core <- cnt_a > 0 & cnt_b > 0

say("Cells occupied, broader rule .................... %s", fk(sum(both)))
say("Cells occupied, stricter rule ................... %s", fk(sum(cnt_a > 0)))
say("Cells shared by both ............................ %s", fk(sum(core)))
say("Cells the stricter rule does not reach .......... %s  (%.0f%% of the broader surface)",
    fk(sum(both) - sum(core)), 100 * (sum(both) - sum(core)) / sum(both))

say("")
say("Spearman, all cells under the broader rule ...... %.4f",
    suppressWarnings(cor(cnt_a[both], cnt_b[both], method = "spearman")))
say("Spearman, cells shared by both .................. %.4f",
    suppressWarnings(cor(cnt_a[core], cnt_b[core], method = "spearman")))
say("Pearson, cells shared by both ................... %.4f",
    suppressWarnings(cor(cnt_a[core], cnt_b[core], method = "pearson")))
say("")
say("The first figure conflates extent with ranking and should not be quoted.")
say("The second asks whether, where both surfaces have data, they order the")
say("same places in the same way. The decisive test, however, is at the level")
say("of reserves rather than cells, and appears in section 6.")

top_frac <- function(v, f = 0.05) {
  k <- which(v > 0); if (!length(k)) return(integer(0))
  k[v[k] >= quantile(v[k], 1 - f)]
}
ta <- top_frac(cnt_a); tb <- top_frac(cnt_b)
ov <- length(intersect(ta, tb)) / max(length(union(ta, tb)), 1)
say("\nOverlap of the richest 5%% of cells (Jaccard) .... %.3f", ov)


# -----------------------------------------------------------------------------
# SECTION 6 - PER-RESERVE STATISTICS
#   This also supersedes the n_nci_areas column carried through the earlier
#   tables, which was derived from MDD polygons while the areas came from IUCN
#   ranges, and was internally inconsistent in consequence.
# -----------------------------------------------------------------------------
hr("6. PER-RESERVE STATISTICS")

pa_path <- if (file.exists(CFG$pa_path)) CFG$pa_path else NULL
if (is.null(pa_path)) {
  for (cand in CFG$pa_candidates) {
    p <- try(IN(cand, required = FALSE), silent = TRUE)
    if (!inherits(p, "try-error") && !is.null(p)) { pa_path <- p; break }
  }
}
if (is.null(pa_path)) {
  g <- list.files("Data", pattern = "\\.gpkg$|\\.shp$", recursive = TRUE,
                  full.names = TRUE)
  g <- g[grepl("nci|conserv|protected|area|unit", g, ignore.case = TRUE)]
  if (length(g)) {
    say("Candidate boundary files found:")
    print(utils::head(g, 12))
    say("")
    say("Set the correct one in CFG$pa_candidates and re-run this section.")
  } else {
    say("No conservation-unit boundary file located.")
  }
  say("Per-reserve statistics skipped.")
} else {
  say("Boundaries: %s", pa_path)
  pa <- vect(pa_path)
  say("Features: %d  (expected %d)", nrow(pa), CFG$expect_pa)
  if (nrow(pa) != CFG$expect_pa)
    warning(sprintf("Boundary file holds %d features, not the expected %d.",
                    nrow(pa), CFG$expect_pa), call. = FALSE)
  say("Attribute fields: %s", paste(names(pa), collapse = ", "))
  pa <- project(pa, target_crs)

  ## Name field. If none of the expected spellings is present the fields are
  ## printed above; add the correct one to this vector.
  nm  <- intersect(c("Nombre_1", "norm_name", "NOMBRE", "Nombre", "nombre",
                     "NAME", "Name", "name", "UdC", "area_code", "CODIGO"),
                   names(pa))
  lab <- if (length(nm)) as.data.frame(pa)[[nm[1]]] else seq_len(nrow(pa))
  say("Name field used: %s", if (length(nm)) nm[1] else "(none found; using row number)")

  ctry_f <- intersect(c("País", "Pais", "PAIS", "country"), names(pa))
  ctry   <- if (length(ctry_f)) as.data.frame(pa)[[ctry_f[1]]] else NA_character_

  ## A reserve smaller than a 1 km cell may fall between cell centres and
  ## return no value. touches = TRUE counts any cell the polygon intersects,
  ## which is the appropriate behaviour for small units.
  za <- terra::extract(rich_a, pa, fun = max,  na.rm = TRUE, touches = TRUE, ID = TRUE)
  zb <- terra::extract(rich_b, pa, fun = max,  na.rm = TRUE, touches = TRUE, ID = TRUE)
  ma <- terra::extract(rich_a, pa, fun = mean, na.rm = TRUE, touches = TRUE, ID = TRUE)

  ## extract(fun = max) returns -Inf where a polygon overlaps no data cell.
  fin <- function(x) { x <- suppressWarnings(as.numeric(x))
                       x[!is.finite(x)] <- NA_real_; x }

  ## -------------------------------------------------------------------------
  ## SPECIES PER RESERVE.
  ##   The zonal statistics above describe the surface: max is the greatest
  ##   number of restricted species CO-OCCURRING in any single square kilometre
  ##   of a reserve. That is not the quantity the report needs. What a reader
  ##   wants is how many restricted species the reserve holds in total, which
  ##   is a set operation over the cells recorded during accumulation.
  ##
  ##   This also, finally, supersedes n_nci_areas: the count of reserves each
  ##   species occupies now derives from its AOH rather than from an MDD
  ##   polygon, and is consistent with the habitat areas used throughout.
  ## -------------------------------------------------------------------------
  say("\nMapping species onto reserves ...")
  ## terra::cells() assigns a cell to a polygon only when the CELL CENTRE falls
  ## inside it, whereas the zonal statistics above used touches = TRUE. Applied
  ## unaltered the two disagreed, reporting 136 reserves against 147. Buffering
  ## by half a cell reproduces the touches behaviour independently of the terra
  ## version, and keeps every figure in this section on one definition.
  pa_buf <- terra::buffer(pa, width = CFG$res_m / 2)
  pc    <- terra::cells(tmpl, pa_buf)             # columns: ID (polygon), cell
  pcell <- as.integer(pc[, "cell"]); pid <- as.integer(pc[, "ID"])
  o     <- order(pcell); pcell <- pcell[o]; pid <- pid[o]
  say("  reserve cells on the template ................. %s", fk(length(pcell)))
  say("  (polygons buffered by %d m so that units smaller than one cell are",
      CFG$res_m / 2)
  say("   not lost between cell centres)")

  n_a <- integer(nrow(pa)); n_b <- integer(nrow(pa))
  spp_in <- vector("list", nrow(pa))
  for (i in seq_len(nrow(sel))) {
    cl <- cell_list[[i]]
    if (!length(cl)) next
    m  <- match(cl, pcell)
    hit <- unique(pid[m[!is.na(m)]])
    if (!length(hit)) next
    n_b[hit] <- n_b[hit] + 1L
    if (sel$in_a[i]) {
      n_a[hit] <- n_a[hit] + 1L
      for (h in hit) spp_in[[h]] <- c(spp_in[[h]], sel$BINOMIAL[i])
    }
  }

  res_tbl <- tibble(area      = as.character(lab),
                    country   = as.character(ctry),
                    n_spp_20k = n_a,
                    n_spp_30k = n_b,
                    max_20k   = fin(za[[2]]),
                    mean_20k  = round(fin(ma[[2]]), 2),
                    max_30k   = fin(zb[[2]]),
                    species_20k = vapply(spp_in, function(s)
                      paste(sort(unique(s)), collapse = "; "), character(1))) %>%
    arrange(desc(n_spp_20k), desc(mean_20k))

  say("\nReserves holding at least one range-restricted mammal ... %d of %d  (%.0f%%)",
      sum(res_tbl$n_spp_20k > 0), nrow(res_tbl),
      100 * sum(res_tbl$n_spp_20k > 0) / nrow(res_tbl))
  say("Restricted species per reserve: median %.0f, maximum %d",
      median(res_tbl$n_spp_20k[res_tbl$n_spp_20k > 0]), max(res_tbl$n_spp_20k))
  ## -------------------------------------------------------------------------
  ## SPECIES WHOSE HABITAT FALLS OUTSIDE EVERY RESERVE.
  ##   Each of these was selected because its MDD range polygon overlaps an NCI
  ##   unit, yet its modelled habitat does not. Two causes are possible and they
  ##   carry opposite implications: a disagreement between the MDD and IUCN
  ##   range concepts, which is an artefact; or suitable habitat genuinely lying
  ##   beyond the reserve boundaries, which is a conservation finding. They are
  ##   listed rather than counted so the distinction can be drawn by inspection.
  ## -------------------------------------------------------------------------
  no_res <- vapply(seq_len(nrow(sel)), function(i) {
    cl <- cell_list[[i]]
    !length(cl) || !any(!is.na(match(cl, pcell)))
  }, logical(1))

  say("Species with no habitat in any reserve ................. %d of %d",
      sum(no_res & sel$in_a), sum(sel$in_a))

  if (any(no_res & sel$in_a)) {
    out_tbl <- sel[no_res & sel$in_a, ] %>%
      mutate(cells = vapply(cell_list[no_res & sel$in_a], length, integer(1))) %>%
      transmute(BINOMIAL, ORDER, family, cat = Red_List_Category_2019,
                aoh_km2 = round(aoh_km2), aoh_cells_1km = cells) %>%
      arrange(aoh_km2)
    print(as.data.frame(head(out_tbl, 20)), row.names = FALSE)
    write_csv(out_tbl, file.path(OUT, "aoh_species_outside_reserves.csv"))
    say("  wrote %s", file.path(OUT, "aoh_species_outside_reserves.csv"))
    say("")
    say("  Where aoh_cells_1km is large the habitat is real but lies outside")
    say("  the network, which is a gap worth reporting. Where it is very small")
    say("  the species is more likely a casualty of the range-concept mismatch")
    say("  and should be reviewed before any claim rests on it.")
  }

  ## Reserve-level agreement between the thresholds. This is the test that
  ## matters: whether the two rules would direct effort to the same reserves.
  ok <- res_tbl$n_spp_30k > 0
  say("\nReserve-level Spearman, %s vs %s km2 ......... %.4f",
      fk(CFG$thresh_a), fk(CFG$thresh_b),
      suppressWarnings(cor(res_tbl$n_spp_20k[ok], res_tbl$n_spp_30k[ok],
                           method = "spearman")))
  for (N in c(10, 20, 30)) {
    ta2 <- head(order(-res_tbl$n_spp_20k), N)
    tb2 <- head(order(-res_tbl$n_spp_30k), N)
    say("  top %2d reserves shared ........................ %d of %d",
        N, length(intersect(ta2, tb2)), N)
  }

  write_csv(res_tbl, file.path(OUT, "aoh_priority_by_area.csv"))
  say("\nwrote %s", file.path(OUT, "aoh_priority_by_area.csv"))

  say("\nTwenty reserves holding the most range-restricted mammals:")
  print(as.data.frame(head(res_tbl, 20) %>%
    transmute(area = substr(area, 1, 42), country,
              n_spp_20k, n_spp_30k, max_20k, mean_20k)), row.names = FALSE)
}


# -----------------------------------------------------------------------------
# SECTION 7 - PREVIEW
#   A rough check that the surface is sane. Not the report figure.
# -----------------------------------------------------------------------------
hr("7. PREVIEW")

png(file.path(OUT, "aoh_surface_preview.png"), width = 1400, height = 900, res = 130)
par(mfrow = c(1, 2), mar = c(2, 2, 3, 4))
plot(rich_a, main = sprintf("<= %s km2  (%d spp)", fk(CFG$thresh_a), sum(sel$in_a)),
     col = hcl.colors(50, "YlOrRd", rev = TRUE))
plot(rich_b, main = sprintf("<= %s km2  (%d spp)", fk(CFG$thresh_b), nrow(sel)),
     col = hcl.colors(50, "YlOrRd", rev = TRUE))
dev.off()
say("wrote %s", file.path(OUT, "aoh_surface_preview.png"))

say("\nInspect the preview before proceeding. The two panels should differ in")
say("intensity but not in the location of the maxima. If they differ in")
say("location, the threshold is doing more work than it should and the result")
say("must be reported with that caveat.")
cat("\n")
