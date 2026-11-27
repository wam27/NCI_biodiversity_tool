# =============================================================================
# mammal_v2_18g_rr_map_aoh_iucn.R     RANGE-RESTRICTED MAMMALS: CUMULATIVE AREA OF HABITAT (AOH) MAP
#
# This replaces map 4 of script 18 (which stacked the smooth MDD range outlines).
# Here each species is drawn from its OWN habitat raster (Lumbierres et al. 2022 AOH:
# range minus unsuitable elevation and habitat), as on the range-restricted page of the
# earlier mammal report. Each 1-km cell counts how many range-restricted species have
# suitable habitat in it.
#
# WHICH SPECIES (v3, IUCN basis): non-marine species whose IUCN global range is <= 20,000 km2
# (list made by mammal_v2_18f_rr_iucn_list.R -> rr_iucn_species.csv; run that script first).
# Their AOH raster is found by the linked IUCN name (the AOH files use IUCN names), then by the v1.2 name.
# The AOH is NOT cut to the MDD map: it lies inside the IUCN range by construction, so no wedges.
# One raster = one IUCN species, counted once even if two MDD species share it.
# A species with no AOH raster is NOT drawn (listed in rr_iucn_species_aoh_status.csv); the caption
# must say "N of M species". Nothing is replaced by range outlines.
#
# Two versions: "nci" (species in the 185 NCI areas) and "five_countries" (hotspots NCI
# does not yet cover).
#
# Outputs (Docs/Report_supp/Mammals/figures_v2/):
#   map4_rr_aoh_iucn_<version>_iucn20k.png                  A4 portrait, 300 dpi
#   rr_iucn_aoh_richness_<version>_1km_iucn20k.tif          for ArcGIS Pro (cells with 0 species = NoData)
#   rr_iucn_species_aoh_status.csv    per species: AOH found? which file?
#   rr_iucn_aoh_by_nci_area.csv  per NCI area: highest overlap inside it
#   rr_iucn_aoh_map_numbers.csv  numbers for the caption
#
# RUN: restart R, source this file. First test: CELL_KM <- 5 (a few minutes); final: 1.
#      The 1-km run reads about 60-240 rasters of ~100 m: allow 10-40 minutes.
# Send me  mammal_v2_18g_rr_map_aoh_iucn_log.txt  (v2 folder) and look at the PNGs.
# =============================================================================
suppressPackageStartupMessages({ library(sf); library(terra); library(dplyr); library(ggplot2) })

#### 0. SETTINGS ####
PROJECT_DIR <- "Z:/NCI_2026/"
IN       <- "Data/Lists/List of Mammals/v2/"
RDS_DIR  <- "Data/RDS/"
AOH_ROOT <- "Data/AOHs/Lumbierres_2022/Mammals"
OUT_DIR  <- "Docs/Report_supp/Mammals/figures_v2/"
THRESHOLD_KM2 <- 20000       # range-restricted = IUCN range <= 20,000 km2 (list made by mammal_v2_18f_rr_iucn_list.R)
CELL_KM  <- 1                 # 5 = quick test
CRS_MAP  <- "+proj=moll +lon_0=-80 +datum=WGS84 +units=m"
BG_COL   <- "#0d1b4c"
RAMP     <- c("#2a5aa8", "#3f86c6", "#7db4d8", "#d9cf7a", "#f5d63d", "#fff7a8")   # low -> high
COLOUR_STRETCH <- "sqrt"
PA_LINE  <- 0.12
DPI      <- 300
MAP_EXTENT <- "andes"         # "andes" = Colombia to Bolivia (as before); "all" = also Mexico
# Species to leave OFF the habitat map (they still count in every table). Empty = draw all (decision 19 Nov 2026:
# many small-range Lumbierres rasters are close to the range outline, so none is singled out; the report text
# explains the straight/round edges, e.g. Thomasomys vulcani). Example: c("Thomasomys vulcani")
AOH_MAP_EXCLUDE <- character(0)
VERSIONS <- c("nci", "five_countries")
# v2: cut every habitat raster to the species' OWN MDD v1.2 range map (habitat inside BOTH).
# Why: some species are narrow-range in MDD (a recent split) but their AOH raster belongs to the
# older, broader IUCN species, giving large straight-edged areas that are not real habitat.
MASK_BY_MDD <- FALSE      # v3: IUCN basis, the AOH is NOT cut to the MDD map (AOH lies inside the IUCN range by construction)
SRC  <- "Data/Ranges/MAMMALS_MDD/MDD_ALL_spatial.gpkg"
TAG  <- if (MASK_BY_MDD) "mddclip" else "iucn20k"      # added to the file names

LOG <- file.path(PROJECT_DIR, IN, "mammal_v2_18g_rr_map_aoh_iucn_log.txt")
setwd(PROJECT_DIR)
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
sf::sf_use_s2(FALSE)
try(terra::terraOptions(progress = 0), silent = TRUE)
rd <- function(f) { x <- read.csv(file.path(IN, f), check.names = FALSE, stringsAsFactors = FALSE, encoding = "UTF-8")
  if ("area_code" %in% names(x)) x$area_code <- as.character(x$area_code); x }
png_dev <- if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else "png"

# ---- 21 Nov 2026: five-country map as ONE page = Andes panel + Mexico inset ----------------
# The five-country map shows ALL range-restricted species of the five countries (inside NCI
# units and in the gaps). Mexico is far from the Andes, so it is drawn as an inset with the SAME
# colour scale. Three files: *_andes.png, *_mexico.png (to arrange yourself in Canva) and
# *_two_panel.png (Andes page with the Mexico inset). If the inset covers land, change INSET_POS
# (left, bottom, width, height as fractions of the page) and re-run.
INSET_POS <- c(x = 0.56, y = 0.70, w = 0.42, h = 0.27)
two_panel <- function(ras, df, mx, ctry_m, pa_m, pa_names, pa_max, parts, nm, legend_title, out_file) {
  is_mx <- grepl("mexico", nm)
  views <- list(andes = sf::st_bbox(parts[!is_mx, ]), mexico = sf::st_bbox(parts[is_mx, ]))
  mk <- function(bb, legend) {
    ggplot() +
      geom_sf(data = ctry_m, fill = BG_COL, colour = "grey60", linewidth = 0.25) +
      geom_raster(data = df, aes(x, y, fill = n)) +
      geom_sf(data = ctry_m, fill = NA, colour = "grey60", linewidth = 0.25) +
      geom_sf(data = pa_m, fill = NA, colour = scales::alpha("white", 0.9), linewidth = PA_LINE * 1.5) +
      scale_fill_gradientn(colours = RAMP, name = legend_title, trans = COLOUR_STRETCH,
                           breaks = unique(c(1, round(mx / 4), round(mx / 2), mx)), limits = c(1, mx)) +
      coord_sf(crs = CRS_MAP, xlim = bb[c("xmin", "xmax")], ylim = bb[c("ymin", "ymax")], expand = TRUE) +
      theme_void() +
      theme(plot.background = element_rect(fill = BG_COL, colour = NA),
            panel.background = element_rect(fill = BG_COL, colour = NA),
            legend.position = if (legend) c(0.04, 0.05) else "none", legend.justification = c(0, 0),
            legend.title = element_text(colour = "white", size = 11),
            legend.text = element_text(colour = "white", size = 10),
            legend.key.height = unit(1.2, "cm"))
  }
  pA <- mk(views$andes, TRUE)
  pM <- mk(views$mexico, FALSE) + labs(title = "  Mexico") +
    theme(plot.title = element_text(colour = "white", size = 12),
          plot.background = element_rect(fill = BG_COL, colour = "grey75", linewidth = 0.6))
  open_png <- function(f, w, h) {
    if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png(f, width = w, height = h, units = "in", res = DPI)
    else grDevices::png(f, width = w, height = h, units = "in", res = DPI)
  }
  base <- sub("\\.png$", "", out_file)
  bg <- function() grid::grid.rect(gp = grid::gpar(fill = BG_COL, col = NA))   # navy page, no white margins
  open_png(paste0(base, "_andes.png"), 8.27, 11.69);  bg(); suppressWarnings(print(pA, newpage = FALSE)); grDevices::dev.off()
  open_png(paste0(base, "_mexico.png"), 6, 4.2);      bg(); suppressWarnings(print(pM, newpage = FALSE)); grDevices::dev.off()
  open_png(paste0(base, "_two_panel.png"), 8.27, 11.69)
  grid::grid.newpage(); bg()
  suppressWarnings(print(pA, vp = grid::viewport()))
  suppressWarnings(print(pM, vp = grid::viewport(x = INSET_POS[["x"]], y = INSET_POS[["y"]], width = INSET_POS[["w"]],
                                                 height = INSET_POS[["h"]], just = c("left", "bottom"))))
  grDevices::dev.off()
  cat(sprintf("  saved %s_two_panel.png (+ _andes.png, _mexico.png)\n", basename(base)))
  # numbers for the caption, per panel
  cen <- suppressWarnings(sf::st_centroid(sf::st_geometry(pa_m)))
  do.call(rbind, lapply(names(views), function(k) {
    bb <- views[[k]]
    r  <- terra::crop(ras, terra::ext(bb[["xmin"]], bb[["xmax"]], bb[["ymin"]], bb[["ymax"]]))
    m  <- suppressWarnings(terra::global(r, "max", na.rm = TRUE)[1, 1])
    pk <- terra::xyFromCell(r, which(terra::values(r) == m))
    ll <- if (nrow(pk)) sf::st_coordinates(sf::st_transform(sf::st_sfc(sf::st_point(pk[1, ]), crs = CRS_MAP), 4326)) else matrix(NA, 1, 2)
    inb <- lengths(sf::st_intersects(cen, sf::st_as_sfc(bb))) > 0
    pm  <- if (any(inb)) max(pa_max[inb]) else 0
    data.frame(version = paste0("five_countries, ", k, " panel"),
               item = c("peak overlap (species in one cell)", "peak cells (count)", "peak location (lon, lat)",
                        "highest overlap inside any NCI area in this panel", "NCI area(s) with that highest overlap"),
               value = c(m, nrow(pk), sprintf("%.3f, %.3f", ll[1, 1], ll[1, 2]), pm,
                         if (pm > 0) paste(head(pa_names[inb & pa_max == pm], 5), collapse = "; ") else "none"))
  }))
}

main <- function() {
  cat("\n===== 1. Species and their AOH rasters =====\n")
  b   <- rd("mammal_v12_backbone.csv"); lk <- rd("mammal_v12_iucn_link.csv"); lg <- rd("mammal_v12_species_area_long.csv")
  met <- rd("mammal_v12_metrics_by_area.csv"); met <- met[met$layer == "pa", ]
  rr  <- read.csv(file.path(OUT_DIR, "rr_iucn_species.csv"), stringsAsFactors = FALSE, encoding = "UTF-8")
  sp  <- b[b$id12 %in% lg$id12 & b$realm_class != "marine" & b$id12 %in% rr$id12[rr$rr_iucn_20k], ]
  sp$iucn_range_km2 <- rr$iucn_range_km2[match(sp$id12, rr$id12)]
  # 18 Nov 2026 (FULL RULE): the NCI set = range-restricted species whose IUCN range touches an NCI area (script 19)
  il <- rd("mammal_v12_iucn_area_long.csv")
  sets <- list(nci = sp$id12[sp$id12 %in% il$id12[il$layer == "pa"]], five_countries = sp$id12[sp$id12 %in% il$id12[il$layer == "country"]])
  cat(sprintf("range-restricted species: %d in NCI areas | %d in the five countries\n", length(sets$nci), length(sets$five_countries)))

  tifs <- list.files(AOH_ROOT, pattern = "\\.tif$", recursive = TRUE, full.names = TRUE)
  idx  <- setNames(tifs, sub("\\.tif$", "", basename(tifs)))
  cat(sprintf("AOH rasters on disk: %d\n", length(tifs)))
  if (!length(tifs)) stop("No .tif files under ", AOH_ROOT, " - check the path (the NAS drive must be connected).")
  sp$iucn_first <- trimws(sub(";.*", "", lk$iucn_name[match(sp$id12, lk$id12)]))
  cand1 <- gsub(" ", "_", sp$name12); cand2 <- gsub(" ", "_", sp$iucn_first)
  # IUCN name first: the Lumbierres rasters are named by IUCN taxonomy
  sp$tif <- ifelse(!is.na(cand2) & cand2 %in% names(idx), idx[cand2], ifelse(cand1 %in% names(idx), idx[cand1], NA_character_))
  sp$aoh_found_by <- ifelse(!is.na(cand2) & cand2 %in% names(idx), "IUCN name", ifelse(cand1 %in% names(idx), "v1.2 name", "no AOH raster"))
  ex <- sp$name12 %in% AOH_MAP_EXCLUDE
  sp$tif[ex] <- NA_character_; sp$aoh_found_by[ex] <- "excluded: raster is the range outline"
  cat(sprintf("excluded from the map (habitat raster = range outline): %s\n", paste(sp$name12[ex], collapse = ", ")))
  for (v in names(sets)) cat(sprintf("   %-15s AOH raster found for %d of %d species (v1.2 name %d, IUCN name %d)\n", v,
      sum(!is.na(sp$tif[sp$id12 %in% sets[[v]]])), length(sets[[v]]),
      sum(sp$aoh_found_by[sp$id12 %in% sets[[v]]] == "v1.2 name"), sum(sp$aoh_found_by[sp$id12 %in% sets[[v]]] == "IUCN name")))

  pa   <- readRDS(file.path(RDS_DIR, "pa_sf.rds")); ctry <- readRDS(file.path(RDS_DIR, "countries_sf.rds"))
  to_map <- function(x) sf::st_make_valid(sf::st_transform(x, CRS_MAP))
  ctry_m <- to_map(ctry); pa_m <- to_map(pa); pa_m <- pa_m[!sf::st_is_empty(pa_m), ]; pa_m$area_code <- as.character(pa_m$area_code)
  land <- terra::vect(sf::st_union(ctry_m)); cs <- CELL_KM * 1000; e <- terra::ext(land)
  tmpl <- terra::rast(terra::ext(floor(e$xmin / cs) * cs, ceiling(e$xmax / cs) * cs, floor(e$ymin / cs) * cs, ceiling(e$ymax / cs) * cs),
                      resolution = cs, crs = CRS_MAP)

  # MDD v1.2 range maps of the species that have an AOH raster (only used when MASK_BY_MDD)
  rng <- NULL
  if (MASK_BY_MDD) {
    nm_need <- sp$name12[sp$id12 %in% sets$five_countries & !is.na(sp$tif)]
    lyr <- sf::st_layers(SRC)$name[1]
    want <- unique(c(gsub(" ", "_", nm_need), nm_need))
    cat("reading the MDD range maps of these species (a few minutes)...\n")
    rng <- sf::st_read(SRC, quiet = TRUE, query = sprintf('SELECT * FROM "%s" WHERE sciname IN (%s)', lyr,
             paste0("'", gsub("'", "''", want), "'", collapse = ",")))
    rng$name12 <- trimws(gsub("_", " ", rng$sciname)); rng <- sf::st_make_valid(rng)
    cat(sprintf("MDD range maps read: %d of %d species\n", length(unique(rng$name12)), length(nm_need)))
  }

  # one species: its AOH raster -> 1-km cells (habitat present anywhere in the cell) -> cell numbers of the template
  # (with MASK_BY_MDD: only cells inside the species' own MDD range map). n_raw = cells before the cut.
  species_cells <- function(path, name12 = NA) {
    r <- terra::rast(path)
    native_m <- if (terra::is.lonlat(r)) terra::res(r)[1] * 111320 else terra::res(r)[1]
    fact <- max(1, round(cs / native_m))
    if (fact > 1) r <- terra::aggregate(r, fact = fact, fun = "max", na.rm = TRUE)
    bb <- terra::ext(terra::project(terra::as.polygons(terra::ext(r), crs = terra::crs(r)), CRS_MAP))
    tm <- terra::rast(terra::ext(floor(bb$xmin / cs) * cs, ceiling(bb$xmax / cs) * cs, floor(bb$ymin / cs) * cs, ceiling(bb$ymax / cs) * cs),
                      resolution = cs, crs = CRS_MAP)
    pj <- terra::project(r, tm, method = "near")
    v <- terra::values(pj, mat = FALSE); hit <- which(!is.na(v) & v > 0)
    n_raw <- length(hit)
    if (MASK_BY_MDD && n_raw > 0) {
      pol <- rng[rng$name12 == name12, ]
      if (!nrow(pol)) { out <- integer(0); attr(out, "n_raw") <- n_raw; attr(out, "note") <- "no MDD map found"; return(out) }
      m <- terra::rasterize(terra::vect(sf::st_transform(pol, CRS_MAP)), pj, field = 1, background = 0, touches = TRUE)
      mv <- terra::values(m, mat = FALSE); hit <- hit[mv[hit] == 1]
    }
    cells <- if (length(hit)) terra::cellFromXY(tmpl, terra::xyFromCell(pj, hit)) else integer(0)
    out <- unique(cells[!is.na(cells)]); attr(out, "n_raw") <- n_raw; out
  }

  cat("\n===== 2. Stack the habitat rasters =====\n")
  cells_of <- list(); status <- character(0); sp$n_cells_raw <- NA_real_; sp$n_cells_used <- NA_real_
  need <- unique(sp$id12[sp$id12 %in% sets$five_countries & !is.na(sp$tif)])
  need <- need[!duplicated(sp$tif[match(need, sp$id12)])]       # one raster = one IUCN species: counted once
  t0 <- Sys.time()
  for (k in seq_along(need)) {
    i <- match(need[k], sp$id12)
    res <- tryCatch(species_cells(sp$tif[i], sp$name12[i]), error = function(e) { cat(sprintf("   FAILED %s: %s\n", sp$name12[i], conditionMessage(e))); NULL })
    cells_of[[as.character(need[k])]] <- res
    sp$n_cells_raw[i] <- if (is.null(res)) NA else attr(res, "n_raw"); sp$n_cells_used[i] <- if (is.null(res)) NA else length(res)
    status[as.character(need[k])] <- if (is.null(res)) "failed" else if (!length(res)) "raster has no habitat cell" else "ok"
    if (k %% 10 == 0) cat(sprintf("   %d / %d rasters  (%.1f min)\n", k, length(need), as.numeric(difftime(Sys.time(), t0, units = "mins"))))
    invisible(gc(verbose = FALSE)); suppressMessages(try(terra::tmpFiles(remove = TRUE), silent = TRUE))
  }
  sp$aoh_status <- ifelse(is.na(sp$tif), "no AOH raster", status[as.character(sp$id12)])
  dup <- which(!is.na(sp$tif) & is.na(sp$aoh_status))             # second MDD species sharing a raster: same status, counted once
  for (i in dup) { j <- which(sp$tif == sp$tif[i] & !is.na(sp$aoh_status))[1]; if (!is.na(j)) { sp$aoh_status[i] <- sp$aoh_status[j]; sp$n_cells_raw[i] <- sp$n_cells_raw[j]; sp$n_cells_used[i] <- sp$n_cells_used[j] } }
  sp$aoh_status[is.na(sp$aoh_status)] <- "no AOH raster"
  sp$aoh_status[sp$name12 %in% AOH_MAP_EXCLUDE] <- "excluded: raster is the range outline"
  # n_cells_raw = 1-km cells of the AOH raster; n_cells_used = after the cut to the MDD map; a large drop = the AOH raster
  # belongs to a broader (IUCN) species concept than the MDD species
  sp$pct_kept <- round(100 * sp$n_cells_used / sp$n_cells_raw)
  write.csv(sp[sp$id12 %in% sets$five_countries, c("id12", "name12", "family", "map_area_km2", "iucn_range_km2", "iucn_first", "aoh_found_by", "aoh_status",
            "n_cells_raw", "n_cells_used", "pct_kept", "tif")], file.path(OUT_DIR, "rr_iucn_species_aoh_status.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  dd <- sp[sp$id12 %in% sets$five_countries & !is.na(sp$pct_kept) & sp$pct_kept < 50, c("name12", "aoh_found_by", "n_cells_raw", "n_cells_used", "pct_kept")]
  cat(sprintf(if (MASK_BY_MDD) "\nSpecies where less than half of the AOH raster lies inside the MDD map: %d (the cause of the wedges)\n" else "\nSpecies with less than half of their AOH cells inside the mapped region (rest lies outside the five countries): %d\n", nrow(dd)))
  if (nrow(dd)) print(dd[order(dd$pct_kept), ], row.names = FALSE)

  cat("\n===== 3. Maps =====\n")
  parts <- suppressWarnings(sf::st_cast(sf::st_cast(ctry_m, "MULTIPOLYGON"), "POLYGON")); parts <- parts[as.numeric(sf::st_area(parts)) > 1e10, ]
  nm <- tolower(iconv(parts[[intersect(c("pais", "norm_name"), names(parts))[1]]], to = "ASCII//TRANSLIT"))
  view <- if (MAP_EXTENT == "andes") sf::st_bbox(parts[!grepl("mexico", nm), ]) else sf::st_bbox(parts)
  numbers <- list()
  for (v in VERSIONS) {
    ids <- sets[[v]]; ok <- ids[as.character(ids) %in% names(cells_of) & sp$aoh_status[match(ids, sp$id12)] == "ok"]
    cat(sprintf("version %s: %d of %d species drawn (AOH raster available)\n", v, length(ok), length(ids)))
    cnt <- integer(terra::ncell(tmpl)); for (id in ok) { cc <- cells_of[[as.character(id)]]; cnt[cc] <- cnt[cc] + 1L }
    acc <- terra::rast(tmpl); terra::values(acc) <- cnt
    acc <- terra::mask(acc, land); acc[acc == 0] <- NA
    # Windows cannot replace a .tif that is open elsewhere (ArcGIS Pro, QGIS, or a raster from an
    # earlier run still loaded in this R session). If that happens, the new raster is saved under a
    # name with the date and time instead, and the script carries on with the maps.
    f_tif <- file.path(OUT_DIR, sprintf("rr_iucn_aoh_richness_%s_%dkm_%s.tif", v, CELL_KM, TAG))
    ok_w <- tryCatch({ terra::writeRaster(acc, f_tif, overwrite = TRUE); TRUE }, error = function(e) FALSE)
    if (!ok_w) {
      f_tif <- sub("\\.tif$", format(Sys.time(), "_%Y%m%d_%H%M.tif"), f_tif)
      terra::writeRaster(acc, f_tif, overwrite = TRUE)
      cat("   NOTE: the old .tif is locked (open in ArcGIS/QGIS?). Saved as", basename(f_tif), "\n")
    }
    mx <- terra::global(acc, "max", na.rm = TRUE)[1, 1]
    ex <- terra::extract(acc, terra::vect(pa_m), fun = max, na.rm = TRUE, touches = TRUE)
    pa_max <- suppressWarnings(as.numeric(ex[, 2])); pa_max[!is.finite(pa_max)] <- 0
    peak <- terra::xyFromCell(acc, which(terra::values(acc) == mx)); pk <- sf::st_as_sf(as.data.frame(peak), coords = c("x", "y"), crs = CRS_MAP)
    near <- met$norm_name[match(pa_m$area_code[sf::st_nearest_feature(pk[1, ], pa_m)], met$area_code)]
    ll <- sf::st_coordinates(sf::st_transform(pk[1, ], 4326))
    if (v == "nci") write.csv(data.frame(area_code = pa_m$area_code, norm_name = met$norm_name[match(pa_m$area_code, met$area_code)],
        max_overlap = pa_max)[order(-pa_max), ], file.path(OUT_DIR, "rr_iucn_aoh_by_nci_area.csv"), row.names = FALSE, fileEncoding = "UTF-8")
    df <- as.data.frame(acc, xy = TRUE, na.rm = TRUE); names(df)[3] <- "n"; df$x <- round(df$x); df$y <- round(df$y)
    p <- ggplot() + geom_sf(data = ctry_m, fill = "#16296b", colour = "grey60", linewidth = 0.25) +
      geom_raster(data = df, aes(x, y, fill = n)) +
      geom_sf(data = ctry_m, fill = NA, colour = "grey60", linewidth = 0.25) +
      geom_sf(data = pa_m, fill = NA, colour = scales::alpha("white", 0.8), linewidth = PA_LINE) +
      scale_fill_gradientn(colours = RAMP, name = "Range-restricted\nspecies (AOH)", trans = COLOUR_STRETCH,
                           breaks = unique(c(1, round(mx / 4), round(mx / 2), mx)), limits = c(1, mx)) +
      coord_sf(crs = CRS_MAP, xlim = view[c("xmin", "xmax")], ylim = view[c("ymin", "ymax")], expand = TRUE) +
      theme_void() + theme(plot.background = element_rect(fill = BG_COL, colour = NA), panel.background = element_rect(fill = BG_COL, colour = NA),
        legend.position = c(0.04, 0.05), legend.justification = c(0, 0), legend.title = element_text(colour = "white", size = 11),
        legend.text = element_text(colour = "white", size = 10), legend.key.height = unit(1.2, "cm"))
    suppressWarnings(ggsave(file.path(OUT_DIR, paste0("map4_rr_aoh_iucn_", v, "_", TAG, ".png")), p, width = 8.27, height = 11.69, dpi = DPI, device = png_dev))
    cat(sprintf("saved map4_rr_aoh_%s_%s.png\n", v, TAG))
    if (v == "five_countries")
      numbers[["five_panels"]] <- two_panel(acc, df, mx, ctry_m, pa_m, met$norm_name[match(pa_m$area_code, met$area_code)], pa_max,
                                            parts, nm, "Range-restricted\nspecies (AOH)",
                                            file.path(OUT_DIR, paste0("map4_rr_aoh_iucn_", v, "_", TAG, ".png")))
    # ---- 24 Nov 2026: gap / hotspot numbers measured on THIS habitat map ----
    # Before, Section 6.4 of Report 03 quoted a separate grid of IUCN range polygons that is not
    # drawn anywhere. These lines measure the same things on the map the report shows, with the
    # same rule as the reptile and amphibian maps (hotspot = top 10% of occupied cells), plus the
    # fixed ">= 4 species" cut used in the text so far.
    occ_cells <- which(!is.na(terra::values(acc)[, 1]))
    vals <- terra::values(acc)[occ_cells, 1]
    nci_r <- terra::rasterize(terra::vect(pa_m), acc, field = 1, touches = TRUE)
    inn <- occ_cells %in% terra::cells(nci_r)
    cf <- intersect(c("pais", "norm_name"), names(ctry_m))[1]
    ctry_v <- terra::vect(ctry_m); ctry_v$cid <- seq_len(nrow(ctry_m))
    cid <- terra::values(terra::rasterize(ctry_v, acc, field = "cid"))[occ_cells, 1]
    cname <- as.character(ctry_m[[cf]])[cid]
    hot_cut <- unname(stats::quantile(vals, 0.90))
    shr <- function(sel) sprintf("%s of %s (%.1f%%)", format(sum(sel & inn), big.mark = ","), format(sum(sel), big.mark = ","),
                                 100 * sum(sel & inn) / max(1, sum(sel)))
    rat <- function(sel) sprintf("%.2f x", (sum(sel & inn) / max(1, sum(sel))) / (sum(inn) / length(inn)))
    hot <- vals >= hot_cut; four <- vals >= 4
    by_c <- sapply(sort(unique(stats::na.omit(cname))), function(k) {
      s <- four & cname %in% k
      sprintf("%s: %s cells with >= 4 (%.0f%% of all such cells), %.1f%% of them inside NCI", k, format(sum(s), big.mark = ","),
              100 * sum(s) / max(1, sum(four)), 100 * sum(s & inn) / max(1, sum(s)))
    })
    numbers[[paste0(v, "_gap")]] <- data.frame(version = v,
      item = c("BASELINE: all occupied cells inside NCI units (share)",
               "hotspot threshold (top 10% of occupied cells): >= this many species",
               "hotspot cells (top 10%) inside NCI units (share)",
               "hotspot over-representation, top 10% (hotspot share / baseline share)",
               "cells with >= 4 species inside NCI units (share)",
               "over-representation, >= 4 species (share / baseline share)",
               paste("cells with >= 4 species by country", seq_along(by_c))),
      value = c(shr(rep(TRUE, length(vals))), hot_cut, shr(hot), rat(hot), shr(four), rat(four), unname(by_c)))
    numbers[[v]] <- data.frame(version = v, item = c("range-restricted species (IUCN range <= 20,000 km2)", "species drawn (AOH raster found)",
        "peak overlap (species in one cell)", "peak cells (count)", "peak location (lon, lat)", "NCI area nearest to the peak",
        "highest overlap inside any NCI area", "NCI areas with overlap 0"),
      value = c(length(ids), length(ok), mx, nrow(peak), sprintf("%.3f, %.3f", ll[1], ll[2]), near, max(pa_max), sum(pa_max == 0)))
  }
  nums <- do.call(rbind, numbers); write.csv(nums, file.path(OUT_DIR, "rr_iucn_aoh_map_numbers.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  cat("\nNumbers for the caption:\n"); print(nums, row.names = FALSE)
  nf <- sp[sp$id12 %in% sets$nci & sp$aoh_status != "ok", c("name12", "map_area_km2", "aoh_status")]
  cat(sprintf("\nNCI species NOT drawn (%d): see rr_iucn_species_aoh_status.csv\n", nrow(nf))); print(head(nf[order(nf$map_area_km2), ], 25), row.names = FALSE)
  cat("\nCaption: 'Cumulative Area of Habitat (Lumbierres et al. 2022) of range-restricted mammals (IUCN global range <= 20,000 km2); N of M species with an AOH raster.'\n")
}

sink(LOG, split = TRUE)
tryCatch(main(), error = function(e) cat("\nSTOPPED:", conditionMessage(e), "\n"), finally = sink())
