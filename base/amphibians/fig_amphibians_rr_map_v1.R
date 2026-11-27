#..............................................................................
#     NCI BIODIVERSITY — RANGE-RESTRICTED AMPHIBIANS: CUMULATIVE RANGE MAP
#                        fig_amphibians_rr_map_v1.R   (v1.1)
#  v1.1 (16 Oct 2026): adds the BASELINE share and the over-representation ratio
#  to rr_map_numbers.csv, so the hotspot share can be interpreted.
#..............................................................................
#
# WHAT THIS DOES
#   The amphibian version of the "Range-restricted species" page (Report
#   No. 03 for mammals, fig_reptiles_rr_map_v1.R for reptiles). No complete
#   Area of Habitat (AOH) maps exist for amphibians, so, as for reptiles, we
#   stack RANGE MAPS: here the IUCN Red List maps (native, resident, extant
#   polygons only — the same filter as every other amphibian number) of the
#   range-restricted species (global range <= 10,000 km2, KBA rule). Each
#   1-km cell counts how many range-restricted species' ranges cover it.
#
#   HONEST LABEL: range maps are drawn generously (they include unsuitable
#   habitat inside the outline), so the map shows where narrow-range species
#   COULD occur. Say "range maps" in the caption, never "habitat".
#
#   Two species sets ("versions"):
#     "nci"            range-restricted species PRESENT IN NCI AREAS (288)
#     "five_countries" ALL range-restricted species of the five countries:
#                      shows the hotspots NCI does NOT yet cover (gaps)
#   Two map frames (MAP_EXTENTS):
#     "andes"          Colombia to Bolivia (as the mammal and reptile pages)
#     "mexico"         Mexico alone. NEW for amphibians: Mexico holds many
#                      tiny-range salamanders and frogs (Oaxaca, Guerrero,
#                      Veracruz) that vanish on a continent-wide frame.
#
#   Outputs (Docs/Report_supp/Amphibians/figures_rr/):
#     fig_rr_map_<version>_<frame>.png      page maps (A4 portrait, navy)
#     rr_richness_<version>_1km.tif         GeoTIFF for ArcGIS Pro
#     rr_map_numbers.csv                    numbers for the page text
#     rr_by_nci_area.csv                    per NCI area: range-restricted species
#                                           present + highest overlap inside it
#
# HOW IT IS FAST: instead of drawing every species onto the whole map (slow
#   for 1,000+ species), it lists the 1-km cells each range touches and
#   counts them (terra::cells + tabulate). Same result, minutes not hours.
#
# RUN: after build_master_data_amphibians_v1.R (it writes the simplified
#   ranges to Data/RDS). About 5-15 minutes at 1 km. Edit only SECTION 0.
# PACKAGES: sf, terra, dplyr, ggplot2, scales, ragg (data.table if no arrow)
#..............................................................................

library(sf)
library(terra)
library(dplyr)
library(ggplot2)

#### 0. SETTINGS ####
if (!exists("PROJECT_DIR") || !file.exists(file.path(PROJECT_DIR, "Data/RDS/pa_sf.rds"))) PROJECT_DIR <- "Z:/NCI_2026/"   # ignore a PROJECT_DIR left over from another script
setwd(PROJECT_DIR)

IN_DIR  <- "Data/Lists/List of Amphibians/output_v1/"
RDS_DIR <- "Data/RDS/"
OUT_DIR <- "Docs/Report_supp/Amphibians/figures_rr/"
BASIS   <- "iucn"
CELL_KM <- 1                     # grid cell size; 1 km as the mammal/reptile pages (5 = quick test)
VERSIONS    <- c("nci", "five_countries")
MAP_EXTENTS <- c("andes", "mexico")
CRS_MAP <- "+proj=moll +lon_0=-80 +datum=WGS84 +units=m"   # equal-area, as the other pages
BG_COL  <- "#0d1b4c"             # page background (navy)
RAMP    <- c("#2a5aa8", "#3f86c6", "#7db4d8", "#d9cf7a", "#f5d63d", "#fff7a8")  # low -> high (reptile v1.1)
COLOUR_STRETCH <- "sqrt"         # "sqrt" shows the common low values; "identity" = linear
PA_LINE <- 0.12                  # NCI outline width
HOTSPOT_QUANTILE <- 0.90         # "hotspot" = cells in the top 10% of overlap (for the gap number)
DPI     <- 300

dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
sf::sf_use_s2(FALSE)

#### 1. LOAD ####
read_tab <- function(name) {
  pq <- file.path(IN_DIR, paste0(name, ".parquet"))
  if (requireNamespace("arrow", quietly = TRUE) && file.exists(pq)) return(as.data.frame(arrow::read_parquet(pq)))
  as.data.frame(data.table::fread(file.path(IN_DIR, paste0(name, ".csv")), encoding = "UTF-8"))
}
spp  <- read_tab("amph_spp_master")
pres <- read_tab("amphibian_species_by_area_long")
thr  <- read_tab("range_threshold_amphibians")
rng  <- readRDS(file.path(RDS_DIR, "amphibian_species_ranges_simplified.rds"))
pa   <- readRDS(file.path(RDS_DIR, "pa_sf.rds"))
ctry <- readRDS(file.path(RDS_DIR, "countries_sf.rds"))
thr_km2 <- thr$threshold_used_km2[thr$used %in% TRUE | thr$used %in% "TRUE"][1]

rr_all <- spp$sci_name[spp$range_restricted %in% TRUE]
sets <- list(
  nci            = intersect(rr_all, pres$sci_name[pres$layer == "pa"      & pres$basis == BASIS]),
  five_countries = intersect(rr_all, pres$sci_name[pres$layer == "country" & pres$basis == BASIS]))
no_map <- lapply(sets, function(s) setdiff(s, rng$sci_name))
message(sprintf("Range-restricted species (<= %s km2): %d in NCI areas, %d in the five countries%s",
                format(thr_km2, big.mark = ","), length(sets$nci), length(sets$five_countries),
                if (length(unlist(no_map))) sprintf(" (%d without a simplified map: skipped)", length(unique(unlist(no_map)))) else ""))

to_map <- function(x) sf::st_make_valid(sf::st_transform(x, CRS_MAP))
ctry_m <- to_map(ctry); pa_m <- to_map(pa)
land   <- terra::vect(sf::st_union(ctry_m))
cs     <- CELL_KM * 1000
e      <- terra::ext(land)       # grid aligned to whole cells
tmpl   <- terra::rast(terra::ext(floor(e$xmin / cs) * cs, ceiling(e$xmax / cs) * cs,
                                 floor(e$ymin / cs) * cs, ceiling(e$ymax / cs) * cs),
                      resolution = cs, crs = CRS_MAP)
land_cells <- terra::cells(tmpl, land, touches = TRUE)[, "cell"]
pa_cells   <- unique(terra::cells(tmpl, terra::vect(pa_m), touches = TRUE)[, "cell"])
message(sprintf("Grid: %s x %s cells of %d km", format(terra::ncol(tmpl), big.mark = ","),
                format(terra::nrow(tmpl), big.mark = ","), CELL_KM))

#### 2. STACK THE RANGES (cell lists, counted once per species) ####
rng_m <- to_map(rng[rng$sci_name %in% unique(unlist(sets)), ])
cells_of <- lapply(split(seq_len(nrow(rng_m)), rng_m$sci_name), function(i)
  unique(terra::cells(tmpl, terra::vect(rng_m[i, ]), touches = TRUE)[, "cell"]))   # touches: tiny ranges still count
stack_ranges <- function(species) {
  n <- tabulate(unlist(cells_of[intersect(species, names(cells_of))], use.names = FALSE), nbins = terra::ncell(tmpl))
  n[setdiff(seq_along(n), land_cells)] <- 0L          # sea / outside the five countries
  r <- terra::rast(tmpl); terra::values(r) <- n
  r[r == 0] <- NA
  r
}

#### 3. MAPS, GEOTIFFS AND NUMBERS ####
SMALL <- c("de", "del", "la", "las", "los", "el", "y", "e")
title_es <- function(x) vapply(strsplit(tolower(x), " "), function(w)
  paste(ifelse(seq_along(w) > 1 & w %in% SMALL, w, paste0(toupper(substr(w, 1, 1)), substring(w, 2))), collapse = " "), "")
parts <- suppressWarnings(sf::st_cast(sf::st_cast(ctry_m, "MULTIPOLYGON"), "POLYGON"))
parts <- parts[as.numeric(sf::st_area(parts)) > 1e10, ]          # mainland only (no Galapagos, San Andres)
pnm   <- tolower(as.character(parts[[intersect(c("pais", "norm_name"), names(parts))[1]]]))
is_mx <- grepl("xico", pnm, useBytes = TRUE)                      # "México"/"Mexico", any text encoding
views <- list(andes = sf::st_bbox(parts[!is_mx, ]), mexico = sf::st_bbox(parts[is_mx, ]))

# ---- 21 Nov 2026: five-country map as ONE page = Andes panel + Mexico inset ----------------
# The five-country map shows ALL range-restricted amphibians of the five countries (inside NCI
# units and in the gaps). Mexico is far from the Andes, so it is drawn as an inset with the SAME
# colour scale. Three files: *_andes.png, *_mexico.png (to arrange yourself in Canva) and
# *_two_panel.png (Andes page with the Mexico inset). If the inset covers land, change INSET_POS
# (left, bottom, width, height as fractions of the page) and re-run.
INSET_POS <- c(x = 0.56, y = 0.70, w = 0.42, h = 0.27)
two_panel <- function(ras, df, mx, ctry_m, pa_m, pa_names, pa_max, parts, nm, legend_title, out_file) {
  is_mx <- grepl("xico", nm, useBytes = TRUE)   # "México"/"Mexico", any encoding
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

numbers <- list()
for (v in VERSIONS) {
  message("Version: ", v, " (", length(sets[[v]]), " species)")
  ras <- stack_ranges(sets[[v]])
  terra::writeRaster(ras, file.path(OUT_DIR, sprintf("rr_richness_%s_%dkm.tif", v, CELL_KM)), overwrite = TRUE)
  vals <- terra::values(ras, mat = FALSE)

  # per NCI area: highest overlap inside it, and species present (from the master)
  ex <- terra::extract(ras, terra::vect(pa_m), fun = max, na.rm = TRUE, touches = TRUE)
  pa_stat <- data.frame(area_code = pa_m$area_code, nci_area = title_es(pa_m$norm_name), country = pa_m$pais,
                        max_overlap = suppressWarnings(as.numeric(ex[, 2])))
  pa_stat$max_overlap[!is.finite(pa_stat$max_overlap)] <- 0
  if (v == "nci") {
    n_rr <- pres |> filter(layer == "pa", basis == BASIS, sci_name %in% sets$nci) |> count(area_code, name = "rr_species")
    pa_out <- pa_stat |> left_join(n_rr, by = "area_code") |> mutate(rr_species = coalesce(rr_species, 0L)) |>
      arrange(desc(rr_species), desc(max_overlap))
    data.table::fwrite(pa_out, file.path(OUT_DIR, "rr_by_nci_area.csv"))
  }
  mx  <- max(vals, na.rm = TRUE)
  peak <- which(vals == mx)
  peak_pt <- sf::st_as_sf(as.data.frame(terra::xyFromCell(ras, peak)), coords = c("x", "y"), crs = CRS_MAP)
  peak_ll <- sf::st_coordinates(sf::st_transform(peak_pt[1, ], 4326))
  peak_ctry <- ctry_m[[intersect(c("pais", "norm_name"), names(ctry_m))[1]]][sf::st_nearest_feature(peak_pt[1, ], ctry_m)]
  # GAP number: of the hotspot cells (top 10% of overlap), how many lie in an NCI area?
  hot_cut <- unname(quantile(vals[!is.na(vals)], HOTSPOT_QUANTILE))
  hot <- which(!is.na(vals) & vals >= hot_cut)
  # v1.1: a share means little without its baseline. If NCI areas hold 12% of
  # the hotspot cells but only 2% of all cells with any range-restricted
  # species, hotspots are 6x over-represented in NCI areas (good news);
  # if the baseline is also 12%, NCI is simply average.
  covered <- which(!is.na(vals))
  numbers[[v]] <- data.frame(
    version = v,
    item = c("species stacked", "cells (1 km) covered by >= 1 range-restricted range",
             "peak overlap (species in one cell)", "peak cells (count)", "peak cells inside an NCI area",
             "peak location (lon, lat)", "peak country", "NCI area nearest to the peak",
             "highest overlap inside any NCI area", "NCI area(s) with that highest overlap",
             sprintf("hotspot threshold (top %d%% of cells): >= this many species", round(100 * (1 - HOTSPOT_QUANTILE))),
             "hotspot cells inside NCI areas (share)",
             "BASELINE: all covered cells inside NCI areas (share)",
             "hotspot over-representation in NCI areas (hotspot share / baseline share)"),
    value = c(sum(sets[[v]] %in% names(cells_of)), format(sum(!is.na(vals)), big.mark = ","),
              mx, length(peak), sum(peak %in% pa_cells),
              sprintf("%.3f, %.3f", peak_ll[1], peak_ll[2]), peak_ctry,
              title_es(pa_m$norm_name[sf::st_nearest_feature(peak_pt[1, ], pa_m)]),
              max(pa_stat$max_overlap),
              paste(head(pa_stat$nci_area[pa_stat$max_overlap == max(pa_stat$max_overlap)], 5), collapse = "; "),
              hot_cut, sprintf("%s of %s (%.1f%%)", format(sum(hot %in% pa_cells), big.mark = ","),
                               format(length(hot), big.mark = ","), 100 * mean(hot %in% pa_cells)),
              sprintf("%s of %s (%.1f%%)", format(sum(covered %in% pa_cells), big.mark = ","),
                      format(length(covered), big.mark = ","), 100 * mean(covered %in% pa_cells)),
              sprintf("%.1f x", mean(hot %in% pa_cells) / mean(covered %in% pa_cells))))

  df <- as.data.frame(ras, xy = TRUE, na.rm = TRUE); names(df)[3] <- "n"
  df$x <- round(df$x); df$y <- round(df$y)
  for (fr in MAP_EXTENTS) {
    view <- views[[fr]]
    d_fr <- df[df$x >= view["xmin"] - cs & df$x <= view["xmax"] + cs & df$y >= view["ymin"] - cs & df$y <= view["ymax"] + cs, ]
    if (!nrow(d_fr)) { message("  no range-restricted cells in frame ", fr, " — skipped"); next }
    mx_fr <- max(d_fr$n)        # each frame gets its own colour range, printed in the legend
    p <- ggplot() +
      geom_sf(data = ctry_m, fill = BG_COL, colour = "grey60", linewidth = 0.25) +
      geom_raster(data = d_fr, aes(x, y, fill = n)) +
      geom_sf(data = ctry_m, fill = NA, colour = "grey60", linewidth = 0.25) +
      geom_sf(data = pa_m, fill = NA, colour = scales::alpha("white", 0.8), linewidth = PA_LINE) +
      scale_fill_gradientn(colours = RAMP, name = "Range-restricted\nspecies", trans = COLOUR_STRETCH,
                           breaks = unique(c(1, round(mx_fr / 4), round(mx_fr / 2), mx_fr)), limits = c(1, max(2, mx_fr))) +
      coord_sf(crs = CRS_MAP, xlim = view[c("xmin", "xmax")], ylim = view[c("ymin", "ymax")], expand = TRUE) +
      theme_void() +
      theme(plot.background = element_rect(fill = BG_COL, colour = NA),
            panel.background = element_rect(fill = BG_COL, colour = NA),
            legend.position = c(0.04, 0.05), legend.justification = c(0, 0),
            legend.title = element_text(colour = "white", size = 11),
            legend.text = element_text(colour = "white", size = 10),
            legend.key.height = unit(1.2, "cm"))
    # Mexico is wider than tall: landscape A4 for that frame
    wh <- if (fr == "mexico") c(11.69, 8.27) else c(8.27, 11.69)
    suppressWarnings(ggsave(file.path(OUT_DIR, sprintf("fig_rr_map_%s_%s.png", v, fr)), p, width = wh[1], height = wh[2],
                            dpi = DPI, device = if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else "png"))
    message("  saved fig_rr_map_", v, "_", fr, ".png (colour scale 1-", mx_fr, ")")
  }
  # 22 Nov 2026: the five-country version as ONE page (Andes + Mexico inset, same colour scale),
  # as for reptiles and mammals. Gives fig_rr_map_five_countries_two_panel.png (+ _andes, _mexico).
  if (v == "five_countries")
    numbers[["five_panels"]] <- two_panel(ras, df, mx, ctry_m, pa_m, pa_stat$nci_area, pa_stat$max_overlap,
                                          parts, pnm, "Range-restricted\nspecies",
                                          file.path(OUT_DIR, "fig_rr_map_five_countries.png"))
}
nums <- do.call(rbind, numbers)
data.table::fwrite(nums, file.path(OUT_DIR, "rr_map_numbers.csv"))
print(nums, row.names = FALSE)
message("\nTop 10 NCI areas by range-restricted species present:")
print(head(as.data.frame(data.table::fread(file.path(OUT_DIR, "rr_by_nci_area.csv"), encoding = "UTF-8")), 10), row.names = FALSE)
message("\nDone. Caption: 'Cumulative IUCN Red List range maps (native, extant) of range-restricted amphibians ",
        "(global range <= ", format(thr_km2, big.mark = ","), " km2); range maps, not Area of Habitat.'")
