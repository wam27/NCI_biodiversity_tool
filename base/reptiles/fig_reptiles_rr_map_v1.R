#..............................................................................
#      NCI BIODIVERSITY — RANGE-RESTRICTED REPTILES: CUMULATIVE RANGE MAP
#                        fig_reptiles_rr_map_v1.R
#..............................................................................
#
# WHAT THIS DOES
#   The reptile version of the "Range-restricted species" page of Report
#   No. 03. For mammals that page stacked Area of Habitat (AOH) maps; no AOH
#   maps exist for reptiles, so here we stack RANGE MAPS of the range-restricted
#   species instead (decision 10 Oct 2026). Each 1-km cell counts how many
#   range-restricted species' ranges cover it.
#   18 Nov 2026 (FULL RULE, as mammals): the IUCN range maps are stacked (file
#   reptile_species_iucn_ranges_simplified.rds written by the master script),
#   and a species belongs to the NCI set when its IUCN range touches an NCI area.
#
#   HONEST LABEL: range maps are drawn generously (they include unsuitable
#   habitat inside the outline), so this map shows where narrow-range
#   species COULD occur, at coarser precision than an AOH map. Say "range
#   maps" in the caption, never "habitat".
#
#   Two versions are produced:
#     "nci"            the range-restricted species PRESENT IN NCI AREAS
#                      (same species set as the mammal page)
#     "five_countries" ALL range-restricted species of the five countries:
#                      this one shows hotspots NCI does NOT yet cover (gaps)
#
#   Outputs (Docs/Report_supp/Reptiles/figures_rr/):
#     fig_rr_map_nci.png, fig_rr_map_five_countries.png   page maps (A4 portrait)
#     rr_richness_nci_1km.tif, rr_richness_five_countries_1km.tif  for ArcGIS Pro
#     rr_map_numbers.csv          numbers for the page text (peak, where, ...)
#     rr_by_nci_area.csv          per NCI area: max and mean overlap inside it
#
# RUN: after build_master_data_reptiles_v3.R (needs its simplified ranges in
#   Data/RDS). 1-km version: about 5-15 minutes. Edit only SECTION 0.
# PACKAGES: sf, terra, dplyr, ggplot2, ragg
#..............................................................................

library(sf)
library(terra)
library(dplyr)
library(ggplot2)

#### 0. SETTINGS ####
if (!exists("PROJECT_DIR") || !file.exists(file.path(PROJECT_DIR, "Data/RDS/pa_sf.rds"))) PROJECT_DIR <- "Z:/NCI_2026/"   # ignore a PROJECT_DIR left over from another script
setwd(PROJECT_DIR)

IN_DIR  <- "Data/Lists/List of Reptiles/output_v3/"
RDS_DIR <- "Data/RDS/"
OUT_DIR <- "Docs/Report_supp/Reptiles/figures_rr/"
CELL_KM <- 1                     # grid cell size; 1 km as the mammal page (2-5 = faster test)
VERSIONS <- c("nci", "five_countries")
CRS_MAP <- "+proj=moll +lon_0=-80 +datum=WGS84 +units=m"   # equal-area, as the mammal page
BG_COL  <- "#0d1b4c"             # page background (navy, as the mammal page)
# v1.1: the low end is lighter than the navy background, and the colour scale is
# stretched (square root) so the common values 2-6 are visible, not only the peaks
RAMP    <- c("#2a5aa8", "#3f86c6", "#7db4d8", "#d9cf7a", "#f5d63d", "#fff7a8")  # low -> high
COLOUR_STRETCH <- "sqrt"         # "sqrt" (recommended) or "identity" (plain linear)
PA_LINE <- 0.12                  # NCI outline width; thinner so the colours under them show
DPI     <- 300
MAP_EXTENT <- "andes"           # "andes" = Colombia to Bolivia (as the mammal page);
                                 # "all" = also Mexico (the Andes then become small)

dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
sf::sf_use_s2(FALSE)

#### 1. LOAD ####
read_tab <- function(name) {
  pq <- file.path(IN_DIR, paste0(name, ".parquet"))
  if (requireNamespace("arrow", quietly = TRUE) && file.exists(pq)) return(as.data.frame(arrow::read_parquet(pq)))
  as.data.frame(data.table::fread(file.path(IN_DIR, paste0(name, ".csv")), encoding = "UTF-8"))
}
spp  <- read_tab("rept_spp_master")
pres <- read_tab("reptile_species_by_area_long")
f_iucn <- file.path(RDS_DIR, "reptile_species_iucn_ranges_simplified.rds")
if (!file.exists(f_iucn)) stop("reptile_species_iucn_ranges_simplified.rds not found: run build_master_data_reptiles_v3.R (18 Nov 2026 version) first")
rng  <- readRDS(f_iucn)
pa   <- readRDS(file.path(RDS_DIR, "pa_sf.rds"))
ctry <- readRDS(file.path(RDS_DIR, "countries_sf.rds"))

rr_all <- spp$sci_name[spp$range_restricted %in% TRUE]
sets <- list(
  nci            = intersect(rr_all, pres$sci_name[pres$layer == "pa" & pres$basis == "iucn"]),
  five_countries = intersect(rr_all, pres$sci_name[pres$layer == "country" & pres$basis == "iucn"]))
message(sprintf("Range-restricted species: %d in NCI areas, %d in the five countries",
                length(sets$nci), length(sets$five_countries)))

to_map <- function(x) sf::st_make_valid(sf::st_transform(x, CRS_MAP))
ctry_m <- to_map(ctry); pa_m <- to_map(pa)
land   <- terra::vect(sf::st_union(ctry_m))
cs     <- CELL_KM * 1000
e      <- terra::ext(land)       # grid aligned to whole cells (clean pixel positions)
tmpl   <- terra::rast(terra::ext(floor(e$xmin / cs) * cs, ceiling(e$xmax / cs) * cs,
                                 floor(e$ymin / cs) * cs, ceiling(e$ymax / cs) * cs),
                      resolution = cs, crs = CRS_MAP)

#### 2. STACK THE RANGES ####
stack_ranges <- function(species) {
  r <- rng[rng$sci_name %in% species, ]
  r <- to_map(r)
  acc <- terra::rast(tmpl); terra::values(acc) <- 0L
  for (i in seq_len(nrow(r))) {
    # touches = TRUE: a very small range still marks the cells it touches
    one <- terra::rasterize(terra::vect(r[i, ]), tmpl, field = 1, background = 0, touches = TRUE)
    acc <- acc + one
    if (i %% 25 == 0) message(sprintf("    %d / %d species", i, nrow(r)))
  }
  acc <- terra::mask(acc, land)
  acc[acc == 0] <- NA
  acc
}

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

#### 3. MAPS, GEOTIFFS AND NUMBERS ####
numbers <- list()
for (v in VERSIONS) {
  message("Version: ", v)
  ras <- stack_ranges(sets[[v]])
  terra::writeRaster(ras, file.path(OUT_DIR, sprintf("rr_richness_%s_%dkm.tif", v, CELL_KM)), overwrite = TRUE)

  # per NCI area: highest and mean overlap inside the area
  # touches = TRUE: small reserves (< 1 cell) still get the cells they touch
  ex <- terra::extract(ras, terra::vect(pa_m), fun = max, na.rm = TRUE, touches = TRUE)
  pa_stat <- data.frame(area_code = pa_m$area_code, norm_name = pa_m$norm_name, pais = pa_m$pais,
                        max_overlap = suppressWarnings(as.numeric(ex[, 2])))
  pa_stat$max_overlap[!is.finite(pa_stat$max_overlap)] <- 0
  if (v == "nci") write.csv(pa_stat[order(-pa_stat$max_overlap), ], file.path(OUT_DIR, "rr_by_nci_area.csv"),
                            row.names = FALSE, fileEncoding = "UTF-8")
  mx  <- terra::global(ras, "max", na.rm = TRUE)[1, 1]
  peak_cells <- terra::xyFromCell(ras, which(terra::values(ras) == mx))
  peak_pt <- sf::st_as_sf(as.data.frame(peak_cells), coords = c("x", "y"), crs = CRS_MAP)
  in_pa <- lengths(sf::st_intersects(peak_pt, pa_m)) > 0
  peak_ll <- sf::st_coordinates(sf::st_transform(peak_pt[1, ], 4326))
  near_pa <- pa_m$norm_name[sf::st_nearest_feature(peak_pt[1, ], pa_m)]
  peak_ctry <- ctry_m[[intersect(c("pais", "norm_name"), names(ctry_m))[1]]][
    sf::st_nearest_feature(peak_pt[1, ], ctry_m)]
  numbers[[v]] <- data.frame(
    version = v,
    item = c("species stacked", "peak overlap (species in one cell)", "peak cells (count)",
             "peak cells inside an NCI area", "peak location (lon, lat)", "peak country",
             "NCI area nearest to the peak", "highest overlap inside any NCI area",
             "NCI area(s) with that highest overlap"),
    value = c(length(sets[[v]]), mx, nrow(peak_cells), sum(in_pa),
              sprintf("%.3f, %.3f", peak_ll[1], peak_ll[2]), peak_ctry, near_pa,
              max(pa_stat$max_overlap),
              paste(head(pa_stat$norm_name[pa_stat$max_overlap == max(pa_stat$max_overlap)], 5), collapse = "; ")))

  # map
  df <- as.data.frame(ras, xy = TRUE, na.rm = TRUE); names(df)[3] <- "n"
  df$x <- round(df$x); df$y <- round(df$y)    # exact cell centres
  # Frame = MAINLAND only (pieces > 10,000 km2): small islands (Galapagos, San
  # Andres) would otherwise stretch the frame and pull a corner of Mexico in.
  parts <- suppressWarnings(sf::st_cast(sf::st_cast(ctry_m, "MULTIPOLYGON"), "POLYGON"))
  parts <- parts[as.numeric(sf::st_area(parts)) > 1e10, ]
  nm <- tolower(iconv(parts[[intersect(c("pais", "norm_name"), names(parts))[1]]], to = "ASCII//TRANSLIT"))
  view <- if (MAP_EXTENT == "andes") sf::st_bbox(parts[!grepl("mexico", nm), ]) else sf::st_bbox(parts)
  p <- ggplot() +
    geom_sf(data = ctry_m, fill = BG_COL, colour = "grey60", linewidth = 0.25) +
    geom_raster(data = df, aes(x, y, fill = n)) +
    geom_sf(data = ctry_m, fill = NA, colour = "grey60", linewidth = 0.25) +
    geom_sf(data = pa_m, fill = NA, colour = scales::alpha("white", 0.8), linewidth = PA_LINE) +
    scale_fill_gradientn(colours = RAMP, name = "Range-restricted\nspecies", trans = COLOUR_STRETCH,
                         breaks = unique(c(1, round(mx / 4), round(mx / 2), mx)), limits = c(1, mx)) +
    coord_sf(crs = CRS_MAP, xlim = view[c("xmin", "xmax")], ylim = view[c("ymin", "ymax")], expand = TRUE) +
    theme_void() +
    theme(plot.background = element_rect(fill = BG_COL, colour = NA),
          panel.background = element_rect(fill = BG_COL, colour = NA),
          legend.position = c(0.04, 0.05), legend.justification = c(0, 0),
          legend.title = element_text(colour = "white", size = 11),
          legend.text = element_text(colour = "white", size = 10),
          legend.key.height = unit(1.2, "cm"))
  # (ggplot warns "uneven intervals" for rasters on coord_sf; the cells are exact, the warning is harmless)
  suppressWarnings(ggsave(file.path(OUT_DIR, sprintf("fig_rr_map_%s.png", v)), p, width = 8.27, height = 11.69,
                          dpi = DPI, device = if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else "png"))
  message("  saved fig_rr_map_", v, ".png")
  if (v == "five_countries")
    numbers[["five_panels"]] <- two_panel(ras, df, mx, ctry_m, pa_m, pa_stat$norm_name, pa_stat$max_overlap,
                                          parts, nm, "Range-restricted\nspecies", file.path(OUT_DIR, "fig_rr_map_five_countries.png"))
}
nums <- do.call(rbind, numbers)
write.csv(nums, file.path(OUT_DIR, "rr_map_numbers.csv"), row.names = FALSE, fileEncoding = "UTF-8")
print(nums, row.names = FALSE)
message("\nDone. Caption: 'Cumulative IUCN range maps of range-restricted reptiles ",
        "(IUCN global range at or below the threshold in range_threshold_reptiles.csv); range maps, not Area of Habitat.'")
