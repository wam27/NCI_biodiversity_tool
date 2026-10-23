# =============================================================================
# mammal_v2_18_maps.R          NCI Biodiversity Assessment - REPORT No. 03 (MAMMALS): MAPS (P6)
#
# FIVE MAPS (A4 portrait PNG, 300 dpi, navy background as the reptile and mammal pages)
#   map1_richness           species predicted in each NCI protected area (MDD v1.2 maps)
#   map2_range_rarity       range rarity (primary priority index), x10,000 for readable numbers
#   map3_records_effort     GBIF records per area (effort classes); pink outline = at least one
#                           detection group adequately surveyed
#   map4_rr_nci             cumulative MDD range maps of the 62 range-restricted species present
#   map4_rr_five_countries  ... of all 236 range-restricted species of the five countries
#                           (shows hotspots NCI does not yet cover)
#   map5_survey_priority    the 70 NCI areas with NO record: colour = threatened species predicted
#
# Also writes for ArcGIS Pro:
#   mammal_pa_metrics.gpkg           the 185 NCI areas with every metric and the record counts
#   rr_richness_*_1km.tif            the cumulative range-restricted rasters
# and  fig_map_numbers.csv  with the numbers for the captions.
#
# HONEST CAPTIONS: polygons are drawn with an outline of their own colour so that small
# reserves remain visible at this scale; MDD range maps are drawn generously (they include
# unsuitable habitat inside the outline), so map 4 shows where narrow-range species COULD occur.
# Mexico (4 protected areas) is outside the Andes frame; set MAP_EXTENT <- "all" to include it.
#
# RUN: after scripts 11 and 16 (restart R first). Edit only SECTION 0.
#   First test with CELL_KM <- 5 (about 2 minutes), then CELL_KM <- 1 (5-15 minutes).
# PACKAGES: sf, terra, dplyr, ggplot2, ragg, data.table
# Send me  mammal_v2_18_maps_log.txt  (v2 folder) and look at the PNG files.
# =============================================================================
suppressPackageStartupMessages({ library(sf); library(terra); library(dplyr); library(ggplot2) })

#### 0. SETTINGS ####
PROJECT_DIR <- "Z:/NCI_2026/"
IN      <- "Data/Lists/List of Mammals/v2/"
RDS_DIR <- "Data/RDS/"
SRC     <- "Data/Ranges/MAMMALS_MDD/MDD_ALL_spatial.gpkg"
OUT_DIR <- "Docs/Report_supp/Mammals/figures_v2/"
THRESHOLD_KM2 <- 30000
RUN_MAPS <- c("map1", "map2", "map3", "map4", "map5")   # remove names to skip a map
CELL_KM  <- 1                    # raster cell for map 4 (use 5 for a quick test)
CRS_MAP  <- "+proj=moll +lon_0=-80 +datum=WGS84 +units=m"   # equal-area
BG_COL   <- "#0d1b4c"
RAMP     <- c("#2a5aa8", "#3f86c6", "#7db4d8", "#d9cf7a", "#f5d63d", "#fff7a8")   # low -> high
GREY_FILL <- "#5b6485"           # areas without data / background polygons
PA_LINE  <- 0.12
DPI      <- 300
MAP_EXTENT <- "andes"            # "andes" = Colombia to Bolivia; "all" = also Mexico
EFFORT_COL <- c("none" = "#5b6485", "1-9" = "#2a5aa8", "10-99" = "#7db4d8", "100-999" = "#f5d63d", "1000+" = "#fff7a8")
ADEQ_COL <- "#ff4d6d"

LOG <- file.path(PROJECT_DIR, IN, "mammal_v2_18_maps_log.txt")
setwd(PROJECT_DIR)
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
sf::sf_use_s2(FALSE)
norm <- function(x) trimws(gsub("_", " ", x))
rd <- function(f) { x <- read.csv(file.path(IN, f), check.names = FALSE, stringsAsFactors = FALSE, encoding = "UTF-8")
  if ("area_code" %in% names(x)) x$area_code <- as.character(x$area_code); x }
png_dev <- if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else "png"
numbers <- list()
add_num <- function(map, item, value) numbers[[length(numbers) + 1]] <<- data.frame(map = map, item = item, value = as.character(value))

main <- function() {
  cat("\n===== 1. Load =====\n")
  met <- rd("mammal_v12_metrics_by_area.csv"); met <- met[met$layer == "pa", ]
  pr  <- rd("mammal_v12_occ_pred_vs_rec_by_area.csv"); pr <- pr[pr$layer == "pa", ]
  b   <- rd("mammal_v12_backbone.csv")
  lg  <- rd("mammal_v12_species_area_long.csv")
  pa  <- readRDS(file.path(RDS_DIR, "pa_sf.rds")); pa$area_code <- as.character(pa$area_code)
  ctry <- readRDS(file.path(RDS_DIR, "countries_sf.rds"))
  to_map <- function(x) sf::st_make_valid(sf::st_transform(x, CRS_MAP))
  ctry_m <- to_map(ctry); pa_m <- to_map(pa)
  ne <- sf::st_is_empty(pa_m); if (any(ne)) { cat(sprintf("%d NCI features without geometry left out\n", sum(ne))); pa_m <- pa_m[!ne, ] }

  keep <- c("area_code", "richness", "n_threatened", "n_range_restricted", "n_endemic_country", "range_rarity", "wege", "area_km2")
  d <- merge(pa_m[, "area_code"], met[, keep], by = "area_code", all.x = TRUE)
  d <- merge(d, pr[, c("area_code", "n_records", "n_species_recorded", "effort_class", "n_guilds_adequate",
                       "n_predicted", "n_threatened_predicted", "precision", "recovery")], by = "area_code", all.x = TRUE)
  d$norm_name <- met$norm_name[match(d$area_code, met$area_code)]; d$pais <- met$pais[match(d$area_code, met$area_code)]
  d$range_rarity_x1e4 <- d$range_rarity * 1e4
  d$effort_class <- factor(d$effort_class, levels = names(EFFORT_COL))
  d$adequate <- d$n_guilds_adequate > 0
  cat(sprintf("NCI areas with geometry and metrics: %d of %d\n", sum(!is.na(d$richness)), nrow(d)))
  sf::st_write(sf::st_transform(d, 4326), file.path(OUT_DIR, "mammal_pa_metrics.gpkg"), delete_dsn = TRUE, quiet = TRUE)
  cat("written: mammal_pa_metrics.gpkg (for ArcGIS Pro)\n")

  # frame = MAINLAND only (pieces > 10,000 km2); Galapagos and islands would stretch it
  parts <- suppressWarnings(sf::st_cast(sf::st_cast(ctry_m, "MULTIPOLYGON"), "POLYGON"))
  parts <- parts[as.numeric(sf::st_area(parts)) > 1e10, ]
  nm <- tolower(iconv(parts[[intersect(c("pais", "norm_name"), names(parts))[1]]], to = "ASCII//TRANSLIT"))
  view <- if (MAP_EXTENT == "andes") sf::st_bbox(parts[!grepl("mexico", nm), ]) else sf::st_bbox(parts)

  base_theme <- theme_void() + theme(plot.background = element_rect(fill = BG_COL, colour = NA),
        panel.background = element_rect(fill = BG_COL, colour = NA),
        legend.position = c(0.04, 0.05), legend.justification = c(0, 0),
        legend.title = element_text(colour = "white", size = 11), legend.text = element_text(colour = "white", size = 10),
        legend.key.height = unit(1.2, "cm"))
  frame <- function() coord_sf(crs = CRS_MAP, xlim = view[c("xmin", "xmax")], ylim = view[c("ymin", "ymax")], expand = TRUE)
  backdrop <- function() geom_sf(data = ctry_m, fill = "#16296b", colour = "grey60", linewidth = 0.25)
  save_map <- function(p, name) { suppressWarnings(ggsave(file.path(OUT_DIR, paste0(name, ".png")), p, width = 8.27, height = 11.69, dpi = DPI, device = png_dev))
    cat(sprintf("saved %s.png\n", name)) }
  brk <- function(hi) unique(signif(hi * c(0.04, 0.25, 0.5, 1), 2))

  # continuous map of one variable over the NCI areas (outline = fill colour so small areas stay visible)
  choropleth <- function(var, title, name, trans = "sqrt") {
    x <- d[!is.na(d[[var]]) & d[[var]] > 0, ]; x <- x[order(x[[var]]), ]
    hi <- max(x[[var]]); lo <- min(x[[var]])
    p <- ggplot() + backdrop() +
      geom_sf(data = d[is.na(d[[var]]) | d[[var]] <= 0, ], fill = GREY_FILL, colour = GREY_FILL, linewidth = 0.4) +
      geom_sf(data = x, aes(fill = .data[[var]], colour = .data[[var]]), linewidth = 0.45) +
      geom_sf(data = ctry_m, fill = NA, colour = "grey60", linewidth = 0.25) +
      scale_fill_gradientn(colours = RAMP, name = title, trans = trans, limits = c(lo, hi), breaks = brk(hi)) +
      scale_colour_gradientn(colours = RAMP, trans = trans, limits = c(lo, hi), guide = "none") +
      frame() + base_theme
    save_map(p, name)
    top <- x[order(-x[[var]]), ][1:3, ]
    add_num(name, "highest value", signif(hi, 4)); add_num(name, "top 3 areas", paste(top$norm_name, collapse = "; "))
    add_num(name, "areas shown / areas with value 0 or missing", sprintf("%d / %d", nrow(x), nrow(d) - nrow(x)))
  }

  cat("\n===== 2. Maps 1 and 2: richness and range rarity =====\n")
  if ("map1" %in% RUN_MAPS) choropleth("richness", "Species\npredicted", "map1_richness", "identity")
  if ("map2" %in% RUN_MAPS) choropleth("range_rarity_x1e4", "Range rarity\n(x 10,000)", "map2_range_rarity", "sqrt")

  cat("\n===== 3. Map 3: records and survey adequacy =====\n")
  if ("map3" %in% RUN_MAPS) {
    x <- d[order(d$effort_class), ]
    p <- ggplot() + backdrop() +
      geom_sf(data = x, aes(fill = effort_class, colour = effort_class), linewidth = 0.45) +
      geom_sf(data = x[x$adequate %in% TRUE, ], aes(linetype = "At least one detection group\nadequately surveyed"), fill = NA, colour = ADEQ_COL, linewidth = 0.8) +
      geom_sf(data = ctry_m, fill = NA, colour = "grey60", linewidth = 0.25) +
      scale_fill_manual(values = EFFORT_COL, name = "GBIF records\nin the area", drop = FALSE) +
      scale_colour_manual(values = EFFORT_COL, guide = "none") +
      scale_linetype_manual(values = "solid", name = NULL, guide = guide_legend(override.aes = list(colour = ADEQ_COL, fill = NA))) +
      frame() + base_theme
    save_map(p, "map3_records_effort")
    for (k in names(EFFORT_COL)) add_num("map3_records_effort", paste("areas with records:", k), sum(d$effort_class == k, na.rm = TRUE))
    add_num("map3_records_effort", "areas with at least one adequately surveyed group", sum(d$adequate, na.rm = TRUE))
  }

  cat("\n===== 4. Map 5: survey priority (areas with no record) =====\n")
  if ("map5" %in% RUN_MAPS) {
    z <- d[d$n_records %in% 0, ]; z <- z[order(z$n_threatened_predicted), ]; hi <- max(z$n_threatened_predicted, na.rm = TRUE)
    p <- ggplot() + backdrop() +
      geom_sf(data = d[!(d$n_records %in% 0), ], fill = "#2b3a78", colour = "#2b3a78", linewidth = 0.4) +
      geom_sf(data = z, aes(fill = n_threatened_predicted, colour = n_threatened_predicted), linewidth = 0.6) +
      geom_sf(data = ctry_m, fill = NA, colour = "grey60", linewidth = 0.25) +
      scale_fill_gradientn(colours = c("#7db4d8", "#f5d63d", "#ff7a45", "#ff4d6d"), name = "Threatened species\npredicted (areas\nwith NO record)", limits = c(0, hi)) +
      scale_colour_gradientn(colours = c("#7db4d8", "#f5d63d", "#ff7a45", "#ff4d6d"), limits = c(0, hi), guide = "none") +
      frame() + base_theme
    save_map(p, "map5_survey_priority")
    add_num("map5_survey_priority", "areas with no record", nrow(z))
    add_num("map5_survey_priority", "most threatened species predicted in an area with no record", hi)
    add_num("map5_survey_priority", "top areas (largest threatened count)", paste(head(z$norm_name[order(-z$n_threatened_predicted)], 5), collapse = "; "))
    add_num("map5_survey_priority", "areas with no record shown outside the Andes frame (Mexico)", sum(z$pais %in% c("Mexico", "mexico", "México")))
  }

  cat("\n===== 5. Map 4: range-restricted species (cumulative MDD range maps) =====\n")
  if ("map4" %in% RUN_MAPS) {
    sp <- b[b$id12 %in% lg$id12 & b$realm_class != "marine" & !is.na(b$map_area_km2) & b$map_area_km2 <= THRESHOLD_KM2, ]
    sets <- list(nci = sp$name12[sp$id12 %in% lg$id12[lg$layer == "pa"]],
                 five_countries = sp$name12[sp$id12 %in% lg$id12[lg$layer == "country"]])
    cat(sprintf("range-restricted species: %d in NCI areas | %d in the five countries\n", length(sets$nci), length(sets$five_countries)))
    lyr <- sf::st_layers(SRC)$name[1]
    want <- unique(c(gsub(" ", "_", sets$five_countries), sets$five_countries))
    q <- sprintf('SELECT * FROM "%s" WHERE sciname IN (%s)', lyr, paste0("'", gsub("'", "''", want), "'", collapse = ","))
    cat("reading the range maps of these species from the 12.5 GB file (may take a few minutes)...\n")
    rng <- sf::st_read(SRC, query = q, quiet = TRUE)
    rng$name12 <- norm(rng$sciname)
    cat(sprintf("range maps read: %d of %d species\n", length(unique(rng$name12)), length(sets$five_countries)))
    miss <- setdiff(sets$five_countries, rng$name12); if (length(miss)) cat("   not found in the file:", paste(head(miss, 10), collapse = "; "), "\n")
    rng <- sf::st_make_valid(rng)
    land <- terra::vect(sf::st_union(ctry_m))
    cs <- CELL_KM * 1000; e <- terra::ext(land)
    tmpl <- terra::rast(terra::ext(floor(e$xmin / cs) * cs, ceiling(e$xmax / cs) * cs, floor(e$ymin / cs) * cs, ceiling(e$ymax / cs) * cs),
                        resolution = cs, crs = CRS_MAP)
    for (v in names(sets)) {
      cat("version:", v, "\n")
      r <- to_map(rng[rng$name12 %in% sets[[v]], ])
      acc <- terra::rast(tmpl); terra::values(acc) <- 0L
      for (i in seq_len(nrow(r))) {
        acc <- acc + terra::rasterize(terra::vect(r[i, ]), tmpl, field = 1, background = 0, touches = TRUE)   # touches: tiny ranges still mark their cells
        if (i %% 25 == 0) cat(sprintf("    %d / %d species\n", i, nrow(r)))
      }
      acc <- terra::mask(acc, land); acc[acc == 0] <- NA
      terra::writeRaster(acc, file.path(OUT_DIR, sprintf("rr_richness_%s_%dkm.tif", v, CELL_KM)), overwrite = TRUE)
      mx <- terra::global(acc, "max", na.rm = TRUE)[1, 1]
      ex <- terra::extract(acc, terra::vect(pa_m), fun = max, na.rm = TRUE, touches = TRUE)
      pa_max <- suppressWarnings(as.numeric(ex[, 2])); pa_max[!is.finite(pa_max)] <- 0
      peak <- terra::xyFromCell(acc, which(terra::values(acc) == mx))
      pk <- sf::st_as_sf(as.data.frame(peak), coords = c("x", "y"), crs = CRS_MAP)
      near <- met$norm_name[match(pa_m$area_code[sf::st_nearest_feature(pk[1, ], pa_m)], met$area_code)]
      df <- as.data.frame(acc, xy = TRUE, na.rm = TRUE); names(df)[3] <- "n"; df$x <- round(df$x); df$y <- round(df$y)
      p <- ggplot() + backdrop() + geom_raster(data = df, aes(x, y, fill = n)) +
        geom_sf(data = ctry_m, fill = NA, colour = "grey60", linewidth = 0.25) +
        geom_sf(data = pa_m, fill = NA, colour = scales::alpha("white", 0.8), linewidth = PA_LINE) +
        scale_fill_gradientn(colours = RAMP, name = "Range-restricted\nspecies", trans = "sqrt",
                             breaks = unique(c(1, round(mx / 4), round(mx / 2), mx)), limits = c(1, mx)) +
        frame() + base_theme
      save_map(p, paste0("map4_rr_", v))
      nm4 <- paste0("map4_rr_", v)
      add_num(nm4, "species stacked", length(sets[[v]])); add_num(nm4, "peak overlap (species in one cell)", mx)
      add_num(nm4, "peak cells (count)", nrow(peak)); add_num(nm4, "NCI area nearest to the peak", near)
      add_num(nm4, "highest overlap inside any NCI area", max(pa_max))
      add_num(nm4, "NCI areas with overlap 0 (no range-restricted range map touches them)", sum(pa_max == 0))
      if (v == "nci") write.csv(data.frame(area_code = pa_m$area_code, norm_name = met$norm_name[match(pa_m$area_code, met$area_code)],
            max_overlap = pa_max)[order(-pa_max), ], file.path(OUT_DIR, "rr_by_nci_area.csv"), row.names = FALSE, fileEncoding = "UTF-8")
    }
  }

  nums <- do.call(rbind, numbers)
  write.csv(nums, file.path(OUT_DIR, "fig_map_numbers.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  cat("\n===== Numbers for the captions =====\n"); print(nums, row.names = FALSE)
  cat("\nDone. Files are in ", OUT_DIR, "\n",
      "Captions: MDD v1.2 range maps (generous outlines, not habitat); range-restricted = whole-range map <= 30,000 km2.\n", sep = "")
}

sink(LOG, split = TRUE)
tryCatch(main(), error = function(e) cat("\nSTOPPED:", conditionMessage(e), "\n"), finally = sink())
