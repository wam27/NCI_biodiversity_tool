#..............................................................................
#        NCI BIODIVERSITY - BIRD INFOGRAPHIC FIGURES: SHARED SETTINGS AND HELPERS
#                              fig_birds_common.R   (v1.1, 27 Nov 2026)
#..............................................................................
#
# WHAT THIS IS
#   Not run by itself. fig_birds_ranges_v1.R and fig_birds_occ_v1.R "source" it, so the two
#   bird pages share one set of settings, one way of naming areas and one look
#   (the same idea as fig_mammals_common.R).
#
# WHY THESE SCRIPTS EXIST
#   The bird pages of Report No. 2 were drawn by hand from Report_Richness_CA.R, which read
#   old csv files and the old NCI shapefile (ca_id = row number). These scripts read the SAME
#   files the dashboard reads, so every number and picture equals what the app shows,
#   and they update automatically when the NCI layers change (use after bird_layers_refresh_2611.R).
#
# DATA READ (all small; nothing from the 17 GB eBird files)
#   Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473_v3.parquet   (ranges, per area)
#   Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_AOI_v5.parquet                    (eBird records, per area, in BirdLife names)
#   Data/Lists/List of Birds/spp_slim.parquet                                         (species table, ranges)
#   Data/Lists/dashboard_bird_species_v5.csv                                          (species table, records; BirdLife names)
#   Data/Lists/dashboard_area_names_v5.csv                                            (official area names)
#   Data/RDS/pa_sf.rds, countries_sf.rds
#
# v1.1 (27 Nov 2026): the records page now reads the SAME BirdLife-named files as the dashboard
#   (round 18/19). Run bird_occ_birdlife_2611.R after bird_layers_refresh_2611.R, then these figures.
#   Area labels come from the master's area names (accents kept; no more 'Yasgolca-santa Lucia').
#
# PACKAGES: sf, dplyr, ggplot2, data.table, arrow, viridisLite, ggforce, ragg
#..............................................................................

suppressPackageStartupMessages({ library(sf); library(dplyr); library(ggplot2); library(data.table) })
if (!exists("PROJECT_DIR")) PROJECT_DIR <- "Z:/NCI_2026/"
setwd(PROJECT_DIR)

#### 0. SETTINGS (shared) ####
RANGE_PQ   <- "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473_v3.parquet"
OCC_PQ     <- "Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_AOI_v5.parquet"   # eBird records, BirdLife names
SPP_PQ     <- "Data/Lists/List of Birds/spp_slim.parquet"
OCC_SPP_CSV    <- "Data/Lists/dashboard_bird_species_v5.csv"      # one row per bird species (BirdLife names)
AREA_NAMES_CSV <- "Data/Lists/dashboard_area_names_v5.csv"        # official area names (master v5)
RDS_DIR    <- "Data/RDS/"

LAYER         <- "pa"      # NCI conservation areas
TOP_N_RICH    <- 20
TOP_N_THREAT  <- 10
TOP_N_FAMILY  <- 10
TOP_N_ENDEMIC <- 10
ZOOM_COUNTRY  <- "Ecuador"        # the zoomed threatened-species map (Report No. 2 shows Ecuador)
N_ANDES       <- c("Colombia", "Ecuador", "Peru", "Bolivia")   # as written in the data (no accents)
MEXICO        <- "Mexico"
RICHNESS_PALETTE <- "turbo"       # "turbo" (as in Report No. 2), "mako" or "rocket"
NO_RECORD_COLOUR <- "#9a9a9a"     # areas without eBird records (occurrence page only)
FONT <- "sans"                    # e.g. "Lato" if installed on your PC
DPI  <- 300

IUCN_COLS <- c(LC = "#4F5BD5", NT = "#9B6BE8", VU = "#3A2C9E", EN = "#7A1FD1",
               CR = "#1E1446", EW = "#5b5b5b", EX = "#000000", DD = "#8C8C8C", NE = "#4A4A4A")
IUCN_LABS <- c(LC = "Least Concern", NT = "Near Threatened", VU = "Vulnerable",
               EN = "Endangered", CR = "Critically Endangered", EW = "Extinct in the Wild",
               EX = "Extinct", DD = "Data Deficient", NE = "Not Evaluated")
THR <- c("CR", "EN", "VU")
COUNTRY_NAME <- c(Ecuador = "Ecuador", Peru = "Per\u00fa", Colombia = "Colombia", Bolivia = "Bolivia",
                  Mexico = "M\u00e9xico")                      # display names (\u codes: Windows-safe)
MIGRATION_COLS <- c("Not a Migrant" = "#cfcfcf", "Full Migrant" = "#2e8b57",
                    "Altitudinal Migrant" = "#e8a43a", "Nomadic" = "#5a3e85", "Unknown" = "#8c8c8c")

dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
sf::sf_use_s2(FALSE)

#### 1. READING AND SMALL HELPERS ####
# parquet needs the 'arrow' package (the dashboard already uses it)
if (!exists("read_pq")) read_pq <- function(path) {
  if (!requireNamespace("arrow", quietly = TRUE)) stop("Please run install.packages(\"arrow\") once.")
  if (!file.exists(path)) stop("Missing file: ", path, "  (did you run setwd(\"Z:/NCI_2026\") ?)")
  as.data.frame(arrow::read_parquet(path))
}
# the per-area files hold each area's species as one text "Genus species; Genus species; ..."
# -> one row per area x species
explode <- function(d) {
  d <- as.data.table(d)[!is.na(spp_list) & spp_list != "", .(area_code, pais, spp_list)]
  d[, .(sci_name = trimws(unlist(strsplit(spp_list, ";", fixed = TRUE)))), by = .(area_code, pais)][sci_name != ""]
}
fam_title <- function(x) ifelse(is.na(x) | x == "", NA_character_, paste0(toupper(substr(x, 1, 1)), tolower(substring(x, 2))))
pct_lab <- function(x) ifelse(100 * x < 1, sprintf("%.1f%%", 100 * x), sprintf("%.0f%%", 100 * x))
fmt <- function(x) format(x, big.mark = ",", trim = TRUE)
cat_factor <- function(x) {                       # IUCN category -> factor (missing = Not Evaluated)
  x <- ifelse(is.na(x) | x == "", "NE", x)
  factor(x, levels = names(IUCN_COLS))
}
trend_table <- function(x) table(factor(ifelse(is.na(x) | x == "", "Unknown", x),
                                        levels = c("Unknown", "Stable", "Decreasing", "Increasing")))
migration_table <- function(x) table(factor(ifelse(is.na(x) | x == "", "Unknown", x), levels = names(MIGRATION_COLS)))

pa_sf   <- readRDS(file.path(RDS_DIR, "pa_sf.rds"))
ctry_sf <- readRDS(file.path(RDS_DIR, "countries_sf.rds"))
n_areas <- length(unique(pa_sf$area_code))

#### 2. SHORT AREA NAMES (same rules as the amphibian / reptile / mammal pages) ####
SMALL <- c("de", "del", "la", "las", "los", "el", "y", "e")
title_es <- function(x) vapply(x, function(s) {
  if (is.na(s)) return(NA_character_)
  if (grepl("[[:lower:]]", s)) return(s)            # already mixed case (as in the master): keep as written
  w <- strsplit(tolower(s), " ")[[1]]
  w <- ifelse(seq_along(w) > 1 & w %in% SMALL, w, paste0(toupper(substr(w, 1, 1)), substring(w, 2)))
  w <- gsub("-([[:alpha:]])", "-\\U\\1", w, perl = TRUE)      # Alto Nanay-Pintuyacu, not Nanay-pintuyacu
  paste(w, collapse = " ")
}, "", USE.NAMES = FALSE)
short_name <- function(x) { x <- title_es(x); x <- gsub("^(acus) provincial de ", "\\1 ", x, ignore.case = TRUE); gsub("^Comunal ", "", x, ignore.case = TRUE) }
SHORT_NAME_FIX <- c(
  "Ca\u00f1ones de los r\u00edos Melcocho y Santo Domingo" = "R\u00edos Melcocho y Santo Domingo",   # master spelling (v5)
  "Cuchillas de el Tigre, el Cal\u00f3n y la Osa" = "El Tigre, El Cal\u00f3n y La Osa",
  "P\u00e1ramo de Vida Maitam\u00e1 - Sons\u00f3n"   = "P\u00e1ramo de Vida Maitam\u00e1",
  "Canones de los Rios Melcocho y Santo Domingo" = "R\u00edos Melcocho y Santo Domingo",
  "Cuchillas de el Tigre, el Calon y la Osa"     = "El Tigre, El Cal\u00f3n y La Osa",
  "Paramo de Vida Maitama - Sonson"              = "P\u00e1ramo de Vida Maitam\u00e1",
  "Alto Nanay-pintuyacu-chambira"                = "Alto Nanay-Pintuyacu-Chambira",
  "El Garzal de Santa Maria de Fatima"           = "El Garzal de Santa Mar\u00eda de F\u00e1tima",
  "Bosques, Marmoles y Pantagoras"               = "Bosques, M\u00e1rmoles y Pant\u00e1goras",
  "Acmus el Chaco"                               = "Acmus El Chaco",
  "Acmus Pinas"                                  = "Acmus Pi\u00f1as",
  "Acus del Condor Andino"                       = "Acus del C\u00f3ndor Andino",
  "Acmus Ona"                                    = "Acmus O\u00f1a",
  "Acmus Sucua"                                  = "Acmus Suc\u00faa",
  "Selva Pluvial Central las Siete Sabias - Esperanza de Vida" = "Selva Pluvial Central las Siete Sabias",
  "Parque la Colorada de Alamos"                 = "Parque La Colorada de \u00c1lamos",
  "Cienaga de Barbacoas"                         = "Ci\u00e9naga de Barbacoas",
  "Acmus Fuentes de Agua Para Pastaza"           = "Acmus Fuentes de Agua para Pastaza")
# label for every area code. Names that two areas share (two "Cazaderos", two "Pisaca") get the area code
# added, because bar charts need unique labels. Works from ALL areas, so every page labels them alike.
AREA_NAMES <- if (file.exists(AREA_NAMES_CSV)) utils::read.csv(AREA_NAMES_CSV, stringsAsFactors = FALSE, fileEncoding = "UTF-8") else {
  message("Area names file not found (", AREA_NAMES_CSV, "): labels use the names in the occurrence file."); NULL }
make_labels <- function(area_names) {            # data frame with area_code + norm_name
  an <- unique(area_names[, c("area_code", "norm_name")])
  nm  <- an$norm_name
  if (!is.null(AREA_NAMES)) {                      # official name from the master where there is one
    m  <- AREA_NAMES$area_name[match(an$area_code, AREA_NAMES$area_code)]
    nm <- ifelse(is.na(m) | m == "", nm, m)
  }
  lab <- short_name(nm)
  lab <- unname(ifelse(lab %in% names(SHORT_NAME_FIX), SHORT_NAME_FIX[lab], lab))
  dup <- unique(lab[duplicated(lab)])
  if (length(dup)) message("Areas sharing a name (code added to the label): ", paste(dup, collapse = ", "))
  lab <- ifelse(lab %in% dup, paste0(lab, " (", an$area_code, ")"), lab)
  setNames(lab, an$area_code)
}

#### 3. LOOK AND SAVE ####
theme_clean <- theme_void(base_family = FONT) +
  theme(plot.background = element_rect(fill = "transparent", colour = NA),
        panel.background = element_rect(fill = "transparent", colour = NA),
        legend.background = element_rect(fill = "transparent", colour = NA))
save_png <- function(p, file, w, h) {
  ggsave(file.path(OUT_DIR, file), p, width = w, height = h, dpi = DPI, bg = "transparent",
         device = if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else "png")
  message("  saved ", file)
}
pal <- switch(RICHNESS_PALETTE,
              turbo  = viridisLite::turbo(100, begin = 0.1, end = 0.95),
              mako   = rev(viridisLite::mako(100, begin = 0.15, end = 0.95)),
              rocket = rev(viridisLite::rocket(100, begin = 0.15, end = 0.95)))
thr_pal <- rev(viridisLite::rocket(100, begin = 0.05, end = 0.92))

#### 4. PLOT BUILDERS (used by both pages) ####
# 4a. horizontal bars, area names written to the LEFT of the bars
bar_chart <- function(d, vcol, cols, file, w, h) {          # d: rows in the order to show, with $label
  d$v <- d[[vcol]]; d$label <- factor(d$label, levels = rev(d$label))
  p <- ggplot(d, aes(x = v, y = label, fill = v)) +
    geom_col(width = 0.82) +
    geom_text(aes(label = v), hjust = -0.15, colour = "grey20", family = FONT, size = 3.6) +
    scale_fill_gradientn(colours = cols, guide = "none") +
    scale_x_continuous(expand = expansion(mult = c(0, 0.12))) + coord_cartesian(clip = "off") + theme_clean +
    theme(axis.text.y = element_text(family = FONT, size = 10, colour = "grey25", hjust = 1, margin = margin(r = 4)),
          plot.margin = margin(5, 28, 5, 5))        # room on the right so the numbers are never cut
  save_png(p, file, w, h)
}
GRAD_RICH   <- grDevices::colorRampPalette(c("#d4dc4e", "#e8a43a", "#d9541e", "#8b1a0e"))(100)
GRAD_THREAT <- grDevices::colorRampPalette(c("#a0256a", "#5a1d5e", "#140f2d"))(100)
GRAD_ENDEM  <- grDevices::colorRampPalette(c("#7fc8a9", "#2e8b57", "#0b3d2e"))(100)

# 4b. maps. vals = pa_sf with the column to colour (and 'pais'); NA = no data.
#     no_data_label: if given, NA areas are drawn grey with that legend key; otherwise they are not drawn.
mainland <- function(g, lon_min) {                           # drops far islands (Galapagos ...) from the frame
  parts <- sf::st_cast(sf::st_geometry(sf::st_union(g)), "POLYGON")
  lon   <- sf::st_coordinates(sf::st_centroid(parts))[, 1]
  sf::st_sf(geometry = parts[lon > lon_min])
}
region_map <- function(vals, vcol, cols, lim, fill_name, regions, file, w, h, legend_pos,
                       lon_min = -84, no_data_label = NULL) {
  ctr <- ctry_sf[ctry_sf$pais %in% regions, ]
  ext <- sf::st_bbox(mainland(ctr, lon_min))
  d <- vals[vals$pais %in% regions, ]; d$v <- d[[vcol]]
  p <- ggplot() + geom_sf(data = ctr, fill = "#e3e3e3", colour = "white", linewidth = 0.4)
  if (!is.null(no_data_label) && any(is.na(d$v)))
    p <- p + geom_sf(data = d[is.na(d$v), ], aes(alpha = no_data_label), fill = NO_RECORD_COLOUR,
                     colour = NO_RECORD_COLOUR, linewidth = 0.15) +
      scale_alpha_manual(values = setNames(1, no_data_label), name = NULL,
                         guide = guide_legend(order = 2, override.aes = list(colour = NA)))
  p <- p + geom_sf(data = d[!is.na(d$v), ], aes(fill = v, colour = v), linewidth = 0.15) +
    scale_fill_gradientn(colours = cols, limits = lim, name = fill_name, guide = guide_colourbar(order = 1),
                         breaks = function(l) { b <- pretty(l); b[b == round(b)] }) +   # whole numbers only
    scale_colour_gradientn(colours = cols, limits = lim, guide = "none") +
    coord_sf(xlim = ext[c(1, 3)], ylim = ext[c(2, 4)]) +
    theme_clean + theme(legend.position = legend_pos, legend.title = element_text(face = "bold", size = 9),
                        legend.text = element_text(size = 8), legend.key.height = unit(0.9, "cm"))
  save_png(p, file, w, h)
}

# 4c. species per country: one grey pill per country (ranges page) ...
pills_single <- function(pc, file) {                         # pc: name, species (sorted, largest first)
  pc <- pc |> mutate(x = row_number(), h = species / max(species)); w <- 0.32
  pills <- bind_rows(lapply(seq_len(nrow(pc)), function(i)
    data.frame(id = i, x = pc$x[i] + c(-w, w, w, -w), y = c(0, 0, pc$h[i], pc$h[i]))))
  p <- ggplot() +
    ggforce::geom_shape(data = pills, aes(x, y, group = id), fill = "#d9d9d9", radius = unit(0.25, "cm")) +
    geom_text(data = pc, aes(x, h + 0.06, label = fmt(species)), family = FONT, size = 4.2, colour = "grey30") +
    geom_text(data = pc, aes(x, -0.06, label = name), family = FONT, size = 3.2, colour = "grey35") +
    coord_cartesian(clip = "off") + theme_clean
  save_png(p, file, 4.4, 3.2)
}
# ... or two pills: predicted (grey) next to confirmed (coloured) (occurrence page)
pills_double <- function(pc, file) {                         # pc: name, R, O
  pc <- pc |> mutate(x = row_number(), hR = R / max(R, O), hO = O / max(R, O)); w <- 0.17
  pill <- function(x0, h, id) data.frame(id = id, x = x0 + c(-w, w, w, -w), y = c(0, 0, h, h))
  pills <- bind_rows(lapply(seq_len(nrow(pc)), function(i)
    rbind(cbind(pill(pc$x[i] - 0.19, pc$hR[i], paste0("R", i)), src = "R"),
          cbind(pill(pc$x[i] + 0.19, pc$hO[i], paste0("O", i)), src = "O"))))
  p <- ggplot() +
    ggforce::geom_shape(data = filter(pills, src == "R"), aes(x, y, group = id), fill = "#d9d9d9", radius = unit(0.18, "cm")) +
    ggforce::geom_shape(data = filter(pills, src == "O"), aes(x, y, group = id), fill = "#d9541e", radius = unit(0.18, "cm")) +
    geom_text(data = pc, aes(x - 0.19, hR + 0.06, label = fmt(R)), family = FONT, size = 3.4, colour = "grey45") +
    geom_text(data = pc, aes(x + 0.19, hO + 0.06, label = fmt(O)), family = FONT, size = 3.6, colour = "grey15", fontface = "bold") +
    geom_text(data = pc, aes(x, -0.07, label = name), family = FONT, size = 3.2, colour = "grey35") +
    annotate("rect", xmin = c(0.6, 2.6), xmax = c(0.75, 2.75), ymin = 1.2, ymax = 1.27, fill = c("#d9d9d9", "#d9541e")) +
    annotate("text", x = c(0.8, 2.8), y = 1.235, hjust = 0, size = 3, colour = "grey30", family = FONT,
             label = c("Predicted (range maps)", "Confirmed (eBird)")) +
    coord_cartesian(ylim = c(-0.1, 1.3), clip = "off") + theme_clean
  save_png(p, file, 5.4, 3.6)
}

# 4d. IUCN donut. Big slices: % inside the ring. Small slices (< 5%): name + % outside with a leader line.
donut_plot <- function(cat_tab, file) {
  dn <- data.frame(cat = names(cat_tab), n = as.integer(cat_tab)) |> filter(n > 0) |>
    mutate(share = n / sum(n), end = cumsum(share), start = lag(end, default = 0), mid = (start + end) / 2,
           pct = ifelse(share >= 0.01, sprintf("%.0f%%", 100 * share), sprintf("%.1f%%", 100 * share)),
           inside = share >= 0.05, ang = 2 * pi * mid, lx = sin(ang), ly = cos(ang))
  outl <- dn |> filter(!inside) |> mutate(side = ifelse(lx >= 0, 1, -1)) |>
    group_by(side) |> arrange(desc(ly), .by_group = TRUE) |>
    mutate(ty = { y <- 1.15 * ly; for (k in seq_along(y)[-1]) y[k] <- min(y[k], y[k - 1] - 0.16); y },
           tx = side * 1.32) |> ungroup()
  p <- ggplot() +
    ggforce::geom_arc_bar(data = dn, aes(x0 = 0, y0 = 0, r0 = 0.55, r = 1, start = 2 * pi * start,
                                         end = 2 * pi * end, fill = cat), colour = "white") +
    geom_text(data = filter(dn, inside), aes(0.78 * lx, 0.78 * ly, label = pct), colour = "white", family = FONT, size = 3.8) +
    geom_text(data = filter(dn, inside), aes(1.15 * lx, 1.15 * ly, label = IUCN_LABS[cat], hjust = ifelse(lx >= 0, 0, 1)),
              colour = "grey25", family = FONT, size = 3) +
    geom_segment(data = outl, aes(x = 1.02 * lx, y = 1.02 * ly, xend = tx * 0.97, yend = ty), colour = "grey55", linewidth = 0.3) +
    geom_text(data = outl, aes(tx, ty, label = paste0(IUCN_LABS[cat], "  ", pct), hjust = ifelse(side > 0, 0, 1)),
              colour = "grey25", family = FONT, size = 3) +
    scale_fill_manual(values = IUCN_COLS, guide = "none") +
    coord_fixed(xlim = c(-2.3, 2.3), ylim = c(-1.25, 1.35), clip = "off") + theme_clean
  save_png(p, file, 7, 4.2)
}

# 4e. population trends: rounded squares, area = share of species
trend_plot <- function(trend_tab, file) {
  tr <- data.frame(trend = names(trend_tab), n = as.integer(trend_tab)) |> filter(n > 0) |>
    mutate(share = n / sum(n), side = pmax(sqrt(share), 0.06),
           x1 = cumsum(lag(side, default = 0)) + (row_number() - 1) * 0.22, x2 = x1 + side)
  sq <- bind_rows(lapply(seq_len(nrow(tr)), function(i)
    data.frame(id = i, trend = tr$trend[i], x = c(tr$x1[i], tr$x2[i], tr$x2[i], tr$x1[i]), y = c(0, 0, tr$side[i], tr$side[i]))))
  tr_cols <- c(Unknown = "#cfcfcf", Stable = "#a6a6a6", Decreasing = "#5e5e5e", Increasing = "#2b2b2b")
  p <- ggplot() +
    ggforce::geom_shape(data = sq, aes(x, y, group = id, fill = trend), radius = unit(0.3, "cm")) +
    geom_text(data = tr, aes((x1 + x2) / 2, -0.05, label = paste0(trend, "\n", pct_lab(share))),
              family = FONT, size = 3.2, colour = "grey25", vjust = 1) +
    scale_fill_manual(values = tr_cols, guide = "none") + coord_fixed(clip = "off") + theme_clean
  save_png(p, file, 5, 3)
}

# 4f. top families (the "Family diversity" panel of the old script): 1st yellow, 2nd teal, rest grey
family_plot <- function(fam_tab, file) {
  d <- data.frame(family = names(fam_tab), n = as.integer(fam_tab)) |> arrange(desc(n)) |> slice_head(n = TOP_N_FAMILY) |>
    mutate(rank = dense_rank(desc(n)), grp = case_when(rank == 1 ~ "a", rank == 2 ~ "b", TRUE ~ "c"),
           family = factor(family, levels = rev(family)))
  p <- ggplot(d, aes(x = n, y = family, fill = grp)) +
    geom_col(width = 0.7) +
    geom_text(aes(label = n), hjust = -0.2, colour = "grey20", family = FONT, size = 3.6) +
    scale_fill_manual(values = c(a = "#F1C40F", b = "#1ABC9C", c = "#bdbdbd"), guide = "none") +
    scale_x_continuous(expand = expansion(mult = c(0, 0.12))) + coord_cartesian(clip = "off") + theme_clean +
    theme(axis.text.y = element_text(family = FONT, size = 10, colour = "grey25", hjust = 1, margin = margin(r = 4)))
  save_png(p, file, 5, 3.6)
}

# 4g. migratory status (new): resident vs migrants
migration_plot <- function(mig_tab, file) {
  d <- data.frame(status = names(mig_tab), n = as.integer(mig_tab)) |> filter(n > 0) |>
    mutate(share = n / sum(n), status = factor(status, levels = rev(status)))
  p <- ggplot(d, aes(x = n, y = status, fill = status)) +
    geom_col(width = 0.7) +
    geom_text(aes(label = paste0(fmt(n), "  (", pct_lab(share), ")")), hjust = -0.1, colour = "grey20", family = FONT, size = 3.5) +
    scale_fill_manual(values = MIGRATION_COLS, guide = "none") +
    scale_x_continuous(expand = expansion(mult = c(0, 0.35))) + coord_cartesian(clip = "off") + theme_clean +
    theme(axis.text.y = element_text(family = FONT, size = 10, colour = "grey25", hjust = 1, margin = margin(r = 4)))
  save_png(p, file, 5.2, 2.6)
}

message("fig_birds_common.R loaded: layer '", LAYER, "', ", n_areas, " NCI conservation units in pa_sf.rds")
