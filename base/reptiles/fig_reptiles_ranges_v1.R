#..............................................................................
#            NCI BIODIVERSITY — REPTILE INFOGRAPHIC FIGURES (RANGES)
#                        fig_reptiles_ranges_v1.R
#..............................................................................
#
# WHAT THIS DOES
#   Re-creates the panels of "Reptile Diversity" (Report No. 1, Canva page)
#   from the outputs of build_master_data_reptiles_v3.R. Each panel is saved
#   as its own TRANSPARENT PNG, so you drop it into the same Canva layout:
#
#     fig01_top20_richness_bars.png     "Top biodiverse conservation areas"
#     fig02_richness_map.png            map of NCI areas coloured by species
#     fig03_species_per_country.png     "Species per Country" pills
#     fig04_threatened_map.png          "Highest diversity of threatened species"
#     fig05_top_threatened_bars.png     "Top protected areas by threatened ..."
#     fig06_iucn_donut.png              "IUCN red list categories"
#     fig07_population_trends.png       "Population trends"
#     infographic_numbers.csv           EVERY number on the page (headline
#                                       species/families, per country, %s...)
#                                       -> type these into Canva text boxes
#
# RUN: after the master script. Takes ~1 minute. Edit only SECTION 0.
# PACKAGES: sf, dplyr, ggplot2, scales, viridisLite, ggforce, ragg (and arrow
# if you want it to read .parquet; otherwise it reads the .csv twins).
#..............................................................................

library(sf)
library(dplyr)
library(ggplot2)

#### 0. SETTINGS ####
# use Z:/NCI_2026 unless PROJECT_DIR already points to a project folder (only my test copies do that);
# a PROJECT_DIR left over from another script can no longer send the run to the wrong folder
if (!exists("PROJECT_DIR") || !file.exists(file.path(PROJECT_DIR, "Data/RDS/pa_sf.rds"))) PROJECT_DIR <- "Z:/NCI_2026/"
setwd(PROJECT_DIR)

IN_DIR  <- "Data/Lists/List of Reptiles/output_v3/"
RDS_DIR <- "Data/RDS/"
OUT_DIR <- "Docs/Report_supp/Reptiles/figures_ranges/"

# Which species list the page describes (label it in Canva!):
#   "combined" = GARD + species only IUCN maps (sea turtles, marine iguana...)
#   "gard"     = GARD only (closest to Report No. 1's 755 species)
BASIS <- "gard"            # GARD-only richness, as decided for the infographics (Oct 2026)
IBASIS <- "iucn"           # FULL RULE (18 Nov 2026): threatened, Red List, trends and
                           # range-restricted counts use IUCN range maps (Red List basis)

# Family names on the page:
#   "report" = as GARD/IUCN name them (Dipsadidae separate) — like Report No. 1
#   "rdb"    = Reptile Database 2026 (Dipsadidae merged into Colubridae)
FAMILY_STYLE <- "report"

LAYER         <- "pa"        # NCI protected areas
TOP_N_RICH    <- 20
TOP_N_THREAT  <- 8
ZOOM_COUNTRY  <- "EC"        # threatened-species map zooms on this country
ZOOM_MAINLAND_ONLY <- TRUE   # TRUE = Ecuador map without the Galapagos
                             # (EC = Ecuador, as in Report No. 1)

# Colours. RICHNESS_PALETTE "turbo" matches Report No. 1 and the bird/mammal
# pages. A rainbow scale is hard to read for colour-blind readers and not
# perceptually even; "mako" or "rocket" (single-hue-like) are safer if you
# ever redesign all pages together.
RICHNESS_PALETTE <- "turbo"
FONT   <- "sans"             # e.g. "Roboto Condensed" if installed on your PC
DPI    <- 300

IUCN_COLS <- c(LC = "#4F5BD5", NT = "#9B6BE8", VU = "#3A2C9E", EN = "#7A1FD1",
               CR = "#1E1446", DD = "#8C8C8C", NE = "#4A4A4A")
IUCN_LABS <- c(LC = "Least Concern", NT = "Near Threatened", VU = "Vulnerable",
               EN = "Endangered", CR = "Critically Endangered",
               DD = "Data Deficient", NE = "Not Evaluated")

dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
sf::sf_use_s2(FALSE)

#### 1. LOAD ####
read_out <- function(name) {
  pq <- file.path(IN_DIR, paste0(name, ".parquet"))
  if (requireNamespace("arrow", quietly = TRUE) && file.exists(pq)) return(as.data.frame(arrow::read_parquet(pq)))
  as.data.frame(data.table::fread(file.path(IN_DIR, paste0(name, ".csv")), encoding = "UTF-8"))
}
spp  <- read_out("rept_spp_master")
pres <- read_out("reptile_species_by_area_long")
mets <- read_out("rept_metrics_combined")

pa_sf   <- readRDS(file.path(RDS_DIR, "pa_sf.rds"))
ctry_sf <- readRDS(file.path(RDS_DIR, "countries_sf.rds"))

# rept_metrics_combined is the COMBINED basis. For the GARD basis the per-area
# counts are rebuilt from the presence table so the bars match the basis.
pres_l  <- pres |> filter(layer == LAYER, basis == BASIS)    # richness, families, endemism
pres_li <- pres |> filter(layer == LAYER, basis == IBASIS)   # threatened / Red List / RR
if (!nrow(pres_li)) stop("No 'iucn' rows in reptile_species_by_area_long: rerun build_master_data_reptiles_v3.R")
thr_i <- pres_li |>
  left_join(spp |> select(sci_name, category), by = "sci_name") |>
  group_by(area_code) |>
  summarise(n_threatened = n_distinct(sci_name[category %in% c("CR", "EN", "VU")]), .groups = "drop")
per_area <- pres_l |>
  group_by(area_code) |>
  summarise(richness = n_distinct(sci_name),
            area_country = first(area_country), .groups = "drop") |>
  left_join(thr_i, by = "area_code") |>
  mutate(n_threatened = coalesce(n_threatened, 0L))
area_names <- mets |> filter(layer == LAYER) |> distinct(area_code, norm_name)
per_area <- per_area |> left_join(area_names, by = "area_code")

# Short display names, Report No. 1 style ("ACUS PROVINCIAL DE PASTAZA" ->
# "Acus Pastaza"). Edit SHORT_NAME_FIX for any name you want different.
SMALL <- c("de", "del", "la", "las", "los", "el", "y", "e")
title_es <- function(x) vapply(strsplit(tolower(x), " "), function(w)
  paste(ifelse(seq_along(w) > 1 & w %in% SMALL, w, paste0(toupper(substr(w, 1, 1)), substring(w, 2))),
        collapse = " "), "")
short_name <- function(x) {
  x <- title_es(x)
  x <- gsub("^Acus Provincial De |^Acus Provincial de ", "Acus ", x)
  x <- gsub("^Comunal ", "", x)
  x
}
# Labels as written in Report No. 1 (accents restored; the data store names
# without accents). Written with \u codes so Windows reads them correctly:
# \u00e1=á \u00e9=é \u00ed=í \u00f3=ó \u00fa=ú \u00f1=ñ. Add your own lines freely.
SHORT_NAME_FIX <- c(
  "Canones de los Rios Melcocho y Santo Domingo" = "R\u00edos Melcocho y Santo Domingo",
  "Cuchillas de el Tigre, el Calon y la Osa"     = "El Tigre, El Cal\u00f3n y La Osa",
  "Paramo de Vida Maitama - Sonson"              = "P\u00e1ramo de Vida Maitam\u00e1",
  "Alto Nanay-pintuyacu-chambira"                = "Alto Nanay-Pintuyacu-Chambira",
  "El Garzal de Santa Maria de Fatima"           = "El Garzal de Santa Mar\u00eda de F\u00e1tima",
  "Bosques, Marmoles y Pantagoras"               = "Bosques, M\u00e1rmoles y Pant\u00e1goras",
  "Acmus el Chaco"                               = "Acmus El Chaco",
  "Acmus Pinas"                                  = "Acmus Pi\u00f1as",
  "Acus del Condor Andino"                       = "Acus del C\u00f3ndor Andino",
  "Acmus Ona"                                    = "Acmus O\u00f1a")
per_area$label <- short_name(per_area$norm_name)
per_area$label <- ifelse(per_area$label %in% names(SHORT_NAME_FIX), SHORT_NAME_FIX[per_area$label], per_area$label)
# Nov 2026: a few NCI areas share one short name (e.g. two "Cazaderos", two "Pisaca"). Bar charts need
# unique labels, so repeated names get the area code added. Built from ALL areas of the layer so that
# every page labels them the same way.
all_lab <- short_name(area_names$norm_name)
all_lab <- unname(ifelse(all_lab %in% names(SHORT_NAME_FIX), SHORT_NAME_FIX[all_lab], all_lab))
dup_lab <- unique(all_lab[duplicated(all_lab)])
per_area$label <- ifelse(per_area$label %in% dup_lab, paste0(per_area$label, " (", per_area$area_code, ")"), per_area$label)
if (length(dup_lab)) message("Areas sharing a name (code added to the label): ", paste(dup_lab, collapse = ", "))

layer_spp <- spp |> filter(sci_name %in% pres_l$sci_name)    # GARD set: richness, families, endemism
layer_spp_i <- spp |> filter(sci_name %in% pres_li$sci_name) # IUCN set: Red List, threatened, RR
fam_col   <- if (FAMILY_STYLE == "report") "family_report" else "family"

theme_clean <- theme_void(base_family = FONT) +
  theme(plot.background = element_rect(fill = "transparent", colour = NA),
        panel.background = element_rect(fill = "transparent", colour = NA),
        legend.background = element_rect(fill = "transparent", colour = NA))
save_png <- function(p, file, w, h) {
  ggsave(file.path(OUT_DIR, file), p, width = w, height = h, dpi = DPI, bg = "transparent",
         device = if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else "png")
  message("  saved ", file)
}

#### 2. NUMBERS FOR THE CANVA TEXT BOXES ####
# percentages: whole numbers, but one decimal below 1% (so 0.4% never shows as "0%")
pct_lab <- function(x) ifelse(100 * x < 1, sprintf("%.1f%%", 100 * x), sprintf("%.0f%%", 100 * x))
fam_tab <- sort(table(layer_spp[[fam_col]]), decreasing = TRUE)
per_country <- pres_l |> filter(!is.na(area_country)) |> distinct(area_country, sci_name) |>
  count(area_country, name = "species") |> arrange(desc(species))
cat_tab   <- table(factor(ifelse(is.na(layer_spp_i$category), "NE", layer_spp_i$category), levels = names(IUCN_COLS)))
trend_src <- layer_spp_i |> filter(category %in% setdiff(names(IUCN_COLS), "NE"))
trend_tab <- table(factor(ifelse(is.na(trend_src$population_trend) | trend_src$population_trend == "",
                                 "Unknown", trend_src$population_trend),
                          levels = c("Unknown", "Stable", "Decreasing", "Increasing")))

numbers <- bind_rows(
  data.frame(item = "basis", value = paste0(BASIS, " (richness, families, endemism); ", IBASIS, " (Red List, threatened, range-restricted)")),
  data.frame(item = "species", value = as.character(nrow(layer_spp))),
  data.frame(item = paste0("families (", FAMILY_STYLE, " names)"), value = as.character(length(fam_tab))),
  data.frame(item = paste("family:", names(fam_tab)[1:5]), value = paste(as.integer(fam_tab[1:5]), "spp")),
  data.frame(item = paste("species in", per_country$area_country), value = as.character(per_country$species)),
  data.frame(item = "threatened species (CR+EN+VU)", value = as.character(sum(layer_spp_i$category %in% c("CR", "EN", "VU")))),
  data.frame(item = "endemic species", value = as.character(sum(layer_spp$endemic %in% TRUE))),
  data.frame(item = "range-restricted species", value = as.character(sum(layer_spp_i$range_restricted %in% TRUE))),
  data.frame(item = paste("IUCN", names(cat_tab)), value = sprintf("%d (%.1f%%)", as.integer(cat_tab), 100 * cat_tab / sum(cat_tab))),
  data.frame(item = paste("trend", names(trend_tab)), value = sprintf("%d (%s)", as.integer(trend_tab), pct_lab(trend_tab / sum(trend_tab))))
)
write.csv(numbers, file.path(OUT_DIR, "infographic_numbers.csv"), row.names = FALSE)
message("Numbers for the page:"); print(numbers, row.names = FALSE)

#### 3. TOP-20 RICHNESS BARS ####
top <- per_area |> arrange(desc(richness)) |> slice_head(n = TOP_N_RICH) |>
  mutate(label = factor(label, levels = rev(label)))
grad <- grDevices::colorRampPalette(c("#d4dc4e", "#e8a43a", "#d9541e", "#8b1a0e"))(100)
p1 <- ggplot(top, aes(x = richness, y = label, fill = richness)) +
  geom_col(width = 0.82) +
  geom_text(aes(x = max(richness) * 0.01, label = label), hjust = 0, colour = "white",
            family = FONT, size = 3.6) +
  geom_text(aes(label = richness), hjust = -0.15, colour = "grey20", family = FONT, size = 3.6) +
  scale_fill_gradientn(colours = grad, guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.08))) +
  theme_clean
save_png(p1, "fig01_top20_richness_bars.png", 5.2, 6.4)

#### 4. RICHNESS MAP ####
map_df <- pa_sf |> left_join(per_area |> select(area_code, richness), by = "area_code") |>
  filter(!is.na(richness))
pal <- switch(RICHNESS_PALETTE,
              turbo  = viridisLite::turbo(100, begin = 0.1, end = 0.95),
              mako   = rev(viridisLite::mako(100, begin = 0.15, end = 0.95)),
              rocket = rev(viridisLite::rocket(100, begin = 0.15, end = 0.95)))
p2 <- ggplot() +
  geom_sf(data = ctry_sf, fill = "#e3e3e3", colour = "white", linewidth = 0.4) +
  geom_sf(data = map_df, aes(fill = richness, colour = richness), linewidth = 0.15) +
  scale_fill_gradientn(colours = pal, name = "Number of\nspecies") +
  scale_colour_gradientn(colours = pal, guide = "none") +
  theme_clean + theme(legend.position = c(0.25, 0.25),
                      legend.title = element_text(face = "bold", size = 9),
                      legend.key.height = unit(0.9, "cm"))
save_png(p2, "fig02_richness_map.png", 7, 9)

#### 5. SPECIES PER COUNTRY ####
ISO_NAME <- c(EC = "Ecuador", PE = "Per\u00fa", CO = "Colombia", BO = "Bolivia", MX = "M\u00e9xico")
pc <- per_country |> mutate(name = ISO_NAME[area_country], x = row_number(), h = species / max(species))
w  <- 0.32
pills <- bind_rows(lapply(seq_len(nrow(pc)), function(i)
  data.frame(id = i, x = pc$x[i] + c(-w, w, w, -w), y = c(0, 0, pc$h[i], pc$h[i]))))
p3 <- ggplot() +
  ggforce::geom_shape(data = pills, aes(x, y, group = id), fill = "#d9d9d9", radius = unit(0.25, "cm")) +
  geom_text(data = pc, aes(x, h + 0.06, label = species), family = FONT, size = 4.2, colour = "grey30") +
  geom_text(data = pc, aes(x, -0.06, label = name), family = FONT, size = 3.2, colour = "grey35") +
  coord_cartesian(clip = "off") + theme_clean
save_png(p3, "fig03_species_per_country.png", 4.4, 3.2)

#### 6. THREATENED MAP (zoom) ####
zoom <- ctry_sf[ctry_sf$area_code == ZOOM_COUNTRY |
                  toupper(substr(iconv(ctry_sf$pais, to = "ASCII//TRANSLIT"), 1, 2)) == ZOOM_COUNTRY, ]
# Leave far-off islands (Galapagos, west of 85 W) out of the zoom: they push
# the mainland into a corner of the picture.
if (ZOOM_MAINLAND_ONLY) {
  parts <- sf::st_cast(sf::st_geometry(sf::st_union(zoom)), "POLYGON")
  lon   <- sf::st_coordinates(sf::st_transform(sf::st_centroid(parts), 4326))[, 1]
  zoom  <- sf::st_sf(geometry = parts[lon > -85])
}
zoom_codes <- per_area$area_code[per_area$area_country %in% ZOOM_COUNTRY]
thr_df <- pa_sf |> left_join(per_area |> select(area_code, n_threatened), by = "area_code") |>
  filter(area_code %in% zoom_codes, n_threatened > 0)
thr_pal <- rev(viridisLite::rocket(100, begin = 0.05, end = 0.92))
p4 <- ggplot() +
  geom_sf(data = zoom, fill = "#e3e3e3", colour = "white", linewidth = 0.4) +
  geom_sf(data = thr_df, aes(fill = n_threatened), colour = NA) +
  scale_fill_gradientn(colours = thr_pal, name = "Threatened\nspecies") +
  coord_sf(xlim = sf::st_bbox(zoom)[c(1, 3)], ylim = sf::st_bbox(zoom)[c(2, 4)]) +
  theme_clean + theme(legend.position = c(0.08, 0.85),
                      legend.title = element_text(face = "bold", size = 9))
save_png(p4, "fig04_threatened_map.png", 6, 6)

#### 7. TOP THREATENED BARS ####
topt <- per_area |> arrange(desc(n_threatened), desc(richness)) |> slice_head(n = TOP_N_THREAT) |>
  mutate(label = factor(label, levels = rev(label)))
tgrad <- grDevices::colorRampPalette(c("#a0256a", "#5a1d5e", "#140f2d"))(100)
p5 <- ggplot(topt, aes(x = n_threatened, y = label, fill = n_threatened)) +
  geom_col(width = 0.82) +
  geom_text(aes(x = max(n_threatened) * 0.02, label = label), hjust = 0, colour = "white", family = FONT, size = 3.4) +
  geom_text(aes(label = n_threatened), hjust = -0.3, colour = "grey20", family = FONT, size = 3.4) +
  scale_fill_gradientn(colours = tgrad, guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.08))) + theme_clean
save_png(p5, "fig05_top_threatened_bars.png", 4.2, 2.8)

#### 8. IUCN DONUT ####
# Big slices: % inside the ring. Small slices (< 5%): name + % outside, with a
# short leader line, spread vertically so labels never collide.
dn <- data.frame(cat = names(cat_tab), n = as.integer(cat_tab)) |> filter(n > 0) |>
  mutate(share = n / sum(n), end = cumsum(share), start = lag(end, default = 0),
         mid = (start + end) / 2,
         pct = ifelse(share >= 0.01, sprintf("%.0f%%", 100 * share), sprintf("%.1f%%", 100 * share)),
         inside = share >= 0.05,
         ang = 2 * pi * mid, lx = sin(ang), ly = cos(ang))
outl <- dn |> filter(!inside) |> mutate(side = ifelse(lx >= 0, 1, -1)) |>
  group_by(side) |> arrange(desc(ly), .by_group = TRUE) |>
  mutate(ty = { y <- 1.15 * ly; for (k in seq_along(y)[-1]) y[k] <- min(y[k], y[k - 1] - 0.16); y },
         tx = side * 1.32) |> ungroup()
p6 <- ggplot() +
  ggforce::geom_arc_bar(data = dn, aes(x0 = 0, y0 = 0, r0 = 0.55, r = 1, start = 2 * pi * start,
                                       end = 2 * pi * end, fill = cat), colour = "white") +
  geom_text(data = filter(dn, inside), aes(0.78 * lx, 0.78 * ly, label = pct),
            colour = "white", family = FONT, size = 3.8) +
  geom_text(data = filter(dn, inside), aes(1.15 * lx, 1.15 * ly, label = IUCN_LABS[cat],
                                            hjust = ifelse(lx >= 0, 0, 1)),
            colour = "grey25", family = FONT, size = 3) +
  geom_segment(data = outl, aes(x = 1.02 * lx, y = 1.02 * ly, xend = tx * 0.97, yend = ty),
               colour = "grey55", linewidth = 0.3) +
  geom_text(data = outl, aes(tx, ty, label = paste0(IUCN_LABS[cat], "  ", pct), hjust = ifelse(side > 0, 0, 1)),
            colour = "grey25", family = FONT, size = 3) +
  scale_fill_manual(values = IUCN_COLS, guide = "none") +
  coord_fixed(xlim = c(-2.3, 2.3), ylim = c(-1.25, 1.35), clip = "off") + theme_clean
save_png(p6, "fig06_iucn_donut.png", 7, 4.2)

#### 9. POPULATION TRENDS (rounded squares, area = share) ####
tr <- data.frame(trend = names(trend_tab), n = as.integer(trend_tab)) |> filter(n > 0) |>
  mutate(share = n / sum(n), side = pmax(sqrt(share), 0.06),   # tiny shares stay visible
         x1 = cumsum(lag(side, default = 0)) + (row_number() - 1) * 0.22, x2 = x1 + side)
sq <- bind_rows(lapply(seq_len(nrow(tr)), function(i)
  data.frame(id = i, x = c(tr$x1[i], tr$x2[i], tr$x2[i], tr$x1[i]), y = c(0, 0, tr$side[i], tr$side[i]))))
tr_cols <- c(Unknown = "#cfcfcf", Stable = "#a6a6a6", Decreasing = "#5e5e5e", Increasing = "#2b2b2b")
p7 <- ggplot() +
  ggforce::geom_shape(data = sq, aes(x, y, group = id, fill = tr$trend[id]), radius = unit(0.3, "cm")) +
  geom_text(data = tr, aes((x1 + x2) / 2, -0.05, label = paste0(trend, "\n", pct_lab(share))),
            family = FONT, size = 3.2, colour = "grey25", vjust = 1) +
  scale_fill_manual(values = tr_cols, guide = "none") +
  coord_fixed(clip = "off") + theme_clean
save_png(p7, "fig07_population_trends.png", 5, 3)

message("\nDone. Figures in ", OUT_DIR,
        "\nLabel the page with the basis used ('", BASIS, "') and family naming ('", FAMILY_STYLE, "').")
