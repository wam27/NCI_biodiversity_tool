#..............................................................................
#          NCI BIODIVERSITY — AMPHIBIAN INFOGRAPHIC FIGURES (RANGES)
#                        fig_amphibians_ranges_v1.R   (v1.1)
#..............................................................................
#
# WHAT THIS DOES
#   The "Potential Amphibian Diversity — based on IUCN Ranges" page: the
#   twin of the reptile page, built from build_master_data_amphibians_v1.R.
#   Every panel is its own TRANSPARENT PNG, so you drop it into the same
#   Canva layout you used for reptiles:
#
#     fig01_top20_richness_bars.png     "Top biodiverse conservation areas"
#     fig02_richness_map.png            map of NCI areas coloured by species
#     fig03_species_per_country.png     "Species per Country" pills
#     fig04_threatened_map.png          "Highest diversity of threatened species"
#     fig05_top_threatened_bars.png     "Top protected areas by threatened ..."
#     fig06_iucn_donut.png              "IUCN red list categories"
#     fig07_population_trends.png       "Population trends"
#   NEW for amphibians (optional panels: second page, report text, donors):
#     fig08_three_groups.png            frogs & toads / salamanders / caecilians
#                                       (circle AREA = number of species)
#     fig09_top_range_restricted.png    areas with most range-restricted species
#     fig10_top_chytrid.png             areas with most species threatened by
#                                       chytrid fungus (IUCN threat text)
#     infographic_numbers.csv           EVERY number on the page -> type these
#                                       into the Canva text boxes
#
# v1.1 (16 Oct 2026): area names moved OUT of the bars, to their left, on
#   fig01, fig05, fig09 and fig10 — same layout as the occurrence page.
#
# RUN: after build_master_data_amphibians_v1.R. About 1 minute.
#      Edit only SECTION 0.
# PACKAGES: sf, dplyr, ggplot2, data.table, viridisLite, ggforce, ragg
#           (arrow optional, only to read .parquet faster).
#..............................................................................

library(sf)
library(dplyr)
library(ggplot2)

#### 0. SETTINGS ####
if (!exists("PROJECT_DIR") || !file.exists(file.path(PROJECT_DIR, "Data/RDS/pa_sf.rds"))) PROJECT_DIR <- "Z:/NCI_2026/"   # ignore a PROJECT_DIR left over from another script
setwd(PROJECT_DIR)

IN_DIR  <- "Data/Lists/List of Amphibians/output_v1/"
RDS_DIR <- "Data/RDS/"
OUT_DIR <- "Docs/Report_supp/Amphibians/figures_ranges/"
BASIS   <- "iucn"              # the only range basis for amphibians

# Family names on the page:
#   "report" = as in Report No. 1 (25 families): tree frogs of the subfamily
#              Phyllomedusinae (monkey & leaf frogs: Agalychnis, Phyllomedusa,
#              Cruziohyla...) shown as their own family, Phyllomedusidae, as in
#              Amphibian Species of the World (Frost).
#   "aweb"   = AmphibiaWeb 2026 (24 families): Phyllomedusinae kept inside Hylidae.
FAMILY_STYLE <- "report"

LAYER         <- "pa"          # NCI protected areas
TOP_N_RICH    <- 20
TOP_N_THREAT  <- 8
TOP_N_EXTRA   <- 8             # bars in the two NEW panels (fig09, fig10)
ZOOM_COUNTRY  <- "EC"          # threatened-species map zooms on this country
ZOOM_MAINLAND_ONLY <- TRUE     # TRUE = Ecuador without the Galapagos

# Colours. "turbo" matches Report No. 1. The top-20 bars use the SAME colours
# as the map (a bar with 150 species has the colour of a 150-species reserve),
# exactly like the Report No. 1 amphibian page.
RICHNESS_PALETTE <- "turbo"
FONT   <- "sans"               # e.g. "Roboto Condensed" if installed on your PC
DPI    <- 300

IUCN_COLS <- c(LC = "#4F5BD5", NT = "#9B6BE8", VU = "#3A2C9E", EN = "#7A1FD1",
               CR = "#1E1446", DD = "#8C8C8C", NE = "#4A4A4A")
IUCN_LABS <- c(LC = "Least Concern", NT = "Near Threatened", VU = "Vulnerable",
               EN = "Endangered", CR = "Critically Endangered",
               DD = "Data Deficient", NE = "Not Evaluated")
GROUP_COLS <- c("Frogs & toads" = "#2e8b57", "Salamanders" = "#e8a43a", "Caecilians" = "#7a4e2d")

dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
sf::sf_use_s2(FALSE)

#### 1. LOAD ####
read_out <- function(name) {
  pq <- file.path(IN_DIR, paste0(name, ".parquet"))
  if (requireNamespace("arrow", quietly = TRUE) && file.exists(pq)) return(as.data.frame(arrow::read_parquet(pq)))
  as.data.frame(data.table::fread(file.path(IN_DIR, paste0(name, ".csv")), encoding = "UTF-8"))
}
spp  <- read_out("amph_spp_master")
for (cl in intersect(c("category", "population_trend", "family", "subfamily", "order"), names(spp)))
  spp[[cl]] <- as.character(spp[[cl]])           # an all-empty column is read as TRUE/FALSE otherwise
pres <- read_out("amphibian_species_by_area_long")
mets <- read_out("amph_metrics_iucn")
bb   <- readRDS(file.path(IN_DIR, "taxonomy_backbone_amphibians.rds"))$bb    # world list, for the global share

pa_sf   <- readRDS(file.path(RDS_DIR, "pa_sf.rds"))
ctry_sf <- readRDS(file.path(RDS_DIR, "countries_sf.rds"))

# ---- family names (see FAMILY_STYLE) ----
PHYLLO_GENERA <- c("Agalychnis", "Callimedusa", "Cruziohyla", "Hylomantis", "Phasmahyla",
                   "Phrynomedusa", "Phyllomedusa", "Pithecopus")
fam_display <- function(sci, fam, subfam) {
  if (FAMILY_STYLE != "report") return(fam)
  phyllo <- (!is.na(subfam) & subfam == "Phyllomedusinae") | sub(" .*", "", sci) %in% PHYLLO_GENERA
  ifelse(fam %in% "Hylidae" & phyllo, "Phyllomedusidae", fam)
}
spp$fam_show <- fam_display(spp$sci_name, spp$family,
                            if ("subfamily" %in% names(spp)) spp$subfamily else NA_character_)
bb$fam_show  <- fam_display(bb$sci_name, bb$family, bb$subfamily)
spp$group <- case_when(spp$order %in% "Caudata" ~ "Salamanders", spp$order %in% "Gymnophiona" ~ "Caecilians",
                       TRUE ~ "Frogs & toads")

pres_l <- pres |> filter(layer == LAYER, basis == BASIS)
per_area <- pres_l |>
  left_join(spp |> select(sci_name, category, range_restricted, bd_named), by = "sci_name") |>
  group_by(area_code) |>
  summarise(richness = n_distinct(sci_name),
            n_threatened = n_distinct(sci_name[category %in% c("CR", "EN", "VU")]),
            n_rr  = n_distinct(sci_name[range_restricted %in% TRUE]),
            n_bd  = n_distinct(sci_name[bd_named %in% TRUE]),
            area_country = first(area_country), .groups = "drop")
area_names <- mets |> filter(layer == LAYER) |> distinct(area_code, norm_name)
per_area <- per_area |> left_join(area_names, by = "area_code")

# Short display names, Report No. 1 style ("ACUS PROVINCIAL DE PASTAZA" ->
# "Acus Pastaza"). Accents are restored with SHORT_NAME_FIX (the data store
# names without accents). \u codes so Windows reads them correctly:
# \u00e1=á \u00e9=é \u00ed=í \u00f3=ó \u00fa=ú \u00f1=ñ \u00c1=Á.
# The script PRINTS every label it uses: add a line here for any you want changed.
SMALL <- c("de", "del", "la", "las", "los", "el", "y", "e")
title_es <- function(x) vapply(strsplit(tolower(x), " "), function(w)
  paste(ifelse(seq_along(w) > 1 & w %in% SMALL, w, paste0(toupper(substr(w, 1, 1)), substring(w, 2))),
        collapse = " "), "")
short_name <- function(x) { x <- title_es(x); x <- gsub("^Acus Provincial [Dd]e ", "Acus ", x); gsub("^Comunal ", "", x) }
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
  "Acmus Ona"                                    = "Acmus O\u00f1a",
  "Acmus Sucua"                                  = "Acmus Suc\u00faa",
  "Acmus Pangui"                                 = "Acmus Pangui",
  "Selva Pluvial Central las Siete Sabias - Esperanza de Vida" = "Selva Pluvial Central las Siete Sabias",
  "Parque la Colorada de Alamos"                 = "Parque La Colorada de \u00c1lamos",
  "Cienaga de Barbacoas"                         = "Ci\u00e9naga de Barbacoas",
  "Acmus Fuentes de Agua Para Pastaza"           = "Acmus Fuentes de Agua para Pastaza")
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

layer_spp <- spp |> filter(sci_name %in% pres_l$sci_name)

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
rich_lim <- c(0, max(per_area$richness))     # same colour scale for map and bars
# Area names are written to the LEFT of every bar chart (v1.1), as on the
# occurrence page: the two pages then share one layout in Canva.
names_left <- theme(axis.text.y = element_text(family = FONT, size = 10, colour = "grey25", hjust = 1,
                                               margin = margin(r = 4)))

#### 2. NUMBERS FOR THE CANVA TEXT BOXES ####
# percentages: whole numbers, but one decimal below 1% (so 0.4% never shows as "0%")
pct_lab <- function(x) ifelse(100 * x < 1, sprintf("%.1f%%", 100 * x), sprintf("%.0f%%", 100 * x))
fam_tab <- sort(table(layer_spp$fam_show), decreasing = TRUE)
per_country <- pres_l |> filter(!is.na(area_country)) |> distinct(area_country, sci_name) |>
  count(area_country, name = "species") |> arrange(desc(species))
cat_tab   <- table(factor(ifelse(is.na(layer_spp$category) | layer_spp$category == "", "NE", layer_spp$category),
                          levels = names(IUCN_COLS)))
trend_src <- layer_spp |> filter(category %in% setdiff(names(IUCN_COLS), "NE"))
trend_tab <- table(factor(ifelse(is.na(trend_src$population_trend) | trend_src$population_trend == "",
                                 "Unknown", trend_src$population_trend),
                          levels = c("Unknown", "Stable", "Decreasing", "Increasing")))
grp_tab <- table(factor(layer_spp$group, levels = names(GROUP_COLS)))

numbers <- bind_rows(
  data.frame(item = "basis", value = "IUCN Red List range maps (native, extant)"),
  data.frame(item = "species", value = as.character(nrow(layer_spp))),
  data.frame(item = paste0("families (", FAMILY_STYLE, " names)"), value = as.character(length(fam_tab))),
  data.frame(item = paste("family:", names(fam_tab)[1:5]), value = paste(as.integer(fam_tab[1:5]), "spp")),
  data.frame(item = paste("species in", per_country$area_country), value = as.character(per_country$species)),
  data.frame(item = paste("group:", names(grp_tab)), value = as.character(as.integer(grp_tab))),
  data.frame(item = "threatened species (CR+EN+VU)", value = sprintf("%d (%s of assessed species)",
             sum(layer_spp$category %in% c("CR", "EN", "VU")),
             pct_lab(sum(layer_spp$category %in% c("CR", "EN", "VU")) /
                       sum(!is.na(layer_spp$category) & !layer_spp$category %in% c("", "NE"))))),
  data.frame(item = "endemic species (one country only)", value = as.character(sum(layer_spp$endemic %in% TRUE))),
  data.frame(item = "range-restricted species (<= 10,000 km2)", value = as.character(sum(layer_spp$range_restricted %in% TRUE))),
  data.frame(item = "species with chytrid fungus named as a threat", value = as.character(sum(layer_spp$bd_named %in% TRUE))),
  data.frame(item = "species described since 2000", value = as.character(sum(layer_spp$year_described >= 2000, na.rm = TRUE))),
  data.frame(item = "share of the world's amphibian species", value = sprintf("%s of %s (%.1f%%)", format(nrow(layer_spp), big.mark = ","),
             format(nrow(bb), big.mark = ","), 100 * nrow(layer_spp) / nrow(bb))),
  data.frame(item = paste("IUCN", names(cat_tab)), value = sprintf("%d (%.1f%%)", as.integer(cat_tab), 100 * cat_tab / sum(cat_tab))),
  data.frame(item = paste("trend", names(trend_tab)), value = sprintf("%d (%s)", as.integer(trend_tab), pct_lab(trend_tab / sum(trend_tab))))
)
write.csv(numbers, file.path(OUT_DIR, "infographic_numbers.csv"), row.names = FALSE, fileEncoding = "UTF-8")
message("Numbers for the page:"); print(numbers, row.names = FALSE)

#### 3. TOP-20 RICHNESS BARS ####
top <- per_area |> arrange(desc(richness)) |> slice_head(n = TOP_N_RICH) |>
  mutate(label = factor(label, levels = rev(label)))
p1 <- ggplot(top, aes(x = richness, y = label, fill = richness)) +
  geom_col(width = 0.82) +
  geom_text(aes(label = richness), hjust = -0.15, colour = "grey20", family = FONT, size = 3.6) +
  scale_fill_gradientn(colours = pal, limits = rich_lim, guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.12))) + coord_cartesian(clip = "off") +
  theme_clean + names_left
save_png(p1, "fig01_top20_richness_bars.png", 6.2, 6.4)

#### 4. RICHNESS MAP ####
map_df <- pa_sf |> left_join(per_area |> select(area_code, richness), by = "area_code") |>
  filter(!is.na(richness))
p2 <- ggplot() +
  geom_sf(data = ctry_sf, fill = "#e3e3e3", colour = "white", linewidth = 0.4) +
  geom_sf(data = map_df, aes(fill = richness, colour = richness), linewidth = 0.15) +
  scale_fill_gradientn(colours = pal, limits = rich_lim, name = "Number of\nspecies") +
  scale_colour_gradientn(colours = pal, limits = rich_lim, guide = "none") +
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
# Leave far-off islands (Galapagos, west of 85 W) out of the zoom.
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
  theme_clean + theme(legend.position = c(0.08, 0.2),       # bottom-left, as in Report No. 1
                      legend.title = element_text(face = "bold", size = 9))
save_png(p4, "fig04_threatened_map.png", 6, 6)

#### 7. TOP THREATENED BARS ####
topt <- per_area |> arrange(desc(n_threatened), desc(richness)) |> slice_head(n = TOP_N_THREAT) |>
  mutate(label = factor(label, levels = rev(label)))
tgrad <- grDevices::colorRampPalette(c("#d7263d", "#a0256a", "#5a1d5e", "#140f2d"))(100)
p5 <- ggplot(topt, aes(x = n_threatened, y = label, fill = n_threatened)) +
  geom_col(width = 0.82) +
  geom_text(aes(label = n_threatened), hjust = -0.3, colour = "grey20", family = FONT, size = 3.4) +
  scale_fill_gradientn(colours = tgrad, guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.1))) + theme_clean +
  names_left + theme(axis.text.y = element_text(size = 9))
save_png(p5, "fig05_top_threatened_bars.png", 5.2, 2.8)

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

#### 10. NEW — THE THREE AMPHIBIAN GROUPS ####
# Circle AREA is proportional to species (so 17 salamanders look small but
# visible next to 763 frogs; bar heights would make them a sliver).
g3 <- data.frame(group = names(grp_tab), n = as.integer(grp_tab)) |> filter(n > 0) |>
  mutate(r = sqrt(n / max(n)), r = pmax(r, 0.08))
g3$x0 <- cumsum(c(g3$r[1], head(g3$r, -1) + g3$r[-1] + 0.25))
p8 <- ggplot(g3) +
  ggforce::geom_circle(aes(x0 = x0, y0 = r, r = r, fill = group), colour = NA) +
  geom_text(aes(x0, -0.12, label = paste0(group, "\n", n, " species")), family = FONT, size = 3.3,
            colour = "grey25", vjust = 1, lineheight = 0.9) +
  scale_fill_manual(values = GROUP_COLS, guide = "none") +
  coord_fixed(ylim = c(-0.45, max(2 * g3$r)), clip = "off") + theme_clean
save_png(p8, "fig08_three_groups.png", 5, 3)

#### 11. NEW — AREAS WITH MOST RANGE-RESTRICTED SPECIES ####
bars_extra <- function(d, col, cols, file) {
  d <- d |> rename(v = all_of(col)) |> filter(v > 0) |> arrange(desc(v), desc(richness)) |>
    slice_head(n = TOP_N_EXTRA) |> mutate(label = factor(label, levels = rev(label)))
  p <- ggplot(d, aes(x = v, y = label, fill = v)) +
    geom_col(width = 0.82) +
    geom_text(aes(label = v), hjust = -0.3, colour = "grey20", family = FONT, size = 3.4) +
    scale_fill_gradientn(colours = cols, guide = "none") +
    scale_x_continuous(expand = expansion(mult = c(0, 0.1))) + theme_clean +
    names_left + theme(axis.text.y = element_text(size = 9))
  save_png(p, file, 5.2, 2.8)
}
bars_extra(per_area, "n_rr", c("#7fc8a9", "#2e8b57", "#0b3d2e"), "fig09_top_range_restricted.png")

#### 12. NEW — AREAS WITH MOST SPECIES THREATENED BY CHYTRID ####
# Wording for the page: "species for which the IUCN names chytrid fungus as a
# threat". It does NOT mean the fungus has been detected in the reserve.
bars_extra(per_area, "n_bd", c("#f2b134", "#d9541e", "#6b1d0e"), "fig10_top_chytrid.png")

message("\nArea labels used (add a SHORT_NAME_FIX line in section 0 for any you want changed):")
print(sort(unique(c(as.character(top$label), as.character(topt$label)))))
message("\nDone. Figures in ", OUT_DIR,
        "\nLabel the page: 'based on IUCN Ranges' and family naming ('", FAMILY_STYLE, "').")
