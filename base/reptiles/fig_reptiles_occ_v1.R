#..............................................................................
#         NCI BIODIVERSITY — REPTILE INFOGRAPHIC FIGURES (OCCURRENCES)
#                        fig_reptiles_occ_v1.R
#..............................................................................
#
# WHAT THIS DOES
#   The occurrence twin of fig_reptiles_ranges_v1.R: the same seven panels,
#   built from CONFIRMED records (GBIF, cleaned by
#   build_master_data_reptiles_occ_v1.R) instead of range maps, plus three
#   panels that only occurrence data can tell. Report No. 2 (birds) shows
#   ranges (R) and occurrences (O) side by side; these PNGs let you do the
#   same for reptiles. Every panel is a TRANSPARENT PNG for Canva:
#
#     fig01_top20_recorded_bars.png      areas with most CONFIRMED species
#     fig02_recorded_richness_map.png    NCI areas coloured by confirmed species;
#                                        areas with NO record drawn as grey outlines
#     fig03_species_per_country_RO.png   per country: predicted (grey pill) vs
#                                        confirmed (coloured pill)
#     fig04_threatened_map_O.png         confirmed threatened species (zoom country)
#     fig05_top_threatened_bars_O.png    areas with most confirmed threatened spp.
#     fig06_iucn_donut_O.png             IUCN categories of confirmed species
#     fig07_population_trends_O.png      population trends of confirmed species
#     fig08_records_by_source.png        NEW: records per decade, by source
#                                        (iNaturalist / other field obs. / museum)
#     fig09_documentation_status.png     NEW: how many NCI areas have 0, 1-9,
#                                        10-99, 100-999, 1000+ records
#     fig10_ranges_vs_records.png        NEW: predicted vs confirmed vs both
#     infographic_numbers_occ.csv        EVERY number for the text boxes,
#                                        with the range (R) value next to it
#
# RUN: after build_master_data_reptiles_occ_v1.R (v1.4+). About 1-2 minutes
# (it reads the big occ_records_in_areas file). Edit only SECTION 0.
# PACKAGES: sf, dplyr, ggplot2, data.table, viridisLite, ggforce, ragg
# (arrow is optional: faster reading of .parquet files).
#..............................................................................

library(sf)
library(dplyr)
library(ggplot2)
library(data.table)

#### 0. SETTINGS ####
# use Z:/NCI_2026 unless PROJECT_DIR already points to a project folder (only my test copies do that);
# a PROJECT_DIR left over from another script can no longer send the run to the wrong folder
if (!exists("PROJECT_DIR") || !file.exists(file.path(PROJECT_DIR, "Data/RDS/pa_sf.rds"))) PROJECT_DIR <- "Z:/NCI_2026/"
setwd(PROJECT_DIR)

IN_DIR  <- "Data/Lists/List of Reptiles/output_v3/"          # range master outputs
OCC_DIR <- "Data/Occurrences/REPTILES_GBIF/output/"          # occurrence outputs
RDS_DIR <- "Data/RDS/"
OUT_DIR <- "Docs/Report_supp/Reptiles/figures_occurrences/"

BASIS         <- "gard"      # range basis used for the (R) comparison numbers
FAMILY_STYLE  <- "report"    # same as the range page
LAYER         <- "pa"        # NCI protected areas
TOP_N_RICH    <- 20
TOP_N_THREAT  <- 8
ZOOM_COUNTRY  <- "EC"
ZOOM_MAINLAND_ONLY <- TRUE   # TRUE = Ecuador map without the Galapagos
NO_RECORD_STYLE  <- "grey"      # big map, areas without records: "grey" or "hide"
NO_RECORD_COLOUR <- "#9a9a9a"   # their colour when "grey"
RICHNESS_PALETTE <- "turbo"
FONT <- "sans"
DPI  <- 300

INAT_KEY <- "50c9509d-22c7-4a22-a47d-8c48425ef4a7"
SPECIMEN_BASIS <- c("PRESERVED_SPECIMEN", "MATERIAL_CITATION", "MATERIAL_SAMPLE")
SOURCE_COLS <- c("iNaturalist" = "#74ac00", "Other field observations" = "#2f7d6d",
                 "Museum specimens" = "#5a3e85")
IUCN_COLS <- c(LC = "#4F5BD5", NT = "#9B6BE8", VU = "#3A2C9E", EN = "#7A1FD1",
               CR = "#1E1446", DD = "#8C8C8C", NE = "#4A4A4A")
IUCN_LABS <- c(LC = "Least Concern", NT = "Near Threatened", VU = "Vulnerable",
               EN = "Endangered", CR = "Critically Endangered",
               DD = "Data Deficient", NE = "Not Evaluated")

dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
sf::sf_use_s2(FALSE)

#### 1. LOAD ####
read_tab <- function(dir, name, cols = NULL) {
  pq <- file.path(dir, paste0(name, ".parquet"))
  if (requireNamespace("arrow", quietly = TRUE) && file.exists(pq)) {
    # (two separate calls: arrow evaluates col_select lazily, so an
    #  "if (...) NULL" inside it silently selected NO columns — v1.1 fix)
    x <- if (is.null(cols)) arrow::read_parquet(pq) else arrow::read_parquet(pq, col_select = dplyr::all_of(cols))
    return(as.data.frame(x))
  }
  as.data.frame(data.table::fread(file.path(dir, paste0(name, ".csv")), encoding = "UTF-8",
                                  select = cols, showProgress = FALSE))
}
spp  <- read_tab(IN_DIR, "rept_spp_master")
pres <- read_tab(IN_DIR, "reptile_species_by_area_long")
mets <- read_tab(IN_DIR, "rept_metrics_combined")
rec  <- read_tab(OCC_DIR, "occ_records_in_areas",
                 c("layer", "area_code", "sci_name", "family", "year", "basisOfRecord", "datasetKey"))
adeq <- read_tab(OCC_DIR, "occ_adequacy_area_by_group")
rec  <- rec[rec$layer == LAYER, ]

pa_sf   <- readRDS(file.path(RDS_DIR, "pa_sf.rds"))
ctry_sf <- readRDS(file.path(RDS_DIR, "countries_sf.rds"))
n_areas <- nrow(pa_sf)

# country of each NCI area (from the range master; every area has one)
area_ctry <- pres |> filter(layer == LAYER) |> distinct(area_code, area_country)
pres_r    <- pres |> filter(layer == LAYER, basis == BASIS)     # richness, families, endemism
# FULL RULE (18 Nov 2026): the (R) threatened and range-restricted numbers use IUCN ranges
pres_ri   <- pres |> filter(layer == LAYER, basis == "iucn")
if (!nrow(pres_ri)) stop("No 'iucn' rows in reptile_species_by_area_long: rerun build_master_data_reptiles_v3.R")

# Species attributes. Recorded species with no range map (e.g. recently
# described ones) are not in rept_spp_master: their family comes from GBIF
# and their IUCN category shows as "Not Evaluated" (no range data to link).
fam_col <- if (FAMILY_STYLE == "report") "family_report" else "family"
rec_spp <- rec |> distinct(sci_name, gbif_family = family) |> distinct(sci_name, .keep_all = TRUE) |>
  left_join(spp |> select(sci_name, fam = all_of(fam_col), category, endemic, range_restricted,
                          population_trend), by = "sci_name") |>
  mutate(in_range_data = !is.na(fam) | sci_name %in% spp$sci_name,
         fam = ifelse(is.na(fam), gbif_family, fam))
n_no_range <- sum(!rec_spp$in_range_data)

per_area <- rec |>
  left_join(spp |> select(sci_name, category), by = "sci_name") |>
  group_by(area_code) |>
  summarise(richness = n_distinct(sci_name),
            n_threatened = n_distinct(sci_name[category %in% c("CR", "EN", "VU")]),
            n_records = n(), .groups = "drop") |>
  left_join(area_ctry, by = "area_code")

# Short display names — identical rules to the range page.
area_names <- mets |> filter(layer == LAYER) |> distinct(area_code, norm_name)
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
  "Selva Pluvial Central las Siete Sabias - Esperanza de Vida" = "Selva Pluvial Central las Siete Sabias",
  "Parque la Colorada de Alamos"                 = "Parque La Colorada de \u00c1lamos",
  "Cienaga de Barbacoas"                         = "Ci\u00e9naga de Barbacoas",
  "Acmus Fuentes de Agua Para Pastaza"           = "Acmus Fuentes de Agua para Pastaza")
per_area <- per_area |> left_join(area_names, by = "area_code") |>
  mutate(label = short_name(norm_name),
         label = ifelse(label %in% names(SHORT_NAME_FIX), SHORT_NAME_FIX[label], label))
# Nov 2026: a few NCI areas share one short name (e.g. two "Cazaderos", two "Pisaca"). Bar charts need
# unique labels, so repeated names get the area code added. Built from ALL areas of the layer so that
# every page labels them the same way.
all_lab <- short_name(area_names$norm_name)
all_lab <- unname(ifelse(all_lab %in% names(SHORT_NAME_FIX), SHORT_NAME_FIX[all_lab], all_lab))
dup_lab <- unique(all_lab[duplicated(all_lab)])
per_area$label <- ifelse(per_area$label %in% dup_lab, paste0(per_area$label, " (", per_area$area_code, ")"), per_area$label)
if (length(dup_lab)) message("Areas sharing a name (code added to the label): ", paste(dup_lab, collapse = ", "))

# record source classes
rec$source <- ifelse(rec$basisOfRecord %in% SPECIMEN_BASIS, "Museum specimens",
              ifelse(rec$datasetKey == INAT_KEY, "iNaturalist", "Other field observations"))

theme_clean <- theme_void(base_family = FONT) +
  theme(plot.background = element_rect(fill = "transparent", colour = NA),
        panel.background = element_rect(fill = "transparent", colour = NA),
        legend.background = element_rect(fill = "transparent", colour = NA))
save_png <- function(p, file, w, h) {
  ggsave(file.path(OUT_DIR, file), p, width = w, height = h, dpi = DPI, bg = "transparent",
         device = if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else "png")
  message("  saved ", file)
}
pct_lab <- function(x) ifelse(100 * x < 1, sprintf("%.1f%%", 100 * x), sprintf("%.0f%%", 100 * x))
fmt <- function(x) format(x, big.mark = ",", trim = TRUE)

#### 2. NUMBERS FOR THE CANVA TEXT BOXES (O = occurrences, R = ranges) ####
spp_r  <- spp |> filter(sci_name %in% pres_r$sci_name)
spp_ri <- spp |> filter(sci_name %in% pres_ri$sci_name)
fam_tab <- sort(table(rec_spp$fam), decreasing = TRUE)
cnt_ctry <- function(d) d |> filter(!is.na(area_country)) |> distinct(area_country, sci_name) |>
  count(area_country, name = "species")
per_country <- full_join(cnt_ctry(rec |> left_join(area_ctry, by = "area_code")) |> rename(O = species),
                         cnt_ctry(pres_r) |> rename(R = species), by = "area_country") |>
  mutate(O = coalesce(O, 0L)) |> arrange(desc(R))
both_spp <- intersect(unique(rec$sci_name), unique(pres_r$sci_name))
cat_tab <- table(factor(ifelse(is.na(rec_spp$category), "NE", rec_spp$category), levels = names(IUCN_COLS)))
trend_src <- rec_spp |> filter(category %in% setdiff(names(IUCN_COLS), "NE"))
trend_tab <- table(factor(ifelse(is.na(trend_src$population_trend) | trend_src$population_trend == "",
                                 "Unknown", trend_src$population_trend),
                          levels = c("Unknown", "Stable", "Decreasing", "Increasing")))
src_tab <- table(factor(rec$source, levels = names(SOURCE_COLS)))
spec_only <- rec |> group_by(sci_name) |> summarise(only_spec = all(source == "Museum specimens"), .groups = "drop")
adeq_pa <- adeq[adeq$layer == LAYER, ]
n_thr <- function(s) sum(spp$category[match(s, spp$sci_name)] %in% c("CR", "EN", "VU"))
n_end <- function(s) sum(spp$endemic[match(s, spp$sci_name)] %in% TRUE)
n_rr  <- function(s) sum(spp$range_restricted[match(s, spp$sci_name)] %in% TRUE)
rec_per_area <- c(per_area$n_records, rep(0, n_areas - nrow(per_area)))

row <- function(item, O, R = NA) data.frame(item = item, occurrences_O = as.character(O),
                                            ranges_R = ifelse(is.na(R), "", as.character(R)))
numbers <- bind_rows(
  row("species", nrow(rec_spp), nrow(spp_r)),
  row(paste0("families (", FAMILY_STYLE, " names)"), length(fam_tab),
      length(unique(spp_r[[fam_col]]))),
  row(paste("family:", names(head(fam_tab, 5))), paste(as.integer(head(fam_tab, 5)), "spp")),
  row(paste("species in", per_country$area_country), per_country$O, per_country$R),
  row("threatened species (CR+EN+VU)", n_thr(rec_spp$sci_name), n_thr(spp_ri$sci_name)),
  row("endemic species", n_end(rec_spp$sci_name), n_end(spp_r$sci_name)),
  row("range-restricted species", n_rr(rec_spp$sci_name), n_rr(spp_ri$sci_name)),
  row("predicted AND confirmed (both sources)", length(both_spp)),
  row("predicted, not yet recorded (survey gap)", nrow(spp_r) - length(both_spp)),
  row("recorded, not predicted by range maps", nrow(rec_spp) - length(both_spp)),
  row("  of which: no range map at all", n_no_range),
  row("share of predicted species already recorded", pct_lab(length(both_spp) / nrow(spp_r))),
  row("records inside NCI areas", fmt(nrow(rec))),
  row("NCI areas with at least one record", sprintf("%d of %d (%s)", nrow(per_area), n_areas,
                                                     pct_lab(nrow(per_area) / n_areas))),
  row("median records per NCI area", median(rec_per_area)),
  row("area holding most records", sprintf("%s (%s records, %s of all)",
                                          per_area$label[which.max(per_area$n_records)],
                                          fmt(max(per_area$n_records)),
                                          pct_lab(max(per_area$n_records) / nrow(rec)))),
  row(paste("records from", names(src_tab)), sprintf("%s (%s)", fmt(as.integer(src_tab)),
                                                     pct_lab(as.numeric(src_tab) / sum(src_tab)))),
  row("species known ONLY from museum specimens", sum(spec_only$only_spec)),
  row("records from 2000 onwards", pct_lab(mean(rec$year >= 2000, na.rm = TRUE))),
  row("NCI areas with >= 1 well-documented reptile group", length(unique(adeq_pa$area_code[adeq_pa$adequacy == "adequate"]))),
  row(paste("IUCN", names(cat_tab)), sprintf("%d (%.1f%%)", as.integer(cat_tab), 100 * cat_tab / sum(cat_tab))),
  row(paste("trend", names(trend_tab)), sprintf("%d (%s)", as.integer(trend_tab), pct_lab(trend_tab / sum(trend_tab))))
)
write.csv(numbers, file.path(OUT_DIR, "infographic_numbers_occ.csv"), row.names = FALSE, fileEncoding = "UTF-8")
message("Numbers for the page (O = confirmed records, R = range maps):"); print(numbers, row.names = FALSE)
if (n_no_range > 0)
  message(sprintf("Note: %d confirmed species have no range map, so no IUCN category is linked (shown as 'Not Evaluated').", n_no_range))

#### 3. TOP-20 CONFIRMED RICHNESS BARS ####
top <- per_area |> arrange(desc(richness), desc(n_records)) |> slice_head(n = TOP_N_RICH) |>
  mutate(label = factor(label, levels = rev(label)))
grad <- grDevices::colorRampPalette(c("#d4dc4e", "#e8a43a", "#d9541e", "#8b1a0e"))(100)
# Names are written to the LEFT of the bars: confirmed counts are very uneven
# (one area has 7x more than the 20th), so names inside short bars get cut.
p1 <- ggplot(top, aes(x = richness, y = label, fill = richness)) +
  geom_col(width = 0.82) +
  geom_text(aes(label = richness), hjust = -0.15, colour = "grey20", family = FONT, size = 3.6) +
  scale_fill_gradientn(colours = grad, guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.12))) + coord_cartesian(clip = "off") + theme_clean +
  theme(axis.text.y = element_text(family = FONT, size = 10, colour = "grey25", hjust = 1,
                                   margin = margin(r = 4)))
save_png(p1, "fig01_top20_recorded_bars.png", 6.2, 6.4)

#### 4. CONFIRMED RICHNESS MAP ####
# NCI areas with no reptile record yet. Options (section 0, NO_RECORD_STYLE):
#   "grey" = filled mid-grey, with its own legend key "No reptile records yet"
#            (honest: shows where fieldwork is missing, can't be mistaken for data)
#   "hide" = not drawn at all (the map shows only areas with records)
map_df  <- pa_sf |> left_join(per_area |> select(area_code, richness), by = "area_code")
pal <- switch(RICHNESS_PALETTE,
              turbo  = viridisLite::turbo(100, begin = 0.1, end = 0.95),
              mako   = rev(viridisLite::mako(100, begin = 0.15, end = 0.95)),
              rocket = rev(viridisLite::rocket(100, begin = 0.15, end = 0.95)))
NO_REC_LAB <- "No reptile\nrecords yet"
p2 <- ggplot() +
  geom_sf(data = ctry_sf, fill = "#e3e3e3", colour = "white", linewidth = 0.4)
if (NO_RECORD_STYLE == "grey")
  p2 <- p2 + geom_sf(data = filter(map_df, is.na(richness)), aes(alpha = NO_REC_LAB),
                     fill = NO_RECORD_COLOUR, colour = NO_RECORD_COLOUR, linewidth = 0.15) +
    scale_alpha_manual(values = setNames(1, NO_REC_LAB), name = NULL,
                       guide = guide_legend(order = 2, override.aes = list(colour = NA)))
p2 <- p2 +
  geom_sf(data = filter(map_df, !is.na(richness)), aes(fill = richness, colour = richness), linewidth = 0.15) +
  scale_fill_gradientn(colours = pal, name = "Confirmed\nspecies", guide = guide_colourbar(order = 1)) +
  scale_colour_gradientn(colours = pal, guide = "none") +
  theme_clean + theme(legend.position = c(0.25, 0.25),
                      legend.title = element_text(face = "bold", size = 9),
                      legend.text = element_text(size = 8),
                      legend.key.height = unit(0.9, "cm"))
save_png(p2, "fig02_recorded_richness_map.png", 7, 9)

#### 5. SPECIES PER COUNTRY: PREDICTED (R) vs CONFIRMED (O) ####
ISO_NAME <- c(EC = "Ecuador", PE = "Per\u00fa", CO = "Colombia", BO = "Bolivia", MX = "M\u00e9xico")
pc <- per_country |> mutate(name = ISO_NAME[area_country], x = row_number(),
                            hR = R / max(R), hO = O / max(R))
w <- 0.17
pill <- function(x0, h, id) data.frame(id = id, x = x0 + c(-w, w, w, -w), y = c(0, 0, h, h))
pills <- bind_rows(lapply(seq_len(nrow(pc)), function(i)
  rbind(cbind(pill(pc$x[i] - 0.19, pc$hR[i], paste0("R", i)), src = "R"),
        cbind(pill(pc$x[i] + 0.19, pc$hO[i], paste0("O", i)), src = "O"))))
# (two separate layers with fixed colours: more robust than a mapped fill)
p3 <- ggplot() +
  ggforce::geom_shape(data = filter(pills, src == "R"), aes(x, y, group = id), fill = "#d9d9d9",
                      radius = unit(0.18, "cm")) +
  ggforce::geom_shape(data = filter(pills, src == "O"), aes(x, y, group = id), fill = "#d9541e",
                      radius = unit(0.18, "cm")) +
  geom_text(data = pc, aes(x - 0.19, hR + 0.06, label = R), family = FONT, size = 3.4, colour = "grey45") +
  geom_text(data = pc, aes(x + 0.19, hO + 0.06, label = O), family = FONT, size = 3.6, colour = "grey15",
            fontface = "bold") +
  geom_text(data = pc, aes(x, -0.07, label = name), family = FONT, size = 3.2, colour = "grey35") +
  annotate("rect", xmin = c(0.6, 2.6), xmax = c(0.75, 2.75), ymin = 1.2, ymax = 1.27,
           fill = c("#d9d9d9", "#d9541e")) +
  annotate("text", x = c(0.8, 2.8), y = 1.235, hjust = 0, size = 3, colour = "grey30", family = FONT,
           label = c("Predicted (range maps)", "Recorded (records)")) +
  coord_cartesian(ylim = c(-0.1, 1.3), clip = "off") + theme_clean
save_png(p3, "fig03_species_per_country_RO.png", 5.4, 3.6)

#### 6. CONFIRMED THREATENED MAP (zoom) ####
zoom <- ctry_sf[ctry_sf$area_code == ZOOM_COUNTRY |
                  toupper(substr(iconv(ctry_sf$pais, to = "ASCII//TRANSLIT"), 1, 2)) == ZOOM_COUNTRY, ]
# Leave far-off islands (Galapagos, west of 85 W) out of the zoom: they push
# the mainland into a corner of the picture.
if (ZOOM_MAINLAND_ONLY) {
  parts <- sf::st_cast(sf::st_geometry(sf::st_union(zoom)), "POLYGON")
  lon   <- sf::st_coordinates(sf::st_transform(sf::st_centroid(parts), 4326))[, 1]
  zoom  <- sf::st_sf(geometry = parts[lon > -85])
}
thr_df <- pa_sf |> left_join(per_area |> select(area_code, n_threatened, area_country), by = "area_code") |>
  filter(area_country %in% ZOOM_COUNTRY, n_threatened > 0)
thr_pal <- rev(viridisLite::rocket(100, begin = 0.05, end = 0.92))
p4 <- ggplot() +
  geom_sf(data = zoom, fill = "#e3e3e3", colour = "white", linewidth = 0.4) +
  geom_sf(data = thr_df, aes(fill = n_threatened), colour = NA) +
  scale_fill_gradientn(colours = thr_pal, name = "Confirmed\nthreatened\nspecies") +
  coord_sf(xlim = sf::st_bbox(zoom)[c(1, 3)], ylim = sf::st_bbox(zoom)[c(2, 4)]) +
  theme_clean + theme(legend.position = c(0.08, 0.85), legend.title = element_text(face = "bold", size = 9))
save_png(p4, "fig04_threatened_map_O.png", 6, 6)

#### 7. TOP CONFIRMED-THREATENED BARS ####
topt <- per_area |> filter(n_threatened > 0) |> arrange(desc(n_threatened), desc(richness)) |>
  slice_head(n = TOP_N_THREAT) |> mutate(label = factor(label, levels = rev(label)))
tgrad <- grDevices::colorRampPalette(c("#a0256a", "#5a1d5e", "#140f2d"))(100)
p5 <- ggplot(topt, aes(x = n_threatened, y = label, fill = n_threatened)) +
  geom_col(width = 0.82) +
  geom_text(aes(label = n_threatened), hjust = -0.3, colour = "grey20", family = FONT, size = 3.4) +
  scale_fill_gradientn(colours = tgrad, guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.1))) + theme_clean +
  theme(axis.text.y = element_text(family = FONT, size = 9, colour = "grey25", hjust = 1,
                                   margin = margin(r = 4)))
save_png(p5, "fig05_top_threatened_bars_O.png", 5.2, 2.8)

#### 8. IUCN DONUT (confirmed species) ####
dn <- data.frame(cat = names(cat_tab), n = as.integer(cat_tab)) |> filter(n > 0) |>
  mutate(share = n / sum(n), end = cumsum(share), start = lag(end, default = 0), mid = (start + end) / 2,
         pct = ifelse(share >= 0.01, sprintf("%.0f%%", 100 * share), sprintf("%.1f%%", 100 * share)),
         inside = share >= 0.05, ang = 2 * pi * mid, lx = sin(ang), ly = cos(ang))
outl <- dn |> filter(!inside) |> mutate(side = ifelse(lx >= 0, 1, -1)) |>
  group_by(side) |> arrange(desc(ly), .by_group = TRUE) |>
  mutate(ty = { y <- 1.15 * ly; for (k in seq_along(y)[-1]) y[k] <- min(y[k], y[k - 1] - 0.16); y },
         tx = side * 1.32) |> ungroup()
p6 <- ggplot() +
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
save_png(p6, "fig06_iucn_donut_O.png", 7, 4.2)

#### 9. POPULATION TRENDS (confirmed species) ####
tr <- data.frame(trend = names(trend_tab), n = as.integer(trend_tab)) |> filter(n > 0) |>
  mutate(share = n / sum(n), side = pmax(sqrt(share), 0.06),
         x1 = cumsum(lag(side, default = 0)) + (row_number() - 1) * 0.22, x2 = x1 + side)
sq <- bind_rows(lapply(seq_len(nrow(tr)), function(i)
  data.frame(id = i, x = c(tr$x1[i], tr$x2[i], tr$x2[i], tr$x1[i]), y = c(0, 0, tr$side[i], tr$side[i]))))
tr_cols <- c(Unknown = "#cfcfcf", Stable = "#a6a6a6", Decreasing = "#5e5e5e", Increasing = "#2b2b2b")
p7 <- ggplot() +
  ggforce::geom_shape(data = sq, aes(x, y, group = id, fill = tr$trend[id]), radius = unit(0.3, "cm")) +
  geom_text(data = tr, aes((x1 + x2) / 2, -0.05, label = paste0(trend, "\n", pct_lab(share))),
            family = FONT, size = 3.2, colour = "grey25", vjust = 1) +
  scale_fill_manual(values = tr_cols, guide = "none") + coord_fixed(clip = "off") + theme_clean
save_png(p7, "fig07_population_trends_O.png", 5, 3)

#### 10. NEW — RECORDS PER DECADE, BY SOURCE ####
# Tells the story of HOW we know: museum expeditions in the 20th century,
# citizen science since ~2010. Records without a year are left out here.
dec <- rec |> filter(!is.na(year), year >= 1900) |>
  mutate(decade = pmin(floor(year / 10) * 10, 2020)) |>
  count(decade, source) |> mutate(source = factor(source, levels = rev(names(SOURCE_COLS))))
p8 <- ggplot(dec, aes(x = decade, y = n, fill = source)) +
  geom_col(width = 8.2) +
  scale_fill_manual(values = SOURCE_COLS, name = NULL, breaks = names(SOURCE_COLS)) +
  scale_x_continuous(breaks = seq(1900, 2020, 20), labels = function(x) paste0(x, "s")) +
  scale_y_continuous(labels = function(x) format(x, big.mark = ","), expand = expansion(mult = c(0, 0.05))) +
  theme_minimal(base_family = FONT) +
  theme(plot.background = element_rect(fill = "transparent", colour = NA),
        panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
        axis.title = element_blank(), axis.text = element_text(colour = "grey35", size = 8),
        legend.position = "top", legend.text = element_text(size = 8, colour = "grey30"))
save_png(p8, "fig08_records_by_source.png", 5.6, 3.2)

#### 11. NEW — DOCUMENTATION STATUS OF NCI AREAS ####
bins <- cut(rec_per_area, c(-Inf, 0, 9, 99, 999, Inf),
            labels = c("No records", "1\u20139", "10\u201399", "100\u2013999", "1,000+"))
ds <- as.data.frame(table(bins)) |> mutate(x = row_number())
ds_cols <- c("#cfcfcf", "#f2c9a5", "#e8a43a", "#d9541e", "#8b1a0e")
p9 <- ggplot(ds, aes(x = x, y = Freq, fill = bins)) +
  geom_col(width = 0.75) +
  geom_text(aes(label = Freq), vjust = -0.4, family = FONT, size = 3.8, colour = "grey20") +
  geom_text(aes(y = -max(Freq) * 0.06, label = bins), family = FONT, size = 3.1, colour = "grey35") +
  annotate("text", x = 3, y = -max(ds$Freq) * 0.16, label = "reptile records per NCI area",
           family = FONT, size = 3, colour = "grey45") +
  scale_fill_manual(values = ds_cols, guide = "none") +
  coord_cartesian(ylim = c(0, max(ds$Freq) * 1.12), clip = "off") + theme_clean +
  theme(plot.margin = margin(10, 5, 25, 5))
save_png(p9, "fig09_documentation_status.png", 4.8, 3.2)

#### 12. NEW — PREDICTED vs CONFIRMED (whole NCI network) ####
# Three bars on one scale: predicted only (survey gap), both, confirmed only.
vb <- data.frame(part = c("Predicted, not yet\nrecorded", "Predicted and\nrecorded", "Recorded, not\non range maps"),
                 n = c(nrow(spp_r) - length(both_spp), length(both_spp), nrow(rec_spp) - length(both_spp)),
                 col = c("#d9d9d9", "#d9541e", "#8b1a0e")) |> mutate(x = row_number())
p10 <- ggplot(vb, aes(x = x, y = n)) +
  geom_col(aes(fill = col), width = 0.7) +
  geom_text(aes(label = n), vjust = -0.4, family = FONT, size = 4.2, colour = "grey20") +
  geom_text(aes(y = -max(n) * 0.1, label = part), family = FONT, size = 3, colour = "grey35", lineheight = 0.9) +
  scale_fill_identity() + coord_cartesian(ylim = c(0, max(vb$n) * 1.12), clip = "off") + theme_clean +
  theme(plot.margin = margin(10, 5, 30, 5))
save_png(p10, "fig10_ranges_vs_records.png", 4.8, 3.4)

message("\nDone. Figures in ", OUT_DIR,
        "\nLabel the page: 'Confirmed = GBIF records (DOI in gbif_download_citation.txt); ",
        "predicted = GARD 1.7 ranges'.")
