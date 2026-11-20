#..............................................................................
#        NCI BIODIVERSITY - MAMMAL INFOGRAPHICS: SHARED SETUP   (v2, 21 Oct 2026)
#                          fig_mammals_common.R
#..............................................................................
# You do NOT run this file by itself. It is loaded by
#     fig_mammals_ranges_v2.R   (page 1: range maps)
#     fig_mammals_occ_v2.R      (page 2: GBIF occurrences)
# Keep the three files in the same folder (Z:/NCI_2026/ or wherever you source them from).
#
# BASIS (same as Report 03):
#   - species, richness, range rarity: MDD v1.2 maps (815 species in the 185 NCI protected areas)
#   - range-restricted: IUCN global range <= 20,000 km2, native + extant polygons (script 18f list)
#   - IUCN category / trend: IUCN Red List link of script 10
# It reads the outputs of scripts 09, 10, 11 and 18f. Nothing is recomputed spatially.
#..............................................................................

suppressPackageStartupMessages({ library(sf); library(dplyr); library(ggplot2) })

#### 0. SETTINGS (edit here only) ####
if (!exists("PROJECT_DIR")) PROJECT_DIR <- "Z:/NCI_2026/"
setwd(PROJECT_DIR)
IN      <- "Data/Lists/List of Mammals/v2/"
RR_CSV  <- "Docs/Report_supp/Mammals/figures_v2/rr_iucn_species.csv"     # script 18f
RDS_DIR <- "Data/RDS/"
LAYER   <- "pa"                      # NCI protected areas
TOP_N_RICH   <- 20
TOP_N_THREAT <- 8
TOP_N_EXTRA  <- 8                    # bars in the extra panels (range-restricted, range rarity)
ZOOM_NAMES   <- c("colombia", "ecuador", "peru", "bolivia")   # threatened-species map zooms on the Andean countries (Mexico left out, as in the old page)
RICHNESS_PALETTE <- "turbo"          # same as the reptile / amphibian / bird pages
FONT <- "sans"                       # e.g. "Roboto Condensed" if installed on your PC
DPI  <- 300
THR  <- c("CR", "EN", "VU")

IUCN_COLS <- c(LC = "#4F5BD5", NT = "#9B6BE8", VU = "#3A2C9E", EN = "#7A1FD1",
               CR = "#1E1446", DD = "#8C8C8C", NE = "#4A4A4A")
IUCN_LABS <- c(LC = "Least Concern", NT = "Near Threatened", VU = "Vulnerable",
               EN = "Endangered", CR = "Critically Endangered",
               DD = "Data Deficient", NE = "Not Evaluated")
# \u codes so Windows reads the accents correctly: \u00fa = u-acute, \u00e9 = e-acute
ISO_NAME <- c(Ecuador = "Ecuador", Peru = "Per\u00fa", Colombia = "Colombia", Bolivia = "Bolivia", Mexico = "M\u00e9xico")

sf::sf_use_s2(FALSE)

#### 1. LOAD ####
rd <- function(f) {
  x <- as.data.frame(data.table::fread(file.path(IN, f), encoding = "UTF-8", showProgress = FALSE))
  if ("area_code" %in% names(x)) x$area_code <- as.character(x$area_code)
  x
}
b   <- rd("mammal_v12_backbone.csv")
lk  <- rd("mammal_v12_iucn_link.csv")
lg  <- rd("mammal_v12_species_area_long.csv")
# 18 Nov 2026 (FULL RULE): richness, families, endemism on the MDD maps; threatened, Red List, trends and
# range-restricted on the IUCN ranges (species x area file written by script 19).
if (!file.exists(file.path(IN, "mammal_v12_iucn_area_long.csv"))) stop("mammal_v12_iucn_area_long.csv not found: run script 19 first")
il  <- rd("mammal_v12_iucn_area_long.csv")
met <- rd("mammal_v12_metrics_by_area.csv")
if (!file.exists(RR_CSV)) stop("rr_iucn_species.csv not found - run mammal_v2_18f_rr_iucn_list.R first")
rrl <- as.data.frame(data.table::fread(RR_CSV, encoding = "UTF-8", showProgress = FALSE))
rr_ids <- rrl$id12[rrl$rr_iucn_20k %in% c(TRUE, "TRUE", 1)]
for (cl in c("family", "order")) b[[cl]] <- as.character(b[[cl]])

pa_sf   <- readRDS(file.path(RDS_DIR, "pa_sf.rds")); pa_sf$area_code <- as.character(pa_sf$area_code)
ctry_sf <- readRDS(file.path(RDS_DIR, "countries_sf.rds"))

# ---- one row per backbone species, with the attributes the pages need ----
cap <- function(x) { x <- tolower(x); paste0(toupper(substr(x, 1, 1)), substring(x, 2)) }   # CRICETIDAE -> Cricetidae
bx <- b
bx$category     <- as.character(lk$iucn_category[match(bx$id12, lk$id12)])
bx$status_basis <- as.character(lk$status_basis[match(bx$id12, lk$id12)])
bx$trend        <- if ("population_trend" %in% names(lk)) as.character(lk$population_trend[match(bx$id12, lk$id12)]) else NA_character_
bx$cat_group    <- ifelse(bx$status_basis %in% "not_linked", "NE", bx$category)
bx$cat_show     <- ifelse(bx$cat_group %in% names(IUCN_COLS), bx$cat_group, "NE")       # EX / unknown / NA -> Not Evaluated
bx$family_lab   <- cap(bx$family); bx$order_lab <- cap(bx$order)
bx$threatened   <- bx$category %in% THR & !(bx$status_basis %in% "not_linked")
bx$restricted   <- bx$realm_class != "marine" & bx$id12 %in% rr_ids        # IUCN native-extant range <= 20,000 km2
bx$endemic_country <- bx$endemic_nci %in% TRUE
world <- bx[(bx$extinct %in% 0 | is.na(bx$extinct)) & (bx$domestic %in% 0 | is.na(bx$domestic)), ]

# ---- NCI protected areas: names, countries, species by area (ranges) ----
pm <- met |> filter(layer == LAYER) |> select(area_code, norm_name, pais, area_km2, range_rarity)
pres_pa <- lg |> filter(layer == LAYER) |> distinct(area_code, id12)          # MDD maps
pa_ids  <- unique(pres_pa$id12)
pa      <- bx[bx$id12 %in% pa_ids, ]                                        # MDD: richness, families, endemism
pres_pa_i <- il |> filter(layer == LAYER) |> distinct(area_code, id12)      # IUCN ranges
pa_i_ids  <- unique(pres_pa_i$id12)
pai       <- bx[bx$id12 %in% pa_i_ids, ]                                    # IUCN: threatened, Red List, trends, range-restricted
n_areas <- nrow(pm)

per_area_R <- pres_pa |> group_by(area_code) |> summarise(richness = n_distinct(id12), .groups = "drop")
per_area_I <- pres_pa_i |>
  left_join(bx |> select(id12, threatened, restricted), by = "id12") |>
  group_by(area_code) |>
  summarise(n_threatened = n_distinct(id12[threatened]), n_rr = n_distinct(id12[restricted]), .groups = "drop")
per_area_R <- pm |> left_join(per_area_R, by = "area_code") |> left_join(per_area_I, by = "area_code") |>
  mutate(across(c(richness, n_threatened, n_rr), ~ coalesce(.x, 0L)))

# Short display names, same rules as the reptile and amphibian pages ("ACUS PROVINCIAL DE PASTAZA" -> "Acus Pastaza").
SMALL <- c("de", "del", "la", "las", "los", "el", "y", "e")
title_es <- function(x) vapply(strsplit(tolower(x), " "), function(w)
  paste(ifelse(seq_along(w) > 1 & w %in% SMALL, w, paste0(toupper(substr(w, 1, 1)), substring(w, 2))), collapse = " "), "")
# Nov 2026 (Simon): keep the official form of the names, e.g. "ACUS Provincial de Pastaza", "Comunal Tamshiyacu Tahuayo".
short_name <- function(x) { x <- title_es(x); gsub("^Acus Provincial [Dd]e ", "Acus Provincial de ", x) }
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
  "Selva Pluvial Central las Siete Sabias - Esperanza de Vida" = "Selva Pluvial Central las Siete Sabias",
  "Parque la Colorada de Alamos"                 = "Parque La Colorada de \u00c1lamos",
  "Cienaga de Barbacoas"                         = "Ci\u00e9naga de Barbacoas",
  "Acmus Fuentes de Agua Para Pastaza"           = "Acmus Fuentes de Agua para Pastaza",
  "Estrella Hidrica de Caldas"                   = "Estrella H\u00eddrica de Caldas",
  "Rio Negro Sopladora"                          = "R\u00edo Negro Sopladora",
  "Shaushi-pueblo Viejo-san Vicente"             = "Shaushi-Pueblo Viejo-San Vicente",
  "Huambalo la Moya"                             = "Huambal\u00f3 La Moya")
pm$label <- short_name(pm$norm_name)
pm$label <- ifelse(pm$label %in% names(SHORT_NAME_FIX), SHORT_NAME_FIX[pm$label], pm$label)
pm$label <- sub("^Acmus ", "ACMUS ", sub("^Acus ", "ACUS ", pm$label))       # ACUS / ACMUS in capitals, as in the report tables
# Nov 2026: areas that share one short name (two "Cazaderos", two "Pisaca") get the area code added,
# because the bar charts need unique labels.
dup_lab <- unique(pm$label[duplicated(pm$label)])
pm$label <- ifelse(pm$label %in% dup_lab, paste0(pm$label, " (", pm$area_code, ")"), pm$label)
per_area_R$label <- pm$label[match(per_area_R$area_code, pm$area_code)]
pm$country_ok <- tolower(iconv(pm$pais, to = "ASCII//TRANSLIT")) %in% ZOOM_NAMES

#### 2. LOOK ####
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
names_left <- theme(axis.text.y = element_text(family = FONT, size = 10, colour = "grey25", hjust = 1, margin = margin(r = 4)))
pct_lab <- function(x) ifelse(100 * x < 1, sprintf("%.1f%%", 100 * x), sprintf("%.0f%%", 100 * x))
fmt <- function(x) format(x, big.mark = ",", trim = TRUE)

#### 3. PANELS SHARED BY BOTH PAGES (the data differ, the drawing is the same) ####
# Zoom on the Andean countries (Galapagos stays in, as on the old mammal page)
zoom_sf <- function() {
  nm <- tolower(iconv(ctry_sf$pais, to = "ASCII//TRANSLIT"))
  ctry_sf[nm %in% ZOOM_NAMES, ]
}
draw_threat_map <- function(per_area, legend_title, file) {
  zoom <- zoom_sf()
  d <- pa_sf |> left_join(per_area |> select(area_code, n_threatened), by = "area_code") |>
    filter(area_code %in% pm$area_code[pm$country_ok], !is.na(n_threatened), n_threatened > 0)
  thr_pal <- rev(viridisLite::rocket(100, begin = 0.05, end = 0.92))
  bb <- sf::st_bbox(zoom)
  p <- ggplot() +
    geom_sf(data = zoom, fill = "#e3e3e3", colour = "white", linewidth = 0.4) +
    geom_sf(data = d, aes(fill = n_threatened), colour = NA) +
    scale_fill_gradientn(colours = thr_pal, name = legend_title) +
    coord_sf(xlim = bb[c(1, 3)], ylim = bb[c(2, 4)]) +
    theme_clean + theme(legend.position = c(0.08, 0.2), legend.title = element_text(face = "bold", size = 9))
  save_png(p, file, 6, 7)
}
draw_threat_bars <- function(per_area, file) {
  topt <- per_area |> filter(n_threatened > 0) |> arrange(desc(n_threatened), desc(richness)) |>
    slice_head(n = TOP_N_THREAT) |> mutate(label = factor(label, levels = rev(label)))
  tgrad <- grDevices::colorRampPalette(c("#d7263d", "#a0256a", "#5a1d5e", "#140f2d"))(100)
  p <- ggplot(topt, aes(x = n_threatened, y = label, fill = n_threatened)) +
    geom_col(width = 0.82) +
    geom_text(aes(label = n_threatened), hjust = -0.3, colour = "grey20", family = FONT, size = 3.4) +
    scale_fill_gradientn(colours = tgrad, guide = "none") +
    scale_x_continuous(expand = expansion(mult = c(0, 0.1))) + theme_clean +
    names_left + theme(axis.text.y = element_text(size = 9))
  save_png(p, file, 5.2, 2.8)
  topt
}
draw_donut <- function(cat_tab, file) {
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
draw_trends <- function(trend_tab, file) {
  tr <- data.frame(trend = names(trend_tab), n = as.integer(trend_tab)) |> filter(n > 0) |>
    mutate(share = n / sum(n), side = pmax(sqrt(share), 0.06),
           x1 = cumsum(lag(side, default = 0)) + (row_number() - 1) * 0.22, x2 = x1 + side)
  sq <- bind_rows(lapply(seq_len(nrow(tr)), function(i)
    data.frame(id = i, x = c(tr$x1[i], tr$x2[i], tr$x2[i], tr$x1[i]), y = c(0, 0, tr$side[i], tr$side[i]))))
  tr_cols <- c(Unknown = "#cfcfcf", Stable = "#a6a6a6", Decreasing = "#5e5e5e", Increasing = "#2b2b2b")
  p <- ggplot() +
    ggforce::geom_shape(data = sq, aes(x, y, group = id, fill = tr$trend[id]), radius = unit(0.3, "cm")) +
    geom_text(data = tr, aes((x1 + x2) / 2, -0.05, label = paste0(trend, "\n", pct_lab(share))),
              family = FONT, size = 3.2, colour = "grey25", vjust = 1) +
    scale_fill_manual(values = tr_cols, guide = "none") + coord_fixed(clip = "off") + theme_clean
  save_png(p, file, 5, 3)
}
trend_table <- function(sp_df) {
  src <- sp_df[sp_df$cat_show %in% setdiff(names(IUCN_COLS), "NE"), ]
  table(factor(ifelse(is.na(src$trend) | src$trend == "", "Unknown", src$trend),
               levels = c("Unknown", "Stable", "Decreasing", "Increasing")))
}
message("Common setup loaded: ", nrow(pa), " species in ", n_areas, " NCI areas | ", length(rr_ids), " range-restricted (IUCN list)")
