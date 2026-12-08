#..............................................................................
#         NCI BIODIVERSITY - BIRD INFOGRAPHIC FIGURES (OCCURRENCES, eBird)
#                          fig_birds_occ_v1.R   (v1.1, 27 Nov 2026)
#..............................................................................
#
# WHAT THIS DOES
#   The "Confirmed Bird Diversity - based on eBird records" page: the same panels as
#   fig_birds_ranges_v1.R, built from the eBird records inside NCI conservation units, plus panels that
#   only records can tell. It uses the SAME file as the dashboard
#   (occ_mcepb_3445_AOI_v5.parquet: eBird records written with BirdLife/HBW names).
#   Every panel is a TRANSPARENT PNG for Canva.
#
#     fig01_top20_recorded_bars.png          areas with most CONFIRMED species
#     fig02a_recorded_richness_map_NAndes.png  confirmed species per area; areas with no eBird
#     fig02b_recorded_richness_map_Mexico.png  record yet are grey (one colour scale for both)
#     fig03_species_per_country_RO.png       per country: predicted (grey) vs confirmed (colour)
#     fig04a_threatened_map_NAndes_O.png     confirmed threatened species (CR+EN+VU)
#     fig04b_threatened_map_Ecuador_O.png    same, zoom on ZOOM_COUNTRY
#     fig05_top_threatened_bars_O.png        areas with most confirmed threatened species
#     fig06_iucn_donut_O.png                 IUCN categories of confirmed species
#     fig07_population_trends_O.png          population trends of confirmed species
#     fig08_top_families_O.png               the 10 largest families among confirmed species
#     fig09_migratory_status_O.png           resident / migrant species recorded
#   NEW for the occurrence page:
#     fig10_ranges_vs_records.png            predicted only / both / confirmed only
#     fig11_confirmation_status.png          NCI conservation units by the share of their predicted species
#                                            that eBird has already confirmed
#     infographic_numbers_occ.csv            EVERY number for the text boxes, with the
#                                            range (R) value next to it
#
# ABOUT NAMES: since v1.1 both pages use ONE name list, BirdLife/HBW, exactly as the dashboard does.
#   The eBird records were translated to BirdLife names when bird_occ_birdlife_2611.R built the
#   _v5 file, so 'predicted' and 'confirmed' species are compared name for name (no crosswalk file
#   is needed any more). A country-endemic species is one whose BirdLife country list holds a
#   single one of the five countries; the count under the eBird list is shown beside it.
#
# NOT INCLUDED: number of eBird records per area. The area file holds species lists, not
#   record counts (the 17 GB eBird files are not read here). Ask if you want a records panel.
#
# RUN: after bird_layers_refresh_2611.R AND bird_occ_birdlife_2611.R. About 1-2 minutes.
# PACKAGES: sf, dplyr, ggplot2, data.table, arrow, viridisLite, ggforce, ragg
#..............................................................................

if (!exists("PROJECT_DIR")) PROJECT_DIR <- "Z:/NCI_2026/"
setwd(PROJECT_DIR)
OUT_DIR <- "Docs/Report_supp/Birds/figures_occurrences/"
source("Scripts/Git/NCI_biodiversity_tool/base/birds/fig_birds_common.R")

#### 1. LOAD ####
rng  <- read_pq(RANGE_PQ);   spp  <- read_pq(SPP_PQ)
occ  <- read_pq(OCC_PQ)
if (!file.exists(OCC_SPP_CSV)) stop("Missing ", OCC_SPP_CSV, " (run make_dashboard_bird_species_v5_2611.R).")
ospp <- utils::read.csv(OCC_SPP_CSV, stringsAsFactors = FALSE, fileEncoding = "UTF-8")   # BirdLife names; family in capitals
AR <- rng[rng$layer == LAYER, ]                           # ranges, per area (the R numbers)
AO <- occ[occ$layer == LAYER, ]                           # eBird, per area (the O numbers)
for (cl in c("richness", "n_threatened", "n_endemic")) { AR[[cl]] <- as.integer(AR[[cl]]); AO[[cl]] <- as.integer(AO[[cl]]) }
if (!nrow(AO)) stop("No rows for layer '", LAYER, "' in ", OCC_PQ)
pres_r <- explode(AR)                                     # predicted: area x species (BirdLife names)
pres_o <- explode(AO)                                     # confirmed: area x species (BirdLife names, same as pres_r)

if (length(miss <- setdiff(pres_o$sci_name, ospp$sci_name)))     # only 3 seabirds of the KBA/WDPA layers (the app adds them itself)
  warning("Species in the records file but not in ", OCC_SPP_CSV, " (left out of the species panels): ", paste(head(miss, 10), collapse = ", "))
layer_o <- ospp[ospp$sci_name %in% pres_o$sci_name, ]     # confirmed species with their attributes
layer_o$fam <- fam_title(layer_o$family)
layer_r <- spp[spp$sci_name %in% pres_r$sci_name, ]

# every area code of the layer gets one label (shared with the ranges page)
lab_map <- make_labels(rbind(AR[, c("area_code", "norm_name")], AO[, c("area_code", "norm_name")]))
AO$label <- unname(lab_map[AO$area_code])
per_area <- AO |> arrange(desc(richness))
n_with <- nrow(AO)

# predicted and confirmed species now share one name list (BirdLife), so they can be compared directly
do_compare <- TRUE

#### 2. NUMBERS FOR THE CANVA TEXT BOXES (O = eBird, R = ranges) ####
fam_tab   <- sort(table(layer_o$fam), decreasing = TRUE)
cnt <- function(d) d |> distinct(pais, sci_name) |> count(pais, name = "n")
per_country <- full_join(cnt(pres_o) |> rename(O = n), cnt(pres_r) |> rename(R = n), by = "pais") |>
  mutate(O = coalesce(O, 0L), R = coalesce(R, 0L), name = unname(COUNTRY_NAME[pais])) |> arrange(desc(R))
cat_tab   <- table(cat_factor(layer_o$category))
trend_tab <- trend_table(layer_o$population_trend)
mig_tab   <- migration_table(layer_o$migration)
richest   <- per_area[1, ]
n_thr <- function(tab, sp) sum(tab$category[match(sp, tab$sci_name)] %in% THR)

if (do_compare) {
  P <- unique(pres_r$sci_name); C <- unique(pres_o$sci_name); both <- intersect(P, C)
  # per area: share of predicted species that eBird has confirmed there
  rk <- pres_r |> distinct(area_code, sci_name)
  ok <- pres_o |> distinct(area_code, sci_name)
  conf <- rk |> mutate(hit = paste(area_code, sci_name) %in% paste(ok$area_code, ok$sci_name)) |>
    group_by(area_code) |> summarise(n_pred = n(), n_conf = sum(hit), .groups = "drop") |>
    mutate(share = n_conf / n_pred)
}

row <- function(item, O, R = NA) data.frame(item = item, ebird_O = as.character(O), ranges_R = ifelse(is.na(R), "", as.character(R)))
numbers <- bind_rows(
  row("NCI conservation units with at least one eBird species", sprintf("%d of %d (%s)", n_with, nrow(AR), pct_lab(n_with / nrow(AR)))),
  row("species", nrow(layer_o), nrow(layer_r)),
  row("families", length(fam_tab), length(unique(fam_title(layer_r$family)))),
  row(paste("family:", names(fam_tab)[1:5]), paste(as.integer(fam_tab[1:5]), "spp")),
  row(paste("species in", per_country$pais), per_country$O, per_country$R),
  row("threatened species (CR+EN+VU)", n_thr(ospp, layer_o$sci_name), n_thr(spp, layer_r$sci_name)),
  row("country-endemic species (BirdLife country lists)", sum(layer_o$endemic %in% TRUE), sum(layer_r$endemic %in% TRUE)),
  row("country-endemic species (eBird list, for reference)", sum(layer_o$is_endemic_ebird %in% TRUE)),
  row("area with most confirmed species", sprintf("%s (%d)", richest$label, richest$richness)),
  row("median confirmed species per area", median(AO$richness)),
  if (do_compare) bind_rows(
    row("predicted AND confirmed (both sources)", length(both)),
    row("predicted, not yet confirmed (survey gap)", length(P) - length(both)),
    row("confirmed, not predicted by range maps", length(C) - length(both)),
    row("share of predicted species already confirmed", pct_lab(length(both) / length(P))),
    row("areas where eBird confirmed >= 75% of predicted species", sum(conf$share >= 0.75))),
  row(paste("migratory status:", names(mig_tab)), sprintf("%d (%s)", as.integer(mig_tab), pct_lab(mig_tab / sum(mig_tab)))),
  row(paste("IUCN", names(cat_tab)), sprintf("%d (%.1f%%)", as.integer(cat_tab), 100 * cat_tab / sum(cat_tab))),
  row(paste("trend", names(trend_tab)), sprintf("%d (%s)", as.integer(trend_tab), pct_lab(trend_tab / sum(trend_tab))))
)
write.csv(numbers, file.path(OUT_DIR, "infographic_numbers_occ.csv"), row.names = FALSE, fileEncoding = "UTF-8")
message("Numbers for the page (O = eBird, R = range maps):"); print(numbers, row.names = FALSE)

#### 3. TOP-20 CONFIRMED RICHNESS BARS ####
bar_chart(per_area |> slice_head(n = TOP_N_RICH), "richness", GRAD_RICH, "fig01_top20_recorded_bars.png", 6.2, 6.4)

#### 4. CONFIRMED RICHNESS MAPS (areas without eBird records: grey) ####
map_df <- pa_sf |> left_join(AO |> select(area_code, richness), by = "area_code")
lim <- c(0, max(AO$richness))
NO_REC <- "No eBird\nrecords yet"
region_map(map_df, "richness", pal, lim, "Confirmed\nspecies", N_ANDES, "fig02a_recorded_richness_map_NAndes.png",
           6.5, 8.5, c(0.2, 0.25), no_data_label = NO_REC)
region_map(map_df, "richness", pal, lim, "Confirmed\nspecies", MEXICO, "fig02b_recorded_richness_map_Mexico.png",
           7, 4.8, "right", lon_min = -125, no_data_label = NO_REC)

#### 5. SPECIES PER COUNTRY: PREDICTED vs CONFIRMED ####
pills_double(per_country, "fig03_species_per_country_RO.png")

#### 6. CONFIRMED THREATENED MAPS ####
thr_df <- pa_sf |> left_join(AO |> select(area_code, n_threatened), by = "area_code")
thr_df$n_threatened[thr_df$n_threatened %in% 0] <- NA
thr_lim <- c(1, max(AO$n_threatened))
region_map(thr_df, "n_threatened", thr_pal, thr_lim, "Confirmed\nthreatened\nspecies", N_ANDES, "fig04a_threatened_map_NAndes_O.png",
           6.5, 8.5, c(0.2, 0.25))
region_map(thr_df, "n_threatened", thr_pal, thr_lim, "Confirmed\nthreatened\nspecies", ZOOM_COUNTRY, "fig04b_threatened_map_Ecuador_O.png",
           6, 6, c(0.1, 0.75))

#### 7. TOP CONFIRMED-THREATENED BARS ####
topt <- AO |> filter(n_threatened > 0) |> arrange(desc(n_threatened), desc(richness)) |> slice_head(n = TOP_N_THREAT)
bar_chart(topt, "n_threatened", GRAD_THREAT, "fig05_top_threatened_bars_O.png", 5.2, 3.4)

#### 8. IUCN DONUT, POPULATION TRENDS, FAMILIES, MIGRATION ####
donut_plot(cat_tab, "fig06_iucn_donut_O.png")
trend_plot(trend_tab, "fig07_population_trends_O.png")
family_plot(fam_tab, "fig08_top_families_O.png")
migration_plot(mig_tab, "fig09_migratory_status_O.png")

#### 9. NEW - PREDICTED vs CONFIRMED (whole NCI network) and CONFIRMATION STATUS PER AREA ####
if (do_compare) {
  vb <- data.frame(part = c("Predicted, not yet\nconfirmed", "Predicted and\nconfirmed", "Confirmed, not\non range maps"),
                   n = c(length(P) - length(both), length(both), length(C) - length(both)),
                   col = c("#d9d9d9", "#d9541e", "#8b1a0e")) |> mutate(x = row_number())
  p10 <- ggplot(vb, aes(x = x, y = n)) +
    geom_col(aes(fill = col), width = 0.7) +
    geom_text(aes(label = fmt(n)), vjust = -0.4, family = FONT, size = 4.2, colour = "grey20") +
    geom_text(aes(y = -max(n) * 0.1, label = part), family = FONT, size = 3, colour = "grey35", lineheight = 0.9) +
    scale_fill_identity() + coord_cartesian(ylim = c(0, max(vb$n) * 1.12), clip = "off") + theme_clean +
    theme(plot.margin = margin(10, 5, 30, 5))
  save_png(p10, "fig10_ranges_vs_records.png", 4.8, 3.4)

  # every NCI conservation unit of the layer: share of its predicted species that eBird has confirmed there
  all_codes <- data.frame(area_code = unique(AR$area_code)) |> left_join(conf, by = "area_code")
  lv <- c("No eBird\nspecies", "Under 25%", "25-49%", "50-74%", "75% or more")
  cls <- ifelse(!all_codes$area_code %in% AO$area_code, lv[1],
         ifelse(is.na(all_codes$share) | all_codes$share < 0.25, lv[2],
         ifelse(all_codes$share < 0.50, lv[3], ifelse(all_codes$share < 0.75, lv[4], lv[5]))))
  cs <- as.data.frame(table(factor(cls, levels = lv))) |> setNames(c("bin", "n")) |> mutate(x = row_number())
  p11 <- ggplot(cs, aes(x = x, y = n, fill = bin)) +
    geom_col(width = 0.75) +
    geom_text(aes(label = n), vjust = -0.4, family = FONT, size = 3.8, colour = "grey20") +
    geom_text(aes(y = -max(n) * 0.07, label = bin), family = FONT, size = 3.1, colour = "grey35", lineheight = 0.9) +
    annotate("text", x = 3, y = -max(cs$n) * 0.2, label = "predicted species confirmed by eBird, per NCI conservation unit",
             family = FONT, size = 3, colour = "grey45") +
    scale_fill_manual(values = c("#cfcfcf", "#f2c9a5", "#e8a43a", "#d9541e", "#8b1a0e"), guide = "none") +
    coord_cartesian(ylim = c(0, max(cs$n) * 1.12), clip = "off") + theme_clean + theme(plot.margin = margin(10, 5, 28, 5))
  save_png(p11, "fig11_confirmation_status.png", 5.2, 3.4)
}

message("\nArea labels used on the bars:")
print(sort(unique(c(per_area$label[seq_len(min(TOP_N_RICH, nrow(per_area)))], topt$label))))
message("\nDone. Figures in ", OUT_DIR, "\nLabel the page: 'Confirmed = eBird records (cleaned); species names as in BirdLife/HBW'.")
