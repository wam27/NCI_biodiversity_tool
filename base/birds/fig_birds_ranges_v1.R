#..............................................................................
#            NCI BIODIVERSITY - BIRD INFOGRAPHIC FIGURES (RANGES)
#                        fig_birds_ranges_v1.R   (v1.0, 11 Nov 2026)
#..............................................................................
#
# WHAT THIS DOES
#   The "Potential Bird Diversity - based on BirdLife ranges" page, in the same style as the
#   reptile and amphibian pages. Every panel is its own TRANSPARENT PNG for Canva.
#   It uses the SAME file as the dashboard (master_bird_ranges_3473_v3.parquet), so the
#   numbers match the app. Species are the birds whose BirdLife range overlaps an NCI conservation unit
#   (origin native, presence extant, seasonal 1-3, as in Report No. 2).
#
#     fig01_top20_richness_bars.png        areas with most species
#     fig02a_richness_map_NAndes.png       Colombia, Ecuador, Peru, Bolivia  (one colour scale
#     fig02b_richness_map_Mexico.png       Mexico                             for both maps)
#     fig03_species_per_country.png        species per country (pills)
#     fig04a_threatened_map_NAndes.png     threatened species (CR+EN+VU) per area
#     fig04b_threatened_map_Ecuador.png    same, zoom on ZOOM_COUNTRY
#     fig05_top_threatened_bars.png        areas with most threatened species
#     fig06_iucn_donut.png                 IUCN Red List categories
#     fig07_population_trends.png          population trends
#     fig08_top_families.png               the 10 largest families  (was "Fam_div")
#     fig09_migratory_status.png           resident / full / altitudinal migrants / nomadic  (new)
#     fig10_top_endemic_bars.png           areas with most country-endemic species          (new)
#     infographic_numbers.csv              EVERY number for the Canva text boxes
#
# RUN: after bird_layers_refresh_2611.R (or any time: it just reads the current files).
#      About 1-2 minutes. Edit only the settings you want in fig_birds_common.R.
# PACKAGES: sf, dplyr, ggplot2, data.table, arrow, viridisLite, ggforce, ragg
#..............................................................................

if (!exists("PROJECT_DIR")) PROJECT_DIR <- "Z:/NCI_2026/"
setwd(PROJECT_DIR)
OUT_DIR <- "Docs/Report_supp/Birds/figures_ranges/"
source("Scripts/Git/NCI_biodiversity_tool/base/birds/fig_birds_common.R")

#### 1. LOAD ####
rng <- read_pq(RANGE_PQ)
spp <- read_pq(SPP_PQ)
A   <- rng[rng$layer == LAYER, ]                          # one row per NCI conservation unit (the dashboard's numbers)
for (cl in c("richness", "n_threatened", "n_endemic")) A[[cl]] <- as.integer(A[[cl]])
if (!nrow(A)) stop("No rows for layer '", LAYER, "' in ", RANGE_PQ)
pres <- explode(A)                                        # area x species
if (!all(pres$sci_name %in% spp$sci_name))
  message("Note: ", sum(!unique(pres$sci_name) %in% spp$sci_name), " species are not in spp_slim (no IUCN data for them).")
layer_spp <- spp[spp$sci_name %in% pres$sci_name, ]
layer_spp$fam <- fam_title(layer_spp$family)

lab_map <- make_labels(A)
A$label <- unname(lab_map[A$area_code])
per_area <- A |> arrange(desc(richness))

#### 2. NUMBERS FOR THE CANVA TEXT BOXES ####
fam_tab   <- sort(table(layer_spp$fam), decreasing = TRUE)
per_country <- pres |> distinct(pais, sci_name) |> count(pais, name = "species") |> arrange(desc(species)) |>
  mutate(name = unname(COUNTRY_NAME[pais]))
cat_tab   <- table(cat_factor(layer_spp$category))
trend_tab <- trend_table(layer_spp$population_trend)
mig_tab   <- migration_table(layer_spp$migration)
richest   <- per_area[1, ]

numbers <- bind_rows(
  data.frame(item = "source", value = "BirdLife ranges (native, extant, seasonal 1-3)"),
  data.frame(item = "NCI conservation units", value = as.character(nrow(A))),
  data.frame(item = "species", value = as.character(nrow(layer_spp))),
  data.frame(item = "families", value = as.character(length(fam_tab))),
  data.frame(item = paste("family:", names(fam_tab)[1:5]), value = paste(as.integer(fam_tab[1:5]), "spp")),
  data.frame(item = paste("species in", per_country$pais), value = as.character(per_country$species)),
  data.frame(item = "threatened species (CR+EN+VU)", value = as.character(sum(layer_spp$category %in% THR))),
  data.frame(item = "country-endemic species", value = as.character(sum(layer_spp$endemic %in% TRUE))),
  data.frame(item = "area with most species", value = sprintf("%s (%d)", richest$label, richest$richness)),
  data.frame(item = "median species per area", value = as.character(median(A$richness))),
  data.frame(item = paste("migratory status:", names(mig_tab)), value = sprintf("%d (%s)", as.integer(mig_tab), pct_lab(mig_tab / sum(mig_tab)))),
  data.frame(item = paste("IUCN", names(cat_tab)), value = sprintf("%d (%.1f%%)", as.integer(cat_tab), 100 * cat_tab / sum(cat_tab))),
  data.frame(item = paste("trend", names(trend_tab)), value = sprintf("%d (%s)", as.integer(trend_tab), pct_lab(trend_tab / sum(trend_tab))))
)
write.csv(numbers, file.path(OUT_DIR, "infographic_numbers.csv"), row.names = FALSE, fileEncoding = "UTF-8")
message("Numbers for the page:"); print(numbers, row.names = FALSE)

#### 3. TOP-20 RICHNESS BARS ####
bar_chart(per_area |> slice_head(n = TOP_N_RICH), "richness", GRAD_RICH, "fig01_top20_richness_bars.png", 6.2, 6.4)

#### 4. RICHNESS MAPS (one colour scale for both, as in Report No. 2) ####
map_df <- pa_sf |> left_join(A |> select(area_code, richness), by = "area_code")
lim <- c(0, max(A$richness))
region_map(map_df, "richness", pal, lim, "Number of\nspecies", N_ANDES, "fig02a_richness_map_NAndes.png",
           6.5, 8.5, c(0.2, 0.25))
region_map(map_df, "richness", pal, lim, "Number of\nspecies", MEXICO, "fig02b_richness_map_Mexico.png",
           7, 4.8, "right", lon_min = -125)

#### 5. SPECIES PER COUNTRY ####
pills_single(per_country, "fig03_species_per_country.png")

#### 6. THREATENED MAPS ####
thr_df <- pa_sf |> left_join(A |> select(area_code, n_threatened), by = "area_code")
thr_df$n_threatened[thr_df$n_threatened %in% 0] <- NA            # areas with none are not drawn
thr_lim <- c(1, max(A$n_threatened))
region_map(thr_df, "n_threatened", thr_pal, thr_lim, "Threatened\nspecies", N_ANDES, "fig04a_threatened_map_NAndes.png",
           6.5, 8.5, c(0.2, 0.25))
region_map(thr_df, "n_threatened", thr_pal, thr_lim, "Threatened\nspecies", ZOOM_COUNTRY, "fig04b_threatened_map_Ecuador.png",
           6, 6, c(0.1, 0.75))

#### 7. TOP THREATENED BARS ####
topt <- A |> filter(n_threatened > 0) |> arrange(desc(n_threatened), desc(richness)) |> slice_head(n = TOP_N_THREAT)
bar_chart(topt, "n_threatened", GRAD_THREAT, "fig05_top_threatened_bars.png", 5.2, 3.4)

#### 8. IUCN DONUT, POPULATION TRENDS, FAMILIES, MIGRATION ####
donut_plot(cat_tab, "fig06_iucn_donut.png")
trend_plot(trend_tab, "fig07_population_trends.png")
family_plot(fam_tab, "fig08_top_families.png")
migration_plot(mig_tab, "fig09_migratory_status.png")

#### 9. TOP ENDEMIC BARS (species found in only one country) ####
tope <- A |> filter(n_endemic > 0) |> arrange(desc(n_endemic), desc(richness)) |> slice_head(n = TOP_N_ENDEMIC)
bar_chart(tope, "n_endemic", GRAD_ENDEM, "fig10_top_endemic_bars.png", 5.2, 3.4)

message("\nArea labels used on the bars:")
print(sort(unique(c(per_area$label[seq_len(min(TOP_N_RICH, nrow(per_area)))], topt$label, tope$label))))
message("\nDone. Figures in ", OUT_DIR, "\nLabel the page: 'based on BirdLife International ranges'.")
