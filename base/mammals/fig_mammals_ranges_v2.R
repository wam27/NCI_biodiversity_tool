#..............................................................................
#          NCI BIODIVERSITY - MAMMAL INFOGRAPHIC FIGURES (RANGES)   v2
#                        fig_mammals_ranges_v2.R
#..............................................................................
#
# WHAT THIS DOES
#   Re-creates the mammal "ranges" page from the v2 outputs (Report 03 basis).
#   Each panel is its own TRANSPARENT PNG for the same Canva layout as the
#   reptile and amphibian pages:
#
#     fig01_top20_richness_bars.png     areas with most potential species
#     fig02_richness_map.png            NCI areas coloured by species
#     fig03_species_per_country.png     "Species per country" pills
#     fig04_threatened_map.png          threatened species, Andean countries
#     fig05_top_threatened_bars.png     areas with most threatened species
#     fig06_iucn_donut.png              IUCN Red List categories
#     fig07_population_trends.png       population trends (assessed species)
#     fig08_top_orders.png              the five biggest orders (circle AREA = species)
#     fig09_top_range_restricted.png    areas with most range-restricted species
#                                       (IUCN range <= 20,000 km2)
#     fig10_top_range_rarity.png        areas with the highest range-rarity score
#     infographic_numbers.csv           EVERY number on the page -> Canva text boxes
#
#   CHANGES FROM THE OLD MAMMAL PAGE
#     - The old top-20 chart split each bar into "IUCN" and "MDD adds". That
#       comparison is gone: richness is MDD v1.2 only (decision of Report 03).
#     - "Range-restricted" now means IUCN native-extant range <= 20,000 km2
#       (67 species in NCI areas), not the MDD map <= 30,000 km2.
#     - 93 NCI species have no usable IUCN range: they are NOT in the 67. The
#       numbers file says so; put that in the page footnote.
#
# RUN: after scripts 09, 10, 11 and 18f. About 1 minute. Edit only the next block
#      (and SECTION 0 of fig_mammals_common.R if a path changes).
# PACKAGES: sf, dplyr, ggplot2, data.table, viridisLite, ggforce, ragg
#..............................................................................

OUT_DIR <- "Docs/Report_supp/Mammals/figures_ranges_v2/"

cands <- c("fig_mammals_common.R", "Z:/NCI_2026/fig_mammals_common.R", "Z:/NCI_2026/Scripts/Git/NCI_biodiversity_tool/base/mammals/fig_mammals_common.R")
cf <- cands[file.exists(cands)][1]
if (is.na(cf)) stop("fig_mammals_common.R not found: put it next to this script (or in Z:/NCI_2026/)")
source(cf)
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
per_area <- per_area_R
rich_lim <- c(0, max(per_area$richness))

#### 1. NUMBERS FOR THE CANVA TEXT BOXES ####
fam_tab <- sort(table(pa$family_lab), decreasing = TRUE)
ord_tab <- sort(table(pa$order_lab), decreasing = TRUE)
per_country <- pres_pa |> left_join(pm |> select(area_code, pais), by = "area_code") |>
  distinct(pais, id12) |> count(pais, name = "species") |> arrange(desc(species))
# 18 Nov 2026 (FULL RULE): Red List donut, trends, threatened and range-restricted on the IUCN ranges (pai);
# richness, families, orders, countries and endemism on the MDD maps (pa).
cat_tab <- table(factor(pai$cat_show, levels = names(IUCN_COLS)))
trend_tab <- trend_table(pai)
n_assessed <- sum(pai$cat_show %in% setdiff(names(IUCN_COLS), "NE"))
n_thr <- sum(pai$threatened)
un <- rrl[rrl$id12 %in% pa_ids & rrl$no_iucn_range %in% c(TRUE, "TRUE", 1), ]     # no IUCN range: only the MDD map places them
nonmar <- pa[pa$realm_class != "marine", ]

numbers <- bind_rows(
  data.frame(item = "basis", value = "MDD v1.2 maps: richness, families, countries, endemic | IUCN ranges: Red List, threatened, trends, range-restricted"),
  data.frame(item = "species whose IUCN range touches an NCI area", value = as.character(nrow(pai))),
  data.frame(item = "species", value = as.character(nrow(pa))),
  data.frame(item = "  non-marine / marine", value = sprintf("%d / %d", nrow(nonmar), sum(pa$realm_class == "marine"))),
  data.frame(item = "families", value = as.character(length(fam_tab))),
  data.frame(item = "orders", value = as.character(length(ord_tab))),
  data.frame(item = paste("family:", names(fam_tab)[1:5]), value = paste(as.integer(fam_tab[1:5]), "spp")),
  data.frame(item = paste("order:", names(ord_tab)[1:5]), value = paste(as.integer(ord_tab[1:5]), "spp")),
  data.frame(item = paste("species in", per_country$pais), value = as.character(per_country$species)),
  data.frame(item = "threatened species (CR+EN+VU)", value = sprintf("%d (%s of assessed species)", n_thr, pct_lab(n_thr / n_assessed))),
  data.frame(item = "  CR / EN / VU", value = sprintf("%d / %d / %d", sum(pai$cat_show == "CR"), sum(pai$cat_show == "EN"), sum(pai$cat_show == "VU"))),
  data.frame(item = "endemic to one country", value = as.character(sum(pa$endemic_country))),
  data.frame(item = "range-restricted (IUCN range <= 20,000 km2)", value = as.character(sum(pai$restricted))),
  data.frame(item = "  ... of which threatened", value = as.character(sum(pai$restricted & pai$threatened))),
  data.frame(item = "  ... of which Data Deficient or not evaluated", value = as.character(sum(pai$restricted & pai$cat_show %in% c("DD", "NE")))),
  data.frame(item = "species that could NOT be classified (no IUCN range)", value = as.character(nrow(un))),
  data.frame(item = "share of the world's living wild mammals", value = sprintf("%s of %s (%.1f%%)", fmt(nrow(pa)), fmt(nrow(world)), 100 * nrow(pa) / nrow(world))),
  data.frame(item = paste("IUCN (IUCN ranges)", names(cat_tab)), value = sprintf("%d (%.1f%%)", as.integer(cat_tab), 100 * cat_tab / sum(cat_tab))),
  data.frame(item = paste("trend", names(trend_tab)), value = sprintf("%d (%s)", as.integer(trend_tab), pct_lab(trend_tab / sum(trend_tab)))),
  data.frame(item = "areas with at least one range-restricted species", value = sprintf("%d of %d", sum(per_area$n_rr > 0), n_areas))
)
write.csv(numbers, file.path(OUT_DIR, "infographic_numbers.csv"), row.names = FALSE, fileEncoding = "UTF-8")
message("Numbers for the page:"); print(numbers, row.names = FALSE)

#### 2. TOP-20 RICHNESS BARS ####
top <- per_area |> arrange(desc(richness), label) |> slice_head(n = TOP_N_RICH) |>
  mutate(label = factor(label, levels = rev(label)))
p1 <- ggplot(top, aes(x = richness, y = label, fill = richness)) +
  geom_col(width = 0.82) +
  geom_text(aes(label = richness), hjust = -0.15, colour = "grey20", family = FONT, size = 3.6) +
  scale_fill_gradientn(colours = pal, limits = rich_lim, guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.12))) + coord_cartesian(clip = "off") +
  theme_clean + names_left
save_png(p1, "fig01_top20_richness_bars.png", 6.2, 6.4)

#### 3. RICHNESS MAP ####
map_df <- pa_sf |> left_join(per_area |> select(area_code, richness), by = "area_code") |> filter(!is.na(richness))
p2 <- ggplot() +
  geom_sf(data = ctry_sf, fill = "#e3e3e3", colour = "white", linewidth = 0.4) +
  geom_sf(data = map_df, aes(fill = richness, colour = richness), linewidth = 0.15) +
  scale_fill_gradientn(colours = pal, limits = rich_lim, name = "Number of\nspecies") +
  scale_colour_gradientn(colours = pal, limits = rich_lim, guide = "none") +
  theme_clean + theme(legend.position = c(0.25, 0.25), legend.title = element_text(face = "bold", size = 9),
                      legend.key.height = unit(0.9, "cm"))
save_png(p2, "fig02_richness_map.png", 7, 9)

#### 4. SPECIES PER COUNTRY ####
pc <- per_country |> mutate(name = coalesce(ISO_NAME[pais], pais), x = row_number(), h = species / max(species))
w <- 0.32
pills <- bind_rows(lapply(seq_len(nrow(pc)), function(i)
  data.frame(id = i, x = pc$x[i] + c(-w, w, w, -w), y = c(0, 0, pc$h[i], pc$h[i]))))
p3 <- ggplot() +
  ggforce::geom_shape(data = pills, aes(x, y, group = id), fill = "#d9d9d9", radius = unit(0.25, "cm")) +
  geom_text(data = pc, aes(x, h + 0.06, label = species), family = FONT, size = 4.2, colour = "grey30") +
  geom_text(data = pc, aes(x, -0.06, label = name), family = FONT, size = 3.2, colour = "grey35") +
  coord_cartesian(clip = "off") + theme_clean
save_png(p3, "fig03_species_per_country.png", 4.4, 3.2)

#### 5. THREATENED MAP, BARS, DONUT, TRENDS ####
draw_threat_map(per_area, "Threatened\nspecies", "fig04_threatened_map.png")
topt <- draw_threat_bars(per_area, "fig05_top_threatened_bars.png")
draw_donut(cat_tab, "fig06_iucn_donut.png")
draw_trends(trend_tab, "fig07_population_trends.png")

#### 6. THE FIVE BIGGEST ORDERS (circle AREA = species) ####
o6 <- c(head(as.integer(ord_tab), 5), sum(tail(as.integer(ord_tab), -5)))
o6n <- c(head(names(ord_tab), 5), sprintf("Other orders (%d)", length(ord_tab) - 5))
g3 <- data.frame(group = o6n, n = o6) |> mutate(r = pmax(sqrt(n / max(n)), 0.08))
g3$x0 <- cumsum(c(g3$r[1], head(g3$r, -1) + g3$r[-1] + 0.25))
ord_cols <- setNames(c("#8c5a2b", "#5a3e85", "#c8a24a", "#2e8b57", "#d9541e", "#b0b0b0"), g3$group)
p8 <- ggplot(g3) +
  ggforce::geom_circle(aes(x0 = x0, y0 = r, r = r, fill = group), colour = NA) +
  geom_text(aes(x0, -0.12, label = paste0(group, "\n", n, " spp")), family = FONT, size = 3, colour = "grey25", vjust = 1, lineheight = 0.9) +
  scale_fill_manual(values = ord_cols, guide = "none") +
  coord_fixed(ylim = c(-0.5, max(2 * g3$r)), clip = "off") + theme_clean
save_png(p8, "fig08_top_orders.png", 8, 3)

#### 7. EXTRA BARS: RANGE-RESTRICTED AND RANGE RARITY ####
bars_extra <- function(d, col, cols, file, lab = function(v) v) {
  d <- d |> rename(v = all_of(col)) |> filter(v > 0) |> arrange(desc(v), desc(richness)) |>
    slice_head(n = TOP_N_EXTRA) |> mutate(label = factor(label, levels = rev(label)))
  p <- ggplot(d, aes(x = v, y = label, fill = v)) +
    geom_col(width = 0.82) +
    geom_text(aes(label = lab(v)), hjust = -0.3, colour = "grey20", family = FONT, size = 3.4) +
    scale_fill_gradientn(colours = cols, guide = "none") +
    scale_x_continuous(expand = expansion(mult = c(0, 0.12))) + theme_clean +
    names_left + theme(axis.text.y = element_text(size = 9))
  save_png(p, file, 5.2, 2.8)
  d
}
rr_top <- bars_extra(per_area, "n_rr", c("#7fc8a9", "#2e8b57", "#0b3d2e"), "fig09_top_range_restricted.png")
rar_top <- bars_extra(per_area, "range_rarity", c("#f2b134", "#d9541e", "#6b1d0e"), "fig10_top_range_rarity.png", lab = function(v) signif(v, 3))

message("\nTop range-restricted areas:"); print(as.data.frame(rr_top[, c("label", "v")]), row.names = FALSE)
message("\nArea labels used (add a SHORT_NAME_FIX line in fig_mammals_common.R for any you want changed):")
print(sort(unique(c(as.character(top$label), as.character(topt$label), as.character(rr_top$label), as.character(rar_top$label)))))
message("\nDone. Figures in ", OUT_DIR,
        "\nLabel the page: 'Richness: MDD v1.2 range maps. Red List, threatened and range-restricted (IUCN range <= 20,000 km2): IUCN ranges (native, extant).'",
        "\nFootnote: '", nrow(un), " species have no usable IUCN range and are not classified.'")
