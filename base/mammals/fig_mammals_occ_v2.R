#..............................................................................
#        NCI BIODIVERSITY - MAMMAL INFOGRAPHIC FIGURES (OCCURRENCES)   v2
#                          fig_mammals_occ_v2.R
#..............................................................................
#
# WHAT THIS DOES
#   The occurrence twin of fig_mammals_ranges_v2.R: the same panels built from
#   CONFIRMED GBIF records (cleaned by scripts 14-15, effort and adequacy by
#   script 16), plus panels that only occurrence data can tell. Every panel is
#   a TRANSPARENT PNG for Canva:
#
#     fig01_top20_recorded_bars.png      areas with most CONFIRMED species
#     fig02_recorded_richness_map.png    NCI areas coloured by confirmed species;
#                                        areas with NO record in grey
#     fig03_species_per_country_RO.png   per country: predicted (grey) vs confirmed (colour)
#     fig04_threatened_map_O.png         confirmed threatened species (Andean countries)
#     fig05_top_threatened_bars_O.png    areas with most confirmed threatened species
#     fig06_iucn_donut_O.png             IUCN categories of confirmed species
#     fig07_population_trends_O.png      population trends of confirmed species
#     fig08_records_by_source.png        records per decade, by source
#     fig09_documentation_status.png     NCI areas with 0, 1-9, 10-99, 100-999, 1,000+ records
#     fig10_ranges_vs_records.png        predicted vs confirmed vs both
#     fig11_adequacy_by_group.png        per detection group: areas well surveyed / some / none
#     fig12_threatened_last_seen.png     predicted threatened species: seen since 2000? before? never?
#     fig13_top_range_restricted_O.png   areas with most CONFIRMED range-restricted species
#     infographic_numbers_occ.csv        EVERY number for the text boxes, with the range (R) value next to it
#
#   BASIS: GBIF records counted only inside the countries where the species is
#   expected (script 15). Predicted = MDD v1.2 maps. Range-restricted = IUCN
#   native-extant range <= 20,000 km2 (script 18f list).
#
# RUN: after scripts 09, 10, 11, 15, 16, 18f. About 1-2 minutes (reads the big
#      records file). Needs the 'arrow' package for the .parquet files.
# PACKAGES: sf, dplyr, ggplot2, data.table, viridisLite, ggforce, ragg, arrow
#..............................................................................

OUT_DIR <- "Docs/Report_supp/Mammals/figures_occurrences_v2/"
NO_RECORD_COLOUR <- "#9a9a9a"        # areas without records on the big map
RECENT_YEAR <- 2000                  # "seen recently" = a dated record from this year on
INAT_KEY <- "50c9509d-22c7-4a22-a47d-8c48425ef4a7"
SPECIMEN_BASIS <- c("PRESERVED_SPECIMEN", "MATERIAL_CITATION", "MATERIAL_SAMPLE")
SOURCE_COLS <- c("iNaturalist" = "#74ac00", "Other field observations" = "#2f7d6d",
                 "Camera traps and sensors" = "#d9541e", "Museum specimens" = "#5a3e85")
GUILD_LABS <- c(conspicuous_terrestrial = "Conspicuous\nterrestrial", small_terrestrial = "Small\nterrestrial",
                arboreal_cryptic = "Arboreal /\ncryptic", volant = "Bats", fossorial = "Fossorial", aquatic = "Aquatic")

cands <- c("fig_mammals_common.R", "Z:/NCI_2026/fig_mammals_common.R", "Z:/NCI_2026/Scripts/Git/NCI_biodiversity_tool/base/mammals/fig_mammals_common.R")
cf <- cands[file.exists(cands)][1]
if (is.na(cf)) stop("fig_mammals_common.R not found: put it next to this script (or in Z:/NCI_2026/)")
source(cf)
if (!requireNamespace("arrow", quietly = TRUE)) stop("Install the 'arrow' package: install.packages('arrow')")
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

#### 1. LOAD THE RECORDS ####
rec <- as.data.frame(arrow::read_parquet(file.path(IN, "mammal_v12_occ_clean.parquet"),
         col_select = dplyr::all_of(c("rid", "id12", "year", "basisOfRecord", "dataset"))))
ina <- as.data.frame(arrow::read_parquet(file.path(IN, "mammal_v12_occ_in_areas.parquet")))
ina$area_code <- as.character(ina$area_code)
ina <- ina[ina$layer == LAYER, c("rid", "area_code")]
rec_pa <- merge(ina, rec, by = "rid")                  # one row per record x area (a record can touch 2 overlapping areas)
rec_u  <- rec_pa[!duplicated(rec_pa$rid), ]            # one row per record
rec_pa$source <- ifelse(rec_pa$basisOfRecord %in% SPECIMEN_BASIS, "Museum specimens",
                 ifelse(rec_pa$basisOfRecord == "MACHINE_OBSERVATION", "Camera traps and sensors",
                 ifelse(rec_pa$dataset %in% INAT_KEY, "iNaturalist", "Other field observations")))
rec_u$source <- rec_pa$source[match(rec_u$rid, rec_pa$rid)]
adq <- rd("mammal_v12_occ_adequacy_area_guild.csv"); adq <- adq[adq$layer == LAYER, ]

conf_ids <- unique(rec_pa$id12)                        # species with at least one record in an NCI area
conf <- bx[bx$id12 %in% conf_ids, ]                    # (includes recorded species the maps do not predict)
pred <- pa                                             # predicted by the MDD maps
both_ids <- intersect(conf_ids, pa_ids)
message(sprintf("records in NCI areas: %s | species recorded: %d | predicted: %d | both: %d",
                fmt(nrow(rec_u)), length(conf_ids), nrow(pred), length(both_ids)))

#### 2. PER-AREA TABLE (confirmed) ####
per_area <- rec_pa |>
  left_join(bx |> select(id12, threatened, restricted), by = "id12") |>
  group_by(area_code) |>
  summarise(richness = n_distinct(id12), n_threatened = n_distinct(id12[threatened]),
            n_rr = n_distinct(id12[restricted]), n_records = n(), .groups = "drop")
per_area <- per_area |> left_join(pm |> select(area_code, pais, label), by = "area_code")
rich_lim <- c(0, max(per_area$richness))
rec_per_area <- pm |> left_join(per_area |> select(area_code, n_records), by = "area_code") |>
  mutate(n_records = coalesce(n_records, 0L)) |> pull(n_records)

#### 3. NUMBERS FOR THE CANVA TEXT BOXES (O = occurrences, R = ranges) ####
fam_tab  <- sort(table(conf$family_lab), decreasing = TRUE)
ord_tab  <- sort(table(conf$order_lab), decreasing = TRUE)
cnt_ctry <- function(d) d |> left_join(pm |> select(area_code, pais), by = "area_code") |>
  distinct(pais, id12) |> count(pais, name = "species")
per_country <- full_join(cnt_ctry(rec_pa) |> rename(O = species), cnt_ctry(pres_pa) |> rename(R = species), by = "pais") |>
  mutate(O = coalesce(O, 0L), R = coalesce(R, 0L)) |> arrange(desc(R))
cat_tab   <- table(factor(conf$cat_show, levels = names(IUCN_COLS)))
trend_tab <- trend_table(conf)
src_tab   <- table(factor(rec_u$source, levels = names(SOURCE_COLS)))
spec_only <- rec_pa |> group_by(id12) |> summarise(only_spec = all(source == "Museum specimens"), .groups = "drop")
last_seen <- rec_pa |> group_by(id12) |> summarise(last_year = suppressWarnings(max(year, na.rm = TRUE)), .groups = "drop") |>
  mutate(last_year = ifelse(is.finite(last_year), last_year, NA))
seen_class <- function(s) {
  ly <- last_seen$last_year[match(s, last_seen$id12)]
  dplyr::case_when(!s %in% last_seen$id12 ~ "No record in NCI areas",
                   is.na(ly)              ~ "Records without a date",
                   ly >= RECENT_YEAR      ~ paste0("Recorded since ", RECENT_YEAR),
                   TRUE                   ~ paste0("Last record before ", RECENT_YEAR))
}
# 18 Nov 2026 (FULL RULE): predicted threatened / range-restricted = IUCN range touches an NCI area (pai)
thr_pred <- pai$id12[pai$threatened]; thr_conf <- conf$id12[conf$threatened]
seen_levels <- c(paste0("Recorded since ", RECENT_YEAR), paste0("Last record before ", RECENT_YEAR),
                 "Records without a date", "No record in NCI areas")
seen_tab <- table(factor(seen_class(thr_pred), levels = seen_levels))
n_adequate_areas <- n_distinct(adq$area_code[adq$adequacy == "adequate"])

row <- function(item, O, R = NA) data.frame(item = item, occurrences_O = as.character(O), ranges_R = ifelse(is.na(R), "", as.character(R)))
numbers <- bind_rows(
  row("species", nrow(conf), nrow(pred)),
  row("families", length(fam_tab), n_distinct(pred$family_lab)),
  row("orders", length(ord_tab), n_distinct(pred$order_lab)),
  row(paste("family:", names(head(fam_tab, 5))), paste(as.integer(head(fam_tab, 5)), "spp")),
  row(paste("order:", names(head(ord_tab, 5))), paste(as.integer(head(ord_tab, 5)), "spp")),
  row(paste("species in", per_country$pais), per_country$O, per_country$R),
  row("threatened species (CR+EN+VU)", length(thr_conf), length(thr_pred)),
  row("  predicted threatened species confirmed by records", sprintf("%d of %d (%s)", sum(thr_pred %in% conf_ids), length(thr_pred), pct_lab(mean(thr_pred %in% conf_ids)))),
  row(paste0("  confirmed threatened species with NO dated record since ", RECENT_YEAR), sum(seen_class(thr_conf) != paste0("Recorded since ", RECENT_YEAR))),
  row("endemic to one country", sum(conf$endemic_country), sum(pred$endemic_country)),
  row("range-restricted (IUCN range <= 20,000 km2)", sum(conf$restricted), sum(pai$restricted)),
  row("predicted AND confirmed (both sources)", length(both_ids)),
  row("predicted, not yet confirmed (survey gap)", nrow(pred) - length(both_ids)),
  row("confirmed, not predicted by the maps", length(setdiff(conf_ids, pa_ids))),
  row("share of predicted species already confirmed", pct_lab(length(both_ids) / nrow(pred))),
  row("records inside NCI areas (each record once)", fmt(nrow(rec_u))),
  row("NCI areas with at least one record", sprintf("%d of %d (%s)", sum(rec_per_area > 0), n_areas, pct_lab(mean(rec_per_area > 0)))),
  row("median records per NCI area", median(rec_per_area)),
  row("area holding most records", sprintf("%s (%s records)", per_area$label[which.max(per_area$n_records)], fmt(max(per_area$n_records)))),
  row(paste("records from", names(src_tab)), sprintf("%s (%s)", fmt(as.integer(src_tab)), pct_lab(as.numeric(src_tab) / sum(src_tab)))),
  row("species known ONLY from museum specimens", sum(spec_only$only_spec)),
  row(paste0("records from ", RECENT_YEAR, " onwards"), pct_lab(mean(rec_u$year >= RECENT_YEAR, na.rm = TRUE))),
  row("NCI areas with >= 1 well-surveyed detection group", n_adequate_areas),
  row("area x group combinations well surveyed", sprintf("%d of %d", sum(adq$adequacy == "adequate"), n_areas * length(GUILD_LABS))),
  row(paste("IUCN", names(cat_tab)), sprintf("%d (%.1f%%)", as.integer(cat_tab), 100 * cat_tab / sum(cat_tab))),
  row(paste("trend", names(trend_tab)), sprintf("%d (%s)", as.integer(trend_tab), pct_lab(trend_tab / sum(trend_tab)))),
  row(paste("predicted threatened:", names(seen_tab)), sprintf("%d (%s)", as.integer(seen_tab), pct_lab(as.numeric(seen_tab) / sum(seen_tab))))
)
write.csv(numbers, file.path(OUT_DIR, "infographic_numbers_occ.csv"), row.names = FALSE, fileEncoding = "UTF-8")
message("Numbers for the page (O = confirmed records, R = range maps):"); print(numbers, row.names = FALSE)

#### 4. TOP-20 CONFIRMED RICHNESS BARS ####
top <- per_area |> arrange(desc(richness), desc(n_records)) |> slice_head(n = TOP_N_RICH) |>
  mutate(label = factor(label, levels = rev(label)))
p1 <- ggplot(top, aes(x = richness, y = label, fill = richness)) +
  geom_col(width = 0.82) +
  geom_text(aes(label = richness), hjust = -0.15, colour = "grey20", family = FONT, size = 3.6) +
  scale_fill_gradientn(colours = pal, limits = rich_lim, guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.12))) + coord_cartesian(clip = "off") +
  theme_clean + names_left
save_png(p1, "fig01_top20_recorded_bars.png", 6.2, 6.4)

#### 5. CONFIRMED RICHNESS MAP (areas without records in grey) ####
map_df <- pa_sf |> left_join(per_area |> select(area_code, richness), by = "area_code")
NO_REC_LAB <- "No mammal\nrecords yet"
p2 <- ggplot() +
  geom_sf(data = ctry_sf, fill = "#e3e3e3", colour = "white", linewidth = 0.4) +
  geom_sf(data = filter(map_df, is.na(richness)), aes(alpha = NO_REC_LAB),
          fill = NO_RECORD_COLOUR, colour = NO_RECORD_COLOUR, linewidth = 0.15) +
  scale_alpha_manual(values = setNames(1, NO_REC_LAB), name = NULL,
                     guide = guide_legend(order = 2, override.aes = list(colour = NA))) +
  geom_sf(data = filter(map_df, !is.na(richness)), aes(fill = richness, colour = richness), linewidth = 0.15) +
  scale_fill_gradientn(colours = pal, limits = rich_lim, name = "Confirmed\nspecies", guide = guide_colourbar(order = 1)) +
  scale_colour_gradientn(colours = pal, limits = rich_lim, guide = "none") +
  theme_clean + theme(legend.position = c(0.25, 0.25), legend.title = element_text(face = "bold", size = 9),
                      legend.text = element_text(size = 8), legend.key.height = unit(0.9, "cm"))
save_png(p2, "fig02_recorded_richness_map.png", 7, 9)

#### 6. SPECIES PER COUNTRY: PREDICTED (R) vs CONFIRMED (O) ####
pc <- per_country |> mutate(name = coalesce(ISO_NAME[pais], pais), x = row_number(), hR = R / max(R), hO = O / max(R))
w <- 0.17
pill <- function(x0, h, id) data.frame(id = id, x = x0 + c(-w, w, w, -w), y = c(0, 0, h, h))
pills <- bind_rows(lapply(seq_len(nrow(pc)), function(i)
  rbind(cbind(pill(pc$x[i] - 0.19, pc$hR[i], paste0("R", i)), src = "R"),
        cbind(pill(pc$x[i] + 0.19, pc$hO[i], paste0("O", i)), src = "O"))))
p3 <- ggplot() +
  ggforce::geom_shape(data = filter(pills, src == "R"), aes(x, y, group = id), fill = "#d9d9d9", radius = unit(0.18, "cm")) +
  ggforce::geom_shape(data = filter(pills, src == "O"), aes(x, y, group = id), fill = "#2e8b57", radius = unit(0.18, "cm")) +
  geom_text(data = pc, aes(x - 0.19, hR + 0.06, label = R), family = FONT, size = 3.4, colour = "grey45") +
  geom_text(data = pc, aes(x + 0.19, hO + 0.06, label = O), family = FONT, size = 3.6, colour = "grey15", fontface = "bold") +
  geom_text(data = pc, aes(x, -0.07, label = name), family = FONT, size = 3.2, colour = "grey35") +
  annotate("rect", xmin = c(0.6, 2.6), xmax = c(0.75, 2.75), ymin = 1.2, ymax = 1.27, fill = c("#d9d9d9", "#2e8b57")) +
  annotate("text", x = c(0.8, 2.8), y = 1.235, hjust = 0, size = 3, colour = "grey30", family = FONT,
           label = c("Predicted (range maps)", "Confirmed (records)")) +
  coord_cartesian(ylim = c(-0.1, 1.3), clip = "off") + theme_clean
save_png(p3, "fig03_species_per_country_RO.png", 5.4, 3.6)

#### 7. THREATENED MAP, BARS, DONUT, TRENDS (confirmed species) ####
draw_threat_map(per_area, "Confirmed\nthreatened\nspecies", "fig04_threatened_map_O.png")
topt <- draw_threat_bars(per_area, "fig05_top_threatened_bars_O.png")
draw_donut(cat_tab, "fig06_iucn_donut_O.png")
draw_trends(trend_tab, "fig07_population_trends_O.png")

#### 8. RECORDS PER DECADE, BY SOURCE ####
dec <- rec_u |> filter(!is.na(year), year >= 1900) |>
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
save_png(p8, "fig08_records_by_source.png", 5.8, 3.2)

#### 9. DOCUMENTATION STATUS OF NCI AREAS ####
bins <- cut(rec_per_area, c(-Inf, 0, 9, 99, 999, Inf), labels = c("No records", "1\u20139", "10\u201399", "100\u2013999", "1,000+"))
ds <- as.data.frame(table(bins)) |> mutate(x = row_number())
ds_cols <- c("#cfcfcf", "#c7e9c0", "#74c476", "#2e8b57", "#0b3d2e")
p9 <- ggplot(ds, aes(x = x, y = Freq, fill = bins)) +
  geom_col(width = 0.75) +
  geom_text(aes(label = Freq), vjust = -0.4, family = FONT, size = 3.8, colour = "grey20") +
  geom_text(aes(y = -max(Freq) * 0.06, label = bins), family = FONT, size = 3.1, colour = "grey35") +
  annotate("text", x = 3, y = -max(ds$Freq) * 0.16, label = "mammal records per NCI area", family = FONT, size = 3, colour = "grey45") +
  scale_fill_manual(values = ds_cols, guide = "none") +
  coord_cartesian(ylim = c(0, max(ds$Freq) * 1.12), clip = "off") + theme_clean + theme(plot.margin = margin(10, 5, 25, 5))
save_png(p9, "fig09_documentation_status.png", 4.8, 3.2)

#### 10. PREDICTED vs CONFIRMED (whole NCI network) ####
vb <- data.frame(part = c("Predicted, not yet\nconfirmed", "Predicted and\nconfirmed", "Confirmed, not\non range maps"),
                 n = c(nrow(pred) - length(both_ids), length(both_ids), length(setdiff(conf_ids, pa_ids))),
                 col = c("#d9d9d9", "#2e8b57", "#0b3d2e")) |> mutate(x = row_number())
p10 <- ggplot(vb, aes(x = x, y = n)) +
  geom_col(aes(fill = col), width = 0.7) +
  geom_text(aes(label = n), vjust = -0.4, family = FONT, size = 4.2, colour = "grey20") +
  geom_text(aes(y = -max(n) * 0.1, label = part), family = FONT, size = 3, colour = "grey35", lineheight = 0.9) +
  scale_fill_identity() + coord_cartesian(ylim = c(0, max(vb$n) * 1.12), clip = "off") + theme_clean +
  theme(plot.margin = margin(10, 5, 30, 5))
save_png(p10, "fig10_ranges_vs_records.png", 4.8, 3.4)

#### 11. SURVEY ADEQUACY BY DETECTION GROUP ####
# The adequacy table only has rows for area x group combinations WITH records, so "no records" = areas - rows.
# Well surveyed = "adequate" (script 16 rule); everything else with records = "Some records".
ad <- bind_rows(lapply(names(GUILD_LABS), function(g) {
  d <- adq[adq$guild == g, ]
  well <- sum(d$adequacy == "adequate"); some <- nrow(d) - well
  data.frame(group = g, status = c("Well surveyed", "Some records", "No records"), n = c(well, some, n_areas - well - some))
})) |>
  mutate(group = factor(GUILD_LABS[group], levels = rev(GUILD_LABS)),
         status = factor(status, levels = c("No records", "Some records", "Well surveyed")))
ad_cols <- c("Well surveyed" = "#2e8b57", "Some records" = "#a1d99b", "No records" = "#d9d9d9")
p11 <- ggplot(ad, aes(x = n, y = group, fill = status)) +
  geom_col(width = 0.72) +
  geom_text(data = filter(ad, status == "Well surveyed", n > 0), aes(x = n, label = n), hjust = -0.3,
            family = FONT, size = 3.4, colour = "grey10", fontface = "bold") +
  scale_fill_manual(values = ad_cols, name = NULL, breaks = rev(names(ad_cols))) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.02))) +
  theme_clean + theme(axis.text.y = element_text(family = FONT, size = 9, colour = "grey25", hjust = 1, margin = margin(r = 4), lineheight = 0.9),
                      legend.position = "top", legend.text = element_text(size = 8, colour = "grey30"))
save_png(p11, "fig11_adequacy_by_group.png", 5.4, 3.4)

#### 12. THREATENED SPECIES: WHEN WERE THEY LAST SEEN? ####
# "No record" does not mean absent: it means nobody has documented it in an NCI area yet.
ls_df <- data.frame(cls = names(seen_tab), n = as.integer(seen_tab)) |>
  mutate(x = row_number(), col = c("#2e8b57", "#e8a43a", "#b0b0b0", "#d9d9d9"),
         lab = gsub("^(Last record|Records without|No record) ", "\\1\n", cls),
         lab = sub("^Recorded since ", "Recorded\nsince ", lab))
p12 <- ggplot(ls_df, aes(x = x, y = n)) +
  geom_col(aes(fill = col), width = 0.7) +
  geom_text(aes(label = n), vjust = -0.4, family = FONT, size = 4.2, colour = "grey20") +
  geom_text(aes(y = -max(n) * 0.1, label = lab), family = FONT, size = 3, colour = "grey35", lineheight = 0.9) +
  scale_fill_identity() + coord_cartesian(ylim = c(0, max(ls_df$n) * 1.12), clip = "off") + theme_clean +
  theme(plot.margin = margin(10, 5, 30, 5))
save_png(p12, "fig12_threatened_last_seen.png", 5.4, 3.4)

#### 13. AREAS WITH MOST CONFIRMED RANGE-RESTRICTED SPECIES ####
rrt <- per_area |> filter(n_rr > 0) |> arrange(desc(n_rr), desc(richness)) |> slice_head(n = TOP_N_EXTRA) |>
  mutate(label = factor(label, levels = rev(label)))
p13 <- ggplot(rrt, aes(x = n_rr, y = label, fill = n_rr)) +
  geom_col(width = 0.82) +
  geom_text(aes(label = n_rr), hjust = -0.3, colour = "grey20", family = FONT, size = 3.4) +
  scale_fill_gradientn(colours = c("#7fc8a9", "#2e8b57", "#0b3d2e"), guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.1))) + theme_clean + names_left + theme(axis.text.y = element_text(size = 9))
save_png(p13, "fig13_top_range_restricted_O.png", 5.2, 2.8)

message("\nArea labels used (add a SHORT_NAME_FIX line in fig_mammals_common.R for any you want changed):")
print(sort(unique(c(as.character(top$label), as.character(topt$label), as.character(rrt$label)))))
message("\nDone. Figures in ", OUT_DIR,
        "\nLabel the page: 'Confirmed = GBIF records (download doi:10.15468/dl.hp7xxg, 11 Aug 2026), counted only inside the species' expected countries; ",
        "predicted = MDD v1.2 range maps.'")
 