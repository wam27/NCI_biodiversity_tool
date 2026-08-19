# =============================================================================
# check_occurrences_complete.R
# Parity audit for the occurrence page: does it have everything the range page
# has, and has every number printed from the data?
# =============================================================================
# THREE KNOWN GAPS THIS CLOSES
#   1. The occurrence donut and trends exist ONLY as HTML widgets. Canva cannot
#      import a widget. The range page got static PNGs; this page did not.
#   2. The occurrence donut percentages have never been printed, so nothing on
#      that panel has been verified. Same standard as everything else: it does
#      not go in the report until it appears in a console.
#   3. Endemics, range-restricted species and triple-flag species have been
#      counted on the RANGE side only. The report will want the documented
#      counterpart of each - "of the 14 triple-flag species, how many has anyone
#      actually recorded?" is a sharper question than either number alone.
# =============================================================================

library(tidyverse); library(arrow); library(data.table); library(plotly); library(htmlwidgets)

setwd("Z:/NCI_2026")
OUT <- "Docs/Report_supp/Mammals"
LST <- "Data/Lists/List of Mammals"
OCC <- "Data/Occurrences/MAMMALS_GBIF/output"
occf <- function(f) file.path(OCC, f)
say <- function(...) cat(sprintf(...), "\n", sep = "")

# =============================================================================
# 1. PANEL INVENTORY  — what is actually on disk
# =============================================================================
say("\n=================================================================")
say(" PANEL INVENTORY")
say("=================================================================")
want <- tribble(
  ~panel,                 ~range_file,                  ~occ_file,
  "Family diversity",     "rng_Fam_div.png",            "occ_Fam_div.png",
  "Species per country",  "rng_Country_div.png",        "occ_Country_div.png",
  "Top 20 areas",         "rng_rich_PA_top20.png",      "occ_rich_PA_top20.png",
  "Richness map, Andes",  "rng_richness_NAndes.png",    "occ_richness_NAndes.png",
  "Threatened map",       "rng_IUCN_NAndes.png",        "occ_IUCN_NAndes.png",
  "Top 10 threatened",    "rng_IUCN_PA_top10.png",      "occ_IUCN_PA_top10.png",
  "Red List donut (PNG)", "rng_IUCN_donut_815.png",     "occ_IUCN_donut.png",
  "Population trends (PNG)","rng_Pop_trends_815.png",   "occ_Pop_trends.png")

inv <- want %>% mutate(
  range_ok = file.exists(file.path(OUT, range_file)),
  occ_ok   = file.exists(file.path(OUT, occ_file)))
print(as.data.frame(inv %>% select(panel, range_ok, occ_ok)), row.names = FALSE)

extra <- c("occ_effort_bins.png", "occ_survey_gap.png")
say("\nOccurrence-only panels (no range equivalent, by design):")
for (f in extra) say("  %-28s %s", f,
                     if (file.exists(file.path(OUT, f))) "present" else "MISSING")

# =============================================================================
# 2. REBUILD THE MASTER TABLE
# =============================================================================
spp <- as_tibble(read_parquet(file.path(LST, "mam_spp_slim.parquet")))
met <- as_tibble(read_parquet(
  "Data/Ranges/MAMMALS_IUCN/output_ranges/master_mammal_ranges_iucn.parquet"))
pa  <- met %>% filter(layer == "pa")

recs <- fread(occf("occ_records_in_areas.csv.gz"))[layer == "pa" & !is.na(iucn_name)]
obs <- as_tibble(recs) %>% distinct(area_code, sci_name = iucn_name) %>%
  left_join(spp %>% select(sci_name, family, order, category, population_trend,
                           endemic, range_area_km2), by = "sci_name")
obs_spp <- obs %>% distinct(sci_name, .keep_all = TRUE)

pa_names <- unique(trimws(unlist(strsplit(paste(pa$spp_list, collapse = "; "), ";\\s*"))))
pa_names <- pa_names[nchar(pa_names) > 0]
net <- spp %>% filter(sci_name %in% pa_names)

say("\n=================================================================")
say(" OCCURRENCE HEADLINE NUMBERS")
say("=================================================================")
chk <- function(a, b) say("  %-50s %s", a, b)
chk("Species documented in protected areas", nrow(obs_spp))
chk("Families documented", n_distinct(obs_spp$family))
chk("Records inside protected areas", format(nrow(recs), big.mark = ","))
chk("Areas with at least one record", n_distinct(obs$area_code))
chk("Areas with NO record", nrow(pa) - n_distinct(obs$area_code))

# =============================================================================
# 3. RED LIST MIX  — never printed before
# =============================================================================
colors_iucn <- c(NE = "#494848", DD = "#777777", LC = "#4D61D6", NT = "#3320B5",
                 VU = "#7703F0", EN = "#9B00FB", CR = "#34006A")
iucn_occ <- obs_spp %>% count(category) %>%
  mutate(percent = round(100 * n / sum(n), 1),
         category = factor(category, levels = names(colors_iucn))) %>% arrange(category)
say("\n--- RED LIST MIX OF THE DOCUMENTED FAUNA ---")
print(as.data.frame(iucn_occ), row.names = FALSE)

thr_occ <- sum(obs_spp$category %in% c("CR","EN","VU"))
chk("Threatened documented (CR+EN+VU)",
    sprintf("%d (%.1f%%)", thr_occ, 100 * thr_occ / nrow(obs_spp)))

say("\n  >> ASYMMETRY YOU MUST CAPTION. The range donut is drawn on 815 MDD taxa")
say("     and carries an NE slice at 13.6%%. This donut CANNOT have one: every")
say("     documented species reached the record table THROUGH the IUCN")
say("     crosswalk, so being IUCN-assessed is a precondition of appearing here")
say("     at all. The two donuts are not the same chart on different data - they")
say("     have structurally different denominators. Caption accordingly.")

# --- static PNGs, the gap ---------------------------------------------------
donut <- iucn_occ %>% mutate(ymax = cumsum(n), ymin = lag(ymax, default = 0)) %>%
  ggplot(aes(ymin = ymin, ymax = ymax, xmin = 3, xmax = 4, fill = category)) +
  geom_rect(colour = "white", linewidth = 0.8) +
  coord_polar(theta = "y") + xlim(c(1.5, 4)) +
  scale_fill_manual(values = colors_iucn, drop = FALSE, name = NULL) +
  theme_void() + theme(legend.position = "right", legend.text = element_text(size = 20))
ggsave(file.path(OUT, "occ_IUCN_donut.png"), donut, width = 8, height = 6,
       dpi = 300, bg = "white")
say("\n  SAVED occ_IUCN_donut.png (was HTML only)")

colors_trend <- c(Stable = "#2ecc71", Increasing = "#f1c40f",
                  Decreasing = "#c0392b", Unknown = "#95a5a6")
trend_occ <- obs_spp %>%
  mutate(t = if_else(population_trend %in% c("Decreasing","Increasing","Stable"),
                     population_trend, "Unknown")) %>%
  count(t, name = "n", sort = TRUE) %>%
  mutate(percent = round(100 * n / sum(n), 1))
say("\n--- POPULATION TRENDS OF THE DOCUMENTED FAUNA ---")
print(as.data.frame(trend_occ), row.names = FALSE)

trends <- trend_occ %>% mutate(t = fct_reorder(t, n)) %>%
  ggplot(aes(n, t, fill = t)) +
  geom_col(width = 0.72) +
  geom_text(aes(label = sprintf("%d (%.0f%%)", n, percent)),
            hjust = -0.12, size = 7, colour = "grey15") +
  scale_fill_manual(values = colors_trend, guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.30))) +
  labs(x = "", y = "") +
  theme_minimal(base_size = 10) +
  theme(axis.text.y = element_text(size = 26), axis.text.x = element_blank(),
        panel.grid = element_blank())
ggsave(file.path(OUT, "occ_Pop_trends.png"), trends, width = 9, height = 5,
       dpi = 300, bg = "white")
say("  SAVED occ_Pop_trends.png (was HTML only)")

# =============================================================================
# 4. PREDICTED vs DOCUMENTED  — the comparisons the report needs
# =============================================================================
say("\n=================================================================")
say(" PREDICTED vs DOCUMENTED   (the report's core table)")
say("=================================================================")

cmp <- function(label, pred_n, doc_n)
  say("  %-38s %5d  %5d   %5.1f%%", label, pred_n, doc_n,
      100 * doc_n / max(pred_n, 1))

say("  %-38s %5s  %5s   %6s", "", "range", "recs", "% doc")
cmp("Species", nrow(net), nrow(obs_spp))
cmp("Families", n_distinct(net$family), n_distinct(obs_spp$family))
cmp("Threatened (CR+EN+VU)",
    sum(net$category %in% c("CR","EN","VU")), thr_occ)
cmp("Endemic to one NCI country",
    sum(net$endemic %in% TRUE), sum(obs_spp$endemic %in% TRUE))
cmp("Range-restricted (<50,000 km2)",
    sum(net$range_area_km2 < 50000, na.rm = TRUE),
    sum(obs_spp$range_area_km2 < 50000, na.rm = TRUE))
cmp("Data Deficient",
    sum(net$category == "DD"), sum(obs_spp$category == "DD"))

# --- triple-flag species: how many has anyone actually seen? ----------------
tf <- net %>% filter(!is.na(range_area_km2), range_area_km2 < 50000,
                     category %in% c("CR","EN","VU"),
                     population_trend == "Decreasing")
tf_doc <- tf %>% mutate(documented = sci_name %in% obs_spp$sci_name)
say("\n--- TRIPLE-FLAG SPECIES: restricted + threatened + declining ---")
say("  %d species predicted | %d documented by any record (%.0f%%)",
    nrow(tf), sum(tf_doc$documented), 100 * mean(tf_doc$documented))
print(as.data.frame(tf_doc %>% arrange(range_area_km2) %>%
  transmute(sci_name, comm_name, category, range_km2 = round(range_area_km2),
            documented)), row.names = FALSE)
say("  >> The undocumented ones are the report's monitoring priority list:")
say("     highest-urgency species with no field evidence anywhere in the network.")

# =============================================================================
# 5. GUILD SUMMARY  (occurrence-only, no range equivalent)
# =============================================================================
say("\n--- DETECTION GUILD SUMMARY ---")
g <- fread(occf("occ_observed_fauna_by_guild.csv")) %>% as_tibble()
print(as.data.frame(g), row.names = FALSE)
gap <- fread(occf("occ_survey_gap_by_guild.csv")) %>% as_tibble()
print(as.data.frame(gap), row.names = FALSE)

# =============================================================================
# 6. WHAT IS STILL MISSING
# =============================================================================
say("\n=================================================================")
say(" REMAINING GAPS")
say("=================================================================")
miss <- inv %>% filter(!occ_ok) %>% pull(occ_file)
if (length(miss)) {
  say("  Occurrence panels still absent:")
  for (m in miss) say("    %s", m)
} else say("  None - the occurrence page has every panel the range page has.")
say("\n  Deliberate differences, not gaps:")
say("    - occ_effort_bins.png and occ_survey_gap.png have no range equivalent.")
say("      They exist because the documented count is 58%% of the predicted one")
say("      and that needs explaining on the page where the reader meets it.")
say("    - The Mexico occurrence map was dropped: 2 sampled reserves ~700 km")
say("      apart leave the frame 90%% empty. Use a text callout.")
say("=================================================================")
