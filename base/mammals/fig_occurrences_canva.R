# =============================================================================
# fig_occurrences_canva.R
# Canva panels — page: "DOCUMENTED MAMMAL DIVERSITY  (based on occurrences)"
# Built from GBIF occurrence records only. No range data enters this page.
# =============================================================================
# Supersedes fig_05_canva_occurrences.R, which referenced a column `País` that
# does not exist. The cleaned gpkg carries:
#   pais, nombre_1, nivel_de_d, tipo_gover, categoria, fecha, hectareas,
#   acres_1, f__natural, ecosistema, pueblos_in, apoyo_de_n, apoyo,
#   area_code, area_sqkm, area_ha, norm_name
# `pais` is lowercase and unaccented ("Ecuador"). area_sqkm already exists, so
# no st_area call is needed.
#
# TWO RULES THIS PAGE FOLLOWS
#
# 1. AN AREA WITH NO RECORDS IS NOT AN AREA WITH NO MAMMALS.
#    The range scripts do  n[is.na(n)] <- 0.  Correct there. Fatal here: 73 of
#    185 areas hold no mammal record at all, and colouring them at the bottom of
#    a turbo ramp tells a donor the reserve is empty. They are drawn in flat
#    grey with their own legend entry, "No records".
#
# 2. NEVER LABEL A CHART BY NAME ALONE.
#    Two distinct reserves are both called PISACA (PA_0161, 24.5 km2, national;
#    PA_0177, 4.1 km2, private). Aggregating by name silently merges them. This
#    is also how Report No. 01 acquired a phantom "Pisaca 245" - a row-order
#    join attached another area's count to it. Everything here joins and groups
#    on area_code, and disambiguates duplicate names before plotting.
# =============================================================================

library(tidyverse)
library(sf)
library(rnaturalearth)
library(viridis)
library(arrow)
library(data.table)
library(plotly)
library(htmlwidgets)

setwd("Z:/NCI_2026")
OUT <- "Docs/Report_supp/Mammals"
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
OCC  <- "Data/Occurrences/MAMMALS_GBIF/output"
occf <- function(f) file.path(OCC, f)

# =============================================================================
# 1. LOAD  +  DISAMBIGUATE DUPLICATE AREA NAMES
# =============================================================================
pa_sf <- st_read("Data/Protected_Areas/NCI_CA/202510_NCI_UdC_clean.gpkg", quiet = TRUE)
pa_sf$area_code <- as.character(pa_sf$area_code)

pa_meta <- pa_sf %>% st_drop_geometry() %>%
  transmute(area_code, pais, norm_name, area_sqkm,
            categoria = if ("categoria" %in% names(.)) categoria else NA_character_)

# Duplicate names get their category appended, so no two bars can merge.
dupes <- pa_meta %>% count(norm_name) %>% filter(n > 1) %>% pull(norm_name)
if (length(dupes)) {
  cat("Duplicate area names disambiguated:", paste(dupes, collapse = ", "), "\n")
  pa_meta <- pa_meta %>%
    mutate(label = if_else(norm_name %in% dupes,
                           paste0(str_to_title(norm_name), " (",
                                  str_trunc(coalesce(categoria, area_code), 22), ")"),
                           str_to_title(norm_name)))
} else pa_meta <- pa_meta %>% mutate(label = str_to_title(norm_name))

spp <- as_tibble(read_parquet("Data/Lists/List of Mammals/mam_spp_slim.parquet"))

recs <- fread(occf("occ_records_in_areas.csv.gz"))
recs_pa <- recs[layer == "pa" & !is.na(iucn_name)]

master_df <- as_tibble(recs_pa) %>%
  distinct(area_code, sci_name = iucn_name) %>%
  left_join(spp %>% select(sci_name, Family = family, order, category,
                           population_trend, endemic),
            by = "sci_name") %>%
  left_join(pa_meta, by = "area_code") %>%
  mutate(population_trend = if_else(is.na(population_trend) | population_trend == "",
                                    "Unknown", population_trend))

# =============================================================================
# 2. HEADLINE NUMBERS  — type these into Canva
# =============================================================================
n_species <- n_distinct(master_df$sci_name)
n_areas   <- n_distinct(master_df$area_code)
cat("\n=========== DOCUMENTED MAMMAL DIVERSITY ===========\n")
cat(sprintf("  species documented        : %d\n", n_species))
cat(sprintf("  families                  : %d\n", n_distinct(master_df$Family)))
top_fam <- master_df %>% distinct(sci_name, Family) %>% count(Family, sort = TRUE) %>% head(2)
cat(sprintf("  %-18s %d spp\n  %-18s %d spp\n",
            top_fam$Family[1], top_fam$n[1], top_fam$Family[2], top_fam$n[2]))
cat(sprintf("  threatened (CR/EN/VU)     : %d\n",
            n_distinct(master_df$sci_name[master_df$category %in% c("CR","EN","VU")])))
cat(sprintf("  records inside reserves   : %s\n", format(nrow(recs_pa), big.mark = ",")))
cat(sprintf("  reserves with records     : %d of %d\n", n_areas, nrow(pa_meta)))
cat(sprintf("  reserves with NO records  : %d\n", nrow(pa_meta) - n_areas))
cat("===================================================\n")

# =============================================================================
# 3. FAMILY DIVERSITY
# =============================================================================
Fam_div <- master_df %>%
  distinct(sci_name, Family) %>% count(Family, name = "n", sort = TRUE) %>%
  filter(!is.na(Family)) %>% slice_max(n, n = 10) %>%
  mutate(Family = fct_reorder(Family, n),
         grp = case_when(row_number() == 1 ~ "Rank1", row_number() == 2 ~ "Rank2",
                         TRUE ~ "Other")) %>%
  ggplot(aes(n, Family, fill = grp)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = n), hjust = -0.18, size = 10) +
  scale_fill_manual(values = c(Rank1 = "#F1C40F", Rank2 = "#1ABC9C", Other = "grey75"),
                    guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.14))) +
  labs(x = NULL, y = NULL) +
  theme_minimal(base_size = 13) +
  theme(axis.text.x = element_blank(),
        axis.text.y = element_text(size = 30, hjust = 1),
        panel.grid.major.y = element_blank(), panel.grid.minor = element_blank())
ggsave(file.path(OUT, "occ_Fam_div.png"), Fam_div, width = 8, height = 6, dpi = 300)

# =============================================================================
# 4. SPECIES PER COUNTRY
# =============================================================================
Country_diversity <- master_df %>% filter(!is.na(pais)) %>%
  distinct(sci_name, pais) %>% count(pais, name = "species_count", sort = TRUE)
print(as.data.frame(Country_diversity), row.names = FALSE)

Country_div <- Country_diversity %>%
  mutate(pais = fct_reorder(pais, species_count, .desc = TRUE)) %>%
  ggplot(aes(pais, species_count)) +
  geom_col(width = 0.75, fill = "gray85") +
  geom_text(aes(label = species_count), vjust = -0.4, size = 14) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
  labs(x = "", y = "") +
  theme_minimal(base_size = 10) +
  theme(axis.text.x = element_text(size = 50), axis.text.y = element_blank(),
        axis.ticks.y = element_blank(), panel.grid = element_blank())
ggsave(file.path(OUT, "occ_Country_div.png"), Country_div, width = 8, height = 6, dpi = 300)

# =============================================================================
# 5. POPULATION TRENDS  and  RED LIST DONUT
# =============================================================================
Pop_trends <- master_df %>% distinct(sci_name, population_trend) %>%
  count(population_trend, name = "species_count", sort = TRUE) %>%
  mutate(percent = round(100 * species_count / sum(species_count), 1))
print(as.data.frame(Pop_trends), row.names = FALSE)

colors_trend <- c(Stable = "#2ecc71", Increasing = "#f1c40f",
                  Decreasing = "#c0392b", Unknown = "#95a5a6")
pt <- plot_ly(Pop_trends, type = "treemap", labels = ~population_trend,
              values = ~species_count, parents = "",
              marker = list(colors = unname(colors_trend[Pop_trends$population_trend])),
              hovertemplate = paste("<b>%{label}</b><br>Species: %{value}",
                                    "<br>%{percentParent:.1%}<extra></extra>")) %>%
  layout(showlegend = TRUE, margin = list(l = 20, r = 20, b = 20, t = 20))
saveWidget(pt, file.path(OUT, "occ_Pop_trends.html"), selfcontained = TRUE)

colors_iucn <- c(NE = "#494848", DD = "#777777", LC = "#4D61D6", NT = "#3320B5",
                 VU = "#7703F0", EN = "#9B00FB", CR = "#34006A")
iucn_summary <- master_df %>% distinct(sci_name, category) %>%
  count(category) %>%
  mutate(percent = round(100 * n / sum(n), 1),
         category = factor(category, levels = names(colors_iucn))) %>%
  arrange(category)
print(as.data.frame(iucn_summary), row.names = FALSE)

p_donut <- plot_ly(iucn_summary, labels = ~category, values = ~n, type = "pie",
        hole = 0.5, sort = FALSE, textinfo = "none",
        hoverinfo = "label+percent+value",
        marker = list(colors = unname(colors_iucn[as.character(iucn_summary$category)]),
                      line = list(color = "#ffffff", width = 1))) %>%
  layout(showlegend = TRUE, legend = list(orientation = "h", x = 0.1, y = -0.1),
         margin = list(l = 20, r = 20, b = 80, t = 20))
saveWidget(p_donut, file.path(OUT, "occ_IUCN_donut.html"), selfcontained = TRUE)

# =============================================================================
# 6. TOP 20 AREAS BY DOCUMENTED RICHNESS
# =============================================================================
sp_per_pa <- master_df %>% count(area_code, name = "n")

top20 <- sp_per_pa %>% left_join(pa_meta, by = "area_code") %>%
  slice_max(n, n = 20) %>% mutate(label = fct_reorder(label, n))

rich_min <- min(sp_per_pa$n); rich_max <- max(sp_per_pa$n)

Rich_PA_bars <- ggplot(top20, aes(n, label, fill = n)) +
  geom_col(width = 0.7, alpha = 0.95) +
  geom_text(aes(label = n), hjust = -0.18, size = 5) +
  scale_fill_viridis_c(option = "turbo", limits = c(rich_min, rich_max)) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(x = "Species documented", y = "", fill = "Richness") +
  theme_minimal(base_size = 10) +
  theme(axis.text.y = element_text(size = 16), axis.text.x = element_text(size = 14),
        legend.position = "right", panel.grid = element_blank())
ggsave(file.path(OUT, "occ_rich_PA_top20.png"), Rich_PA_bars, width = 9, height = 7, dpi = 300)

# =============================================================================
# 7. MAPS  — sampled in colour, unsampled in grey
# =============================================================================
pa_map <- pa_sf %>% left_join(sp_per_pa, by = "area_code")
sampled   <- pa_map %>% filter(!is.na(n))
unsampled <- pa_map %>% filter(is.na(n))
cat(sprintf("\nMapped: %d sampled, %d with no records\n", nrow(sampled), nrow(unsampled)))

MEX <- c("México", "Mexico")
AND <- c("Colombia", "Ecuador", "Perú", "Peru", "Bolivia")

basemap_mex <- ne_countries(scale = "medium", returnclass = "sf") %>%
  filter(admin == "Mexico")
basemap_and <- ne_countries(scale = "medium", returnclass = "sf") %>%
  filter(admin %in% c("Colombia", "Ecuador", "Peru", "Bolivia"))

map_occ <- function(sel, basemap, col, lims, opt, dir, lab, file) {
  s <- sampled   %>% filter(pais %in% sel)
  u <- unsampled %>% filter(pais %in% sel)
  p <- ggplot() +
    geom_sf(data = basemap, fill = "gray90", color = "white") +
    { if (nrow(u)) geom_sf(data = u, fill = "gray55", color = NA) } +
    geom_sf(data = s, aes(fill = .data[[col]]), color = NA) +
    scale_fill_viridis_c(option = opt, direction = dir, limits = lims) +
    theme_minimal() +
    theme(panel.grid = element_blank(), axis.title = element_blank(),
          axis.text = element_blank(),
          legend.title = element_text(size = 14), legend.text = element_text(size = 12)) +
    labs(fill = lab)
  ggsave(file.path(OUT, file), p, width = 8, height = 6, dpi = 1000)
}

map_occ(MEX, basemap_mex, "n", c(rich_min, rich_max), "turbo", 1,
        "Species\ndocumented", "occ_richness_mex.png")
map_occ(AND, basemap_and, "n", c(rich_min, rich_max), "turbo", 1,
        "Species\ndocumented", "occ_richness_NAndes.png")
cat(">>> Canva legend: add a dark-grey swatch labelled 'No mammal records'.\n")

# --- threatened species per area --------------------------------------------
thr_per_pa <- master_df %>% filter(category %in% c("CR","EN","VU")) %>%
  count(area_code, name = "species_count")
pa_thr <- pa_sf %>% inner_join(thr_per_pa, by = "area_code")
thr_lims <- range(pa_thr$species_count)

IUCN_NA <- ggplot() +
  geom_sf(data = basemap_and, fill = "gray90", color = "white") +
  geom_sf(data = pa_map %>% filter(pais %in% AND), fill = "gray70", color = NA) +
  geom_sf(data = pa_thr %>% filter(pais %in% AND), aes(fill = species_count), color = NA) +
  scale_fill_viridis_c(option = "rocket", direction = -1, limits = thr_lims) +
  theme_minimal() +
  theme(panel.grid = element_blank(), axis.title = element_blank(),
        axis.text = element_blank(),
        legend.title = element_text(size = 14), legend.text = element_text(size = 12)) +
  labs(fill = "Threatened\nspecies")
ggsave(file.path(OUT, "occ_IUCN_NAndes.png"), IUCN_NA, width = 8, height = 6, dpi = 1000)

IUCN_PA_bars <- thr_per_pa %>% left_join(pa_meta, by = "area_code") %>%
  slice_max(species_count, n = 10) %>% mutate(label = fct_reorder(label, species_count)) %>%
  ggplot(aes(species_count, label, fill = species_count)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = species_count), hjust = -0.25, size = 5) +
  scale_fill_viridis_c(option = "rocket", direction = -1, limits = thr_lims) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.14))) +
  labs(x = "Threatened species", y = "", fill = "Threatened") +
  theme_minimal(base_size = 10) +
  theme(axis.text.y = element_text(size = 16), axis.text.x = element_text(size = 14),
        legend.position = "right", panel.grid = element_blank())
ggsave(file.path(OUT, "occ_IUCN_PA_top10.png"), IUCN_PA_bars, width = 9, height = 5, dpi = 300)

# =============================================================================
# 8. THE TWO PANELS THE BIRD PAGE NEVER NEEDED
# =============================================================================
# Birds reached 93% confirmation, so nobody asked why the occurrence page was
# smaller. Mammals reach 58%. Without these two panels a reader concludes NCI
# protects fewer mammals, rather than that the fieldwork has not happened.

eff <- fread(occf("occ_effort_by_area.csv")) %>% as_tibble()
Effort <- eff %>%
  mutate(bin = cut(n_records, c(-Inf, 0, 9, 49, 199, Inf),
                   labels = c("No records", "1-9", "10-49", "50-199", "200+"))) %>%
  count(bin) %>%
  ggplot(aes(bin, n, fill = bin)) +
  geom_col(width = 0.72) +
  geom_text(aes(label = n), vjust = -0.4, size = 12) +
  scale_fill_manual(values = c("No records" = "gray55", "1-9" = "#FCD3A1",
                               "10-49" = "#F79256", "50-199" = "#C1436D",
                               "200+" = "#4A1942"), guide = "none") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
  labs(x = "", y = "") +
  theme_minimal(base_size = 10) +
  theme(axis.text.x = element_text(size = 26), axis.text.y = element_blank(),
        panel.grid = element_blank())
ggsave(file.path(OUT, "occ_effort_bins.png"), Effort, width = 9, height = 5, dpi = 300)

gap <- fread(occf("occ_survey_gap_by_guild.csv")) %>% as_tibble()
GUILD_LAB <- c(conspicuous_terrestrial = "Conspicuous terrestrial",
               small_terrestrial = "Small terrestrial", arboreal_cryptic = "Arboreal / cryptic",
               volant = "Bats", fossorial = "Fossorial", aquatic = "Aquatic")
PAL_ADQ <- c(adequate = "#1B7837", partial = "#A6DBA0",
             `degenerate estimate` = "#C2A5CF", insufficient = "#F0C9A0",
             no_records = "#BDBDBD")

Gap <- gap %>% select(guild, any_of(names(PAL_ADQ))) %>%
  pivot_longer(-guild, names_to = "adequacy", values_to = "n") %>%
  mutate(guild = factor(GUILD_LAB[guild], levels = rev(GUILD_LAB)),
         adequacy = factor(adequacy, levels = names(PAL_ADQ))) %>%
  ggplot(aes(n, guild, fill = adequacy)) +
  geom_col(width = 0.74) +
  scale_fill_manual(values = PAL_ADQ, name = NULL,
                    labels = c("Adequate","Partial","Degenerate","Insufficient","No records")) +
  scale_x_continuous(expand = c(0, 0)) +
  labs(x = "", y = "") +
  theme_minimal(base_size = 10) +
  theme(axis.text.y = element_text(size = 22), axis.text.x = element_text(size = 14),
        legend.position = "bottom", legend.text = element_text(size = 13),
        panel.grid = element_blank())
ggsave(file.path(OUT, "occ_survey_gap.png"), Gap, width = 11, height = 5, dpi = 300)

cat("\nPanels written to ", OUT, "\n", sep = "")
