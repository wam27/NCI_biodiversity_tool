library(tidyverse)
library(ggplot2)
library(ggforce)
library(ggridges)
library(sf)
library(rnaturalearth)
library(viridis)
library(terra)
library(plotly)

# Set up the environment
setwd("D:/Projects2026/NCI_2026/")


#-----------------------------
# AMPHIBIANS------------------
#-----------------------------

amph_in_CA_ranges<-read.csv("Data/Lists/List of Amphibians/Amph_in_CA.csv", fileEncoding = "latin1")
amph_in_CA_ranges_ENR<-amph_in_CA_ranges%>%
  filter(amph_in_CA_ranges$presence == 1 &
           amph_in_CA_ranges$origin == 1 &
           amph_in_CA_ranges$seasonal == 1)

amph_in_CA_list<-read.csv("Data/Lists/List of Amphibians/Amphibians_NCI_CA_808.csv", fileEncoding = "latin1")

amph_in_CA_ranges_ENR_join <- amph_in_CA_ranges_ENR %>% left_join(amph_in_CA_list, by = "sci_name") #Join databases 
write.csv(sp_per_pa,"Docs/Report_supp/Amphibians/amph_ENR_spp_per_pa.csv", fileEncoding = "latin1")


#-----------------------------
# BIRDS-----------------------
#-----------------------------

BIRD_in_CA_ranges_ENR<-read.csv("Data/Lists/List of Birds/Birds_ENR_in_CA.csv", fileEncoding = "latin1")
BIRD_in_CA_list<-read.csv("Data/Lists/List of Birds/HBW_AVILIST_NCI_CA_2242.csv", fileEncoding = "latin1") #2242 species. Not counting species with no ranges
BIRD_in_CA_list$sci_name<-BIRD_in_CA_list$Scientific_name_BL

BIRD_in_CA_ranges_ENR_join <- BIRD_in_CA_ranges_ENR %>% left_join(BIRD_in_CA_list, by = "sci_name") #Join databases 
BIRD_in_CA_ranges_ENR_join <- BIRD_in_CA_ranges_ENR_join %>% 
  drop_na(category) #Remove the 7 species that require review

write.csv(BIRD_in_CA_ranges_ENR_join,"Docs/Report_supp/Birds/BIRD_in_CA_ranges_ENR_join2242.csv", fileEncoding = "latin1")


#-----------------------------
# MAMMALS---------------------
#-----------------------------

MAMMALS_in_CA_ranges_ENR<-read.csv("Data/Lists/List of Mammals/Mammals_in_CA.csv", fileEncoding = "latin1")
mammals_in_CA_IUCN<-read.csv("Data/Lists/List of Mammals/Mammals_in_CA_IUCN.csv", fileEncoding = "latin1")

MAMMALS_in_CA_ranges_ENR_join <- MAMMALS_in_CA_ranges_ENR %>% left_join(mammals_in_CA_IUCN, by = "sciname") #Join databases 

write.csv(MAMMALS_in_CA_ranges_ENR_join,"Docs/Report_supp/Mammals/MAMMALS_in_CA_ranges_ENR_join815.csv", fileEncoding = "latin1")

#-----------------------------
# REPTILES--------------------
#-----------------------------

REPT_in_CA_ranges_ENR<-read.csv("Data/Lists/List of Reptiles/Reptiles_in_CA.csv", fileEncoding = "latin1")
REPT_in_CA_ranges_ENR<-REPT_in_CA_ranges_ENR%>%
  rename(sci_name=binomial)
rept_in_CA_IUCN<-read.csv("Data/Lists/List of Reptiles/Reptiles_in_CA_IUCN.csv", fileEncoding = "latin1")

Rept_in_CA_ranges_ENR_join <- REPT_in_CA_ranges_ENR %>% left_join(rept_in_CA_IUCN, by = "sci_name") #Join databases 

write.csv(Rept_in_CA_ranges_ENR_join,"Docs/Report_supp/Reptiles/Rept_in_CA_ranges_ENR_join755.csv", fileEncoding = "latin1")


#-----------------------------
# BIRDS2-----------------------
#-----------------------------

BIRD_occ_ENM<-read.csv("Data/Occurrences/eBird/eBird_AOI/NCI_MCEPB_2277.csv", fileEncoding = "latin1")
BIRD_in_MCEPB_list<-read.csv("Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_Master.csv", fileEncoding = "latin1") #2242 species. Not counting species with no ranges

BIRD_in_occ_ENM_join <- BIRD_occ_ENM %>% left_join(BIRD_in_MCEPB_list, 
                                                         by = c("sci_name"="scientific_name")) #Join databases 


write.csv(BIRD_in_occ_ENM_join,"Docs/Report_supp/Birds/occ_NCI_ENM_2277.csv", fileEncoding = "latin1")


master_df<-BIRD_in_occ_ENM_join


#-----------------------------
#STATS
#-----------------------------

glimpse(Rept_in_CA_ranges_ENR_join)

#Total spp
n_species <- master_df %>% distinct(sci_name) %>% nrow()


#-----------------------------
#Family Diversity
#---------------------------

family_diversity <- master_df %>%
  distinct(sci_name, Family) %>%      # ensure species counted once per family
  count(Family, name = "species_count", sort = TRUE)

Fam_div<-family_diversity %>%
  slice_max(species_count, n = 10) %>%
  mutate(
    family = reorder(Family, species_count),
    rank = dense_rank(desc(species_count)),
    fill_group = case_when(
      rank == 1 ~ "Rank1",
      rank == 2 ~ "Rank2",
      TRUE      ~ "Other"
    )
  ) %>%
  ggplot(aes(x = species_count, y = family, fill = fill_group)) +
  geom_col(height = 0.7) +
  scale_fill_manual(
    values = c(
      "Rank1" = "#F1C40F",
      "Rank2" = "#1ABC9C",
      "Other" = "grey75"
    ),
    guide = "none"
  ) +
  scale_x_continuous(
    breaks = seq(0, max(family_diversity$species_count), by = 20)
  ) +
  labs(
    x = NULL,
    y = NULL,
    title = ""
  ) +
  theme_minimal(base_size = 13) +
  theme(
    axis.text.x = element_text(angle = 0, hjust = 1, size = 30),
    axis.text.y = element_text(angle = 0, hjust = 1, size = 30),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank()
  )

ggsave("Docs/Report_supp/Reptiles/Fam_div.png", Fam_div, width = 8, height = 6, dpi = 300)


#-----------------------------
#Country Diversity
#---------------------------

Country_diversity <- master_df %>%
  distinct(sci_name, País) %>%      # ensure species counted once per country
  count(País, name = "species_count", sort = TRUE)

Country_div <- Country_diversity %>%
  mutate(
    País = forcats::fct_reorder(País, species_count, .desc = TRUE)
  ) %>%
  ggplot(aes(x = País, y = species_count)) +
  
  # Bars closer together
  geom_col(
    width = 0.75,
    fill = "gray85"
  ) +
  
  # Numbers on top of bars
  geom_text(
    aes(label = species_count),
    vjust = -0.4,
    size = 14,
    family = "lato",
    color = "black"
  ) +
  
  labs(
    x = "",
    y = "",
    title = ""
  ) +
  
  theme_minimal(base_size = 10) +
  theme(
    axis.text.x = element_text(size = 50),
    axis.text.y = element_blank(),   # remove y axis text
    axis.ticks.y = element_blank(),  # remove y ticks
    axis.line.y  = element_blank(),  # remove y axis line
    panel.grid = element_blank()
  )

ggsave("Docs/Report_supp/Birds/Country_occ_div.png", Country_div, width = 8, height = 6, dpi = 300)


#-----------------------------
#Pop trends
#---------------------------
master_df <- master_df %>%
  mutate(
    population_trend = if_else(is.na(population_trend), "Unknown", population_trend)
  )

Pop_trends <- master_df %>%
  distinct(sci_name, population_trend) %>%      # ensure species counted once per trend
  count(population_trend, name = "species_count", sort = TRUE)

colors <- c(
  "Stable" = "#2ecc71",
  "Increasing"     = "#f1c40f",
  "Decreasing" = "#c0392b",
  "Unknown" = "#95a5a6"
)

# compute percent
Pop_trends2 <- Pop_trends %>%
  mutate(
    fraction = species_count / sum(species_count),
    percent = round(fraction * 100, 1),
    label = paste0(population_trend, " — ", species_count, " (", percent, "%)")
  )

pt <- plot_ly(
  data = Pop_trends2,
  type = "treemap",
  labels = ~population_trend,
  values = ~species_count,
  parents = "",   # single-level treemap
  hovertemplate = paste(
    "<b>%{label}</b><br>",
    "Species: %{value}<br>",
    "Percentage: %{percentParent:.1%}<extra></extra>"
  )
) %>%
  layout(
    showlegend = TRUE,
    margin = list(l = 20, r = 20, b = 20, t = 20)
  )

pt


saveWidget(pt, "Docs/Report_supp/Birds/Pop_trends_occ.html", selfcontained = TRUE)



#-----------------------------
#Habitat Diversity
#---------------------------

Habitat_diversity <- master_df %>%
  distinct(sci_name, terrestrial, freshwater)

sum(Habitat_diversity$terrestrial=='true') #806
sum(Habitat_diversity$freshwater=='true') #493
sum(Habitat_diversity$freshwater=='true' &
      Habitat_diversity$terrestria=='true') #491


#-----------------------------
#Species per CA
#---------------------------

#-----------------------------
# MAPPING


sp_per_pa <- master_df %>%
  distinct(País,ca_id, Nombre_1, sci_name) %>%
  count(País,ca_id,Nombre_1, sort = TRUE)

# ---- 1. Load protected area polygons ----
# Must contain: pa_name, country, richness
pa_sf <- st_read("Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp")
pa_sf <- st_as_sf(pa_sf, coords = c("lon", "lat"), crs = 4326)

pa_sf$ca_id <- seq_len(nrow(pa_sf))

pa_sf2 <- merge(pa_sf, sp_per_pa, 
                 by = "ca_id", 
                 all.x = TRUE) 
# Replace NA with 0 for missing protected areas
pa_sf2$n[is.na(pa_sf2$n)] <- 0


# Global min and max richness across ALL protected areas
rich_min <- min(pa_sf2$n, na.rm = TRUE)
rich_max <- max(pa_sf2$n, na.rm = TRUE)

# Filter PA polygons for Mexico
pa_mex <- pa_sf2 %>% filter(País.x == "México")

# Load Mexico boundary# LoadPaís.x Mexico boundary
countries_mex <- ne_countries(scale = "medium", returnclass = "sf") %>%
  filter(admin == "Mexico")

#-----------------------------
# MEXICO


mex_plot<-ggplot() +
  geom_sf(data = countries_mex, fill = "gray90", color = "white") +
  geom_sf(data = pa_mex, aes(fill = n), color = NA) +
  scale_fill_viridis_c(option = "turbo", limits = c(rich_min, rich_max)) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.title = element_blank(),
    axis.text = element_blank())+
  labs(
    fill = "Richness"
  )

ggsave("Docs/Report_supp/Birds/richness_mex2_occ.png", mex_plot, width = 8, height = 6, dpi = 1000)

# Filter PA polygons for the other 4 countries
pa_other <- pa_sf2 %>% 
  filter(País.x %in% c("Colombia", "Ecuador", "Perú", "Bolivia"))

# Load boundaries for the 4 countries
countries_other <- ne_countries(scale = "medium", returnclass = "sf") %>%
  filter(admin %in% c("Colombia", "Ecuador", "Peru", "Bolivia"))

south_america <- ne_countries(scale = "medium", returnclass = "sf") %>%
  filter(region_un == "Americas", subregion == "South America")


#-----------------------------
# NORTHERN ANDES


# Plot the 4 countries using the global richness range
NAndes<-ggplot() +
 # geom_sf(data = south_america, fill = "gray80", color = "white") +
  geom_sf(data = countries_other, fill = "gray90", color = "white") +
  geom_sf(data = pa_other, aes(fill = n), color = NA) +
  scale_fill_viridis_c(option = "turbo", limits = c(rich_min, rich_max)) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.title = element_blank(),
    axis.text = element_blank())+
  labs(
    fill = "Richness"
  )

ggsave("Docs/Report_supp/Birds/richness_NAndes2_occ.png", NAndes, width = 8, height = 6, dpi = 1000)


#Richness by CA
# Richness by CA: Top 20 and turbo palette
Rich_PA_bars<-master_df %>%
  mutate(Nombre_1 = str_to_title(Nombre_1)) %>%
  distinct(ca_id, Nombre_1, sci_name) %>%
  count(Nombre_1, sort = TRUE) %>%
  slice_max(n, n = 20) %>%
  ggplot(aes(x = reorder(Nombre_1, n), y = n, fill = n)) +
  geom_text(
    aes(label = n),
    hjust = -0.1,
    size = 3,
    family = "lato",
    color = "black"
  ) +
  geom_col(width = 0.7,     # thinner bars
           linewidth = 0,    # remove sharp outlines
           alpha = 0.95) +
  scale_fill_viridis_c(option = "turbo", limits = c(rich_min, rich_max)) +
  coord_flip() +
  labs(
    x = "",
    y = "Number of Species",
    fill = "Richness"
  ) +
  theme_minimal(base_size = 10) +
  theme( text = element_text(family = "lato", size=10),
         legend.position = "right",
         panel.grid = element_blank()
  )

ggsave("Docs/Report_supp/Birds/rich_PA_top20_occ.png", Rich_PA_bars, width = 8, height = 6, dpi = 300)


#----------------------------------
# RED LIST
#----------------------------------


#Red list
iucn_summary <- master_df %>%
  distinct(sci_name, X2024.IUCN.Red.List.category) %>%
  count(X2024.IUCN.Red.List.category, sort = TRUE)

#Endangered spp per PA

iucn_per_pa <- master_df %>%
  filter(!X2024.IUCN.Red.List.category %in% c("LC", "DD", 'NT','NE','LR/nt','LR/cd')) %>%              
  distinct(País,ca_id,Nombre_1, sci_name) %>%                      
  count(País,ca_id,Nombre_1, sort = TRUE, name = "species_count")                           

pa_sf3 <- merge(pa_sf, iucn_per_pa, 
                by = "ca_id", 
                all.x = TRUE) %>%
  filter(!is.na(species_count))
pa_sf3_cepb<-pa_sf3[pa_sf3$País.x!="México",]

rich_min_iucn <- min(pa_sf3$species_count, na.rm = TRUE)
rich_max_iucn <- max(pa_sf3$species_count, na.rm = TRUE)

# Plot the 4 countries using the global richness range
IUCN_NA<-ggplot() +
  # geom_sf(data = south_america, fill = "gray80", color = "white") +
  geom_sf(data = countries_other, fill = "gray90", color = "white") +
  geom_sf(data = pa_sf3_cepb, aes(fill = species_count), color = NA) +
  scale_fill_viridis_c(option = "rocket",direction = -1, limits = c(rich_min_iucn, rich_max_iucn)) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.title = element_blank(),
    axis.text = element_blank())+
  labs(
    fill = "Richness"
  )

ggsave("Docs/Report_supp/Birds/IUCN_NAndes2_occ.png", IUCN_NA, width = 8, height = 6, dpi = 1000)


#----------------------------------
# ECUADOR RED LIST
#----------------------------------

Ecuador <- ne_countries(scale = "medium", returnclass = "sf") %>%
  filter(admin %in% "Ecuador")

pa_sf3_ecu<-pa_sf3[pa_sf3$País.x=="Ecuador",]

# IUCN ECUADOR MAPPING
IUCN_Ecuador<-ggplot() +
  # geom_sf(data = south_america, fill = "gray80", color = "white") +
  geom_sf(data = Ecuador, fill = "gray90", color = "white") +
  geom_sf(data = pa_sf3_ecu, aes(fill = species_count), color = NA) +
  scale_fill_viridis_c(option = "rocket",direction = -1, limits = c(rich_min_iucn, rich_max_iucn)) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.title = element_blank(),
    axis.text = element_blank())+
  labs(
    fill = "Richness"
  )
ggsave("Docs/Report_supp/Birds/IUCN_Ecuador_OCC.png", IUCN_Ecuador, width = 8, height = 6, dpi = 1000)


iucn_per_pa_ecu<-iucn_per_pa[iucn_per_pa$País=="Ecuador",]
####IUCN Bars
IUCN_PA_bars<-pa_sf3 %>% 
  mutate(Nombre_1.x = str_to_title(Nombre_1.x)) %>%
  slice_max(species_count, n = 10) %>%
  ggplot(aes(x = reorder(Nombre_1.x, species_count), y = species_count, fill = species_count)) +
  # geom_text(
  #   aes(label = species_count),
  #   hjust = -0.4,
  #   size = 2,
  #   family = "lato",
  #   color = "black"
  # ) +
  geom_col() +
  scale_fill_viridis_c(option = "rocket",direction = -1, limits = c(rich_min_iucn, rich_max_iucn)) +
  coord_flip() +
  labs(
    x = "",
    y = "Number of Species",
    fill = "Richness"
  ) +
  theme_minimal(base_size = 10) +
  theme( text = element_text(family = "lato"),
         legend.position = "right",
         panel.grid = element_blank()
  )

ggsave("Docs/Report_supp/Birds/IUCN_PA_top10_2_occ.png", IUCN_PA_bars, width = 8, height = 6, dpi = 300)


#IUCN CATEGORIES DOUGHNUT GRAPH

library(plotly)
library(htmlwidgets)

colors_iucn <- c(
  "NE" = "#494848",
  "DD" = "#777777",
  "LC" = "#4D61D6",
  "NT"= "#3320B5",
  "VU"     = "#7703F0",
  "EN"     = "#9B00FB",
  "CR" = "#34006A"
)


iucn_order <- names(colors_iucn)

# compute percent
iucn_summary2 <- iucn_summary %>%
  mutate(
    fraction = n / sum(n),
    percent = round(fraction * 100, 1),
    label = paste0(X2024.IUCN.Red.List.category, " — ", n, " (", percent, "%)")
  )


# Reorder data to match color order
iucn_summary2 <- iucn_summary2 %>%
  mutate(X2024.IUCN.Red.List.category = factor(X2024.IUCN.Red.List.category, levels = iucn_order)) %>%
  arrange(X2024.IUCN.Red.List.category)

# Plotly donut
p <- plot_ly(
  iucn_summary2,
  labels = ~X2024.IUCN.Red.List.category,
  values = ~n,
  type = "pie",
  hole = 0.5,
  sort=FALSE,
  textinfo = "none",         # hide default labels
  hoverinfo = "label+percent+value",  # what appears on hover
  marker = list(colors = unname(colors_iucn[ iucn_summary2$X2024.IUCN.Red.List.category ]), line = list(color = '#ffffff', width = 1))
) %>%
  layout(
    showlegend = TRUE,
    legend = list(orientation = "h", x = 0.1, y = -0.1),
    margin = list(l = 20, r = 20, b = 80, t = 20),
    annotations = list(
      list(text = "", showarrow = FALSE)
    )
  )

# display in RStudio viewer / browser
p

# Save as self-contained HTML
saveWidget(p, "Docs/Report_supp/Birds/IUCN_over_occ.html", selfcontained = TRUE)

