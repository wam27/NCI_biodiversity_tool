#______________________________________________________________________________
# USAGE
#______________________________________________________________________________
setwd("Z:/NCI_2026")
require(stringr)

source("Scripts/Git/NCI_biodiversity_tool/base/complete_scripts/multi_ranges_fun5.R")
source("Scripts/Git/NCI_biodiversity_tool/base/birds/compute_metrics.R")

# Step 1: load raw SpatVectors as before
AOI1 <- vect("Data/CountryBoundaries/MCEPB.gpkg")
AOI1$area_code <- paste0("CTR_", formatC(seq_len(nrow(AOI1)), width=4, flag="0"))

AOI2 <- vect("Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp")
AOI2$area_code <- paste0("PA_", formatC(seq_len(nrow(AOI2)), width=4, flag="0"))

AOI3 <- vect("Data/Protected_Areas/Programas/Programas.gpkg")
AOI3$area_code <- paste0("PRG_", formatC(seq_len(nrow(AOI3)), width=4, flag="0"))

AOI4 <- vect("Data/Protected_Areas/Potenciales/Potenciales_2026_2030.shp")
AOI4$area_code <- paste0("POT_", formatC(seq_len(nrow(AOI4)), width=4, flag="0"))

AOI5 <- vect("Data/Protected_Areas/WDPA/WDPA_MCEPB.shp")
AOI5$area_code <- paste0("WDPA_", formatC(seq_len(nrow(AOI5)), width=4, flag="0"))

AOI6 <- vect("Data/Protected_Areas/KBAsGlobal_2025_September_02/KBAsMCEPB_2025.shp")
AOI6$area_code <- paste0("KBA_", formatC(seq_len(nrow(AOI6)), width=4, flag="0"))




normalize_pais <- function(x) {
  dplyr::case_when(
    # Colombia
    x %in% c("Colombia", "COLOMBIA", "Col", "COL") ~ "Colombia",
    # Ecuador
    x %in% c("Ecuador", "ECUADOR", "Ec", "ECU") ~ "Ecuador",
    # Peru
    x %in% c("Peru", "Perú", "PERU", "PERÚ", "PER") ~ "Peru",
    # Bolivia
    x %in% c("Bolivia", "BOLIVIA", "BOL") ~ "Bolivia",
    # Mexico
    x %in% c("Mexico", "México", "MEXICO", "MÉXICO", "MEX") ~ "Mexico",
    # fallback — keeps value but flags it so you know to add a rule
    TRUE ~ x
  )
}


ranges <- vect(
  "Data/Ranges/BIRDS_HBW_Birdlife/species/BOTW_2025.gpkg", layer = "all_species"    # Species ranges
)


layers <- list(
  country     = AOI1,
  pa          = AOI2,
  programs    = AOI3,
  potenciales = AOI4,
  wdpa        = AOI5,
  kba         = AOI6   
  
)

name_fields = list(
  country  = "country",
  pa       = "nombre_1",
  programs = "nombre",
  potenciales   = "nombre",
  wdpa     = "name",
  kba      = "nat_name"
)


out <- RANGES_MULTI(ranges    = ranges,
                    spp_name  = ranges$sci_name,
                    layers    = layers,
                    name_fields = name_fields)

# # Access results:
summ<-out$summary                          # quick overview table
cr<-out$by_layer$country$richness       # SpatVector: countries with richness column
par<-out$by_layer$pa$spp_pa_df            # long table: species x PA
mr<-out$by_layer$mosaic$aoi_ranges       # ranges touching any mosaic
rsum<-out$richness_summary

full<-out$all_spp_pa                       # all layers combined in one long table

# Compute all metrics from richness output:
metrics <- compute_metrics(rsum)

full<-full%>% 
  select(-id, -sisid, -source, -compiler, -data_sens, -sens_comm,
         -dist_comm, -tax_comm, -generalisd, -citation, -yrcompiled,
         -yrmodified, -version)

# # Plot richness for any layer:
plot(out$by_layer$country$richness, "richness")
plot(out$by_layer$pa$richness,      "richness")
#
# # Add a new layer anytime — just append to the list:
# layers$ramsar <- ramsar_sv
# id_fields$ramsar <- "NAME"

write.csv(full, "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/BOTW_3473_multi.csv", fileEncoding = "latin1")

#####
full<-read.csv("Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/BOTW_3473_multi.csv", fileEncoding = "latin1")

HBW_ALL_MCEPB_FULL3<-read.csv("Data/Lists/List of Birds/HBW_AVILIST_MCEPB_3473.csv")

fam<-read.csv("Data/Lists/List of Birds/family_eng_names.csv")


HBW_ALL_MCEPB_FULL3<-HBW_ALL_MCEPB_FULL3%>%
  left_join(fam%>%
              distinct(sci_name, .keep_all = TRUE), 
            by= 'sci_name')

master_bird_ranges <- full%>%
  left_join(HBW_ALL_MCEPB_FULL3, by= c("sci_name", "presence", "origin","seasonal"),
            relationship = "many-to-many")




master_bird_ranges <- master_bird_ranges |>
  mutate(across(where(is.list), ~ sapply(., function(x) paste(x, collapse = "; ")))) |>
  mutate(across(where(is.character), ~ str_replace_all(.x, "\n|\r", " "))) # remove any newlines

readr::write_csv(
  master_bird_ranges,
  "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473.csv"
)


matrix_df <- master_bird_ranges %>%  
  filter(seasonal>1)%>% # presence = 1
  distinct(sci_name, layer) %>% 
  mutate(value = 1) %>%     
  pivot_wider(
    names_from = layer,
    values_from = value,
    values_fill = 0)

readr::write_csv(
  matrix_df,
  "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/migratory.csv"
)