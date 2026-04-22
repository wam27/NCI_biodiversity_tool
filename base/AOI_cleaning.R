#WDPA 
require(terra)
require(dplyr)

setwd("Z:/NCI_2026")

WDPA0 <- vect("Data/Protected_Areas/WDPA/WDPA_Mar2026_Public_shp_0/WDPA_Mar2026_Public_shp-polygons0.shp")
WDPA1 <- vect("Data/Protected_Areas/WDPA/WDPA_Mar2026_Public_shp_1/WDPA_Mar2026_Public_shp-polygons1.shp")
WDPA2 <- vect("Data/Protected_Areas/WDPA/WDPA_Mar2026_Public_shp_2/WDPA_Mar2026_Public_shp-polygons2.shp")

WDPA_ALL <- rbind(WDPA0,
                  WDPA1,
                  WDPA2)

WDPA_MCEPB <- WDPA_ALL[
  WDPA_ALL$ISO3 %in% c("MCO", "COL", "ECU", "PER", "BOL"),
]
