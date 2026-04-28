library(sf)
library(dplyr)

sf::sf_use_s2(FALSE)

load_and_save <- function(path, out_rds, dtolerance = 0) {
  lyr <- st_read(path, quiet = TRUE) |>
    st_zm(drop = TRUE) |>
    st_make_valid()
  lyr <- lyr[!st_is_empty(lyr), ]
  lyr |>
    st_transform(3857) |>
    st_simplify(dTolerance = dtolerance) |>
    st_transform(4326) |>
    saveRDS(out_rds)
  cat("Saved:", out_rds, "-", nrow(lyr), "features\n")
  # Verify
  test <- readRDS(out_rds)
  cat("  area_code:", "area_code" %in% names(test),
      "| norm_name:", "norm_name" %in% names(test), "\n")
}

load_and_save("Data/CountryBoundaries/MCEPB_clean.gpkg",
              "Data/RDS/countries_sf.rds")

load_and_save("Data/Protected_Areas/NCI_CA/202510_NCI_UdC_clean.gpkg",
              "Data/RDS/pa_sf.rds")

load_and_save("Data/Protected_Areas/Programas/Programas_clean.gpkg",
              "Data/RDS/programs_sf.rds")

load_and_save("Data/Protected_Areas/Potenciales/Potenciales_2026_2030_clean.gpkg",
              "Data/RDS/potenciales_sf.rds")

load_and_save("Data/Protected_Areas/WDPA/WDPA_MCEPB_clean.gpkg",
              "Data/RDS/wdpa_sf.rds",
              dtolerance = 100)  # WDPA is large — simplify more aggressively

load_and_save("Data/Protected_Areas/KBAsGlobal_2025_September_02/KBAsMCEPB_2025_clean.gpkg",
              "Data/RDS/kba_sf.rds")


# Rebuild wdpa_display_sf from clean source
# More aggressive simplification since this is background display only
st_read("Data/Protected_Areas/WDPA/WDPA_MCEPB_clean.gpkg", quiet = TRUE) |>
  st_zm(drop = TRUE) |>
  st_make_valid() |>
  (\(x) x[!st_is_empty(x), ])() |>
  st_transform(3857) |>
  st_simplify(dTolerance = 500) |>
  st_transform(4326) |>
  saveRDS("Data/RDS/wdpa_display_sf.rds")

# Verify
readRDS("Data/RDS/wdpa_display_sf.rds") |>
  names() |>
  grep("area_code|norm_name", x = _, value = TRUE)
