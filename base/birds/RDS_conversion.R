library(sf)
library(janitor)

normalize_names <- function(x) {
  stringi::stri_trans_general(x, "Latin-ASCII") |> trimws()
}

sf::sf_use_s2(FALSE)

load_layer <- function(path, dtolerance = 0) {
  lyr <- st_read(path, quiet = TRUE) |>
    clean_names() |> st_zm(drop = TRUE) |> st_make_valid()
  lyr <- lyr[!st_is_empty(lyr), ]
  lyr |>
    st_transform(3857) |>
    st_simplify(dTolerance = dtolerance) |>
    st_transform(4326)
}

# Create RDS output folder
dir.create("Data/RDS", showWarnings = FALSE)

cat("Converting layers to RDS...\n")

cat("1/7 countries...\n")
countries_sf <- load_layer("Data/CountryBoundaries/MCEPB.gpkg") |>
  mutate(country = normalize_names(country), pais = normalize_names(pais))
saveRDS(countries_sf, "Data/RDS/countries_sf.rds")
cat("    Done:", format(file.size("Data/RDS/countries_sf.rds"), big.mark=","), "bytes\n")

cat("2/7 protected areas...\n")
pa_sf <- pa_sf[!st_is_empty(pa_sf), ] |>
  st_transform(3857) |>
  st_simplify(dTolerance = 50) |>   # ← adjust after checking numbers
  st_transform(4326) |>
  mutate(
    nombre_1 = normalize_names(nombre_1),
    pais     = normalize_names(pais)
  )
saveRDS(pa_sf, "Data/RDS/pa_sf.rds")
cat("    Done:", format(file.size("Data/RDS/pa_sf.rds"), big.mark=","), "bytes\n")

cat("3/7 programs...\n")
programs_sf <- load_layer("Data/Protected_Areas/Programas/Programas.gpkg") |>
  mutate(nombre = normalize_names(nombre), pais = normalize_names(pais))
saveRDS(programs_sf, "Data/RDS/programs_sf.rds")
cat("    Done:", format(file.size("Data/RDS/programs_sf.rds"), big.mark=","), "bytes\n")

cat("4/7 potenciales...\n")
potenciales_sf <- load_layer("Data/Protected_Areas/Potenciales/Potenciales_2026_2030.shp") |>
  mutate(nombre = normalize_names(nombre), pais = normalize_names(pais))
saveRDS(potenciales_sf, "Data/RDS/potenciales_sf.rds")
cat("    Done:", format(file.size("Data/RDS/potenciales_sf.rds"), big.mark=","), "bytes\n")

cat("5/7 WDPA...\n")
wdpa_sf <- load_layer(
  "Data/Protected_Areas/WDPA/WDPA_MCEPB.shp",
  dtolerance = 500          # was 0, now 500m tolerance
) |> mutate(
  name = normalize_names(name),
  pais = normalize_names(pais)
)
saveRDS(wdpa_sf, "Data/RDS/wdpa_sf.rds")
cat("    Done:", format(file.size("Data/RDS/wdpa_sf.rds"), big.mark=","), "bytes\n")

cat("6/7 KBAs...\n")
kba_sf <- load_layer(
  "Data/Protected_Areas/KBAsGlobal_2025_September_02/KBAsMCEPB_2025.shp",
  dtolerance = 300           # was 0, now 300m tolerance
) |> mutate(
  nat_name = normalize_names(nat_name),
  pais     = normalize_names(country)
)
saveRDS(kba_sf, "Data/RDS/kba_sf.rds")
cat("    Done:", format(file.size("Data/RDS/kba_sf.rds"), big.mark=","), "bytes\n")

cat("7/7 WDPA display layer...\n")
wdpa_display_sf <- wdpa_sf |>
  st_transform(3857) |>
  st_simplify(dTolerance = 2000) |>  # very aggressive for display overlay
  st_transform(4326) |>
  st_make_valid()
saveRDS(wdpa_display_sf, "Data/RDS/wdpa_display_sf.rds")
cat("    Done:", format(file.size("Data/RDS/wdpa_display_sf.rds"), big.mark=","), "bytes\n")

cat("\nAll RDS files created in Data/RDS/\n")
cat("Now update global.R to use readRDS() and restart container.\n")