library(sf)
library(dplyr)
library(janitor)

nci_full <- st_read(NCI_SHP, quiet = TRUE) |>
  clean_names() |>
  st_zm(drop = TRUE) |> st_make_valid() |> st_transform(EA_CRS)

# ---- paths and projection (identical to script_wdpa_filter_patch.R) --------
NCI_SHP  <- "Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp"
WDPA_SHP <- "Data/Protected_Areas/WDPA/WDPA_MCEPB.shp"
AOI_SHP  <- "Data/Protected_Areas/Programas/Supermosaicos/PA_AOI_threat.shp"
EA_CRS   <- "+proj=aea +lat_1=-5 +lat_2=2 +lat_0=-1.5 +lon_0=-78 +datum=WGS84"
OUT      <- "Output/Figure1_KMZ"
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)

# ---- load and dissolve the AOI --------------------------------------------
aoi <- st_read(AOI_SHP, quiet = TRUE) |>
  st_zm(drop = TRUE) |> st_make_valid() |>
  st_transform(EA_CRS) |>
  st_union() |> st_make_valid() |> st_sf(geometry = _)

nci_full <- st_read(NCI_SHP, quiet = TRUE) |>
  clean_names() |>
  st_zm(drop = TRUE) |> st_make_valid() |> st_transform(EA_CRS)
wdpa_raw <- st_read(WDPA_SHP, quiet = TRUE) |>
  st_zm(drop = TRUE) |> st_make_valid() |> st_transform(EA_CRS)

# ---- NCI zone: clipped to the AOI -----------------------------------------
nci_aoi <- suppressWarnings(st_intersection(nci_full, aoi)) |>
  st_make_valid() |> filter(!st_is_empty(geometry)) |>
  mutate(area_km2 = round(as.numeric(st_area(geometry)) / 1e6, 1))
nci_union <- st_union(nci_aoi) |> st_make_valid()

# ---- WDPA zone: strict national only, minus the NCI overlap ---------------
wdpa_aoi <- suppressWarnings(st_intersection(wdpa_raw, aoi)) |>
  st_make_valid() |> filter(!st_is_empty(geometry)) |>
  mutate(area_km2 = round(as.numeric(st_area(geometry)) / 1e6, 1))

wdpa_strict <- wdpa_aoi |>
  filter(DESIG_TYPE == "National",
         IUCN_CAT %in% c("Ia", "Ib", "II", "III", "IV"))

wdpa_zone <- st_difference(st_union(wdpa_strict) |> st_make_valid(),
                           nci_union) |> st_make_valid()

# ---- Unprotected: AOI minus NCI minus ALL WDPA ----------------------------
all_protected <- st_union(nci_union,
                          st_union(wdpa_aoi) |> st_make_valid()) |> st_make_valid()
unprot_zone <- st_difference(aoi, all_protected) |> st_make_valid()

# ---- WDPA, keeping park names (subtract NCI per-polygon, not on the union) --
wdpa_named <- suppressWarnings(st_difference(wdpa_strict, nci_union)) |>
  st_make_valid() |>
  filter(!st_is_empty(geometry)) |>
  mutate(area_km2 = round(as.numeric(st_area(geometry)) / 1e6, 1))

# ---- export ---------------------------------------------------------------
to_kmz <- function(x, file) {
  x   <- st_transform(st_sf(x), 4326)
  kml <- file.path(OUT, paste0(file, ".kml"))
  kmz <- file.path(OUT, paste0(file, ".kmz"))
  suppressWarnings(st_write(x, kml, driver = "KML",
                            delete_dsn = TRUE, quiet = TRUE))
  zip(kmz, kml, flags = "-j")
  unlink(kml)
  cat(sprintf("  %-28s %4d features\n", paste0(file, ".kmz"), nrow(x)))
}

cat("Written to", OUT, ":\n")

to_kmz(
  nci_aoi |> transmute(
    Name        = nombre_1,
    Description = paste0("NCI conservation area<br>",
                         tipo_gover, "<br>", area_km2, " km2")),
  "Figure1_NCI_named")

to_kmz(
  wdpa_named |> transmute(
    Name        = NAME,
    Description = paste0("WDPA state-managed<br>IUCN category ",
                         IUCN_CAT, "<br>", area_km2, " km2")),
  "Figure1_WDPA_named")

to_kmz(
  st_sf(Name        = "Unprotected land",
        Description = "AOI outside NCI and WDPA",
        geometry    = st_geometry(unprot_zone)),
  "Figure1_Unprotected")

to_kmz(
  st_sf(Name        = "Area of interest",
        Description = "Southeastern Ecuador AOI",
        geometry    = st_geometry(aoi)),
  "Figure1_AOI")