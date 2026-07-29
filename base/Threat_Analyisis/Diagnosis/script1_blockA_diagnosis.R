# ============================================================================
# NCI THREAT ANALYSIS — SCRIPT 1: BLOCK A DIAGNOSIS
# ============================================================================
# Characterizes the study area composition within the AOI.
# No sample points, no GEE, no outcomes — purely spatial.
#
# Produces:
#   Console: zone areas, NCI size statistics, data quality flags
#   CSV:     zone_areas.csv, nci_areas.csv
#   PNG:     fig1_zone_map.png, fig2_zone_composition.png,
#            fig3_nci_size_histogram.png, fig4_nci_size_dotplot.png
#
# Author:   Wilderson Medina PhD / NCI Biodiversity Assessment
# Date:     May 2026
# ============================================================================

library(tidyverse)
library(sf)

sf::sf_use_s2(FALSE)

# ─────────────────────────────────────────────────────────────────────────────
# 1. CONFIGURATION
# ─────────────────────────────────────────────────────────────────────────────

AOI_SHP  <- "Data/Protected_Areas/Programas/Supermosaicos/PA_AOI_threat.shp"
NCI_SHP  <- "Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp"
WDPA_SHP <- "Data/Protected_Areas/WDPA/WDPA_MCEPB.shp"

OUTPUT_DIR <- "Output/Threat_Analysis/Diagnosis"
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

# Equal-area projection for Ecuador
EA_CRS <- "+proj=aea +lat_1=-5 +lat_2=2 +lat_0=-1.5 +lon_0=-78 +datum=WGS84"

# Consistent color palette — used across all figures
COL_NCI         <- "#2d8a4e"   # forest green
COL_UNPROTECTED <- "#333333"   # dry earth
COL_WDPA        <- "#6b93c4"   # muted blue (masked, reference only)
COL_AOI         <- "#333333"   # AOI boundary

# ─────────────────────────────────────────────────────────────────────────────
# 2. LOAD SHAPEFILES
# ─────────────────────────────────────────────────────────────────────────────

cat("Loading shapefiles...\n")

normalize_names <- function(x) {
  stringi::stri_trans_general(x, "Latin-ASCII") |> trimws()
}

# AOI — dissolve to single polygon
aoi_raw <- st_read(AOI_SHP, quiet = TRUE) |>
  st_zm(drop = TRUE) |>
  st_make_valid() |>
  st_transform(EA_CRS)

aoi <- aoi_raw |>
  st_union() |>
  st_make_valid() |>
  st_sf(geometry = _)

# NCI — all 185 areas
nci_full <- st_read(NCI_SHP, quiet = TRUE) |>
  janitor::clean_names() |>
  st_zm(drop = TRUE) |>
  st_make_valid() |>
  st_transform(EA_CRS) |>
  mutate(
    nombre_1   = normalize_names(nombre_1),
    pais       = normalize_names(pais),
    tipo_gover = normalize_names(tipo_gover),
    categoria  = normalize_names(categoria),
    area_ha    = hectareas,
    area_km2   = hectareas / 100
  )

# WDPA — used only to define unprotected areas
wdpa_full <- st_read(WDPA_SHP, quiet = TRUE) |>
  janitor::clean_names() |>
  st_zm(drop = TRUE) |>
  st_make_valid() |>
  st_transform(EA_CRS)

cat(sprintf("  NCI total areas (network): %d\n", nrow(nci_full)))
cat(sprintf("  WDPA total areas (region): %d\n", nrow(wdpa_full)))

# ─────────────────────────────────────────────────────────────────────────────
# 3. CLIP TO AOI
# ─────────────────────────────────────────────────────────────────────────────

cat("\nClipping to AOI...\n")

nci_aoi <- suppressWarnings(
  st_intersection(nci_full, aoi)
) |>
  st_make_valid() |>
  filter(!st_is_empty(geometry)) |>
  mutate(area_km2_clipped = as.numeric(st_area(geometry)) / 1e6)

wdpa_aoi <- suppressWarnings(
  st_intersection(wdpa_full, aoi)
) |>
  st_make_valid() |>
  filter(!st_is_empty(geometry))

cat(sprintf("  NCI areas intersecting AOI: %d\n", nrow(nci_aoi)))
cat(sprintf("  WDPA areas intersecting AOI: %d (used only as mask)\n",
            nrow(wdpa_aoi)))

# ─────────────────────────────────────────────────────────────────────────────
# 4. BUILD TWO-ZONE PARTITION
# ─────────────────────────────────────────────────────────────────────────────
# Zone 1: NCI — all areas inside any NCI polygon within the AOI
# Zone 2: Unprotected — AOI minus NCI minus WDPA
# WDPA is masked out and not shown as a zone

cat("\nBuilding zone partition...\n")

nci_union  <- st_union(nci_aoi)  |> st_make_valid()
wdpa_union <- st_union(wdpa_aoi) |> st_make_valid()

# Protection mask = NCI + WDPA (everything with any protection)
protection_mask <- st_union(nci_union, wdpa_union) |> st_make_valid()

# Unprotected = AOI minus everything protected
zone_unprotected <- st_difference(st_geometry(aoi), protection_mask) |>
  st_make_valid()

# Area calculations (km²)
aoi_area_km2         <- as.numeric(st_area(aoi))          / 1e6
nci_area_km2         <- as.numeric(st_area(nci_union))     / 1e6
wdpa_only_area_km2   <- as.numeric(st_area(
  st_difference(wdpa_union, nci_union) |> st_make_valid()
)) / 1e6
unprotected_area_km2 <- as.numeric(st_area(zone_unprotected)) / 1e6

# Check: all zones should sum to AOI
total_check <- nci_area_km2 + wdpa_only_area_km2 + unprotected_area_km2
cat(sprintf("  Geometry check — sum of zones: %.1f km² (AOI: %.1f km², diff: %.3f km²)\n",
            total_check, aoi_area_km2, aoi_area_km2 - total_check))

# ─────────────────────────────────────────────────────────────────────────────
# 5. CONSOLE OUTPUT — ZONE COMPOSITION
# ─────────────────────────────────────────────────────────────────────────────

cat("\n")
cat("================================================================\n")
cat("  BLOCK A — STUDY AREA COMPOSITION\n")
cat("================================================================\n\n")

cat(sprintf("  AOI total area:      %s km²\n",
            format(round(aoi_area_km2, 1), big.mark = ",")))
cat("\n  Two-zone breakdown:\n")
cat(sprintf("  %-20s %10s km²   (%4.1f%% of AOI)\n",
            "NCI zone:",
            format(round(nci_area_km2, 1), big.mark = ","),
            nci_area_km2 / aoi_area_km2 * 100))
cat(sprintf("  %-20s %10s km²   (%4.1f%% of AOI)\n",
            "Unprotected:",
            format(round(unprotected_area_km2, 1), big.mark = ","),
            unprotected_area_km2 / aoi_area_km2 * 100))
cat(sprintf("\n  WDPA masked area:    %s km²   (%4.1f%% of AOI) — excluded\n",
            format(round(wdpa_only_area_km2, 1), big.mark = ","),
            wdpa_only_area_km2 / aoi_area_km2 * 100))

# ─────────────────────────────────────────────────────────────────────────────
# 6. CONSOLE OUTPUT — NCI AREA CHARACTERIZATION
# ─────────────────────────────────────────────────────────────────────────────

cat("\n  NCI areas within AOI:\n")
cat(sprintf("    Count:              %d areas\n", nrow(nci_aoi)))
cat(sprintf("    Total coverage:     %.1f km²\n", nci_area_km2))
cat(sprintf("    Coverage (of AOI):  %.1f%%\n",
            nci_area_km2 / aoi_area_km2 * 100))

cat("\n  Size distribution (km²) — area clipped to AOI:\n")
size_stats <- summary(nci_aoi$area_km2_clipped)
cat(sprintf("    Minimum:     %8.2f km²\n", min(nci_aoi$area_km2_clipped)))
cat(sprintf("    25th pctile: %8.2f km²\n",
            quantile(nci_aoi$area_km2_clipped, 0.25)))
cat(sprintf("    Median:      %8.2f km²\n", median(nci_aoi$area_km2_clipped)))
cat(sprintf("    Mean:        %8.2f km²\n", mean(nci_aoi$area_km2_clipped)))
cat(sprintf("    75th pctile: %8.2f km²\n",
            quantile(nci_aoi$area_km2_clipped, 0.75)))
cat(sprintf("    Maximum:     %8.2f km²\n", max(nci_aoi$area_km2_clipped)))

# Size flags
n_small  <- sum(nci_aoi$area_km2_clipped < 1)
n_medium <- sum(nci_aoi$area_km2_clipped >= 1  & nci_aoi$area_km2_clipped < 100)
n_large  <- sum(nci_aoi$area_km2_clipped >= 100 & nci_aoi$area_km2_clipped < 1000)
n_xlarge <- sum(nci_aoi$area_km2_clipped >= 1000)

cat("\n  Size class breakdown:\n")
cat(sprintf("    < 1 km²:         %d areas\n", n_small))
cat(sprintf("    1 – 100 km²:     %d areas\n", n_medium))
cat(sprintf("    100 – 1000 km²:  %d areas\n", n_large))
cat(sprintf("    > 1000 km²:      %d areas\n", n_xlarge))

# Dominance check — how much area is in the largest NCI polygon?
top1_pct <- max(nci_aoi$area_km2_clipped) / nci_area_km2 * 100
top3_pct <- sum(sort(nci_aoi$area_km2_clipped,
                     decreasing = TRUE)[1:3]) / nci_area_km2 * 100

cat(sprintf("\n  Dominance:\n"))
cat(sprintf("    Largest area covers %.1f%% of total NCI zone\n", top1_pct))
cat(sprintf("    Top 3 areas cover   %.1f%% of total NCI zone\n", top3_pct))

cat("\n  Top 5 NCI areas by size:\n")
nci_aoi |>
  st_drop_geometry() |>
  arrange(desc(area_km2_clipped)) |>
  slice_head(n = 5) |>
  select(nombre_1, tipo_gover, area_km2_clipped) |>
  mutate(area_km2_clipped = round(area_km2_clipped, 1)) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\n  Governance type breakdown:\n")
nci_aoi |>
  st_drop_geometry() |>
  count(tipo_gover, name = "n_areas") |>
  mutate(pct = round(n_areas / sum(n_areas) * 100, 1)) |>
  arrange(desc(n_areas)) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\n  Establishment year range:\n")
nci_aoi |>
  st_drop_geometry() |>
  mutate(est_year = as.integer(format(as.Date(fecha), "%Y"))) |>
  summarise(
    earliest = min(est_year, na.rm = TRUE),
    latest   = max(est_year, na.rm = TRUE),
    n_pre2015 = sum(est_year < 2015, na.rm = TRUE),
    n_2015_2019 = sum(est_year >= 2015 & est_year <= 2019, na.rm = TRUE),
    n_2020_plus = sum(est_year >= 2020, na.rm = TRUE)
  ) |>
  as.data.frame() |>
  print(row.names = FALSE)

# ─────────────────────────────────────────────────────────────────────────────
# 7. EXPORT CSV FILES
# ─────────────────────────────────────────────────────────────────────────────

cat("\nExporting CSV files...\n")

# Zone areas table
zone_csv <- tibble(
  zone = c("NCI", "Unprotected", "WDPA (masked)"),
  area_km2 = round(c(nci_area_km2, unprotected_area_km2,
                     wdpa_only_area_km2), 2),
  pct_of_aoi = round(c(nci_area_km2, unprotected_area_km2,
                        wdpa_only_area_km2) / aoi_area_km2 * 100, 1),
  used_in_analysis = c("Yes — treatment zone",
                       "Yes — control zone",
                       "No — mask only")
)
write_csv(zone_csv, file.path(OUTPUT_DIR, "zone_areas.csv"))
cat(sprintf("  ✓ %s\n", file.path(OUTPUT_DIR, "zone_areas.csv")))

# NCI area-level table
nci_csv <- nci_aoi |>
  st_drop_geometry() |>
  mutate(est_year = as.integer(format(as.Date(fecha), "%Y"))) |>
  select(nombre_1, pais, tipo_gover, categoria,
         area_km2_full = area_km2,
         area_km2_in_aoi = area_km2_clipped,
         est_year) |>
  arrange(desc(area_km2_in_aoi))
write_csv(nci_csv, file.path(OUTPUT_DIR, "nci_areas.csv"))
cat(sprintf("  ✓ %s\n", file.path(OUTPUT_DIR, "nci_areas.csv")))

# ─────────────────────────────────────────────────────────────────────────────
# 8. FIGURES
# ─────────────────────────────────────────────────────────────────────────────

cat("\nGenerating figures...\n")

# ── Figure 1: Zone map ────────────────────────────────────────────────────────

# Build spatial layers for map (WGS84 for display)
zone_unprotected_sf <- st_sf(
  zone = "Unprotected",
  geometry = st_sfc(zone_unprotected, crs = EA_CRS)
) |> st_transform(4326)

nci_aoi_wgs  <- st_transform(nci_aoi, 4326)
aoi_wgs      <- st_transform(aoi, 4326)

fig1 <- ggplot() +
  # AOI background
  geom_sf(data = aoi_wgs,
          fill = COL_UNPROTECTED, color = NA, alpha = 0.3) +
  # Unprotected zone
  geom_sf(data = zone_unprotected_sf,
          fill = COL_UNPROTECTED, color = NA, alpha = 0.7) +
  # NCI areas
  geom_sf(data = nci_aoi_wgs,
          fill = COL_NCI, color = "white", linewidth = 0.2, alpha = 0.85) +
  # AOI boundary
  geom_sf(data = aoi_wgs,
          fill = NA, color = COL_AOI, linewidth = 0.6) +
  # Labels for largest areas only
  geom_sf_text(
    data = nci_aoi_wgs |> filter(area_km2_clipped > 100),
    aes(label = str_wrap(nombre_1, 15)),
    size = 2.2, color = "white", fontface = "bold",
    check_overlap = TRUE
  ) +
  scale_fill_manual(values = c("NCI" = COL_NCI,
                               "Unprotected" = COL_UNPROTECTED)) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title    = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 10, color = "grey40"),
    legend.position = "bottom",
    panel.grid = element_line(color = "grey90", linewidth = 0.3)
  ) +
  labs(
    title    = "Study Area — NCI Conservation Areas within AOI",
    subtitle = sprintf("AOI: %.0f km²  |  NCI zone: %.0f km² (%.1f%%)  |  Unprotected: %.0f km² (%.1f%%)",
                       aoi_area_km2,
                       nci_area_km2, nci_area_km2 / aoi_area_km2 * 100,
                       unprotected_area_km2,
                       unprotected_area_km2 / aoi_area_km2 * 100),
    caption = "Green = NCI conservation areas  |  Tan = Unprotected  |  WDPA areas masked"
  ) #+
  # annotation_north_arrow(
  #   location = "tr", which_north = "true",
  #   pad_x = unit(0.1, "in"), pad_y = unit(0.1, "in"),
  #   style = ggspatial::north_arrow_fancy_orienteering(
  #     fill = c("grey40", "white"), line_col = "grey20")
  # )

# Handle missing ggspatial gracefully
fig1 <- tryCatch({
  library(ggspatial)
  fig1
}, error = function(e) {
  # Remove north arrow annotation if ggspatial not available
  ggplot() +
    geom_sf(data = aoi_wgs,
            fill = COL_UNPROTECTED, color = NA, alpha = 0.3) +
    geom_sf(data = zone_unprotected_sf,
            fill = COL_UNPROTECTED, color = NA, alpha = 0.7) +
    geom_sf(data = nci_aoi_wgs,
            fill = COL_NCI, color = "white", linewidth = 0.2, alpha = 0.85) +
    geom_sf(data = aoi_wgs,
            fill = NA, color = COL_AOI, linewidth = 0.6) +
    geom_sf_text(
      data = nci_aoi_wgs |> filter(area_km2_clipped > 100),
      aes(label = str_wrap(nombre_1, 15)),
      size = 2.2, color = "white", fontface = "bold",
      check_overlap = TRUE
    ) +
    theme_minimal(base_size = 11) +
    theme(
      plot.title    = element_text(face = "bold", size = 13),
      plot.subtitle = element_text(size = 10, color = "grey40"),
      panel.grid    = element_line(color = "grey90", linewidth = 0.3)
    ) +
    labs(
      title    = "Study Area — NCI Conservation Areas within AOI",
      subtitle = sprintf(
        "AOI: %.0f km²  |  NCI: %.0f km² (%.1f%%)  |  Unprotected: %.0f km² (%.1f%%)",
        aoi_area_km2, nci_area_km2, nci_area_km2 / aoi_area_km2 * 100,
        unprotected_area_km2, unprotected_area_km2 / aoi_area_km2 * 100),
      caption = "Green = NCI conservation areas  |  Tan = Unprotected  |  WDPA areas masked"
    )
})

ggsave(file.path(OUTPUT_DIR, "fig1_zone_map.png"),
       fig1, width = 9, height = 8, dpi = 150, bg = "white")
cat(sprintf("  ✓ %s\n", file.path(OUTPUT_DIR, "fig1_zone_map.png")))

# ── Figure 2: Zone area composition bar chart ────────────────────────────────

fig2_data <- tibble(
  zone  = c("NCI zone", "Unprotected"),
  km2   = c(nci_area_km2, unprotected_area_km2),
  label = sprintf("%.0f km²\n(%.1f%%)",
                  c(nci_area_km2, unprotected_area_km2),
                  c(nci_area_km2, unprotected_area_km2) / aoi_area_km2 * 100)
) |>
  mutate(zone = factor(zone, levels = c("NCI zone", "Unprotected")))

fig2 <- ggplot(fig2_data, aes(x = zone, y = km2, fill = zone)) +
  geom_col(width = 0.55, show.legend = FALSE) +
  geom_text(aes(label = label), vjust = -0.4, size = 4, lineheight = 0.9) +
  scale_fill_manual(values = c("NCI zone" = COL_NCI,
                               "Unprotected" = COL_UNPROTECTED)) +
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.18))
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title      = element_text(face = "bold", size = 13),
    plot.subtitle   = element_text(size = 10, color = "grey40"),
    panel.grid.major.x = element_blank(),
    axis.title.x    = element_blank()
  ) +
  labs(
    title    = "Zone Area Composition within AOI",
    subtitle = sprintf("Total AOI: %s km²  |  WDPA masked: %.0f km²",
                       format(round(aoi_area_km2), big.mark = ","),
                       wdpa_only_area_km2),
    y = "Area (km²)"
  )

ggsave(file.path(OUTPUT_DIR, "fig2_zone_composition.png"),
       fig2, width = 6, height = 5, dpi = 150, bg = "white")
cat(sprintf("  ✓ %s\n", file.path(OUTPUT_DIR, "fig2_zone_composition.png")))

# ── Figure 3: NCI size histogram ─────────────────────────────────────────────

fig3 <- ggplot(nci_aoi |> st_drop_geometry(),
               aes(x = area_km2_clipped)) +
  geom_histogram(fill = COL_NCI, color = "white",
                 bins = 20, alpha = 0.85) +
  geom_vline(xintercept = median(nci_aoi$area_km2_clipped),
             linetype = "dashed", color = "grey30", linewidth = 0.8) +
  annotate("text",
           x = median(nci_aoi$area_km2_clipped) * 1.08,
           y = Inf, vjust = 1.5, hjust = 0,
           label = sprintf("Median\n%.1f km²",
                           median(nci_aoi$area_km2_clipped)),
           size = 3.5, color = "grey30") +
  scale_x_log10(labels = scales::comma) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title    = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 10, color = "grey40"),
    panel.grid.minor = element_blank()
  ) +
  labs(
    title    = "NCI Area Size Distribution (within AOI)",
    subtitle = sprintf("%d areas  |  Range: %.1f – %.0f km²  |  Log scale",
                       nrow(nci_aoi),
                       min(nci_aoi$area_km2_clipped),
                       max(nci_aoi$area_km2_clipped)),
    x = "Area (km², log scale)",
    y = "Number of NCI areas"
  )

ggsave(file.path(OUTPUT_DIR, "fig3_nci_size_histogram.png"),
       fig3, width = 7, height = 5, dpi = 150, bg = "white")
cat(sprintf("  ✓ %s\n", file.path(OUTPUT_DIR, "fig3_nci_size_histogram.png")))

# ── Figure 4: NCI size dot plot (all areas ranked by size) ───────────────────

nci_dotplot_dat <- nci_aoi |>
  st_drop_geometry() |>
  arrange(area_km2_clipped) |>
  mutate(
    rank = row_number(),
    # Shorten names for display
    label = str_trunc(nombre_1, 28, "right"),
    size_class = case_when(
      area_km2_clipped <  1    ~ "< 1 km²",
      area_km2_clipped <  100  ~ "1 – 100 km²",
      area_km2_clipped <  1000 ~ "100 – 1000 km²",
      TRUE                     ~ "> 1000 km²"
    ),
    size_class = factor(size_class,
                        levels = c("< 1 km²", "1 – 100 km²",
                                   "100 – 1000 km²", "> 1000 km²"))
  )

fig4 <- ggplot(nci_dotplot_dat,
               aes(x = area_km2_clipped, y = reorder(label, area_km2_clipped),
                   color = size_class)) +
  geom_segment(aes(xend = 0, yend = reorder(label, area_km2_clipped)),
               color = "grey85", linewidth = 0.4) +
  geom_point(size = 2.5) +
  scale_x_log10(labels = scales::comma) +
  scale_color_manual(values = c(
    "< 1 km²"        = "#d9534f",
    "1 – 100 km²"    = "#f0ad4e",
    "100 – 1000 km²" = "#5cb85c",
    "> 1000 km²"     = "#2d8a4e"
  )) +
  theme_minimal(base_size = 9) +
  theme(
    plot.title      = element_text(face = "bold", size = 12),
    plot.subtitle   = element_text(size = 9, color = "grey40"),
    axis.text.y     = element_text(size = 7),
    panel.grid.major.y = element_line(color = "grey93"),
    panel.grid.minor   = element_blank(),
    legend.position = "bottom",
    legend.title    = element_text(size = 9)
  ) +
  labs(
    title    = "NCI Areas within AOI — Ranked by Size",
    subtitle = "Log scale  |  Color indicates size class",
    x        = "Area within AOI (km², log scale)",
    y        = NULL,
    color    = "Size class"
  )

ggsave(file.path(OUTPUT_DIR, "fig4_nci_size_dotplot.png"),
       fig4, width = 8, height = 10, dpi = 150, bg = "white")
cat(sprintf("  ✓ %s\n", file.path(OUTPUT_DIR, "fig4_nci_size_dotplot.png")))

# ─────────────────────────────────────────────────────────────────────────────
# 9. FINAL SUMMARY
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  SCRIPT 1 COMPLETE — BLOCK A DIAGNOSIS\n")
cat("================================================================\n\n")

cat(sprintf("  AOI:              %.0f km²\n", aoi_area_km2))
cat(sprintf("  NCI zone:         %.0f km² (%.1f%%)\n",
            nci_area_km2, nci_area_km2 / aoi_area_km2 * 100))
cat(sprintf("  Unprotected:      %.0f km² (%.1f%%)\n",
            unprotected_area_km2, unprotected_area_km2 / aoi_area_km2 * 100))
cat(sprintf("  WDPA (masked):    %.0f km² (%.1f%%)\n",
            wdpa_only_area_km2, wdpa_only_area_km2 / aoi_area_km2 * 100))
cat(sprintf("  NCI areas:        %d (%.1f – %.0f km²)\n",
            nrow(nci_aoi),
            min(nci_aoi$area_km2_clipped),
            max(nci_aoi$area_km2_clipped)))

cat("\nFiles created:\n")
cat(sprintf("  %s\n", file.path(OUTPUT_DIR, "zone_areas.csv")))
cat(sprintf("  %s\n", file.path(OUTPUT_DIR, "nci_areas.csv")))
cat(sprintf("  %s\n", file.path(OUTPUT_DIR, "fig1_zone_map.png")))
cat(sprintf("  %s\n", file.path(OUTPUT_DIR, "fig2_zone_composition.png")))
cat(sprintf("  %s\n", file.path(OUTPUT_DIR, "fig3_nci_size_histogram.png")))
cat(sprintf("  %s\n", file.path(OUTPUT_DIR, "fig4_nci_size_dotplot.png")))

cat("\nNEXT: Review outputs. Then confirm to proceed with Script 2 (sampling).\n")



# ============================================================================
# ZONE MAP v3 — Coloured legend + area list on right side
# WDPA restricted to state-managed national parks (IUCN Cat Ib/II/IV)
# ============================================================================
library(tidyverse)
library(sf)
library(janitor)
library(stringi)
library(ggrepel)
library(patchwork)
sf::sf_use_s2(FALSE)
NCI_SHP  <- "Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp"
WDPA_SHP <- "Data/Protected_Areas/WDPA/WDPA_MCEPB.shp"
AOI_SHP  <- "Data/Protected_Areas/Programas/Supermosaicos/PA_AOI_threat.shp"
EA_CRS   <- "+proj=aea +lat_1=-5 +lat_2=2 +lat_0=-1.5 +lon_0=-78 +datum=WGS84"
COL_NCI    <- "#2d8a4e"
COL_WDPA   <- "#4a7dc4"
COL_UNPROT <- "#c8a96e"
COL_AOI    <- "#333333"
# ── Load and prepare layers ──────────────────────────────────────────────────
aoi <- st_read(AOI_SHP, quiet = TRUE) |>
  st_zm(drop = TRUE) |> st_make_valid() |>
  st_transform(EA_CRS) |>
  st_union() |> st_make_valid() |> st_sf(geometry = _)
nci_full <- st_read(NCI_SHP, quiet = TRUE) |>
  clean_names() |> st_zm(drop = TRUE) |> st_make_valid() |>
  st_transform(EA_CRS) |>
  mutate(nombre_1 = stri_trans_general(nombre_1, "Latin-ASCII") |> trimws())
nci_aoi <- suppressWarnings(st_intersection(nci_full, aoi)) |>
  st_make_valid() |>
  filter(!st_is_empty(geometry)) |>
  mutate(area_km2_clipped = as.numeric(st_area(geometry)) / 1e6)
nci_union <- st_union(nci_aoi) |> st_make_valid()

# WDPA — load WITHOUT clean_names to preserve DESIG_TYPE, IUCN_CAT columns
wdpa_raw <- st_read(WDPA_SHP, quiet = TRUE) |>
  st_zm(drop = TRUE) |> st_make_valid() |>
  st_transform(EA_CRS)
wdpa_aoi <- suppressWarnings(st_intersection(wdpa_raw, aoi)) |>
  st_make_valid() |>
  filter(!st_is_empty(geometry)) |>
  mutate(area_km2_clip = as.numeric(st_area(geometry)) / 1e6)

# Filter to strict state-managed areas only (Cat Ib/II/IV, national designation)
wdpa_strict <- wdpa_aoi |>
  filter(DESIG_TYPE == "National",
         IUCN_CAT %in% c("Ia", "Ib", "II", "III", "IV"))

cat(sprintf("WDPA: %d total polygons -> %d strict national (Cat Ib/II/IV)\n",
            nrow(wdpa_aoi), nrow(wdpa_strict)))

# WDPA zone = strict only, minus NCI overlap
wdpa_zone <- tryCatch(
  st_difference(st_union(wdpa_strict) |> st_make_valid(), nci_union) |>
    st_make_valid(),
  error = function(e) st_union(wdpa_strict) |> st_make_valid()
)
wdpa_zone_sf <- st_sf(zone = "WDPA", geometry = st_geometry(wdpa_zone)) |>
  st_set_crs(st_crs(aoi))

# Unprotected = AOI - NCI - all WDPA (including community, for land accounting)
all_wdpa_union <- st_union(wdpa_aoi) |> st_make_valid()
all_protected <- st_union(nci_union, all_wdpa_union) |> st_make_valid()
unprot_zone <- st_difference(aoi, all_protected) |> st_make_valid()
unprot_sf <- st_sf(zone = "Unprotected", geometry = st_geometry(unprot_zone)) |>
  st_set_crs(st_crs(aoi))

aoi_wgs     <- st_transform(aoi, 4326)
nci_aoi_wgs <- st_transform(nci_aoi, 4326)
wdpa_wgs    <- st_transform(wdpa_zone_sf, 4326)
unprot_wgs  <- st_transform(unprot_sf, 4326)
aoi_area    <- as.numeric(st_area(aoi)) / 1e6
nci_area    <- as.numeric(st_area(nci_union)) / 1e6
wdpa_area   <- as.numeric(st_area(wdpa_zone)) / 1e6
unprot_area <- as.numeric(st_area(unprot_zone)) / 1e6
# ── Prepare labels ───────────────────────────────────────────────────────────
nci_labels <- nci_aoi_wgs |>
  filter(area_km2_clipped > 200) |>
  arrange(desc(area_km2_clipped)) |>
  mutate(zone_type = "NCI", area_name = nombre_1,
         area_km2 = round(area_km2_clipped, 0))

# WDPA labels — from strict areas only, using NAME column
wdpa_labels <- wdpa_strict |>
  filter(area_km2_clip > 50) |>
  arrange(desc(area_km2_clip)) |>
  st_transform(4326) |>
  mutate(zone_type = "WDPA",
         area_name = NAME,
         area_km2 = round(area_km2_clip, 0))

all_labels <- bind_rows(
  nci_labels  |> select(zone_type, area_name, area_km2, geometry),
  wdpa_labels |> select(zone_type, area_name, area_km2, geometry)
) |>
  mutate(map_id = seq_len(n()), map_label = as.character(map_id),
         centroid = st_centroid(geometry),
         x = st_coordinates(centroid)[, 1],
         y = st_coordinates(centroid)[, 2])
label_coords <- all_labels |> st_drop_geometry()
# ── Build the MAP panel (left) ───────────────────────────────────────────────
fig_map <- ggplot() +
  geom_sf(data = unprot_wgs, fill = COL_UNPROT, color = NA, alpha = 0.7) +
  geom_sf(data = wdpa_wgs, fill = COL_WDPA, color = "white",
          linewidth = 0.15, alpha = 0.75) +
  geom_sf(data = nci_aoi_wgs, fill = COL_NCI, color = "white",
          linewidth = 0.2, alpha = 0.85) +
  geom_sf(data = aoi_wgs, fill = NA, color = COL_AOI, linewidth = 0.6) +
  geom_point(data = label_coords, aes(x = x, y = y),
             shape = 21, size = 2.5, fill = "white",
             color = "#333333", stroke = 0.6) +
  geom_label_repel(
    data = label_coords, aes(x = x, y = y, label = map_label),
    size = 2.8, fontface = "bold", color = "#1a1a2e", fill = "white",
    label.size = 0.3, label.padding = unit(0.15, "lines"),
    box.padding = unit(0.4, "lines"), point.padding = unit(0.25, "lines"),
    segment.color = "#333333", segment.size = 0.4,
    min.segment.length = 0.2, max.overlaps = 30, force = 2, seed = 42
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title    = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 8.5, color = "grey40"),
    panel.grid    = element_line(color = "grey90", linewidth = 0.3),
    axis.title    = element_blank(),
    plot.margin   = margin(t = 5, r = 2, b = 5, l = 5)
  ) +
  labs(
    title = "Study Area \u2014 NCI, WDPA (State-Managed), and Unprotected Land",
    subtitle = sprintf("AOI: %.0f km\u00b2", aoi_area)
  )
# ── Build the LEGEND panel (right side) ──────────────────────────────────────
nci_items  <- label_coords |> filter(zone_type == "NCI") |> arrange(map_id)
wdpa_items <- label_coords |> filter(zone_type == "WDPA") |> arrange(map_id)
n_nci  <- nrow(nci_items)
n_wdpa <- nrow(wdpa_items)
total_lines <- 1 + n_nci + 2 + n_wdpa + 2 + 1 + 2
y_max <- total_lines + 2
legend_panel <- ggplot() +
  xlim(0, 10) + ylim(0, y_max) +
  theme_void() +
  theme(plot.margin = margin(t = 30, r = 10, b = 10, l = 5))
y_pos <- y_max - 1
# ── NCI header ──
legend_panel <- legend_panel +
  annotate("rect", xmin = 0.1, xmax = 0.55, ymin = y_pos - 0.2, ymax = y_pos + 0.2,
           fill = COL_NCI) +
  annotate("text", x = 0.75, y = y_pos, hjust = 0, vjust = 0.5,
           label = sprintf("NCI conservation areas (%.0f km\u00b2, %.1f%%)",
                           nci_area, nci_area / aoi_area * 100),
           size = 3.2, fontface = "bold", color = "#1a1a2e")
for (i in seq_len(n_nci)) {
  y_pos <- y_pos - 0.75
  entry <- sprintf("[%d]  %s  (%d km\u00b2)",
                   nci_items$map_id[i], nci_items$area_name[i], nci_items$area_km2[i])
  legend_panel <- legend_panel +
    annotate("text", x = 0.4, y = y_pos, hjust = 0, vjust = 0.5,
             label = entry, size = 2.4, color = "grey30")
}
# ── WDPA header ──
y_pos <- y_pos - 1.2
legend_panel <- legend_panel +
  annotate("rect", xmin = 0.1, xmax = 0.55, ymin = y_pos - 0.2, ymax = y_pos + 0.2,
           fill = COL_WDPA) +
  annotate("text", x = 0.75, y = y_pos, hjust = 0, vjust = 0.5,
           label = sprintf("WDPA state-managed, Cat Ib/II/IV (%.0f km\u00b2, %.1f%%)",
                           wdpa_area, wdpa_area / aoi_area * 100),
           size = 3.2, fontface = "bold", color = "#1a1a2e")
for (i in seq_len(n_wdpa)) {
  y_pos <- y_pos - 0.75
  entry <- sprintf("[%d]  %s  (%d km\u00b2)",
                   wdpa_items$map_id[i], wdpa_items$area_name[i], wdpa_items$area_km2[i])
  legend_panel <- legend_panel +
    annotate("text", x = 0.4, y = y_pos, hjust = 0, vjust = 0.5,
             label = entry, size = 2.4, color = "grey30")
}
# ── Unprotected header ──
y_pos <- y_pos - 1.2
legend_panel <- legend_panel +
  annotate("rect", xmin = 0.1, xmax = 0.55, ymin = y_pos - 0.2, ymax = y_pos + 0.2,
           fill = COL_UNPROT) +
  annotate("text", x = 0.75, y = y_pos, hjust = 0, vjust = 0.5,
           label = sprintf("Unprotected (%.0f km\u00b2, %.1f%%)",
                           unprot_area, unprot_area / aoi_area * 100),
           size = 3.2, fontface = "bold", color = "#1a1a2e")
# ── Footnote ──
y_pos <- y_pos - 1.2
legend_panel <- legend_panel +
  annotate("text", x = 0.1, y = y_pos, hjust = 0, vjust = 0.5,
           label = "NCI takes priority over WDPA where boundaries overlap.\nCommunity-managed WDPA areas (Cat VI) excluded.",
           size = 2.2, color = "grey50", fontface = "italic", lineheight = 1.2)
# ── Combine map + legend ─────────────────────────────────────────────────────
fig_combined <- fig_map + legend_panel +
  plot_layout(widths = c(3, 2))
ggsave("Output/Threat_Analysis_v2/Diagnosis/fig1_zone_map_v3.png",
       fig_combined, width = 14, height = 9, dpi = 200, bg = "white")
cat("\u2713 fig1_zone_map_v2.png saved\n")