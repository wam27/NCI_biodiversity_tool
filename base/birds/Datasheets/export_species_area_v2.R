# =============================================================================
# export_species_area_v2.R
# NCI Bird Conservation — Long-Format Species × Area Export
# =============================================================================
# PURPOSE:
#   Produces two Excel workbooks (Ranges + Occurrences).
#   Each workbook has TWO sheets:
#     - "Species x Area" : flat long-format table — one row per species per
#                          area, with ALL species attributes and area metrics
#                          joined in. No VLOOKUP needed.
#     - "Metadata"       : column descriptions, sources, and methods notes.
#
# CHANGES FROM v1:
#   - Parquet: v2 → v3 for ranges
#   - cri/TII replaced with wege (WEGE index, Farooq et al. 2020)
#   - Endemic definition: single-country (IUCN ranges) or eBird national lists
#   - Added: n_endemic_ebird, is_endemic_ebird, n_full_migrant,
#     n_altitudinal_migrant, n_nomadic, n_range_restricted, n_small_range
#   - Removed WDPA and KBA from export (excluded per user request)
#   - 4 sheets → 2 sheets: flat join eliminates need for lookup sheets
# =============================================================================

library(arrow)
library(dplyr)
library(tidyr)
library(openxlsx)

OUTPUT_DIR <- "Output"
if (!dir.exists(OUTPUT_DIR)) dir.create(OUTPUT_DIR)

message("Loading data files...")

metrics      <- arrow::read_parquet(
  "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473_v3.parquet"
)
spp_slim     <- arrow::read_parquet(
  "Data/Lists/List of Birds/spp_slim.parquet"
)
occ_metrics  <- arrow::read_parquet(
  "Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_AOI_v2.parquet"
)
occ_spp_slim <- arrow::read_parquet(
  "Data/Occurrences/eBird/eBird_AOI/occ_spp_slim.parquet"
)

message("Data loaded.")

# =============================================================================
# CONFIGURATION
# =============================================================================

EXPORT_LAYERS <- c("country", "pa", "programs", "potenciales")

LAYER_LABELS <- c(
  country     = "Country",
  pa          = "Protected Area (NCI)",
  programs    = "NCI Program Area",
  potenciales = "Projected 2030 Area"
)

# ── Column labels for the flat Species x Area sheet ──────────────────────────
# Ranges: all columns including range-specific metrics
FLAT_COL_LABELS_R <- c(
  area_code             = "Area Code",
  norm_name             = "Area Name",
  layer_label           = "Layer Type",
  pais                  = "Country",
  area_sqkm             = "Area (km\u00B2)",
  # Species attributes
  sci_name              = "Scientific Name",
  comm_name             = "Common Name",
  order                 = "Order",
  family                = "Family",
  family_english_name   = "Family (English)",
  category              = "IUCN Category",
  iucn_group            = "Threat Status",
  endemic               = "IUCN Country Endemic",
  is_endemic_ebird      = "eBird Country Endemic",
  migration             = "Migration Type",
  is_boreal             = "Boreal Migrant",
  population_trend      = "Population Trend",
  range_area_km2        = "Global Range (km\u00B2)",
  # Area metrics
  richness              = "Total Species",
  richness_per_km2      = "Species / km\u00B2",
  biodiv_surplus_std    = "Conservation Value",
  n_threatened          = "Threatened Species",
  pct_threatened        = "% Threatened",
  wege                  = "WEGE",
  n_endemic             = "Endemic Species (IUCN)",
  n_endemic_ebird       = "Endemic Species (eBird)",
  range_rarity          = "Range Rarity",
  n_range_restricted    = "Range-Restricted (<50k km\u00B2)",
  n_small_range         = "Small-Range (<100k km\u00B2)",
  n_migratory           = "Migratory Species",
  n_full_migrant        = "Full Migrants",
  n_altitudinal_migrant = "Altitudinal Migrants",
  n_nomadic             = "Nomadic",
  n_boreal              = "Boreal Migrants",
  n_decreasing          = "Decreasing Species",
  n_stable              = "Stable Species",
  n_increasing          = "Increasing Species"
)

# Occurrences: same but without range-specific columns
OCC_EXCLUDE <- c("range_area_km2", "wege", "range_rarity",
                 "n_range_restricted", "n_small_range")
FLAT_COL_LABELS_O <- FLAT_COL_LABELS_R[
  !names(FLAT_COL_LABELS_R) %in% OCC_EXCLUDE]

# ── Metadata rows ─────────────────────────────────────────────────────────────
METADATA_ROWS <- list(
  list(Column = "Area Code",
       Sheet = "Species x Area",
       Description = "Unique identifier for each geographic area (e.g. PA_0042). Consistent across all NCI datasets."),
  list(Column = "Area Name",
       Sheet = "Species x Area",
       Description = "Official or common name of the geographic area."),
  list(Column = "Layer Type",
       Sheet = "Species x Area",
       Description = "Type of geographic boundary: Country, Protected Area (NCI), NCI Program Area, or Projected 2030 Area."),
  list(Column = "Country",
       Sheet = "Species x Area",
       Description = "Country where the area is located (Mexico, Colombia, Ecuador, Peru, or Bolivia)."),
  list(Column = "Area (km\u00B2)",
       Sheet = "Species x Area",
       Description = "Total area of the geographic unit in square kilometres."),
  list(Column = "Scientific Name",
       Sheet = "Species x Area",
       Description = "Species scientific name following BirdLife International taxonomy (ranges) or Clements/eBird taxonomy (occurrences)."),
  list(Column = "Common Name",
       Sheet = "Species x Area",
       Description = "Species English common name."),
  list(Column = "Order",
       Sheet = "Species x Area",
       Description = "Bird order (e.g. Passeriformes, Piciformes)."),
  list(Column = "Family",
       Sheet = "Species x Area",
       Description = "Bird family scientific name (e.g. Thraupidae, Trochilidae)."),
  list(Column = "Family (English)",
       Sheet = "Species x Area",
       Description = "English vernacular name of the bird family (e.g. Tanagers, Hummingbirds)."),
  list(Column = "IUCN Category",
       Sheet = "Species x Area",
       Description = "IUCN Red List category: CR = Critically Endangered, EN = Endangered, VU = Vulnerable, NT = Near Threatened, LC = Least Concern, DD = Data Deficient."),
  list(Column = "Threat Status",
       Sheet = "Species x Area",
       Description = "Simplified threat grouping: Threatened (CR+EN+VU), Near Threatened, Least Concern, Data Deficient, or Unknown."),
  list(Column = "IUCN Country Endemic",
       Sheet = "Species x Area",
       Description = "Yes if the species entire breeding range falls within a single NCI country, per IUCN Red List range assessments. Species endemic to non-NCI countries (e.g. Brazil, Argentina) are excluded. Source: rredlist R package."),
  list(Column = "eBird Country Endemic",
       Sheet = "Species x Area",
       Description = "Yes if the species is flagged as endemic (Endemico) in official national checklists for one of the five NCI countries, sourced from eBird/Avibase national lists. More authoritative than IUCN for country-level endemism but subject to sampling gaps."),
  list(Column = "Migration Type",
       Sheet = "Species x Area",
       Description = "Species movement strategy per BirdBase/HBW: Resident, Full Migrant (long-distance seasonal), Altitudinal Migrant (elevation-based), or Nomadic (irregular resource-driven)."),
  list(Column = "Boreal Migrant",
       Sheet = "Species x Area",
       Description = "Yes if the species is a Nearctic-Neotropical boreal migrant: breeds in North America and migrates to the Neotropics. Identified using BirdBase realm codes (Nearctic affiliation), migration status (long-distance), and absence of resident populations."),
  list(Column = "Population Trend",
       Sheet = "Species x Area",
       Description = "Global population trend per BirdLife International: Increasing, Stable, Decreasing, or Unknown."),
  list(Column = "Global Range (km\u00B2)",
       Sheet = "Species x Area",
       Description = "Total area of the species global breeding range in square kilometres (HBW-BirdLife International, BOTW 2025). Ranges only — not available for occurrences."),
  list(Column = "Total Species",
       Sheet = "Species x Area",
       Description = "Total number of unique bird species in this area (same value repeated for all species rows of the same area)."),
  list(Column = "Species / km\u00B2",
       Sheet = "Species x Area",
       Description = "Species richness divided by area size. Repeated per area."),
  list(Column = "Conservation Value",
       Sheet = "Species x Area",
       Description = "Z-score of species richness relative to the expected richness from a species-area relationship (SAR) model fitted per spatial layer. Positive = more species than expected; negative = fewer. Repeated per area."),
  list(Column = "Threatened Species",
       Sheet = "Species x Area",
       Description = "Count of CR + EN + VU species in this area. Repeated per area."),
  list(Column = "% Threatened",
       Sheet = "Species x Area",
       Description = "Percentage of the total species community that is threatened (CR+EN+VU). Repeated per area."),
  list(Column = "WEGE",
       Sheet = "Species x Area",
       Description = "Weighted Endemism and Global Endangerment (Farooq et al. 2020, Diversity and Distributions 26:1456-1466). Sums sqrt(range_fraction x extinction_probability) across threatened species. Higher = higher conservation priority. Ranges only."),
  list(Column = "Endemic Species (IUCN)",
       Sheet = "Species x Area",
       Description = "Count of IUCN-defined country endemics in this area. Repeated per area."),
  list(Column = "Endemic Species (eBird)",
       Sheet = "Species x Area",
       Description = "Count of eBird-checklist-defined country endemics in this area. Repeated per area."),
  list(Column = "Range Rarity",
       Sheet = "Species x Area",
       Description = "Sum of 1/range_area across all species (Williams et al. 1996). High values indicate areas with many range-restricted species. Ranges only."),
  list(Column = "Range-Restricted (<50k km\u00B2)",
       Sheet = "Species x Area",
       Description = "Count of species with global range below 50,000 km2 (BirdLife Endemic Bird Area threshold). Ranges only."),
  list(Column = "Small-Range (<100k km\u00B2)",
       Sheet = "Species x Area",
       Description = "Count of species with global range below 100,000 km2. Ranges only."),
  list(Column = "Migratory Species",
       Sheet = "Species x Area",
       Description = "Count of Full Migrant + Altitudinal Migrant + Nomadic species in this area."),
  list(Column = "Full Migrants",
       Sheet = "Species x Area",
       Description = "Count of species classified as Full Migrant (long-distance seasonal migration)."),
  list(Column = "Altitudinal Migrants",
       Sheet = "Species x Area",
       Description = "Count of species undertaking regular elevational movements (critical for Andean conservation)."),
  list(Column = "Nomadic",
       Sheet = "Species x Area",
       Description = "Count of species with irregular, resource-driven movements."),
  list(Column = "Boreal Migrants",
       Sheet = "Species x Area",
       Description = "Count of Nearctic-Neotropical boreal migrants in this area."),
  list(Column = "Decreasing Species",
       Sheet = "Species x Area",
       Description = "Count of species with a globally decreasing population trend."),
  list(Column = "Stable Species",
       Sheet = "Species x Area",
       Description = "Count of species with a globally stable population trend."),
  list(Column = "Increasing Species",
       Sheet = "Species x Area",
       Description = "Count of species with a globally increasing population trend.")
)

# =============================================================================
# HELPERS (preserved from v1)
# =============================================================================

clean_for_excel <- function(df) {
  df <- as.data.frame(df)
  for (col in names(df)) {
    x <- df[[col]]
    if (is.factor(x)) {
      df[[col]] <- as.character(x)
    } else if (is.list(x)) {
      df[[col]] <- sapply(x, function(v) {
        if (is.null(v) || length(v) == 0) return(NA_character_)
        paste(v, collapse = "; ")
      })
    } else if (!is.numeric(x) && !is.integer(x) &&
               !is.logical(x) && !is.character(x)) {
      df[[col]] <- as.character(x)
    }
  }
  df
}

sanitise_text <- function(df) {
  df <- as.data.frame(df)
  for (col in names(df)) {
    if (is.character(df[[col]])) {
      x <- df[[col]]
      x <- enc2utf8(x)
      x <- iconv(x, from = "UTF-8", to = "UTF-8", sub = "")
      ctrl_pattern <- paste0("[", rawToChar(as.raw(c(1:8, 11, 12, 14:31, 127))), "]")
      x <- gsub(ctrl_pattern, "", x, perl = TRUE)
      x <- gsub("[\u00A0\u2028\u2029\uFEFF\u200B-\u200F]", " ", x, perl = TRUE)
      x <- gsub("[\r\n\t]", " ", x)
      x <- gsub("\\s+", " ", x)
      x <- trimws(x)
      x[x == ""] <- NA_character_
      df[[col]] <- x
    }
  }
  df
}

# =============================================================================
# BUILD FLAT SPECIES x AREA TABLE
# One row per species per area, with species attributes and area metrics joined.
# =============================================================================

build_flat_long <- function(metrics_df, spp_df, col_labels,
                             include_wege = TRUE) {

  message("  Unnesting species lists per area...")
  t0 <- proc.time()

  # Step 1: expand spp_list → one row per species per area
  long <- metrics_df |>
    as.data.frame() |>
    dplyr::filter(layer %in% EXPORT_LAYERS) |>
    dplyr::select(area_code, norm_name, layer, pais, area_sqkm, spp_list,
                  # area metrics
                  richness, richness_per_km2, biodiv_surplus_std,
                  n_threatened, pct_threatened,
                  dplyr::any_of(c("wege")),
                  n_endemic, dplyr::any_of("n_endemic_ebird"),
                  dplyr::any_of("range_rarity"),
                  dplyr::any_of("n_range_restricted"),
                  dplyr::any_of("n_small_range"),
                  n_migratory, n_full_migrant, n_altitudinal_migrant,
                  n_nomadic, n_boreal,
                  n_decreasing, n_stable, n_increasing) |>
    dplyr::filter(!is.na(spp_list), nchar(trimws(spp_list)) > 0) |>
    dplyr::mutate(sci_name = strsplit(spp_list, "; ")) |>
    dplyr::select(-spp_list) |>
    tidyr::unnest(sci_name) |>
    dplyr::mutate(sci_name = trimws(sci_name)) |>
    dplyr::filter(nchar(sci_name) > 0) |>
    dplyr::mutate(
      layer_label = dplyr::recode(layer, !!!LAYER_LABELS, .default = layer)
    ) |>
    dplyr::select(-layer) |>
    dplyr::distinct()

  message(sprintf("  Unnested: %d rows in %.1fs", nrow(long),
                  (proc.time()-t0)["elapsed"]))

  # Step 2: join species attributes
  spp_attrs <- spp_df |>
    as.data.frame() |>
    dplyr::mutate(
      iucn_group = dplyr::case_when(
        category %in% c("CR","EN","VU") ~ "Threatened",
        category == "NT"                ~ "Near Threatened",
        category == "LC"                ~ "Least Concern",
        category == "DD"                ~ "Data Deficient",
        TRUE                            ~ "Unknown"
      ),
      endemic          = ifelse(is.na(endemic), "Unknown",
                                ifelse(endemic, "Yes", "No")),
      is_boreal        = ifelse(is.na(is_boreal), "Unknown",
                                ifelse(is_boreal, "Yes", "No")),
      dplyr::across(dplyr::any_of("is_endemic_ebird"),
                    ~ ifelse(is.na(.), "Unknown", ifelse(., "Yes", "No"))),
      dplyr::across(dplyr::any_of("range_area_km2"), ~ round(., 0))
    ) |>
    dplyr::select(dplyr::any_of(c("sci_name", "comm_name", "order",
                                   "family", "family_english_name",
                                   "category", "iucn_group", "endemic",
                                   "is_endemic_ebird", "migration",
                                   "is_boreal", "population_trend",
                                   "range_area_km2")))

  long <- long |>
    dplyr::left_join(spp_attrs, by = "sci_name")

  # Step 3: round numerics
  if ("richness_per_km2"   %in% names(long)) long$richness_per_km2   <- round(long$richness_per_km2,   4)
  if ("biodiv_surplus_std" %in% names(long)) long$biodiv_surplus_std <- round(long$biodiv_surplus_std, 3)
  if ("pct_threatened"     %in% names(long)) long$pct_threatened     <- round(long$pct_threatened,     2)
  if ("range_rarity"       %in% names(long)) long$range_rarity       <- round(long$range_rarity,       6)
  if ("wege"               %in% names(long)) {
    long$wege <- round(long$wege, 4)
    long$wege[!is.finite(long$wege)] <- NA_real_
  }
  for (col in names(long)) {
    if (is.numeric(long[[col]])) long[[col]][!is.finite(long[[col]])] <- NA_real_
  }

  # Step 4: select and rename to human labels
  existing <- intersect(names(col_labels), names(long))
  long <- long[, existing, drop = FALSE]
  rename_map <- col_labels[existing]
  long <- dplyr::rename(long, !!!setNames(names(rename_map), unname(rename_map)))

  # Step 5: sort
  long <- long |>
    dplyr::arrange(`Layer Type`, Country, `Area Code`, `Scientific Name`)

  message(sprintf("  Flat table: %d rows x %d cols", nrow(long), ncol(long)))
  long
}

# =============================================================================
# METADATA BUILDER
# =============================================================================

build_metadata <- function(col_names_present) {
  all_meta <- do.call(rbind, lapply(METADATA_ROWS,
                                    as.data.frame, stringsAsFactors = FALSE))
  all_meta[all_meta$Column %in% col_names_present, ]
}

# =============================================================================
# EXCEL WRITER — 2 sheets: "Species x Area" + "Metadata"
# =============================================================================

write_workbook <- function(flat_df, source_name, filepath) {

  fill_header <- "#1A2A4A"; fill_band1 <- "#EBF1F7"; fill_band2 <- "#FFFFFF"
  fill_meta   <- "#0F3460"; fill_warn  <- "#FFF3CD"
  font_white  <- "#FFFFFF"; font_grey  <- "#555555"; border_blue <- "#4FC3F7"

  wb <- createWorkbook()

  sty_title <- createStyle(
    fontName = "Arial", fontSize = 13, fontColour = font_white,
    fgFill = fill_header, halign = "left", valign = "center",
    textDecoration = "bold")
  sty_header <- createStyle(
    fontName = "Arial", fontSize = 10, fontColour = font_white,
    fgFill = fill_header, halign = "center", valign = "center",
    textDecoration = "bold", border = "Bottom",
    borderColour = border_blue, wrapText = TRUE)
  sty_band1 <- createStyle(fontName = "Arial", fontSize = 9,
                            fgFill = fill_band1, halign = "left")
  sty_band2 <- createStyle(fontName = "Arial", fontSize = 9,
                            fgFill = fill_band2, halign = "left")
  sty_num   <- createStyle(fontName = "Arial", fontSize = 9,
                            numFmt = "#,##0", halign = "right")
  sty_dec4  <- createStyle(fontName = "Arial", fontSize = 9,
                            numFmt = "0.0000", halign = "right")
  sty_dec2  <- createStyle(fontName = "Arial", fontSize = 9,
                            numFmt = "0.00", halign = "right")
  sty_pct   <- createStyle(fontName = "Arial", fontSize = 9,
                            numFmt = "0.0", halign = "right")
  sty_meta_head <- createStyle(
    fontName = "Arial", fontSize = 10, fontColour = font_white,
    fgFill = fill_meta, textDecoration = "bold",
    halign = "left", border = "Bottom", borderColour = border_blue)
  sty_meta_col  <- createStyle(fontName = "Arial", fontSize = 9,
                                fgFill = fill_band1, textDecoration = "bold")
  sty_meta_desc <- createStyle(fontName = "Arial", fontSize = 9,
                                fgFill = fill_band2, wrapText = TRUE)
  sty_note <- createStyle(
    fontName = "Arial", fontSize = 8, fontColour = font_grey,
    fgFill = fill_warn, textDecoration = "italic", wrapText = TRUE)

  # ── Sheet 1: Species x Area ─────────────────────────────────────────────────
  message("  Building Species x Area sheet (", nrow(flat_df), " rows)...")
  df <- clean_for_excel(flat_df) |> sanitise_text()

  addWorksheet(wb, "Species x Area", tabColour = border_blue, gridLines = FALSE)
  writeData(wb, "Species x Area",
            data.frame(x = paste0("NCI Bird Conservation  |  ", source_name,
                                  "  |  Species x Area")),
            startRow = 1, startCol = 1, colNames = FALSE)
  mergeCells(wb, "Species x Area", cols = 1:ncol(df), rows = 1)
  addStyle(wb, "Species x Area", sty_title, rows = 1, cols = 1:ncol(df))
  setRowHeights(wb, "Species x Area", rows = 1, heights = 24)

  writeData(wb, "Species x Area", df,
            startRow = 2, startCol = 1, colNames = TRUE,
            headerStyle = sty_header)
  addFilter(wb, "Species x Area", rows = 2, cols = 1:ncol(df))

  nrows <- nrow(df); ncols <- ncol(df); cn <- names(df)

  if (nrows <= 50000) {
    for (r in seq_len(nrows)) {
      sty <- if (r %% 2 == 1) sty_band1 else sty_band2
      addStyle(wb, "Species x Area", sty,
               rows = r + 2, cols = 1:ncols, gridExpand = TRUE)
    }
  } else {
    message("  (skipping row banding — ", nrows, " rows)")
  }

  # Number formatting
  int_cols  <- c("Total Species", "Threatened Species", "Endemic Species (IUCN)",
                 "Endemic Species (eBird)", "Migratory Species", "Full Migrants",
                 "Altitudinal Migrants", "Nomadic", "Boreal Migrants",
                 "Decreasing Species", "Stable Species", "Increasing Species",
                 "Range-Restricted (<50k km\u00B2)", "Small-Range (<100k km\u00B2)",
                 "Global Range (km\u00B2)", "Area (km\u00B2)")
  dec4_cols <- c("Species / km\u00B2", "Range Rarity", "WEGE", "Conservation Value")
  dec2_cols <- character(0)
  pct_cols  <- "% Threatened"

  apply_fmt <- function(cols, sty) {
    for (col in cols) {
      ci <- which(cn == col)
      if (length(ci))
        addStyle(wb, "Species x Area", sty,
                 rows = 3:(nrows + 2), cols = ci, gridExpand = TRUE)
    }
  }
  apply_fmt(int_cols,  sty_num)
  apply_fmt(dec4_cols, sty_dec4)
  apply_fmt(pct_cols,  sty_pct)

  freezePane(wb, "Species x Area", firstActiveRow = 3, firstActiveCol = 3)

  if (nrows <= 50000) {
    setColWidths(wb, "Species x Area", cols = 1:ncols, widths = "auto")
  } else {
    setColWidths(wb, "Species x Area", cols = 1:ncols, widths = 18)
  }
  for (ci in seq_len(ncols)) {
    if (cn[ci] %in% c("Area Name","Scientific Name","Common Name",
                       "Family (English)","Migration Type"))
      setColWidths(wb, "Species x Area", cols = ci, widths = 28)
  }
  setRowHeights(wb, "Species x Area", rows = 2, heights = 30)

  # ── Sheet 2: Metadata ────────────────────────────────────────────────────────
  message("  Building Metadata sheet...")
  meta_df <- build_metadata(names(flat_df))

  addWorksheet(wb, "Metadata", tabColour = "#27AE60", gridLines = FALSE)
  writeData(wb, "Metadata",
            data.frame(x = paste0("NCI Bird Conservation  |  ",
                                  source_name, "  |  Column Descriptions")),
            startRow = 1, startCol = 1, colNames = FALSE)
  mergeCells(wb, "Metadata", cols = 1:3, rows = 1)
  addStyle(wb, "Metadata", sty_title, rows = 1, cols = 1:3)
  setRowHeights(wb, "Metadata", rows = 1, heights = 24)

  note_row <- 2
  writeData(wb, "Metadata",
            data.frame(x = paste0(
              "Each row in 'Species x Area' represents one species in one ",
              "conservation area. Area metrics (Total Species, WEGE, etc.) ",
              "are repeated for every species row belonging to the same area. ",
              "Filter by 'Area Code' + 'IUCN Category' for targeted queries. ",
              "Filter by 'Boreal Migrant = Yes' to focus on Nearctic migrants."
            )),
            startRow = note_row, startCol = 1, colNames = FALSE)
  mergeCells(wb, "Metadata", cols = 1:3, rows = note_row)
  addStyle(wb, "Metadata", sty_note, rows = note_row, cols = 1:3)
  setRowHeights(wb, "Metadata", rows = note_row, heights = 50)

  # Data sources block
  src_row <- 3
  sources <- data.frame(
    Source = c("Species ranges", "Occurrence records", "Threat status",
               "Endemism (IUCN)", "Endemism (eBird)", "Boreal migrants",
               "WEGE index", "Area of Habitat"),
    Citation = c(
      "HBW-BirdLife International, BOTW 2025. Presence=1, Origin=1, Seasonal<=3.",
      "eBird (Cornell Lab of Ornithology), 2025. Approved records spatially intersected with NCI boundaries.",
      "IUCN Red List of Threatened Species, Version 2024-2. https://www.iucnredlist.org",
      "IUCN Red List range assessments. rredlist R package. Single-country breeding range only.",
      "Official national checklists via eBird/Avibase for Colombia, Ecuador, Peru, Bolivia, Mexico.",
      "BirdBase (Sekercioglu et al. 2025). Nearctic realm + long-distance migrant + no resident populations.",
      "Farooq et al. (2020). Diversity and Distributions 26(11):1456-1466. doi:10.1111/ddi.13148",
      "Huang et al. (2021) PLoS ONE 16(11):e0259299; Lumbierres et al. (2022) Scientific Data 9:749."
    )
  )
  writeData(wb, "Metadata", sources, startRow = src_row, startCol = 1,
            colNames = TRUE)
  addStyle(wb, "Metadata", sty_meta_head, rows = src_row, cols = 1:2)
  for (r in seq_len(nrow(sources))) {
    addStyle(wb, "Metadata", sty_meta_col,  rows = r + src_row, cols = 1)
    addStyle(wb, "Metadata", sty_meta_desc, rows = r + src_row, cols = 2)
  }

  # Column dictionary
  dict_row <- src_row + nrow(sources) + 2
  writeData(wb, "Metadata",
            data.frame(x = "COLUMN DICTIONARY"),
            startRow = dict_row, startCol = 1, colNames = FALSE)
  addStyle(wb, "Metadata", sty_meta_head, rows = dict_row, cols = 1:3)

  writeData(wb, "Metadata", meta_df,
            startRow = dict_row + 1, startCol = 1, colNames = TRUE)
  addStyle(wb, "Metadata", sty_meta_head,
           rows = dict_row + 1, cols = 1:ncol(meta_df))
  for (r in seq_len(nrow(meta_df))) {
    addStyle(wb, "Metadata", sty_meta_col,
             rows = r + dict_row + 1, cols = 1)
    addStyle(wb, "Metadata", sty_meta_desc,
             rows = r + dict_row + 1, cols = 2)
  }

  setColWidths(wb, "Metadata", cols = 1, widths = 36)
  setColWidths(wb, "Metadata", cols = 2, widths = 90)
  setRowHeights(wb, "Metadata",
                rows = (dict_row + 2):(nrow(meta_df) + dict_row + 1),
                heights = 40)
  freezePane(wb, "Metadata", firstActiveRow = dict_row + 2)

  message("  Saving: ", filepath)
  saveWorkbook(wb, filepath, overwrite = TRUE)
  size_mb <- round(file.info(filepath)$size / 1024^2, 1)
  message("  Done. File size: ", size_mb, " MB")
}

# =============================================================================
# BUILD AND EXPORT
# =============================================================================

message("\n[1/2] Building Ranges workbook...")
ranges_flat <- build_flat_long(metrics, spp_slim,
                                FLAT_COL_LABELS_R, include_wege = TRUE)
write_workbook(
  flat_df     = ranges_flat,
  source_name = "Species Ranges (HBW / BirdLife International)",
  filepath    = file.path(OUTPUT_DIR, "NCI_Bird_SpeciesByArea_Ranges_v2025.xlsx")
)

message("\n[2/2] Building Occurrences workbook...")
occ_flat <- build_flat_long(occ_metrics, occ_spp_slim,
                              FLAT_COL_LABELS_O, include_wege = FALSE)
write_workbook(
  flat_df     = occ_flat,
  source_name = "Occurrence Records (eBird)",
  filepath    = file.path(OUTPUT_DIR, "NCI_Bird_SpeciesByArea_Occurrences_v2025.xlsx")
)

message("\n=== EXPORT COMPLETE ===")
message("Files saved to: ", normalizePath(OUTPUT_DIR))
