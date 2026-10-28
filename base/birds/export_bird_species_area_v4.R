# =============================================================================
# export_bird_species_area_v4.R
#
# Produces two Excel workbooks from the bird master parquets:
#   NCI_Bird_SpeciesByArea_Ranges_v4_2026.xlsx
#   NCI_Bird_SpeciesByArea_Occurrences_v4_2026.xlsx
#
# WHAT CHANGED FROM v3:
#   - Programs layer now has 10 new areas (PRG_0001–PRG_0010) instead of
#     the old 14 (PRO_ codes).
#   - "Conservation Value" (biodiv_surplus) removed from both workbooks —
#     a z-score residual from a species-area regression, too opaque for
#     non-specialist readers. Range Rarity is kept (meaningful rank metric).
#   - All column-name bugs from v3 corrected (see notes in Sheet 1 and
#     Sheet 3 sections below).
#
# HOW TO RUN:
#   1. Open RStudio. In the Console: setwd("Z:/NCI_2026")
#   2. Source this script (Ctrl+Shift+S or click Source button)
#   3. Output files written to Data/Exports/
#
# PACKAGES NEEDED: install.packages(c("openxlsx", "arrow", "dplyr"))
# =============================================================================

library(openxlsx)
library(arrow)
library(dplyr)

# ── Paths ─────────────────────────────────────────────────────────────────────
if (!exists("PROJECT_DIR")) PROJECT_DIR <- "Z:/NCI_2026/"
setwd(PROJECT_DIR)

RANGES_PQ  <- "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473_v3.parquet"
OCC_PQ     <- "Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_AOI_v2.parquet"
SPP_SLIM   <- "Data/Lists/List of Birds/spp_slim.parquet"
OUT_DIR    <- "Data/Exports"
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

EXPORT_LAYERS <- c("country", "pa", "programs", "potenciales")

# ── Load data ─────────────────────────────────────────────────────────────────
cat("Reading parquets...\n")
rng <- as.data.frame(arrow::read_parquet(RANGES_PQ)) |>
  dplyr::filter(layer %in% EXPORT_LAYERS)
occ <- as.data.frame(arrow::read_parquet(OCC_PQ)) |>
  dplyr::filter(layer %in% EXPORT_LAYERS)
spp <- as.data.frame(arrow::read_parquet(SPP_SLIM))

cat(sprintf("  Ranges: %d areas | Occ: %d areas | Spp: %d species\n",
            nrow(rng), nrow(occ), nrow(spp)))
cat(sprintf("  spp_slim columns: %s\n", paste(names(spp), collapse = ", ")))

# Diagnostic: confirm the species list column and separator in the parquets
cat(sprintf("  Ranges  — spp_list column: %s\n",
            if ("spp_list" %in% names(rng)) "FOUND" else
              paste("NOT FOUND. Available list-like cols:",
                    paste(grep("list|spp|sci", names(rng), value = TRUE), collapse = ", "))))
cat(sprintf("  Ranges  — all columns: %s\n", paste(names(rng), collapse = ", ")))
cat(sprintf("  Occ     — all columns: %s\n", paste(names(occ), collapse = ", ")))

# ── Helpers ───────────────────────────────────────────────────────────────────
layer_label <- function(x) {
  dplyr::case_when(
    x == "country"     ~ "Country",
    x == "pa"          ~ "Protected Area (NCI)",
    x == "programs"    ~ "NCI Program Area",
    x == "potenciales" ~ "Projected 2030 Area",
    TRUE               ~ x
  )
}

hdr_style <- openxlsx::createStyle(
  fontColour = "#FFFFFF", fgFill = "#1B4332",
  textDecoration = "bold", halign = "center"
)
title_style <- openxlsx::createStyle(
  fontColour = "#1B4332", textDecoration = "bold", fontSize = 11
)
meta_key_style <- openxlsx::createStyle(
  textDecoration = "bold", fgFill = "#E8F5E9"
)

write_title <- function(wb, sheet, txt, n_cols) {
  df <- setNames(data.frame(matrix(c(txt, rep(NA, n_cols - 1)), nrow = 1)),
                 paste0("V", seq_len(n_cols)))
  openxlsx::writeData(wb, sheet, df, colNames = FALSE, startRow = 1)
  if (n_cols > 1) openxlsx::mergeCells(wb, sheet, cols = 1:n_cols, rows = 1)
  openxlsx::addStyle(wb, sheet, title_style, rows = 1, cols = 1, stack = TRUE)
}

# =============================================================================
# MAIN BUILD FUNCTION
# =============================================================================
build_workbook <- function(metrics_df, spp_db, data_source = "Ranges",
                           include_wege = TRUE) {

  is_ranges <- (data_source == "Ranges")
  src_label <- if (is_ranges) "Species Ranges (HBW / BirdLife International)"
               else "Occurrence Records (eBird)"

  wb <- openxlsx::createWorkbook()

  # ============================================================
  # SHEET 1: Species x Area
  # ============================================================
  # NOTE: The species list column in the parquet is "spp_list" (NOT
  # "sci_names_list" — that column is dropped by the pipeline before writing).
  # Species names are separated by "; " (semicolon + space), NOT commas.
  # ============================================================
  cat(sprintf("  [%s] Sheet 1: Species x Area...\n", data_source))

  sxa_rows <- lapply(seq_len(nrow(metrics_df)), function(i) {
    row  <- metrics_df[i, ]
    raw  <- row[["spp_list"]]          # correct column name
    svec <- if (!is.null(raw) && !is.na(raw) && nchar(trimws(raw)) > 0)
              trimws(strsplit(raw, ";")[[1]])  # separator is ";" (semicolon)
            else character(0)
    if (length(svec) == 0) return(NULL)
    data.frame(
      area_code  = row[["area_code"]],
      sci_name   = svec,
      layer_type = layer_label(row[["layer"]]),
      country    = row[["pais"]],
      stringsAsFactors = FALSE
    )
  })
  sxa <- dplyr::bind_rows(sxa_rows)
  names(sxa) <- c("Area Code", "Scientific Name", "Layer Type", "Country")

  openxlsx::addWorksheet(wb, "Species x Area")
  write_title(wb, "Species x Area",
              paste0("NCI Bird Conservation  |  ", src_label, "  |  Species x Area"), 4)
  openxlsx::writeData(wb, "Species x Area", sxa, startRow = 2, headerStyle = hdr_style)
  openxlsx::setColWidths(wb, "Species x Area", cols = 1:4,
                         widths = c(12, 32, 24, 14))
  openxlsx::freezePane(wb, "Species x Area", firstActiveRow = 3)

  cat(sprintf("    %s rows written\n", format(nrow(sxa), big.mark = ",")))

  # ============================================================
  # SHEET 2: Species List
  # ============================================================
  cat(sprintf("  [%s] Sheet 2: Species List...\n", data_source))

  all_spp <- sort(unique(sxa[["Scientific Name"]]))

  want_base <- c("sci_name", "comm_name", "family", "family_eng", "order",
                 "category", "threat_status", "is_endemic", "is_endemic_ebird",
                 "migration_type", "is_boreal", "trend")
  want_cols <- if (is_ranges) c(want_base, "range_km2") else want_base
  have_cols <- intersect(want_cols, names(spp_db))

  sl <- spp_db[spp_db[["sci_name"]] %in% all_spp, have_cols, drop = FALSE]
  sl <- sl[order(sl[["sci_name"]]), , drop = FALSE]

  nice <- c(
    sci_name         = "Scientific Name",
    comm_name        = "Common Name",
    family           = "Family",
    family_eng       = "Family (English)",
    order            = "Order",
    category         = "IUCN Category",
    threat_status    = "Threat Status",
    is_endemic       = "IUCN Country Endemic",
    is_endemic_ebird = "eBird Country Endemic",
    migration_type   = "Migration Type",
    is_boreal        = "Boreal Migrant",
    range_km2        = "Global Range Area (km²)",
    trend            = "Population Trend"
  )
  idx <- match(names(sl), names(nice))
  names(sl)[!is.na(idx)] <- nice[na.omit(idx)]

  openxlsx::addWorksheet(wb, "Species List")
  write_title(wb, "Species List",
              paste0("NCI Bird Conservation  |  ", src_label, "  |  Species List"),
              ncol(sl))
  openxlsx::writeData(wb, "Species List", sl, startRow = 2, headerStyle = hdr_style)
  openxlsx::setColWidths(wb, "Species List", cols = seq_len(ncol(sl)),
                         widths = rep(16, ncol(sl)))
  openxlsx::setColWidths(wb, "Species List", cols = 1, widths = 32)
  if (ncol(sl) >= 2)
    openxlsx::setColWidths(wb, "Species List", cols = 2, widths = 30)
  openxlsx::freezePane(wb, "Species List", firstActiveRow = 3)

  cat(sprintf("    %d species written\n", nrow(sl)))

  # ============================================================
  # SHEET 3: Area Metrics
  # ============================================================
  # NOTE on column name fixes from v3:
  #   - "spp_per_km2"  does not exist → correct name is "richness_per_km2"
  #   - "surplus"      does not exist → correct name is "biodiv_surplus"
  #   - "biodiv_surplus" (Conservation Value) is intentionally EXCLUDED here
  #     (too complex for non-specialist readers; kept only in the dashboard).
  #   - "range_rarity" is kept — it is a meaningful rank metric that is
  #     explained in the Metadata sheet.
  # ============================================================
  cat(sprintf("  [%s] Sheet 3: Area Metrics...\n", data_source))

  want_am_base <- c(
    "area_code", "layer", "pais", "norm_name", "area_sqkm",
    "richness", "richness_per_km2",
    # biodiv_surplus (Conservation Value) intentionally excluded
    "n_threatened", "pct_threatened",
    "n_endemic", "n_endemic_ebird",
    "n_migratory", "n_full_migrant", "n_altitudinal_migrant",
    "n_nomadic", "n_boreal",
    "n_decreasing", "n_stable", "n_increasing"
  )
  # Ranges-only: WEGE, Range Rarity, and range-size counts
  want_am_rng <- c("wege", "range_rarity", "n_range_restricted", "n_small_range")
  want_am     <- if (include_wege) c(want_am_base, want_am_rng) else want_am_base
  have_am     <- intersect(want_am, names(metrics_df))

  am <- metrics_df[, have_am, drop = FALSE]
  am[["layer"]] <- layer_label(am[["layer"]])
  am <- am[order(am[["layer"]], am[["pais"]], am[["norm_name"]]), , drop = FALSE]

  nice_am <- c(
    area_code             = "Area Code",
    layer                 = "Layer Type",
    pais                  = "Country",
    norm_name             = "Area Name",
    area_sqkm             = "Area (km²)",
    richness              = "Total Species",
    richness_per_km2      = "Species per km²",
    n_threatened          = "Threatened Species (CR+EN+VU)",
    pct_threatened        = "% Threatened",
    wege                  = "WEGE",
    n_endemic             = "Endemic Species (IUCN)",
    n_endemic_ebird       = "Endemic Species (eBird)",
    range_rarity          = "Range Rarity",
    n_range_restricted    = "Range-Restricted (<50k km²)",
    n_small_range         = "Small-Range (<100k km²)",
    n_migratory           = "Migratory Species",
    n_full_migrant        = "Full Migrants",
    n_altitudinal_migrant = "Altitudinal Migrants",
    n_nomadic             = "Nomadic",
    n_boreal              = "Boreal Migrants",
    n_decreasing          = "Decreasing Species",
    n_stable              = "Stable Species",
    n_increasing          = "Increasing Species"
  )
  idx_am <- match(names(am), names(nice_am))
  names(am)[!is.na(idx_am)] <- nice_am[na.omit(idx_am)]

  openxlsx::addWorksheet(wb, "Area Metrics")
  write_title(wb, "Area Metrics",
              paste0("NCI Bird Conservation  |  ", src_label, "  |  Area Metrics"),
              ncol(am))
  openxlsx::writeData(wb, "Area Metrics", am, startRow = 2, headerStyle = hdr_style)
  openxlsx::setColWidths(wb, "Area Metrics", cols = seq_len(ncol(am)),
                         widths = rep(14, ncol(am)))
  area_name_col <- which(names(am) == "Area Name")
  if (length(area_name_col) > 0)
    openxlsx::setColWidths(wb, "Area Metrics", cols = area_name_col, widths = 36)
  openxlsx::freezePane(wb, "Area Metrics", firstActiveRow = 3)

  cat(sprintf("    %d areas written\n", nrow(am)))

  # ============================================================
  # SHEET 4: Metadata
  # ============================================================
  cat(sprintf("  [%s] Sheet 4: Metadata...\n", data_source))

  usage <- paste0(
    "USAGE: The 'Species x Area' sheet is in long format — each row is one species in one area. ",
    "To enrich rows with full species attributes, use VLOOKUP on Scientific Name against the ",
    "Species List sheet. To enrich with area attributes, use VLOOKUP on Area Code against the ",
    "Area Metrics sheet. In Excel: Insert > PivotTable for instant summaries by area, family, ",
    "or threat status."
  )

  descs <- data.frame(
    Column = c(
      # Species x Area columns
      "Area Code",
      "Scientific Name",
      "Layer Type",
      "Country",
      # Species List columns
      "Area Name",
      "Common Name",
      "Family",
      "Family (English)",
      "Order",
      "IUCN Category",
      "Threat Status",
      "IUCN Country Endemic",
      "eBird Country Endemic",
      "Migration Type",
      "Boreal Migrant",
      if (is_ranges) "Global Range Area (km2)" else character(0),
      "Population Trend",
      # Area Metrics columns
      "Total Species",
      "Species per km2",
      "Threatened Species (CR+EN+VU)",
      "% Threatened",
      if (include_wege) "WEGE" else character(0),
      "Endemic Species (IUCN)",
      "Endemic Species (eBird)",
      if (include_wege) "Range Rarity" else character(0),
      if (include_wege) "Range-Restricted (<50k km2)" else character(0),
      if (include_wege) "Small-Range (<100k km2)" else character(0),
      "Migratory Species",
      "Full Migrants",
      "Altitudinal Migrants",
      "Nomadic",
      "Boreal Migrants",
      "Decreasing Species",
      "Stable Species",
      "Increasing Species"
    ),
    Description = c(
      "Unique identifier for each geographic area. Join to the Area Metrics sheet on this column.",
      "Species scientific name (BirdLife / HBW taxonomy). Join to the Species List sheet on this column.",
      "Type of geographic boundary: Country, Protected Area (NCI), NCI Program Area, Projected 2030 Area.",
      "Country where the area is located (Mexico, Colombia, Ecuador, Peru, or Bolivia).",
      "Official or common name of the geographic area.",
      "Species common name in English.",
      "Bird family (taxonomic group), e.g. Thraupidae, Trochilidae.",
      "English vernacular name of the bird family, e.g. Tanagers, Hummingbirds.",
      "Bird order (higher taxonomic group), e.g. Passeriformes.",
      "IUCN Red List category: LC = Least Concern, NT = Near Threatened, VU = Vulnerable, EN = Endangered, CR = Critically Endangered, DD = Data Deficient.",
      "Simplified threat grouping: Threatened (CR+EN+VU), Near Threatened (NT), Least Concern (LC), Data Deficient, or Unknown.",
      "Yes if the species entire breeding range falls within a single NCI country, per IUCN range assessments.",
      "Yes if the species is flagged as endemic in official national eBird checklists for one of the five NCI countries.",
      "Species movement strategy: Resident, Full Migrant, Altitudinal Migrant, Nomadic, or combinations.",
      "Yes if the species is a Nearctic-Neotropical boreal migrant (breeds in North America, winters in the Neotropics).",
      if (is_ranges) "Total area of the species breeding range in square kilometres (BirdLife International). Ranges dataset only." else character(0),
      "Global population trend per BirdLife International: Increasing, Stable, Decreasing, or Unknown.",
      "Total number of unique bird species recorded in this area.",
      "Number of species divided by area size in square kilometres. Useful for comparing areas of very different sizes.",
      "Count of species classified as Critically Endangered, Endangered, or Vulnerable in this area.",
      "Percentage of the total species community that is threatened (CR+EN+VU).",
      if (include_wege) "Weighted Endemism and Global Endangerment (Farooq et al. 2020). Sums sqrt(range_fraction x extinction_probability) across threatened species. Higher = higher conservation priority. Ranges dataset only." else character(0),
      "Count of IUCN-defined single-country endemic species in this area.",
      "Count of eBird national-checklist endemic species in this area.",
      if (include_wege) "Sum of 1/range_area across all species present. A species with a 5,000 km2 range contributes 200x more than one with a 1,000,000 km2 range — so areas with many narrow-range species score higher. Ranges dataset only." else character(0),
      if (include_wege) "Count of species with global range below 50,000 km2 (BirdLife Endemic Bird Area threshold). Ranges dataset only." else character(0),
      if (include_wege) "Count of species with global range below 100,000 km2. Ranges dataset only." else character(0),
      "Count of Full Migrant + Altitudinal Migrant + Nomadic species in this area.",
      "Count of species classified as Full Migrant (long-distance seasonal migration).",
      "Count of species undertaking regular elevational movements (key for Andean conservation).",
      "Count of species with irregular, resource-driven movements.",
      "Count of Nearctic-Neotropical boreal migrants confirmed or predicted in this area.",
      "Count of species with a decreasing global population trend.",
      "Count of species with a stable global population trend.",
      "Count of species with an increasing global population trend."
    ),
    stringsAsFactors = FALSE
  )

  openxlsx::addWorksheet(wb, "Metadata")
  openxlsx::writeData(wb, "Metadata",
                      data.frame(A = paste0("NCI Bird Conservation  |  ", src_label,
                                            "  |  Column Descriptions"), B = NA),
                      colNames = FALSE, startRow = 1)
  openxlsx::mergeCells(wb, "Metadata", cols = 1:2, rows = 1)
  openxlsx::addStyle(wb, "Metadata", title_style, rows = 1, cols = 1, stack = TRUE)
  openxlsx::writeData(wb, "Metadata",
                      data.frame(A = usage, B = NA),
                      colNames = FALSE, startRow = 2)
  openxlsx::mergeCells(wb, "Metadata", cols = 1:2, rows = 2)
  openxlsx::writeData(wb, "Metadata", descs, startRow = 3, headerStyle = hdr_style)
  openxlsx::setColWidths(wb, "Metadata", cols = 1:2, widths = c(30, 100))
  openxlsx::addStyle(wb, "Metadata", meta_key_style,
                     rows = 4:(3 + nrow(descs)), cols = 1, stack = TRUE)

  wb
}

# =============================================================================
# BUILD AND SAVE BOTH WORKBOOKS
# =============================================================================
cat("\n=== Building RANGES workbook ===\n")
wb_rng <- build_workbook(rng, spp, data_source = "Ranges", include_wege = TRUE)
out_rng <- file.path(OUT_DIR, "NCI_Bird_SpeciesByArea_Ranges_v4_2026.xlsx")
openxlsx::saveWorkbook(wb_rng, out_rng, overwrite = TRUE)
cat(sprintf("Saved: %s\n", out_rng))

cat("\n=== Building OCCURRENCES workbook ===\n")
wb_occ <- build_workbook(occ, spp, data_source = "Occurrences", include_wege = FALSE)
out_occ <- file.path(OUT_DIR, "NCI_Bird_SpeciesByArea_Occurrences_v4_2026.xlsx")
openxlsx::saveWorkbook(wb_occ, out_occ, overwrite = TRUE)
cat(sprintf("Saved: %s\n", out_occ))

cat(sprintf("\n=== DONE ===\n  Ranges:      %s\n  Occurrences: %s\n", out_rng, out_occ))
