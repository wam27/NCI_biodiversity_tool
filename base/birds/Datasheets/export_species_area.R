# =============================================================================
# export_species_area.R
# NCI Bird Conservation — Long-Format Species × Area Export
# =============================================================================
# PURPOSE:
#   Produces two Excel workbooks where each row represents one species in
#   one area. A species occurring in 5 different areas appears 5 times.
#   This is the "long format" that NCI's analysts need for filtering,
#   pivoting, and joining in Excel/Power BI/R.
#
# OUTPUT:
#   1. NCI_Bird_SpeciesByArea_Ranges.xlsx
#   2. NCI_Bird_SpeciesByArea_Occurrences.xlsx
#
#   Each workbook contains four sheets:
#     - "Species x Area" : long-format presence table (the main deliverable)
#     - "Species List"   : species attributes table (lookup by sci_name)
#     - "Area Metrics"   : area attributes table  (lookup by area_code)
#     - "Metadata"       : column descriptions
#
# DESIGN — KEEP FILES LIGHT:
#   The Species × Area sheet uses ONLY codes, not verbose text. Joining to
#   the lookup sheets is done via VLOOKUP / Power Query / R. This keeps the
#   long sheet compact (~5-15 MB) while preserving all information.
#
# HOW TO RUN:
#   setwd("path/to/your/project")
#   source("export_species_area.R")
#
# REQUIREMENTS:
#   install.packages(c("arrow", "dplyr", "tidyr", "openxlsx"))
# =============================================================================

library(arrow)
library(dplyr)
library(tidyr)
library(openxlsx)

OUTPUT_DIR <- "Output"
if (!dir.exists(OUTPUT_DIR)) dir.create(OUTPUT_DIR)

message("Loading data files...")

metrics      <- arrow::read_parquet(
  "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473_v2.parquet"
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

message("Data loaded. Building long-format tables...")

# =============================================================================
# CONFIGURATION — labels and column mappings
# =============================================================================

LAYER_LABELS <- c(
  country     = "Country",
  pa          = "Protected Area (NCI)",
  programs    = "NCI Program Area",
  potenciales = "Projected 2030 Area",
  wdpa        = "WDPA Protected Area",
  kba         = "Key Biodiversity Area"
)

# ── Species × Area sheet — minimal column set for light file size ────────────
# Only the keys + immediate context. Verbose attributes (family, IUCN, etc.)
# stay in the Species List sheet and are joined via sci_name when needed.
SPP_AREA_COL_LABELS <- c(
  area_code   = "Area Code",
  sci_name    = "Scientific Name",
  layer_label = "Layer Type",
  pais        = "Country"
)

# ── Species List whitelist (lookup table — full attributes here) ─────────────
SPP_WANTED_COLS <- c(
  "sci_name", "comm_name", "family", "family_english_name", "order",
  "iucn", "category", "iucn_group",
  "endemic", "migration", "is_boreal",
  "range_area_km2", "population_trend"
)

SPP_COL_LABELS <- c(
  sci_name            = "Scientific Name",
  comm_name           = "Common Name",
  family              = "Family",
  family_english_name = "Family (English)",
  order               = "Order",
  iucn                = "IUCN Category",
  category            = "IUCN Category",
  iucn_group          = "Threat Status",
  endemic             = "NCI-Country Endemic",
  migration           = "Migration Type",
  is_boreal           = "Boreal Migrant",
  range_area_km2      = "Global Range Area (km\u00B2)",
  population_trend    = "Population Trend"
)

# ── Area Metrics whitelist (lookup table — full attributes here) ─────────────
METRICS_COL_LABELS <- c(
  area_code              = "Area Code",
  layer_label            = "Layer Type",
  pais                   = "Country",
  norm_name              = "Area Name",
  richness               = "Total Species",
  richness_per_km2       = "Species per km\u00B2",
  biodiv_surplus_std     = "Conservation Value",
  n_threatened           = "Threatened Species (CR+EN+VU)",
  pct_threatened         = "% Threatened",
  cri                    = "Threatened Irreplaceability Index (TII)",
  n_endemic              = "Endemic Species",
  range_rarity           = "Range Rarity",
  n_migratory            = "Migratory Species",
  n_boreal               = "Boreal Migrants"
)

# ── Metadata ─────────────────────────────────────────────────────────────────
METADATA_ROWS <- list(
  list(Column = "Area Code",
       Description = "Unique identifier for each geographic area. Use this to join the Species x Area sheet to the Area Metrics sheet."),
  list(Column = "Scientific Name",
       Description = "Species scientific name. Use this to join the Species x Area sheet to the Species List sheet."),
  list(Column = "Layer Type",
       Description = "The type of geographic boundary: Country, Protected Area (NCI), NCI Program Area, Projected 2030 Area, WDPA Protected Area, or Key Biodiversity Area."),
  list(Column = "Country",
       Description = "The country where the area is located (Mexico, Colombia, Ecuador, Peru, or Bolivia)."),
  list(Column = "Area Name",
       Description = "Official or common name of the geographic area."),
  list(Column = "Common Name",
       Description = "Species common name in English."),
  list(Column = "Family",
       Description = "Bird family (taxonomic group), e.g. Thraupidae, Trochilidae."),
  list(Column = "Family (English)",
       Description = "English vernacular name of the bird family, e.g. Tanagers, Hummingbirds."),
  list(Column = "Order",
       Description = "Bird order (higher taxonomic group), e.g. Passeriformes."),
  list(Column = "IUCN Category",
       Description = "IUCN Red List category: LC = Least Concern, NT = Near Threatened, VU = Vulnerable, EN = Endangered, CR = Critically Endangered, DD = Data Deficient, NE = Not Evaluated."),
  list(Column = "Threat Status",
       Description = "Simplified threat grouping: Threatened (CR+EN+VU), Near Threatened (NT), Least Concern (LC), Data Deficient, or Unknown."),
  list(Column = "NCI-Country Endemic",
       Description = "Yes if the species' entire breeding range is within the five NCI project countries; No if also occurs outside; Unknown if not assessed."),
  list(Column = "Migration Type",
       Description = "Species movement strategy: Resident, Full Migrant, Altitudinal Migrant, Nomadic, or combinations."),
  list(Column = "Boreal Migrant",
       Description = "Yes if the species is a Nearctic-Neotropical boreal migrant (breeds in the Nearctic, migrates to the Neotropics). Derived from BirdBase using the criteria: Nearctic realm + classified migratory + not sedentary."),
  list(Column = "Global Range Area (km\u00B2)",
       Description = "Total area of the species' breeding range in square kilometres (BirdLife International). Only available in the Ranges dataset."),
  list(Column = "Population Trend",
       Description = "Global population trend per BirdLife International: Increasing, Stable, Decreasing, or Unknown."),
  list(Column = "Total Species",
       Description = "Total number of unique bird species recorded in this area."),
  list(Column = "Species per km\u00B2",
       Description = "Number of species divided by area size in square kilometres."),
  list(Column = "Conservation Value",
       Description = "How many more or fewer species this area holds than expected from its size. Positive = species-rich; negative = species-poor."),
  list(Column = "Threatened Species (CR+EN+VU)",
       Description = "Count of species in this area classified as Critically Endangered, Endangered, or Vulnerable."),
  list(Column = "% Threatened",
       Description = "Percentage of the total species community that is threatened (CR+EN+VU)."),
  list(Column = "Threatened Irreplaceability Index (TII)",
       Description = "How irreplaceable this area is for globally threatened species. LOWER score = HIGHER conservation priority. Only in the Ranges dataset."),
  list(Column = "Endemic Species",
       Description = "Count of species in this area whose entire breeding range is restricted to the five NCI project countries."),
  list(Column = "Range Rarity",
       Description = "Sum of inverse range sizes across species. Areas with rare-range species score high."),
  list(Column = "Migratory Species",
       Description = "Count of species in this area that undertake regular seasonal movements."),
  list(Column = "Boreal Migrants",
       Description = "Count of species in this area that are Nearctic-Neotropical boreal migrants.")
)

# =============================================================================
# HELPERS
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

# ── Strip control characters that Excel rejects ──────────────────────────────
# Some scientific names and common names contain non-printable characters
# (carriage returns, vertical tabs, BOM, etc.) that Excel's XML parser
# treats as invalid. Strip them defensively before writing.
# ── Strip ALL characters Excel's XML parser can choke on ─────────────────────
sanitise_text <- function(df) {
  df <- as.data.frame(df)
  for (col in names(df)) {
    if (is.character(df[[col]])) {
      x <- df[[col]]
      # 1. Convert to UTF-8 explicitly and replace any invalid bytes
      x <- enc2utf8(x)
      x <- iconv(x, from = "UTF-8", to = "UTF-8", sub = "")
      # 2. Strip ALL ASCII control chars (0x00-0x1F and 0x7F),
      #    keeping only tab (0x09), LF (0x0A), and CR (0x0D)
      # Build the control-char range without a literal NUL in source code
      ctrl_pattern <- paste0("[", rawToChar(as.raw(c(1:8, 11, 12, 14:31, 127))), "]")
      x <- gsub(ctrl_pattern, "", x, perl = TRUE)
      # 3. Replace problematic Unicode whitespace + zero-width chars
      x <- gsub("[\u00A0\u2028\u2029\uFEFF\u200B-\u200F]", " ",
                x, perl = TRUE)
      # 4. Excel cells: strip newlines and tabs entirely from cell text
      x <- gsub("[\r\n\t]", " ", x)
      # 5. Collapse whitespace and trim
      x <- gsub("\\s+", " ", x)
      x <- trimws(x)
      # 6. NA out empty strings to avoid odd empty-cell behaviour
      x[x == ""] <- NA_character_
      df[[col]] <- x
    }
  }
  df
}

# ── Build the long-format Species × Area table from spp_list ─────────────────
# This is the heart of the new export. Takes the metrics table, unnests
# spp_list into one row per species per area, and adds layer labels.
build_species_area_long <- function(metrics_df) {

  message("  Unnesting species lists per area...")
  t0 <- proc.time()

  # Keep only the columns we need before the (expensive) unnest
  long_df <- metrics_df |>
    as.data.frame() |>
    dplyr::filter(!layer %in% c("kba","wdpa")) |>          # ← drop KBA layer
    dplyr::select(area_code, layer, pais, spp_list) |>
    dplyr::filter(!is.na(spp_list), nchar(trimws(spp_list)) > 0) |>
    dplyr::mutate(sci_name = strsplit(spp_list, "; ")) |>
    dplyr::select(-spp_list) |>
    tidyr::unnest(sci_name) |>
    dplyr::mutate(sci_name = trimws(sci_name)) |>
    dplyr::filter(nchar(sci_name) > 0) |>
    # Add friendly layer label
    dplyr::mutate(
      layer_label = dplyr::recode(layer, !!!LAYER_LABELS, .default = layer)
    ) |>
    dplyr::select(area_code, sci_name, layer_label, pais) |>
    # Deduplicate — same species can appear twice within same area_code
    # if metrics has multiple rows per area (unlikely but defensive)
    dplyr::distinct() |>
    # Sort for predictable output and Excel browsing experience
    dplyr::arrange(layer_label, pais, area_code, sci_name)

  elapsed <- (proc.time() - t0)["elapsed"]
  message(sprintf("  Done. %d species-area rows in %.1fs",
                  nrow(long_df), elapsed))

  long_df
}

# ── Prepare the Species List lookup sheet ────────────────────────────────────
prepare_species_lookup <- function(df) {

  iucn_col <- if ("category" %in% names(df)) "category" else "iucn"

  df <- df |>
    as.data.frame() |>
    dplyr::select(any_of(SPP_WANTED_COLS)) |>
    dplyr::mutate(
      across(any_of(c("endemic", "is_boreal")),
             ~ ifelse(is.na(.), "Unknown", ifelse(., "Yes", "No"))),
      across(any_of("range_area_km2"), ~ round(., 0))
    ) |>
    dplyr::select(where(~ !all(is.na(.)))) |>
    dplyr::arrange(
      match(.data[[iucn_col]], c("CR","EN","VU","NT","LC","DD","NE","")),
      sci_name
    )

  rename_map <- SPP_COL_LABELS[names(SPP_COL_LABELS) %in% names(df)]
  df <- dplyr::rename(df, !!!setNames(names(rename_map), unname(rename_map)))

  df
}

# ── Prepare the Area Metrics lookup sheet (compact version) ──────────────────
prepare_area_lookup <- function(df, include_tii = TRUE) {

  df <- df |>
    as.data.frame() |>
    dplyr::filter(!layer %in% c("kba","wdpa")) |>          # ← drop KBA areas
    dplyr::mutate(
      layer_label = dplyr::recode(layer, !!!LAYER_LABELS, .default = layer)
    )

  # Round numerics where they exist
  if ("richness_per_km2"   %in% names(df))
    df$richness_per_km2 <- round(df$richness_per_km2, 4)
  if ("biodiv_surplus_std" %in% names(df))
    df$biodiv_surplus_std <- round(df$biodiv_surplus_std, 3)
  if ("pct_threatened"     %in% names(df))
    df$pct_threatened <- round(df$pct_threatened, 2)
  if ("range_rarity"       %in% names(df))
    df$range_rarity <- round(df$range_rarity, 4)
  # Very small TII values (1e-8 etc) can break Excel's number formatting.
  # Round to a reasonable conservation precision and ensure no Inf/NaN.
  if ("cri" %in% names(df)) {
    df$cri <- round(df$cri, 6)
    df$cri[!is.finite(df$cri)] <- NA_real_
  }
  # Sanitise all numeric columns against Inf/NaN — these silently corrupt
  # the workbook even when the Occurrences file (which lacks them) opens fine
  for (col in names(df)) {
    if (is.numeric(df[[col]])) {
      df[[col]][!is.finite(df[[col]])] <- NA_real_
    }
  }

  desired <- names(METRICS_COL_LABELS)
  if (!include_tii) desired <- setdiff(desired, "cri")
  existing_cols <- intersect(desired, names(df))
  df <- df[, existing_cols, drop = FALSE]
  df <- df[, sapply(df, function(x) !all(is.na(x))), drop = FALSE]

  rename_map <- METRICS_COL_LABELS[names(METRICS_COL_LABELS) %in% names(df)]
  df <- dplyr::rename(df, !!!setNames(names(rename_map), unname(rename_map)))

  df
}

# ── Filter metadata to only columns present in the output ───────────────────
build_metadata <- function(col_names_present) {
  all_meta <- do.call(rbind, lapply(METADATA_ROWS,
                                    as.data.frame, stringsAsFactors = FALSE))
  all_meta[all_meta$Column %in% col_names_present, ]
}

# =============================================================================
# EXCEL WRITER
# =============================================================================

write_workbook <- function(spp_area_df, species_df, area_df,
                           source_name, filepath,
                           split_by = NULL) {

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
  sty_dec2  <- createStyle(fontName = "Arial", fontSize = 9,
                           numFmt = "0.00", halign = "right")
  sty_pct   <- createStyle(fontName = "Arial", fontSize = 9,
                           numFmt = "0.0", halign = "right")
  sty_meta_head <- createStyle(
    fontName = "Arial", fontSize = 10, fontColour = font_white,
    fgFill = fill_meta, textDecoration = "bold",
    halign = "left", border = "Bottom", borderColour = border_blue)
  sty_meta_col <- createStyle(fontName = "Arial", fontSize = 9,
                              fgFill = fill_band1, textDecoration = "bold")
  sty_meta_desc <- createStyle(fontName = "Arial", fontSize = 9,
                               fgFill = fill_band2, wrapText = TRUE)
  sty_note <- createStyle(
    fontName = "Arial", fontSize = 8, fontColour = font_grey,
    fgFill = fill_warn, textDecoration = "italic", wrapText = TRUE)

  # ── Helper: add a formatted data sheet ─────────────────────────────────────
  add_data_sheet <- function(sheet_name, df,
                             integer_cols = character(0),
                             decimal_cols = character(0),
                             percent_cols = character(0),
                             use_table   = TRUE) {

    df <- clean_for_excel(df) |> sanitise_text()
    addWorksheet(wb, sheet_name, tabColour = border_blue, gridLines = FALSE)

    writeData(wb, sheet_name,
              data.frame(x = paste0("NCI Bird Conservation  |  ",
                                    source_name, "  |  ", sheet_name)),
              startRow = 1, startCol = 1, colNames = FALSE)
    mergeCells(wb, sheet_name, cols = 1:ncol(df), rows = 1)
    addStyle(wb, sheet_name, sty_title, rows = 1, cols = 1:ncol(df))
    setRowHeights(wb, sheet_name, rows = 1, heights = 24)

    # writeDataTable adds Excel's filter UI; for very large sheets
    # this can slow Excel down — fall back to plain writeData for >100k rows
    # Always use writeData + addFilter — never writeDataTable.
    # writeDataTable creates Excel "Table" objects which have strict naming
    # and structural rules that frequently trigger repair warnings on
    # multi-sheet workbooks. writeData with a filter gives the same visual
    # behaviour (sortable headers, filter dropdowns) without the strictness.
    writeData(wb, sheet_name, df,
              startRow = 2, startCol = 1, colNames = TRUE,
              headerStyle = sty_header)
    addFilter(wb, sheet_name, rows = 2, cols = 1:ncol(df))

    nrows <- nrow(df); ncols <- ncol(df); cn <- names(df)

    # Banding only for sheets up to 50k rows — beyond that styling is
    # the dominant cost in both file size and write time
    if (nrows <= 50000) {
      for (r in seq_len(nrows)) {
        sty <- if (r %% 2 == 1) sty_band1 else sty_band2
        addStyle(wb, sheet_name, sty,
                 rows = r + 2, cols = 1:ncols, gridExpand = TRUE)
      }
    } else {
      message("  (skipping row banding for ", nrows,
              " rows — keeps file size light)")
    }

    apply_fmt <- function(cols, sty) {
      for (col in cols) {
        ci <- which(cn == col)
        if (length(ci))
          addStyle(wb, sheet_name, sty,
                   rows = 3:(nrows + 2), cols = ci, gridExpand = TRUE)
      }
    }
    apply_fmt(integer_cols, sty_num)
    apply_fmt(decimal_cols, sty_dec2)
    apply_fmt(percent_cols, sty_pct)

    freezePane(wb, sheet_name, firstActiveRow = 3, firstActiveCol = 3)
    # For huge sheets, "auto" column widths force openxlsx to scan every
    # cell of every column to find the max width — slow, and on >100k rows
    # can produce malformed XML width references. Use fixed widths instead.
    if (nrows <= 50000) {
      setColWidths(wb, sheet_name, cols = 1:ncols, widths = "auto")
    } else {
      setColWidths(wb, sheet_name, cols = 1:ncols, widths = 18)
    }
    for (ci in 1:ncols) {
      if (cn[ci] %in% c("Area Name", "Scientific Name",
                        "Common Name", "Family (English)"))
        setColWidths(wb, sheet_name, cols = ci, widths = 28)
    }
    setRowHeights(wb, sheet_name, rows = 2, heights = 30)
  }

  # ── 1. Species x Area (the main deliverable — long format) ─────────────────
  message("  Building Species x Area sheet (", nrow(spp_area_df), " rows)...")
  spp_area_renamed <- spp_area_df |>
    dplyr::rename(
      `Area Code`       = area_code,
      `Scientific Name` = sci_name,
      `Layer Type`      = layer_label,
      `Country`         = pais
    )
  
  if (!is.null(split_by) && split_by %in% names(spp_area_renamed)) {
    # Split into one sheet per group (e.g. one sheet per country)
    groups <- sort(unique(spp_area_renamed[[split_by]]))
    for (grp in groups) {
      chunk      <- dplyr::filter(spp_area_renamed, .data[[split_by]] == grp)
      sheet_name <- paste0("Spp x Area - ", grp)
      message("  Building '", sheet_name, "' (", nrow(chunk), " rows)...")
      add_data_sheet(sheet_name, chunk)
    }
  } else {
    message("  Building Species x Area sheet (", nrow(spp_area_df), " rows)...")
    add_data_sheet("Species x Area", spp_area_renamed)
  }

  # ── 2. Species List (lookup) ────────────────────────────────────────────────
  message("  Building Species List sheet (", nrow(species_df), " rows)...")
  add_data_sheet(
    "Species List", species_df,
    decimal_cols = "Global Range Area (km\u00B2)"
  )

  # ── 3. Area Metrics (lookup) ────────────────────────────────────────────────
  message("  Building Area Metrics sheet (", nrow(area_df), " rows)...")
  add_data_sheet(
    "Area Metrics", area_df,
    integer_cols = c("Total Species", "Threatened Species (CR+EN+VU)",
                     "Endemic Species", "Migratory Species", "Boreal Migrants"),
    decimal_cols = c("Species per km\u00B2", "Conservation Value",
                     "Range Rarity",
                     "Threatened Irreplaceability Index (TII)"),
    percent_cols = "% Threatened"
  )

  # ── 4. Metadata ─────────────────────────────────────────────────────────────
  message("  Building Metadata sheet...")
  all_col_names <- c(names(spp_area_renamed),
                     names(species_df),
                     names(area_df))
  meta_df <- build_metadata(all_col_names)

  addWorksheet(wb, "Metadata", tabColour = "#27AE60", gridLines = FALSE)
  writeData(wb, "Metadata",
            data.frame(x = paste0("NCI Bird Conservation  |  ",
                                  source_name, "  |  Column Descriptions")),
            startRow = 1, startCol = 1, colNames = FALSE)
  mergeCells(wb, "Metadata", cols = 1:2, rows = 1)
  addStyle(wb, "Metadata", sty_title, rows = 1, cols = 1:2)
  setRowHeights(wb, "Metadata", rows = 1, heights = 24)

  # Add a usage note at the top of metadata
  usage_row <- 2
  writeData(wb, "Metadata",
            data.frame(x = paste0(
              "USAGE: The 'Species x Area' sheet is in long format \u2014 ",
              "each row is one species in one area. To enrich rows with ",
              "full species attributes, use VLOOKUP on Scientific Name ",
              "against the Species List sheet. To enrich with area ",
              "attributes, use VLOOKUP on Area Code against the Area ",
              "Metrics sheet. In Excel: Insert > PivotTable for instant ",
              "summaries by area, family, or threat status."
            )),
            startRow = usage_row, startCol = 1, colNames = FALSE)
  mergeCells(wb, "Metadata", cols = 1:2, rows = usage_row)
  addStyle(wb, "Metadata", sty_note, rows = usage_row, cols = 1:2)
  setRowHeights(wb, "Metadata", rows = usage_row, heights = 60)

  writeData(wb, "Metadata", meta_df, startRow = usage_row + 1, startCol = 1,
            colNames = TRUE)
  addStyle(wb, "Metadata", sty_meta_head,
           rows = usage_row + 1, cols = 1:2)

  for (r in seq_len(nrow(meta_df))) {
    addStyle(wb, "Metadata", sty_meta_col,
             rows = r + usage_row + 1, cols = 1)
    addStyle(wb, "Metadata", sty_meta_desc,
             rows = r + usage_row + 1, cols = 2)
  }

  setColWidths(wb, "Metadata", cols = 1, widths = 36)
  setColWidths(wb, "Metadata", cols = 2, widths = 80)
  setRowHeights(wb, "Metadata",
                rows = (usage_row + 2):(nrow(meta_df) + usage_row + 1),
                heights = 36)
  freezePane(wb, "Metadata", firstActiveRow = usage_row + 2)

  message("  Saving: ", filepath)
  saveWorkbook(wb, filepath, overwrite = TRUE)

  size_mb <- round(file.info(filepath)$size / 1024 / 1024, 1)
  message("  Done. File size: ", size_mb, " MB")
}

# =============================================================================
# BUILD AND EXPORT
# =============================================================================

message("\n[1/2] Building Ranges workbook...")

ranges_long    <- build_species_area_long(metrics)
ranges_species <- prepare_species_lookup(spp_slim)
ranges_areas   <- prepare_area_lookup(metrics, include_tii = TRUE)

write_workbook(
  spp_area_df = ranges_long,
  species_df  = ranges_species,
  area_df     = ranges_areas,
  source_name = "Species Ranges (HBW / BirdLife International)",
  filepath    = file.path(OUTPUT_DIR, "NCI_Bird_SpeciesByArea_Ranges.xlsx")
)

message("\n[2/2] Building Occurrences workbook...")

occ_long    <- build_species_area_long(occ_metrics)
occ_species <- prepare_species_lookup(occ_spp_slim)
occ_areas   <- prepare_area_lookup(occ_metrics, include_tii = FALSE)

write_workbook(
  spp_area_df = occ_long,
  species_df  = occ_species,
  area_df     = occ_areas,
  source_name = "Occurrence Records (eBird)",
  filepath    = file.path(OUTPUT_DIR, "NCI_Bird_SpeciesByArea_Occurrences.xlsx")
)

# =============================================================================
# WDPA-ONLY WORKBOOK  (too large for the main file — exported separately)
# =============================================================================

message("\n[3/3] Building WDPA workbook...")

# Re-use build_species_area_long but keep ONLY wdpa this time
build_wdpa_long <- function(metrics_df) {
  message("  Unnesting WDPA species lists...")
  t0 <- proc.time()
  long_df <- metrics_df |>
    as.data.frame() |>
    dplyr::filter(layer == "wdpa") |>
    dplyr::select(area_code, layer, pais, spp_list) |>
    dplyr::filter(!is.na(spp_list), nchar(trimws(spp_list)) > 0) |>
    dplyr::mutate(sci_name = strsplit(spp_list, "; ")) |>
    dplyr::select(-spp_list) |>
    tidyr::unnest(sci_name) |>
    dplyr::mutate(sci_name = trimws(sci_name)) |>
    dplyr::filter(nchar(sci_name) > 0) |>
    dplyr::mutate(
      layer_label = dplyr::recode(layer, !!!LAYER_LABELS, .default = layer)
    ) |>
    dplyr::select(area_code, sci_name, layer_label, pais) |>
    dplyr::distinct() |>
    dplyr::arrange(pais, area_code, sci_name)
  elapsed <- (proc.time() - t0)["elapsed"]
  message(sprintf("  Done. %d WDPA species-area rows in %.1fs", nrow(long_df), elapsed))
  long_df
}

build_wdpa_area_lookup <- function(df) {
  d <- df |>
    as.data.frame() |>
    dplyr::filter(layer == "wdpa") |>
    dplyr::mutate(
      layer_label = dplyr::recode(layer, !!!LAYER_LABELS, .default = layer)
    )
  
  if ("richness_per_km2"   %in% names(d)) d$richness_per_km2   <- round(d$richness_per_km2, 4)
  if ("biodiv_surplus_std" %in% names(d)) d$biodiv_surplus_std <- round(d$biodiv_surplus_std, 3)
  if ("pct_threatened"     %in% names(d)) d$pct_threatened     <- round(d$pct_threatened, 2)
  if ("range_rarity"       %in% names(d)) d$range_rarity       <- round(d$range_rarity, 4)
  if ("cri"                %in% names(d)) {
    d$cri <- round(d$cri, 6)
    d$cri[!is.finite(d$cri)] <- NA_real_
  }
  for (col in names(d)) {
    if (is.numeric(d[[col]])) d[[col]][!is.finite(d[[col]])] <- NA_real_
  }
  
  existing <- intersect(names(METRICS_COL_LABELS), names(d))
  d <- d[, existing, drop = FALSE]
  d <- d[, sapply(d, function(x) !all(is.na(x))), drop = FALSE]
  
  rename_map <- METRICS_COL_LABELS[names(METRICS_COL_LABELS) %in% names(d)]
  dplyr::rename(d, !!!setNames(names(rename_map), unname(rename_map)))
}

wdpa_long   <- build_wdpa_long(metrics)
wdpa_areas  <- build_wdpa_area_lookup(metrics)

write_workbook(
  spp_area_df = wdpa_long,
  species_df  = ranges_species,
  area_df     = wdpa_areas,
  source_name = "WDPA Protected Areas (Species Ranges)",
  filepath    = file.path(OUTPUT_DIR, "NCI_Bird_SpeciesByArea_WDPA.xlsx"),
  split_by    = "Country"    # ← splits into: Mexico, Colombia, Ecuador, Peru, Bolivia
)

message("\n=== EXPORT COMPLETE ===")
message("Files saved to: ", normalizePath(OUTPUT_DIR))

