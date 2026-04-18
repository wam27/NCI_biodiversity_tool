library(dplyr)
library(openxlsx)

# ── Helper: collapse species ─────────────────────────────────────
collapse_species <- function(df) {
  df |>
    distinct(layer, poly_id, poly_name,pais, sci_name, .keep_all = TRUE) |>
    group_by(layer, poly_id, poly_name,pais) |>
    summarise(
      n_species    = n_distinct(sci_name),
      n_threatened = n_distinct(sci_name[iucn_group == "Threatened"]),
      n_endemic    = n_distinct(sci_name[!is.na(endemic) & endemic]),
      n_migratory  = n_distinct(sci_name[migration %in% 
                                           c("Full Migrant", "Altitudinal Migrant", "Nomadic")]),
      threatened_list = paste(sort(unique(sci_name[iucn_group == "Threatened"])), collapse = ", "),
      endemic_list    = paste(sort(unique(sci_name[!is.na(endemic) & endemic])), collapse = ", "),
      # migratory_list intentionally dropped to reduce size
      .groups = "drop"
    ) |>
    arrange(layer, poly_id)
}

# ── Process data ────────────────────────────────────────────────
cat("Processing species...\n")

spp_r <- collapse_species(master_bird_ranges)
spp_o <- collapse_species(BIRD_occur)

# ── Function to export per layer ────────────────────────────────
write_by_layer <- function(df, prefix) {
  
  for (lyr in unique(df$layer)) {
    
    dat <- df |> filter(layer == lyr)
    fn  <- paste0(prefix, "_", lyr, "2.xlsx")
    
    wb <- createWorkbook()
    addWorksheet(wb, "data")
    
    writeData(wb, "data", dat)
    
    # Minimal formatting (lightweight)
    freezePane(wb, "data", firstActiveRow = 2)
    addFilter(wb, "data", row = 1, cols = 1:ncol(dat))
    
    saveWorkbook(wb, fn, overwrite = TRUE)
    
    cat(fn, ":", round(file.size(fn)/1024/1024, 1), "MB\n")
  }
}

# ── Export species ──────────────────────────────────────────────
cat("Writing species files...\n")

write_by_layer(spp_r, "NCI_species_ranges")
write_by_layer(spp_o, "NCI_species_occ")

# ── Export area metrics (single file) ───────────────────────────
cat("Writing area metrics...\n")

wb <- createWorkbook()

addWorksheet(wb, "Ranges")
writeData(wb, "Ranges", spp_r)

addWorksheet(wb, "Occurrences")
writeData(wb, "Occurrences", spp_o)

saveWorkbook(wb, "NCI_area_metrics.xlsx", overwrite = TRUE)

cat("Done.\n")
