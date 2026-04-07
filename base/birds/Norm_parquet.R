library(arrow)
library(data.table)
library(janitor)
library(stringi)
library(dplyr)

normalize_names <- function(x) {
  stringi::stri_trans_general(x, "Latin-ASCII") |> trimws()
}

cat("Pre-normalizing master_bird_ranges...\n")

master <- arrow::read_parquet(
  "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473.parquet"
) |>
  data.table::setDT() |>
  clean_names() |>
  select(-ends_with("_y"), -any_of("source_x")) |>
  rename_with(~ str_remove(.x, "_x$")) |>
  rename(iucn = category) |>
  mutate(
    poly_id          = normalize_names(poly_id),
    pais             = normalize_names(pais),
    population_trend = if_else(is.na(population_trend), "Unknown", population_trend),
    migration        = if_else(is.na(migration) | migration == "", "Unknown", migration),
    endemic          = as.logical(endemic),
    range_area_km2   = replace_na(as.numeric(range_area_km2), 0),
    seasonal         = as.integer(seasonal),
    pais             = if_else(pais == "" | is.na(pais), NA_character_, pais),
    iucn_group = case_when(
      iucn %in% c("CR", "EN", "VU") ~ "Threatened",
      iucn == "NT"                   ~ "Near Threatened",
      iucn == "LC"                   ~ "Least Concern",
      iucn == "DD"                   ~ "Data Deficient",
      TRUE                           ~ NA_character_
    )
  ) |>
  filter(origin == 1, presence == 1, seasonal <= 3)

cat("Rows:", nrow(master), "\n")
cat("Saving pre-processed parquet...\n")

arrow::write_parquet(
  master,
  "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473.parquet",
  compression = "snappy"
)
cat("master_bird_ranges done! Size:",
    format(file.size(
      "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473.parquet"
    ), big.mark=","), "bytes\n")

# ── Same for occurrences ──────────────────────────────────
cat("Pre-normalizing BIRD_occur...\n")

occ <- arrow::read_parquet(
  "Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_AOI.parquet"
) |>
  data.table::setDT() |>
  mutate(
    migration        = if_else(is.na(migration) | migration == "", "Unknown", migration),
    population_trend = if_else(is.na(population_trend), "Unknown", population_trend),
    poly_id          = normalize_names(poly_id),
    pais             = normalize_names(pais),
    sci_name         = scientific_name,
    range_area_km2   = NA_real_,
    pais             = if_else(pais == "" | is.na(pais), NA_character_, pais),
    iucn_group = case_when(
      iucn %in% c("CR", "EN", "VU") ~ "Threatened",
      iucn == "NT"                   ~ "Near Threatened",
      iucn == "LC"                   ~ "Least Concern",
      iucn == "DD"                   ~ "Data Deficient",
      TRUE                           ~ NA_character_
    )
  )

cat("Rows:", nrow(occ), "\n")
cat("Saving pre-processed parquet...\n")

arrow::write_parquet(
  occ,
  "Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_AOI.parquet",
  compression = "snappy"
)
cat("BIRD_occur done! Size:",
    format(file.size(
      "Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_AOI.parquet"
    ), big.mark=","), "bytes\n")

cat("All done! Restart container to test.\n")
