library(data.table)
library(arrow)

# Define ONLY the columns your app actually uses
needed_cols <- c(
  "sci_name",
  "presence",
  "origin", 
  "seasonal",
  "poly_id",
  "poly_name",
  "layer",
  "pais",
  "richness_per_km2",
  "biodiv_surplus_std",
  "source",
  "range_area_km2",
  "comm_name",
  "category",
  "endemic",
  "population_trend",
  "migration",
  "family",
  "Family_English_name",
  "order"
)

cat("Reading CSV - this will take several minutes...\n")

# Read ONLY needed columns from the massive CSV
master_slim <- data.table::fread(
  "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473.csv",
  select = needed_cols
)





cat("Rows:", nrow(master_slim), "\n")
cat("Columns:", ncol(master_slim), "\n")
cat("Memory used:", format(object.size(master_slim), units="MB"), "\n")

# Save as Parquet — compressed and fast
output_path <- "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473.parquet"

cat("Saving as Parquet...\n")
arrow::write_parquet(
  master_slim,
  output_path,
  compression = "snappy"
)

# Verify file size
cat("Done!\n")
cat("Parquet file size:", 
    format(file.size(output_path), big.mark=","), "bytes\n")
cat("Original CSV was ~19GB\n")



#Occurrences

# ─────────────────────────────────────────
# CONVERT OCCURRENCE FILE
# ─────────────────────────────────────────
cat("Converting occurrence file...\n")

occ_cols <- c(
  "poly_id",
  "poly_name",
  "scientific_name",
  "pais",
  "layer",
  "richness_per_km2",
  "biodiv_surplus_std",
  "migration",
  "population_trend",
  "iucn",
  "iucn_group",
  "endemic",
  "comm_name",
  "range_area_km2",
  "source",
  "family",
  "family_english_name"
)

occ_slim <- data.table::fread(
  "Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_AOI.csv",
  select = occ_cols
)

cat("Rows:", nrow(occ_slim), "\n")
cat("RAM used:", format(object.size(occ_slim), units="MB"), "\n")

arrow::write_parquet(
  occ_slim,
  "Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_AOI.parquet",
  compression = "snappy"
)

cat("Occurrence parquet size:", 
    format(file.size(
      "Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_AOI.parquet"
    ), big.mark=","), "bytes\n")

cat("Both files converted successfully!\n")
cat("You can now update global.R\n")
