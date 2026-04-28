library(data.table)
library(arrow)

# Define ONLY the columns your app actually uses

cat("Reading CSV - this will take several minutes...\n")

# Read ONLY needed columns from the massive CSV
master_slim <- data.table::fread(
  "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473_v3.csv"
)

cat("Rows:", nrow(master_slim), "\n")
cat("Columns:", ncol(master_slim), "\n")
cat("Memory used:", format(object.size(master_slim), units="MB"), "\n")

# Save as Parquet — compressed and fast
output_path <- "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/master_bird_ranges_3473_v2.parquet"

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


occ_slim <- data.table::fread(
  "Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_AOI_v2.csv"
)

cat("Rows:", nrow(occ_slim), "\n")
cat("RAM used:", format(object.size(occ_slim), units="MB"), "\n")

arrow::write_parquet(
  occ_slim,
  "Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_AOI_v2.parquet",
  compression = "snappy"
)

cat("Occurrence parquet size:", 
    format(file.size(
      "Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_AOI_v2.parquet"
    ), big.mark=","), "bytes\n")

cat("Both files converted successfully!\n")
cat("You can now update global.R\n")
