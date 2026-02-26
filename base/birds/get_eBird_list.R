library(auk)

# ===============================
# 1. Paths
# ===============================
setwd("D:/Projects2026/NCI_2026/")

ebd_file <- "Data/Occurrences/eBird/ebd_relOct-2025/ebd_relOct-2025.txt"
output_dir <- "Data/Occurrences/eBird/by_species2/"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# ===============================
# 2. Species list
# ===============================

species_1 <- read.csv("Data/Lists/List of Birds/eBird/eBird_Col_1955.csv", stringsAsFactors = FALSE)
species_2 <- read.csv("Data/Lists/List of Birds/eBird/eBird_Ecu_1708.csv", stringsAsFactors = FALSE)
species_3 <- read.csv("Data/Lists/List of Birds/eBird/eBird_Per_1892.csv", stringsAsFactors = FALSE)
species_4 <- read.csv("Data/Lists/List of Birds/eBird/eBird_Bol_1432.csv", stringsAsFactors = FALSE)
species_5 <- read.csv("Data/Lists/List of Birds/eBird/eBird_Mex_1135.csv", stringsAsFactors = FALSE)

species_all <- rbind(species_1,
                     species_2,
                     species_3,
                     species_4,
                     species_5)

species_list <- unique(species_all$sci_name)

# ===============================
# 3. Loop species by species
# ===============================

for (sp in species_list) {
  
  cat("Processing:", sp, "\n")
  
  sp_safe  <- gsub(" ", "_", sp)
  out_file <- file.path(output_dir, paste0(sp_safe, ".txt"))
  
  result <- tryCatch({
    
    ebd_sp <- auk_ebd(ebd_file) |>
      auk_species(sp)
    
    auk_filter(
      ebd_sp,
      file = out_file,
      overwrite = TRUE
    )
    
    # Check if file was created and has size > 0
    if (file.exists(out_file) && file.info(out_file)$size > 0) {
      cat("Saved:", out_file, "\n\n")
    } else {
      cat("No records found for:", sp, "- skipping.\n\n")
      if (file.exists(out_file)) file.remove(out_file)
    }
    
  }, error = function(e) {
    cat("Species not found or error for:", sp, "\n")
    cat("Reason:", e$message, "\n\n")
    NULL
  })
}

cat("Loop completed.\n")