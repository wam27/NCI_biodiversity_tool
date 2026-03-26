library(data.table)
library(readr)
library(purrr)
library(dplyr)
library(janitor)

#-------------------------
# SET WORKING DIRECTORY
#-------------------------
setwd("D:/Projects2026/NCI_2026/")


# Parent directory
parent_dir <- "Data/Occurrences/eBird/sensitive"


# Species list
species <- fread(paste0(parent_dir,"/sensitive_list.csv"))
species_code <- species$ebird_code

# List all folders
dirs <- list.dirs(parent_dir, recursive = FALSE, full.names = TRUE)


# Extract folder names only
dir_names <- basename(dirs)

# Match folders containing species codes
pattern <- paste(species_code, collapse = "|")

matched_dirs <- dirs[grepl(pattern, dir_names)]


# Get folder names
dir_names <- basename(matched_dirs)

# Build full paths to the .txt files
txt_files <- file.path(matched_dirs, paste0(dir_names, ".txt"))

# Check which actually exist (important!)
txt_files <- txt_files[file.exists(txt_files)]


data <- txt_files %>%
  map_dfr(~ {
    read_delim(.x,
               delim = "\t",
               quote = "",
               col_types = cols(.default = col_character()),  # 🔥 key fix
               progress = FALSE)
  })

data <- data %>%
  mutate(
    `OBSERVATION COUNT` = ifelse( `OBSERVATION COUNT` == "X", NA,  `OBSERVATION COUNT`),
    `OBSERVATION COUNT` = as.numeric( `OBSERVATION COUNT`)
  )
data <- data %>%
  select(-`...53`)
#_____________________________________________________________

# List all txt files
files <- list.files(parent_dir, pattern = "\\.txt$", full.names = TRUE)

# Read and merge
data_sens <- files %>%
  map_dfr(~ {
    read_delim(.x,
               delim = "\t",
               quote = "",                              # 🔥 avoids EOF errors
               col_types = cols(.default = col_character()),  # 🔥 avoids type conflicts
               progress = FALSE)
  })

data_merged <- rbind(data,
                     data_sens)

data_clean <- data_merged%>%filter(APPROVED==1) %>%
  distinct(LATITUDE, LONGITUDE, `SCIENTIFIC NAME`, .keep_all = TRUE)

data_clean<- clean_names(data_clean)
data_clean$checklist_id <- NA 
data_clean<-data_clean%>%
  select(-subspecies_common_name,-subspecies_scientific_name)

fwrite(
  data_clean, paste0(parent_dir,"/occ_sensitive_21.csv"),
  bom = TRUE
)

