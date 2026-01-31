if (!require(remotes)) install.packages("remotes")
remotes::install_github("prioritizr/aoh")
if (!require(remotes)) install.packages("remotes")
remotes::install_github("prioritizr/prepr")


# load packages
library(aoh)
library(terra)
library(rappdirs)
library(ggplot2)


# Set up the environment
setwd("D:/Projects2026/NCI_2026/")

# find file path for data
path <- system.file("extdata", "EXAMPLE_SPECIES.zip", package = "aoh")

# import data
spp_range_data <- read_spp_range_data("D:/Projects2026/NCI_2026/Scratch/tornatus.shp")

#Elevation data
elevation<- rast("D:/Projects2026/NCI_2026/Data/AOHs/Lumbierres_2022/dem-100m-esri54017.tif")

#Habitat data
habitat<- rast("D:/Projects2026/NCI_2026/Data/AOHs/Lumbierres_2022/lumbierres-10-5281_zenodo-5146073-v2.tif")

#CrossWalk data

cw<- read.csv("D:/Projects2026/NCI_2026/Data/AOHs/Lumbierres_2022/lumbierres-habitat-data-v2.0.0/prioritizr-lumbierres-habitat-data-5b1015e/data/crosswalk-lumbierres-data.csv", ,
              stringsAsFactors = FALSE)

cw$code <- as.character(cw$code)

# preview data
print(spp_range_data)

# specify cache directory
cache_dir <- user_data_dir("aoh")

# create cache_dir if needed
if (!file.exists(cache_dir)) {
  dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)
}

# prepare information
spp_info_data <- create_spp_info_data(spp_range_data, cache_dir = cache_dir)

# specify cache directory
cache_dir <- user_data_dir("aoh")

# specify folder to save Area of Habitat data
## although we use a temporary directory here to avoid polluting your
## with examples files, you would normally specify the folder
## on your computer where you want to save data
output_dir <- tempdir()

# generate Area of Habitat data
## note that this function might take a complete because it will need to
## download the global habitat and elevation data that first time you run it.
spp_aoh_data <- create_spp_aoh_data(
  spp_info_data, 
  output_dir = output_dir, 
  elevation_data = elevation,
  habitat_data = habitat,
  crosswalk_data = cw,
  cache_dir = cache_dir
)

# preview results
print(spp_aoh_data[, c("id_no", "seasonal", "path")])


