#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

#########################  BIODIVERSITY TOOL ALL RANGES ########################

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

#### READ ME ####

##THIS IS THE THIRD PART on a series of instances for the NCI Biodiversity Tool project.
#This tool will show biodiversity indicators within protected areas in the 
#Tropical Andes. We will get info on species richness, biodiversity indicators, 
#and threats.

### GOAL ###

#Get species richness in NCI conservation areas


require(dplyr)
require(terra)

#______________________________________________________________________________
#---------------------------- ALL ---------------------------------------------
#______________________________________________________________________________

RANGES_NCI <- function(ranges, spp_name, NCI, pol_output = NA) {
  
  # Ensure unique PA identifier
  if (!"ca_id" %in% names(NCI)) {
    NCI$ca_id <- seq_len(nrow(NCI))
  }
  
  # Species–PA intersection matrix (logical)
  rel <- relate(ranges, NCI, relation = "intersects")
  
  # Extract TRUE intersections as index pairs
  idx <- which(rel, arr.ind = TRUE)
  
  # Build long table of intersections
  rel_df <- data.frame(
    spp_id  = idx[, 1],
    ca_id   = idx[, 2]
  )
  
  # Attach species names
  rel_df$sci_name <- spp_name[rel_df$spp_id]
  
  # Species richness per PA
  spp_pa_df <- rel_df |>
    group_by(ca_id) |>
    mutate(
      richness_in_PA = n_distinct(sci_name)) |>
    ungroup()
  
  # Join PA attributes
  spp_pa_df <- spp_pa_df |>
    left_join(as.data.frame(NCI), by = "ca_id")
  
  # Total species intersecting any PA
  spp_n <- n_distinct(rel_df$sci_name)
  
  # Optional: export ranges intersecting merged PA geometry
  if (!is.na(pol_output)) {
    
    NCI_merged <- aggregate(NCI)
    in_pa <- relate(ranges, NCI_merged, relation = "intersects")
    
    writeVector(
      ranges[in_pa],
      pol_output,
      overwrite = TRUE
    )
  }
  
  # Return outputs
  return(list(
    spp_n = spp_n,
    spp_pa_df = spp_pa_df
  ))
}


