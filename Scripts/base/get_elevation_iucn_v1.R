require(rredlist)

get_elevation <- function(genus, species) {
  if (is.na(genus) || is.na(species) || genus == "" || species == "") {
    return(list(
      min_elev = NA, 
      max_elev = NA, 
      systems = NA,
      category = NA,
      population_trend = NA,
      restricted=NA
    ))
  }
  
  tryCatch({
    sp_data <- rl_species_latest(genus, species)
    
    if (is.null(sp_data)) {
      return(list(
        min_elev = NA, 
        max_elev = NA, 
        systems = NA,
        category = NA,
        population_trend = NA,
        restricted=NA
      ))
    }
    
    supp <- sp_data$supplementary_info
    
    if (is.null(supp)) {
      return(list(
        min_elev = NA, 
        max_elev = NA, 
        systems = NA,
        category = NA,
        population_trend = NA,
        restricted=NA
      ))
    }
    
    # Extraer todos los campos
    min_elev <- if (is.null(supp$lower_elevation_limit)) NA else supp$lower_elevation_limit
    max_elev <- if (is.null(supp$upper_elevation_limit)) NA else supp$upper_elevation_limit
    
    systems <- if (is.null(sp_data$systems[1])) {
      NA
    } else if (is.list(sp_data$systems[1])) {
      paste(unlist(sp_data$systems[1]), collapse = ", ")
    } else {
      sp_data$systems[1]
    }
    
    category <- if (is.null(sp_data$red_list_category[[3]])) NA else sp_data$red_list_category[[3]]
    population_trend <- if (is.null(sp_data$population_trend[[1]])) NA else sp_data$population_trend[[1]]
    restricted <- if (is.null(supp$area_restricted_is_restricted)) NA else supp$area_restricted_is_restricted

    
    return(list(
      min_elev = min_elev,
      max_elev = max_elev,
      systems = systems,
      category = category,
      population_trend = population_trend,
      restricted=restricted
    ))
    
  }, error = function(e) {
    cat("  Error:", conditionMessage(e), "\n")
    return(list(
      min_elev = NA, 
      max_elev = NA, 
      systems = NA,
      category = NA,
      population_trend = NA,
      restricted=NA
      
    ))
  })
}
