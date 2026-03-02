require(rredlist)

get_elevation <- function(genus, species) {
  if (is.na(genus) || is.na(species) || genus == "" || species == "") {
    return(list(
      sis_id=NA,
      order=NA,
      family=NA,
      comm_name=NA,
      min_elev = NA, 
      max_elev = NA, 
      systems = NA,
      category = NA,
      endemic =NA,
      population_trend = NA,
      habitats=NA,
      migration=NA,
      url=NA
    ))
  }
  
  tryCatch({
    sp_data <- rl_species_latest(genus, species)
    
    if (is.null(sp_data)) {
      return(list(
        sis_id=NA,
        order=NA,
        family=NA,
        comm_name=NA,
        min_elev = NA, 
        max_elev = NA, 
        systems = NA,
        category = NA,
        endemic =NA,
        population_trend = NA,
        habitats=NA,
        migration=NA,
        url=NA
      ))
    }
    
    supp <- sp_data$supplementary_info
    
    if (is.null(supp)) {
      return(list(
        sis_id=NA,
        order=NA,
        family=NA,
        comm_name=NA,
        min_elev = NA, 
        max_elev = NA, 
        systems = NA,
        category = NA,
        endemic =NA,
        population_trend = NA,
        habitats=NA,
        migration=NA,
        url=NA
      ))
    }
    
    # Extraer todos los campos
    sis_id<- if (is.null(sp_data$sis_taxon_id[[1]])) NA else sp_data$sis_taxon_id[[1]]
    
    order <- if (is.null(sp_data$taxon$order_name[[1]])) NA else sp_data$taxon$order_name[[1]]
    
    family<- if (is.null(sp_data$taxon$family_name[[1]])) NA else sp_data$taxon$family_name[[1]]
    
    comm_name <- if (is.null(sp_data$taxon$common_names[[2]])) NA else sp_data$taxon$common_names[[2]]
    
    category <- if (is.null(sp_data$red_list_category[[3]])) NA else sp_data$red_list_category[[3]]
    
    endemic <- if (is.null(any(sp_data$locations$is_endemic))) NA else any(sp_data$locations$is_endemic)
    
    population_trend <- if (is.null(sp_data$population_trend[[1]])) NA else sp_data$population_trend[[1]]
    
    migration <- if (is.null(supp$movement_patterns[[1]])) NA else supp$movement_patterns[[1]]
    
    
    min_elev <- if (is.null(supp$lower_elevation_limit)) NA else supp$lower_elevation_limit
    
    max_elev <- if (is.null(supp$upper_elevation_limit)) NA else supp$upper_elevation_limit
    
    systems <- if (is.null(sp_data$systems[1])) {
      NA
    } else if (is.list(sp_data$systems[1])) {
      paste(unlist(sp_data$systems[1]), collapse = ", ")
    } else {
      sp_data$systems[1]
    }
    
    
    habitats <- {
      if (is.null(sp_data$habitats) || is.null(sp_data$habitats$code)) {
        NA_character_
      } else if (length(sp_data$habitats$code) == 0) {
        NA_character_
      } else {
        paste(sort(unique(sp_data$habitats$code)), collapse = "; ")
      }
    }
    
    url <- if (is.null(sp_data$url[[1]])) NA else sp_data$url[[1]]
    
    return(list(
      sis_id=  sis_id,
      order=order,
      family=family,
      comm_name=comm_name,
      min_elev = min_elev,
      max_elev = max_elev,
      systems = systems,
      category = category,
      endemic = endemic,
      population_trend = population_trend,
      habitats=habitats,
      migration=migration,
      url=url
    ))
    
  }, error = function(e) {
    cat("  Error:", conditionMessage(e), "\n")
    return(list(
      sis_id=NA,
      order=NA,
      family=NA,
      comm_name=NA,
      min_elev = NA, 
      max_elev = NA, 
      systems = NA,
      category = NA,
      endemic = NA,
      population_trend = NA,
      habitats=NA,
      migration=NA,
      url=NA
      
    ))
  })
}