library(rredlist)
library(dplyr)
library(purrr)

# ── Null-coalescing operator ───────────────────────────────────────────────────
`%||%` <- function(a, b) if (!is.null(a)) a else b

# ── Configuration ──────────────────────────────────────────────────────────────
TARGET_COUNTRIES <- c("CO", "EC", "MX", "PE", "BO")
CHECKPOINT_EVERY <- 100
CHECKPOINT_FILE  <- "iucn_checkpoint.rds"
RATE_LIMIT_SLEEP <- 0.5   # increased: 0.1 was too fast, causing API failures

# ── Single-species fetch ───────────────────────────────────────────────────────
get_iucn_data <- function(genus, species,
                          target_countries = TARGET_COUNTRIES,
                          api_key          = Sys.getenv("IUCN_REDLIST_KEY")) {
  empty_result <- list(
    sis_id = NA, order = NA, family = NA, comm_name = NA,
    category = NA, endemic = NA, countries = NA, season = NA,
    population_trend = NA, threats = NA, habitats = NA,
    migration = NA, systems = NA,
    min_elev = NA, max_elev = NA, url = NA
  )
  
  if (is.na(genus) || is.na(species) || genus == "" || species == "")
    return(empty_result)
  
  Sys.sleep(RATE_LIMIT_SLEEP)
  
  tryCatch({
    sp_data <- rl_species_latest(genus, species, key = api_key)
    if (is.null(sp_data)) return(empty_result)
    
    locs <- sp_data$locations
    
    country_col <- intersect(
      c("country_code", "code"),
      names(locs)
    )[1]
    
    supp <- sp_data$supplementary_info
    
    country_codes <- character(0)
    
    if (!is.null(locs) &&
        nrow(locs) > 0 &&
        !is.na(country_col)) {
      
      country_codes <- sort(
        unique(
          locs[[country_col]][!is.na(locs[[country_col]])]
        )
      )
      
    }
    
   
    
    sis_id <- sp_data$sis_taxon_id %||% NA
    order  <- sp_data$taxon$order_name %||% NA
    family <- sp_data$taxon$family_name %||% NA
    
    # common name
    comm_name <- NA
    if (!is.null(sp_data$taxon$common_names) && nrow(sp_data$taxon$common_names) > 0) {
      cn        <- sp_data$taxon$common_names
      main_name <- cn$name[!is.na(cn$main) & cn$main == TRUE]
      comm_name <- if (length(main_name) > 0) main_name[1] else cn$name[1]
    }
    
    # category
    category <- NA
    if (!is.null(sp_data$red_list_category))
      category <- sp_data$red_list_category$code %||% NA
    
    # population trend
    population_trend <- NA
    if (!is.null(sp_data$population_trend))
      population_trend <- sp_data$population_trend$description$en %||%
      sp_data$population_trend$code %||% NA
    
    # endemic
    # country endemic (strict definition)
    
    endemic <- if (length(country_codes) == 0) {
      
      NA
      
    } else {
      
      length(country_codes) == 1
      
    }
    
    # season — seasonality is a list-column, unlist it
    season <- NA
    if (!is.null(sp_data$locations) && nrow(sp_data$locations) > 0) {
      loc     <- sp_data$locations
      loc_sel <- loc[loc[[country_col]] %in% target_countries, ]
      
      countries <- if (length(country_codes) > 0) {
        
        paste(country_codes, collapse = "; ")
        
      } else {
        
        NA_character_
        
      }
      src     <- if (nrow(loc_sel) > 0) loc_sel$seasonality else loc$seasonality
      sv      <- unique(unlist(src))
      sv      <- sv[!is.na(sv)]
      if (length(sv) > 0) season <- paste(sv, collapse = "; ")
    }
    
    
    
    # threats — can be empty list()
    threats <- NA
    if (is.data.frame(sp_data$threats) && nrow(sp_data$threats) > 0) {
      thr <- sp_data$threats |>
        filter(scope == "Majority (50-90%)") |>
        pull(description) |>
        unlist() |>
        unique()
      thr <- thr[!is.na(thr)]
      if (length(thr) > 0) threats <- paste(thr, collapse = "; ")
    }
    
    # habitats — description is a nested data.frame with $en
    habitats <- NA
    if (is.data.frame(sp_data$habitats) && nrow(sp_data$habitats) > 0) {
      h <- unique(sp_data$habitats$code)
      h <- h[!is.na(h)]
      if (length(h) > 0) habitats <- paste(sort(h), collapse = "; ")
    }
    
    # systems — description is a nested data.frame with $en
    systems <- NA
    if (is.data.frame(sp_data$systems) && nrow(sp_data$systems) > 0) {
      sys_vals <- sp_data$systems$description$en   # nested data.frame → $en
      sys_vals <- unique(sys_vals[!is.na(sys_vals)])
      if (length(sys_vals) > 0) systems <- paste(sys_vals, collapse = "; ")
    }
    
    list(
      sis_id           = sis_id,
      order            = order,
      family           = family,
      comm_name        = comm_name,
      category         = category,
      endemic          = endemic,
      countries        = countries,
      season           = season,
      population_trend = population_trend,
      threats          = threats,
      habitats         = habitats,
      migration        = if (!is.null(supp)) supp$movement_patterns %||% NA else NA,
      systems          = systems,
      min_elev         = if (!is.null(supp)) supp$lower_elevation_limit %||% NA else NA,
      max_elev         = if (!is.null(supp)) supp$upper_elevation_limit %||% NA else NA,
      url              = sp_data$url %||% NA
    )
  }, error = function(e) {
    message("  ✗ Error [", genus, " ", species, "]: ", conditionMessage(e))
    empty_result
  })
}
# ── Batch runner (sequential — reliable for API calls) ────────────────────────
run_iucn_batch <- function(species_df,
                           checkpoint_file  = CHECKPOINT_FILE,
                           checkpoint_every = CHECKPOINT_EVERY) {
  
  # Validate column names
  if (!"sci_name" %in% names(species_df))
   stop("species_df must have a column named 'sci_name'")
  
  # Check API key
  api_key <- Sys.getenv("IUCN_REDLIST_KEY")
  if (api_key == "")
    stop("IUCN_REDLIST_KEY not set. Run: Sys.setenv(IUCN_REDLIST_KEY = 'your_key')")
  message("API key found.")
  
  # Resume from checkpoint
  done_ids <- integer(0)
  results  <- vector("list", nrow(species_df))
  
  if (file.exists(checkpoint_file)) {
    cp                <- readRDS(checkpoint_file)
    done_ids          <- cp$done_ids
    results[done_ids] <- cp$results[done_ids]
    message("Resuming from checkpoint: ", length(done_ids), " species already done.")
  }
  
  todo_ids <- setdiff(seq_len(nrow(species_df)), done_ids)
  total    <- nrow(species_df)
  message(length(todo_ids), " species remaining.\n")
  
  for (i in seq_along(todo_ids)) {
    idx <- todo_ids[i]
    
    # Split sci_name into genus + species on the fly
    parts <- strsplit(species_df$sci_name[idx], " ")[[1]]
    g     <- parts[1]
    s     <- parts[2]
    
    results[[idx]] <- tryCatch(
      get_iucn_data(g, s, api_key = api_key),
      error = function(e) {
        message("  ✗ Batch error [", g, " ", s, "]: ", conditionMessage(e))
        list(sis_id = NA, order = NA, family = NA, comm_name = NA,
             category = NA, endemic = NA, countries = NA, season = NA,
             population_trend = NA, threats = NA, habitats = NA,
             migration = NA, systems = NA,
             min_elev = NA, max_elev = NA, url = NA)
      }
    )
    
    # Progress every 10 species
    if (i %% 10 == 0 || i == length(todo_ids)) {
      pct <- round((length(done_ids) + i) / total * 100, 1)
      message("[", length(done_ids) + i, "/", total, " | ", pct, "%] ", g, " ", s)
    }
    
    # Checkpoint
    if (i %% checkpoint_every == 0 || i == length(todo_ids)) {
      current_done <- c(done_ids, todo_ids[seq_len(i)])
      saveRDS(list(done_ids = current_done, results = results), checkpoint_file)
      message("  ✓ Checkpoint saved (", length(current_done), " done).")
    }
  }
  
  # Bind IUCN results and attach original columns
  iucn_df <- bind_rows(lapply(results, as.data.frame))
  bind_cols(species_df, iucn_df)
}

# ── Usage ──────────────────────────────────────────────────────────────────────
# Step 1 — set your API key (do this once per session):
# Sys.setenv(IUCN_REDLIST_KEY = "your_key_here")
#
# Step 2 — run:
# species_list <- read.csv("your_species.csv")  # needs columns: genus, species
# results_df   <- run_iucn_batch(species_list)
# write.csv(results_df, "iucn_results.csv", row.names = FALSE)