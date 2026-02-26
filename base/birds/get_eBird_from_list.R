#' Download eBird records for a list of species using parallel processing
#'
#' @description
#' Filters an eBird Basic Dataset (EBD) file for a given list of species
#' using the {auk} package. Processing is done in parallel.
#' Optionally sends push notifications via Pushover.
#'
#' @param targets Character vector of species scientific names.
#' @param ebd_file Path to the eBird Basic Dataset (.txt).
#' @param output_dir Directory where filtered species files will be written.
#' @param taxonomy_version Numeric. eBird taxonomy version (default = 2025).
#' @param n_cores Integer. Number of CPU cores to use. Default = detectCores()-1.
#' @param overwrite Logical. Whether to overwrite existing files.
#' @param pushover_user Character. Optional Pushover user key.
#' @param pushover_token Character. Optional Pushover token.
#'
#' @return A dataframe summarizing processing results.
#'
#' @details
#' For each species:
#'  - Filters the EBD file using auk_species()
#'  - Saves results to disk
#'  - Counts number of records
#'  - Logs processing time
#'  - Returns structured status report
#'
#' @export
get_ebird_list <- function(
    targets,
    ebd_file,
    output_dir,
    taxonomy_version = 2025,
    n_cores = max(1, parallel::detectCores() - 1),
    overwrite = FALSE,
    pushover_user = NULL,
    pushover_token = NULL
) {
  
  #-------------------------
  # Package checks
  #-------------------------
  required_pkgs <- c("auk", "parallel", "dplyr", "httr", "R.utils")
  invisible(lapply(required_pkgs, require, character.only = TRUE))
  
  #-------------------------
  # Input validation
  #-------------------------
  stopifnot(is.character(targets))
  stopifnot(file.exists(ebd_file))
  
  if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)
  
  #-------------------------
  # Initialize EBD reference
  #-------------------------
  ebd <- auk::auk_ebd(ebd_file)
  
  #-------------------------
  # Optional Pushover function
  #-------------------------
  pushover_msg <- function(message) {
    if (!is.null(pushover_user) && !is.null(pushover_token)) {
      httr::POST(
        url = "https://api.pushover.net/1/messages.json",
        body = list(
          token   = pushover_token,
          user    = pushover_user,
          message = message
        ),
        encode = "form"
      )
    }
  }
  
  #-------------------------
  # Species processing function
  #-------------------------
  process_species <- function(sp) {
    
    message("Processing: ", sp)
    
    # Sanitize filename
    sp_safe <- gsub(" ", "_", sp)
    output_file <- file.path(output_dir, paste0(sp_safe, "_ebird.txt"))
    
    # Skip if already exists
    if (file.exists(output_file) && !overwrite) {
      return(data.frame(
        species      = sp,
        file         = output_file,
        status       = "skipped_existing_file",
        n_records    = R.utils::countLines(output_file),
        duration_sec = 0,
        timestamp    = as.character(Sys.time()),
        stringsAsFactors = FALSE
      ))
    }
    
    start_time <- Sys.time()
    status     <- "fail"
    n_records  <- NA
    
    tryCatch({
      
      auk::auk_species(ebd, sp, taxonomy_version = taxonomy_version) %>%
        auk::auk_complete() %>%
        auk::auk_filter(output_file, overwrite = TRUE)
      
      if (file.exists(output_file)) {
        n_records <- R.utils::countLines(output_file)
        status    <- "success"
      } else {
        status <- "no_output_file"
      }
      
      pushover_msg(
        paste0("Finished: ", sp, " | Records: ", n_records)
      )
      
    }, error = function(e) {
      status <<- paste0("error: ", e$message)
    })
    
    duration <- as.numeric(Sys.time() - start_time, units = "secs")
    
    data.frame(
      species      = sp,
      file         = output_file,
      status       = status,
      n_records    = n_records,
      duration_sec = duration,
      timestamp    = as.character(Sys.time()),
      stringsAsFactors = FALSE
    )
  }
  
  #-------------------------
  # Parallel setup
  #-------------------------
  cl <- parallel::makeCluster(n_cores)
  
  parallel::clusterExport(
    cl,
    c("ebd", "output_dir", "overwrite", "taxonomy_version",
      "process_species", "pushover_msg"),
    envir = environment()
  )
  
  parallel::clusterEvalQ(cl, {
    library(auk)
    library(dplyr)
    library(R.utils)
  })
  
  #-------------------------
  # Run parallel processing
  #-------------------------
  results <- parallel::parLapply(cl, targets, process_species)
  
  parallel::stopCluster(cl)
  
  report <- dplyr::bind_rows(results)
  
  pushover_msg(
    paste0("Processing completed for ", nrow(report), " species.")
  )
  
  return(report)
}