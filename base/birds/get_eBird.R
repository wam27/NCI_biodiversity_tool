# Load packages
library(parallel)
library(dplyr)
library(jsonlite)
library(httr)
library(auk)
library(R.utils)

setwd("D:/Projects2026/NCI_2026/")

pushover_user  <- "u7f1fpykup14qxbxhfd4j5ox8qfojt"
pushover_token <- "a6td7gih26btqz3bp1k9gd9btkyyj1"

#-------------------------
# LOAD DATA
#-------------------------
Avilist_HBW <- read.csv("Data/Lists/List of Birds/HBW_AVILIST_NCI_CA_2242.csv")

targets  <- Avilist_HBW$Scientific_name
sp_code  <- Avilist_HBW$Species_code_Cornell_Lab

# YOU MUST LOAD YOUR EBD REFERENCE HERE
# (example)
ebd <- auk_ebd("Data/Occurrences/eBird/ebd_relOct-2025/ebd_relOct-2025.txt")

#-------------------------
# Pushover function
#-------------------------
pushover_msg <- function(message, token, user) {
  httr::POST(
    url = "https://api.pushover.net/1/messages.json",
    body = list(
      token   = token,
      user    = user,
      message = message
    ),
    encode = "form"
  )
}

#-------------------------
# Species processing function
#-------------------------
process_species <- function(i) {
  sp      <- targets[i]
  spc     <- sp_code[i]
  message(paste("Starting:", sp))
  
  output_file <- paste0("Data/Occurrences/eBird/eBird_text2/", spc, "_ebird.txt")
  
  if (file.exists(output_file)) {
    return(
      data.frame(
        species      = sp,
        code         = spc,
        file         = output_file,
        status       = "skipped_existing_file",
        n_records    = R.utils::countLines(output_file),
        duration_sec = 0,
        timestamp    = as.character(Sys.time()),
        stringsAsFactors = FALSE
      )
    )
  }
  
  start_time <- Sys.time()
  status     <- "fail"
  n_records  <- NA
    try({
      # Execute AU K filter without read_ebd() for speed
      auk_species(ebd, sp, taxonomy_version = 2025) %>%
        auk_complete() %>%
        auk_filter(output_file, overwrite = TRUE)
      
      # Simple record count
      n_records <- R.utils::countLines(output_file)
      status    <- "success"
      
      # Push notification
      pushover_msg(
        paste0("Finished species: ", sp, " — Records: ", n_records),
        pushover_token,
        pushover_user
      )
    }, silent = TRUE)

  
  duration <- as.numeric(Sys.time() - start_time, units = "secs")
  
  data.frame(
    species      = sp,
    code         = spc,
    file         = output_file,
    status       = status,
    n_records    = n_records,
    duration_sec = duration,
    timestamp    = as.character(Sys.time()),
    stringsAsFactors = FALSE
  )
}

#-------------------------
# PARALLEL SETUP
#-------------------------
n_cores <- max(1, detectCores() - 1)
cl <- makeCluster(n_cores)

clusterExport(cl, c(
  "targets", "sp_code", "ebd",
  "pushover_msg", "pushover_user", "pushover_token",
  "process_species"
))

clusterEvalQ(cl, {
  library(auk)
  library(dplyr)
  library(httr)
  library(R.utils)
})

#-------------------------
# RUN PARALLEL PROCESSING
#-------------------------
results <- parLapply(cl, seq_along(targets), process_species)

stopCluster(cl)

#-------------------------
# FINAL REPORT
#-------------------------
report <- bind_rows(results)
write.csv(report, "Data/Occurrences/eBird/report_species_processing.csv", row.names = FALSE)

pushover_msg(
  message = paste0("Processing completed for ", nrow(report), " species."),
  token = pushover_token,
  user  = pushover_user
)
