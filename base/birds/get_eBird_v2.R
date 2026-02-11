# Optimized, resumable, progress-aware eBird extraction script
# - safe defaults for thermal control
# - per-worker persistent ebd object (loaded once per worker)
# - per-species checkpoint files for resume
# - progress bar via pbapply
# - per-task retries and cool-downs

library(parallel)
library(pbapply)
library(dplyr)
library(R.utils)
library(auk)
library(httr)

# ---- USER SETTINGS ----
setwd("D:/Projects2026/NCI_2026/")

ebd_path <- "Data/Occurrences/eBird/ebd_relOct-2025/ebd_relOct-2025.txt"

# Number of parallel workers to run simultaneously.
# Default tuned for your machine (i9-14900, 24 cores, 32 threads, 64GB RAM)
# Keep this modest to avoid overheating. Increase carefully.
n_workers <- 6

# Pause between tasks (seconds) to give the system a small cool-down (tweak as needed)
cooldown_sec <- 1.2

# Number of retries on failure
max_retries <- 2

# Paths
out_dir     <- "Data/Occurrences/eBird/eBird_text2"
tmpdir_res  <- "Data/Occurrences/eBird/tmp_results"
log_file    <- file.path("Logs", paste0("ebd_extract_log_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".txt"))

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tmpdir_res, recursive = TRUE, showWarnings = FALSE)
dir.create(dirname(log_file), recursive = TRUE, showWarnings = FALSE)

# Pushover (optional)
pushover_user  <- "u7f1fpykup14qxbxhfd4j5ox8qfojt"
pushover_token <- "a6td7gih26btqz3bp1k9gd9btkyyj1"

pushover_msg <- function(message, token = pushover_token, user = pushover_user) {
  tryCatch({
    httr::POST(
      url = "https://api.pushover.net/1/messages.json",
      body = list(token = token, user = user, message = message),
      encode = "form",
      timeout(10)
    )
  }, error = function(e) invisible(NULL))
}

# ---- LOAD MASTER LISTS ----
Avilist_HBW <- read.csv("Data/Lists/List of Birds/HBW_AVILIST_NCI_CA_2242.csv", stringsAsFactors = FALSE)
targets <- Avilist_HBW$Scientific_name
sp_code <- Avilist_HBW$Species_code_Cornell_Lab

# ---- Helper: safe logging ----
log_write <- function(...) {
  txt <- paste0("[", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "] ", paste(..., collapse = " "), "\n")
  cat(txt)
  tryCatch(write(txt, file = log_file, append = TRUE), error = function(e) NULL)
}

# ---- Resume support: find already-processed species ----
processed_files <- list.files(tmpdir_res, pattern = "\\.csv$", full.names = TRUE)
processed_codes <- sub("\\.csv$", "", basename(processed_files))
# processed_files contain species codes for quick skip

log_write("Starting run. Workers:", n_workers, "Cooldown:", cooldown_sec, "sec. Max retries:", max_retries)
log_write("Already processed (resume) count:", length(processed_codes))

# ---- Worker function (runs inside each cluster worker) ----
# NOTE: this function assumes an 'ebd' object exists in the worker environment
process_species_worker <- function(i, targets, sp_code, ebd_path, out_dir, tmpdir_res, max_retries, cooldown_sec) {
  
  sp  <- targets[i]
  spc <- sp_code[i]
  out_file <- file.path(out_dir, paste0(spc, "_ebird.txt"))
  tmp_file <- file.path(tmpdir_res, paste0(spc, ".csv"))
  
  # If already checkpointed, load and return
  if (file.exists(tmp_file)) {
    res <- tryCatch(read.csv(tmp_file, stringsAsFactors = FALSE), error = function(e) NULL)
    if (!is.null(res)) return(res)
  }
  
  # Skip if final output exists too
  if (file.exists(out_file)) {
    nrec <- tryCatch(R.utils::countLines(out_file), error = function(e) NA)
    res <- data.frame(
      species = sp,
      code = spc,
      file = out_file,
      status = "skipped_existing_file",
      n_records = nrec,
      duration_sec = 0,
      timestamp = as.character(Sys.time()),
      stringsAsFactors = FALSE
    )
    write.csv(res, tmp_file, row.names = FALSE)
    return(res)
  }
  
  start_time <- Sys.time()
  status <- "fail"
  n_records <- NA
  
  # retry loop
  for (attempt in seq_len(max_retries + 1)) {
    try({
      # Ensure ebd exists in worker (if not, create it)
      if (!exists("ebd_worker") || is.null(ebd_worker)) {
        ebd_worker <<- auk_ebd(ebd_path)
      }
      
      # Run auk filter
      auk_species(ebd_worker, sp, taxonomy_version = 2025) %>%
        auk_complete() %>%
        auk_filter(out_file, overwrite = TRUE)
      
      n_records <- tryCatch(R.utils::countLines(out_file), error = function(e) NA)
      status <- "success"
      
      # notify (non-blocking)
      try(pushover_msg(paste0("Finished: ", sp, " (", spc, ") — records: ", n_records)), silent = TRUE)
      
      break
    }, silent = TRUE)
    # if we reach here and failure
    Sys.sleep(1.0)  # short backoff
  }
  
  duration <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))
  
  res <- data.frame(
    species = sp,
    code = spc,
    file = out_file,
    status = status,
    n_records = n_records,
    duration_sec = duration,
    timestamp = as.character(Sys.time()),
    stringsAsFactors = FALSE
  )
  
  # write checkpoint
  try(write.csv(res, tmp_file, row.names = FALSE), silent = TRUE)
  
  # cooldown to ease thermal pressure
  Sys.sleep(cooldown_sec)
  
  return(res)
}

# ---- Parallel cluster setup (persistent workers) ----
# limit global math libraries to 1 thread (master)
Sys.setenv(OMP_NUM_THREADS = 1,
           MKL_NUM_THREADS = 1,
           OPENBLAS_NUM_THREADS = 1,
           NUMEXPR_NUM_THREADS = 1,
           RCPP_PARALLEL_NUM_THREADS = 1)

# Decide final worker count (cap to available cores)
max_detected <- parallel::detectCores(logical = TRUE)
n_workers <- min(n_workers, max(1, floor(max_detected/2))) # be conservative
log_write("Using n_workers:", n_workers, "detected logical cores:", max_detected)

cl <- makeCluster(n_workers, outfile = "")  # outfile="" sends worker stdout to master

# Export small objects and functions
clusterExport(cl, c("process_species_worker", "targets", "sp_code", "ebd_path",
                    "out_dir", "tmpdir_res", "max_retries", "cooldown_sec"),
              envir = environment())

# Load required packages and create ebd per worker (persist in worker env as ebd_worker)
clusterEvalQ(cl, {
  # limit BLAS/OMP in worker too
  Sys.setenv(OMP_NUM_THREADS = 1,
             MKL_NUM_THREADS = 1,
             OPENBLAS_NUM_THREADS = 1,
             NUMEXPR_NUM_THREADS = 1,
             RCPP_PARALLEL_NUM_THREADS = 1)
  
  library(auk)
  library(dplyr)
  library(R.utils)
  # Create ebd_worker once per worker session (persistent)
  try({
    ebd_worker <<- auk_ebd(ebd_path)
  }, silent = TRUE)
  NULL
})

# ---- Build index of species to process (skip already processed) ----
all_indices <- seq_along(targets)
already_done_codes <- sub("\\.csv$", "", basename(list.files(tmpdir_res, pattern = "\\.csv$", full.names = FALSE)))
# also skip if final file exists
existing_outputs <- sub("_ebird.txt$", "", basename(list.files(out_dir, pattern = "_ebird.txt$", full.names = FALSE)))

skip_codes <- unique(c(already_done_codes, existing_outputs))
to_process_idx <- all_indices[ !(sp_code %in% skip_codes) ]
log_write("Total to process:", length(to_process_idx), "out of", length(all_indices))

# ---- Run in parallel with progress bar ----
# pbapply will display a progress bar in the console
results_list <- pbapply::pblapply(
  X = to_process_idx,
  FUN = function(ii) {
    process_species_worker(ii, targets, sp_code, ebd_path, out_dir, tmpdir_res, max_retries, cooldown_sec)
  },
  cl = cl
)

# Stop cluster
stopCluster(cl)

# ---- Combine all checkpoint results (resume-friendly) ----
all_tmp <- list.files(tmpdir_res, pattern = "\\.csv$", full.names = TRUE)
report_tbl <- do.call(dplyr::bind_rows, lapply(all_tmp, function(f) tryCatch(read.csv(f, stringsAsFactors = FALSE), error = function(e) NULL)))
report_tbl <- report_tbl[!is.na(report_tbl$species), ]

# write final report
write.csv(report_tbl, "Data/Occurrences/eBird/report_species_processing.csv", row.names = FALSE)

log_write("Finished run. Records written:", nrow(report_tbl))

# Final push notification
try(pushover_msg(paste0("Processing completed for ", nrow(report_tbl), " species.")), silent = TRUE)
