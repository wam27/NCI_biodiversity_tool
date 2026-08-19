# =============================================================================
# gbif_fetch_download_manual.R
# Establish what state the GBIF download is in, then retrieve it directly.
# =============================================================================
# WHY THIS EXISTS
#   GBIF prepared the download successfully - the DOI (10.15468/dl.hz4kum9),
#   record count (2,109,674) and dataset count (1,053) all came back, and those
#   only exist once the file is built on their servers. The failure is on the
#   RETRIEVAL side.
#
#   The most likely cause is R's default download timeout: 60 seconds. A file
#   of a few hundred MB will not finish in that, and the failure is not always
#   raised as an error. This script raises the timeout to an hour and downloads
#   from the GBIF API URL directly, without going through rgbif.
# =============================================================================

setwd("Z:/NCI_2026")

GBIF_DIR <- "Data/Occurrences/MAMMALS_GBIF"
dir.create(GBIF_DIR, recursive = TRUE, showWarnings = FALSE)

say <- function(...) cat(sprintf(...), "\n", sep = "")
`%||%` <- function(a, b) if (is.null(a)) b else a
hr  <- function(t) cat("\n", strrep("=", 72), "\n ", t, "\n", strrep("=", 72), "\n", sep = "")


# =============================================================================
# 1. WHAT IS THE KEY?
# =============================================================================
hr("1. DOWNLOAD KEY")

keyfile <- file.path(GBIF_DIR, "gbif_download_key.txt")
if (file.exists(keyfile)) {
  dl_key <- trimws(readLines(keyfile)[1])
  say("From %s: %s", basename(keyfile), dl_key)
} else {
  # From the successful run reported in the console
  dl_key <- "0004183-260713100355414"
  say("Key file missing. Using the key from your download log: %s", dl_key)
  writeLines(dl_key, keyfile)
  say("Written to %s", keyfile)
}


# =============================================================================
# 2. IS IT STILL AVAILABLE ON GBIF?
# =============================================================================
hr("2. STATUS ON GBIF'S SERVERS")

meta <- tryCatch(rgbif::occ_download_meta(dl_key), error = function(e) {
  say("Could not query GBIF: %s", conditionMessage(e)); NULL })

if (!is.null(meta)) {
  say("Status        : %s", meta$status)
  say("Records       : %s", format(meta$totalRecords, big.mark = ","))
  say("Size          : %s",
      format(structure(meta$size, class = "object_size"), units = "auto"))
  say("DOI           : %s", meta$doi)
  say("Download link : %s", meta$downloadLink)
  say("Created       : %s", meta$created)

  if (!identical(meta$status, "SUCCEEDED"))
    say("\n  >>> Status is not SUCCEEDED. Nothing to retrieve yet.")
} else {
  say("No metadata. Check the key, or open:")
  say("  https://www.gbif.org/occurrence/download/%s", dl_key)
}


# =============================================================================
# 3. IS IT ALREADY ON DISK?
# =============================================================================
hr("3. LOCAL FILES")

expected <- file.path(GBIF_DIR, paste0(dl_key, ".zip"))
found <- list.files(c(GBIF_DIR, ".", getwd()),
                    pattern = paste0("^", dl_key, "\\.zip$"), full.names = TRUE)
found <- unique(found)

if (length(found)) {
  for (f in found)
    say("FOUND: %s  (%s)", normalizePath(f, winslash = "/"),
        format(structure(file.info(f)$size, class = "object_size"), units = "auto"))
} else {
  say("Not on disk. Searched: %s", GBIF_DIR)
  say("Also listing every zip in %s (non-recursive):", GBIF_DIR)
  print(list.files(GBIF_DIR, pattern = "\\.zip$"))
}


# =============================================================================
# 4. DOWNLOAD DIRECTLY
# =============================================================================
hr("4. DIRECT DOWNLOAD")

need <- !length(found) ||
        (!is.null(meta) && file.info(found[1])$size < 0.9 * meta$size)

if (!need) {
  say("A complete file is already present. Nothing to do.")
} else {
  url <- if (!is.null(meta) && nzchar(meta$downloadLink %||% "")) meta$downloadLink
         else sprintf("https://api.gbif.org/v1/occurrence/download/request/%s.zip", dl_key)

  old_timeout <- getOption("timeout")
  options(timeout = 3600)   # ONE HOUR. The default is 60 seconds, which is
                            # almost certainly why occ_download_get() failed.
  say("Timeout raised: %d s -> %d s", old_timeout, getOption("timeout"))
  say("URL : %s", url)
  say("Dest: %s", expected)
  say("\nThis may take several minutes. Progress follows.\n")

  ok <- tryCatch({
    utils::download.file(url, destfile = expected, mode = "wb", quiet = FALSE)
    TRUE
  }, error = function(e) { say("\nDownload failed: %s", conditionMessage(e)); FALSE })

  options(timeout = old_timeout)

  if (ok && file.exists(expected)) {
    sz <- file.info(expected)$size
    say("\nDownloaded: %s",
        format(structure(sz, class = "object_size"), units = "auto"))
    if (!is.null(meta) && sz < 0.9 * meta$size)
      warning("File is smaller than GBIF reports - likely truncated. Re-run.")
  }
}


# =============================================================================
# 5. VERIFY THE ARCHIVE
# =============================================================================
hr("5. VERIFY")

if (file.exists(expected)) {
  inner <- tryCatch(unzip(expected, list = TRUE), error = function(e) NULL)
  if (is.null(inner)) {
    say("Archive is unreadable - the download is incomplete or corrupt.")
    say("Delete it and re-run, or download in a browser from:")
    say("  https://www.gbif.org/occurrence/download/%s", dl_key)
  } else {
    say("Contents:")
    print(inner)
    csvs <- inner$Name[grepl("\\.csv$", inner$Name)]
    if (length(csvs)) {
      say("\nOK - contains %s", csvs[1])
      say("Now run: build_master_data_mammals_occ_v1.R")
    } else {
      say("\nNo .csv inside - this is not a SIMPLE_CSV download.")
    }
  }
} else {
  say("Still no file.")
  say("\nMANUAL ROUTE - open this in a browser and save into %s:", GBIF_DIR)
  say("  https://www.gbif.org/occurrence/download/%s", dl_key)
  say("Save it as: %s.zip", dl_key)
}

cat("\n=== DONE ===\n")
