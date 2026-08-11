
# =============================================================================
# gbif_download_mammals_v1.R
# NCI Biodiversity Tool — request and retrieve GBIF mammal occurrences
# =============================================================================
# WHY A SEPARATE SCRIPT
#   GBIF prepares downloads ASYNCHRONOUSLY - 15 minutes to several hours. This
#   runs rarely; the processing script runs often. Splitting them means you
#   never wait on GBIF while iterating on the analysis.
#
# WHY THE DOWNLOAD API AND NOT occ_search()
#   occ_search() caps at 100,000 records, returns no DOI, and silently
#   truncates when `limit` is reached. The earlier project scripts used
#   limit = 5000 per species, which for a common species like Didelphis
#   marsupialis returns the first 5,000 of far more - a biased sample, not a
#   random one. occ_download() has no practical size limit and returns a DOI
#   that makes the numbers citable in a report.
#
# FILTERING PHILOSOPHY
#   Predicates here are MINIMAL and irreversible; everything else is done
#   downstream where it can be changed without re-downloading. Only three
#   filters are applied at source:
#     hasCoordinate       - records without coordinates cannot be used at all
#     hasGeospatialIssue  - GBIF's own flag for unusable geometry
#     occurrenceStatus    - excludes documented ABSENCES, which would otherwise
#                           be counted as presences downstream
#   NOT filtered here (deliberately): year, basisOfRecord, coordinate
#   uncertainty, institution. All of those are judgement calls and belong in
#   the processing script.
#
# CREDENTIALS
#   Needs a free GBIF account. Set these once, e.g. in ~/.Renviron:
#     GBIF_USER=yourusername
#     GBIF_PWD=yourpassword
#     GBIF_EMAIL=you@example.org
#   Then restart R. usethis::edit_r_environ() opens the file.
# =============================================================================

setwd("Z:/NCI_2026")

suppressPackageStartupMessages({
  library(rgbif); library(dplyr); library(tibble)
})

say <- function(...) cat(sprintf(...), "\n", sep = "")
hr  <- function(t) cat("\n", strrep("=", 76), "\n ", t, "\n", strrep("=", 76), "\n", sep = "")
`%||%` <- function(a, b) if (is.null(a)) b else a


# =============================================================================
# 0. CONFIGURATION
# =============================================================================
CFG <- list(
  countries = c("CO", "EC", "PE", "BO", "MX"),   # NCI countries
  class     = "Mammalia",
  out_dir   = "Data/Occurrences/MAMMALS_GBIF",
  # Country predicate rather than a WKT polygon: MCEPB spans Mexico to Bolivia,
  # so a bounding box would pull in Brazil, Venezuela and the Guianas. Records
  # are clipped to the actual AOI layers in the processing script.
  wait_max_min = 240
)
dir.create(CFG$out_dir, recursive = TRUE, showWarnings = FALSE)

hr("GBIF MAMMAL OCCURRENCE DOWNLOAD")
say("Started %s", format(Sys.time(), "%Y-%m-%d %H:%M"))


# =============================================================================
# 1. CREDENTIALS
# =============================================================================
cred <- c(user = Sys.getenv("GBIF_USER"),
          pwd  = Sys.getenv("GBIF_PWD"),
          mail = Sys.getenv("GBIF_EMAIL"))

if (any(cred == "")) {
  say("\nMissing GBIF credentials: %s",
      paste(names(cred)[cred == ""], collapse = ", "))
  say("Add to ~/.Renviron (usethis::edit_r_environ()) and restart R:")
  say("  GBIF_USER=yourusername")
  say("  GBIF_PWD=yourpassword")
  say("  GBIF_EMAIL=you@example.org")
  stop("GBIF credentials not set.")
}
say("\n1. Credentials found for user: %s", cred[["user"]])


# =============================================================================
# 2. RESOLVE THE TAXON KEY
# =============================================================================
# Looked up rather than hardcoded. GBIF backbone keys are stable in practice
# but a lookup costs one call and removes a silent-failure mode: a wrong
# hardcoded key returns a valid download of the wrong taxon.
bb <- name_backbone(name = CFG$class, rank = "class")
if (is.null(bb$usageKey) || !identical(bb$canonicalName, CFG$class))
  stop("Could not resolve '", CFG$class, "' in the GBIF backbone.")
taxon_key <- bb$usageKey

say("\n2. Taxon resolved: %s -> usageKey %s (%s)",
    bb$canonicalName, taxon_key, bb$status)


# =============================================================================
# 3. PREVIEW THE VOLUME
# =============================================================================
# occ_search(limit = 0) returns the count without fetching records. Worth
# knowing before committing to a download - Mexico alone (CONABIO) is large.
hr("3. RECORD COUNTS BEFORE DOWNLOADING")

counts <- vapply(CFG$countries, function(cc) {
  r <- occ_search(taxonKey = taxon_key, country = cc,
                  hasCoordinate = TRUE, hasGeospatialIssue = FALSE, limit = 0)
  as.integer(r$meta$count)
}, integer(1))

print(data.frame(country = names(counts),
                 records = format(counts, big.mark = ",")), row.names = FALSE)
say("\n   TOTAL (approximate, before download-time filters): %s",
    format(sum(counts), big.mark = ","))

if (sum(counts) > 2e7) {
  say("\n   >>> Over 20 million records. SIMPLE_CSV will be several GB.")
  say("   >>> Consider tightening to a bounding box or a year floor.")
}


# =============================================================================
# 4. REQUEST THE DOWNLOAD
# =============================================================================
hr("4. SUBMITTING DOWNLOAD REQUEST")
say("Predicates:")
say("  taxonKey          = %s  (%s)", taxon_key, CFG$class)
say("  country           in %s", paste(CFG$countries, collapse = ", "))
say("  hasCoordinate     = TRUE")
say("  hasGeospatialIssue= FALSE")
say("  occurrenceStatus  = PRESENT")
say("  format            = SIMPLE_CSV")
say("\nNo year, basisOfRecord or uncertainty filter - those are applied")
say("downstream so they can be changed without re-downloading.")

dl <- occ_download(
  pred("taxonKey", taxon_key),
  pred_in("country", CFG$countries),
  pred("hasCoordinate", TRUE),
  pred("hasGeospatialIssue", FALSE),
  pred("occurrenceStatus", "PRESENT"),
  format = "SIMPLE_CSV",
  user = cred[["user"]], pwd = cred[["pwd"]], email = cred[["mail"]]
)

dl_key <- as.character(dl)
say("\n   Request submitted. Key: %s", dl_key)
say("   Track at: https://www.gbif.org/occurrence/download/%s", dl_key)

# Persist the key immediately, so a crash or timeout does not lose it
writeLines(dl_key, file.path(CFG$out_dir, "gbif_download_key.txt"))
say("   Key saved to gbif_download_key.txt (recover with occ_download_wait())")


# =============================================================================
# 5. WAIT, THEN RETRIEVE
# =============================================================================
hr("5. WAITING FOR GBIF TO PREPARE THE DOWNLOAD")
say("Typically 15 min to a few hours. Safe to interrupt - the key is saved,")
say("and you can resume with:")
say("  key <- readLines('%s')", file.path(CFG$out_dir, "gbif_download_key.txt"))
say("  occ_download_wait(key); occ_download_get(key, path = '%s')", CFG$out_dir)

occ_download_wait(dl_key, status_ping = 60, quiet = FALSE)

meta <- occ_download_meta(dl_key)
say("\n   Ready. %s records, %s",
    format(meta$totalRecords, big.mark = ","),
    format(structure(meta$size, class = "object_size"), units = "auto"))

zip_path <- occ_download_get(dl_key, path = CFG$out_dir, overwrite = TRUE)
say("   Downloaded: %s", as.character(zip_path))


# =============================================================================
# 6. RECORD THE CITATION
# =============================================================================
# The DOI is the point of using this API. Without it the occurrence numbers
# are not reproducible or citable.
hr("6. CITATION")

cit <- tibble(
  download_key  = dl_key,
  doi           = meta$doi,
  n_records     = meta$totalRecords,
  n_datasets    = meta$numberDatasets %||% NA_integer_,
  requested     = as.character(meta$created),
  taxon         = CFG$class,
  countries     = paste(CFG$countries, collapse = ";"),
  citation      = sprintf(
    "GBIF.org (%s) GBIF Occurrence Download https://doi.org/%s",
    format(Sys.Date(), "%d %B %Y"), meta$doi)
)
write.csv(cit, file.path(CFG$out_dir, "gbif_download_citation.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

say("DOI      : %s", meta$doi)
say("Records  : %s", format(meta$totalRecords, big.mark = ","))
say("Datasets : %s", cit$n_datasets)
say("\nCITE AS:")
say("  %s", cit$citation)
say("\nSaved to gbif_download_citation.csv - this belongs in the report methods.")

say("\n=== DOWNLOAD COMPLETE ===")
say("Next: build_master_data_mammals_occ_v1.R (cleaning, thinning, rarefaction)")
say("Finished %s", format(Sys.time(), "%Y-%m-%d %H:%M"))
