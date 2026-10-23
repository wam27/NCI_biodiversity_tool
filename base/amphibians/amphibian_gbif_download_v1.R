#..............................................................................
#                NCI BIODIVERSITY DASHBOARD — AMPHIBIAN OCCURRENCES
#                        amphibian_gbif_download_v1.R
#..............................................................................
#
# WHAT THIS DOES: asks GBIF for ONE citable download (with a DOI) of every
# georeferenced amphibian record in Colombia, Ecuador, Peru, Bolivia and
# Mexico, waits for it, saves it, and writes the citation for the report.
# Same method as mammals and reptiles (occ_download, NOT occ_search, which
# stops at 100,000 records and gives no DOI).
#
# Start it NOW: it does not depend on the range master, and GBIF can take
# from minutes to a few hours to prepare the file.
#
# ONE-TIME SETUP (you already did it for mammals/reptiles): .Renviron with
#   GBIF_USER=…   GBIF_PWD=…   GBIF_EMAIL=…
#..............................................................................

library(rgbif)

setwd("Z:/NCI_2026/")
OUT_DIR  <- "Data/Occurrences/AMPHIBIANS_GBIF/raw/"
NCI_ISO2 <- c("CO", "EC", "PE", "BO", "MX")
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

#### 1. GBIF key for amphibians ####
# v1.1 (15 Oct 2026): "Amphibia" is ALSO the name of several old, unused
# genera (snails, insects, a plant). GBIF's matcher then answers "Multiple
# equal matches" and returns NO key (matchType NONE) — the error you saw.
# Fix: ask GBIF for all candidates (verbose) and keep the one that is
# ACCEPTED, in Animalia, with the expected rank (class for Amphibia, order for
# the three orders). If that still fails, use GBIF's long-standing keys
# (Amphibia = 131, Anura = 952, Caudata = 953, Gymnophiona = 775); the record
# counts printed below are the safety check that the keys are right.
FALLBACK_KEYS <- c(Amphibia = 131, Anura = 952, Caudata = 953, Gymnophiona = 775)
groups <- c(Amphibia = "CLASS", Anura = "ORDER", Caudata = "ORDER", Gymnophiona = "ORDER")

pick_key <- function(nm, want_rank) {
  r <- tryCatch(name_backbone(name = nm, kingdom = "Animalia", verbose = TRUE), error = function(e) NULL)
  if (!is.null(r) && NROW(r)) {
    r <- as.data.frame(r)
    get <- function(col) if (col %in% names(r)) as.character(r[[col]]) else rep(NA_character_, nrow(r))
    ok <- toupper(get("rank")) == want_rank & get("kingdom") %in% "Animalia" &
          toupper(get("status")) %in% c("ACCEPTED", NA) &
          (get("canonicalName") %in% nm | get("scientificName") %in% nm)
    ok[is.na(ok)] <- FALSE
    if (any(ok)) {
      k <- suppressWarnings(as.integer(get("usageKey")[which(ok)[1]]))
      if (!is.na(k)) { message(sprintf("  %-11s key=%d  (GBIF match, rank %s)", nm, k, want_rank)); return(k) }
    }
  }
  message(sprintf("  %-11s key=%d  (GBIF match failed -> long-standing GBIF key used; check the counts below)",
                  nm, FALLBACK_KEYS[[nm]]))
  unname(FALLBACK_KEYS[[nm]])
}
keys <- sapply(names(groups), function(nm) pick_key(nm, groups[[nm]]))

# Double check: GBIF itself must say each key is the expected taxon
for (nm in names(keys)) {
  u <- tryCatch(name_usage(key = keys[[nm]])$data, error = function(e) NULL)
  if (!is.null(u)) {
    message(sprintf("  check: key %d = %s (%s, %s)", keys[[nm]], u$canonicalName[1], u$rank[1], u$kingdom[1]))
    if (!identical(u$canonicalName[1], nm)) stop("Key ", keys[[nm]], " is not ", nm, " — copy these lines to Claude.")
  }
}

# Sanity check before downloading: georeferenced records per group x country.
# Expect Amphibia ~= Anura + Caudata + Gymnophiona; Anura dominates; Caudata
# is large only in Mexico (Ambystoma, Pseudoeurycea...) and Colombia/Ecuador
# (Bolitoglossa); Gymnophiona is tiny everywhere.
cnt <- sapply(keys, function(k) sapply(NCI_ISO2, function(cc)
  occ_search(taxonKey = k, country = cc, hasCoordinate = TRUE, limit = 0)$meta$count))
message("\nGeoreferenced GBIF records per group (columns) and country (rows):")
print(cnt)
if (all(cnt[, "Amphibia"] == 0)) stop("Amphibia returned no records — wrong key. Tell Claude.")
gap <- cnt[, "Amphibia"] - rowSums(cnt[, c("Anura", "Caudata", "Gymnophiona")])
if (any(abs(gap) > 0.01 * cnt[, "Amphibia"]))
  message("NOTE: Amphibia differs from the sum of the 3 orders by >1% in some country (records identified only ",
          "to class, or a backbone quirk). The download uses ALL four keys, so nothing is lost.")

#### 2. Request the download ####
# Same filters as reptiles. Only fossils and captive (living-specimen)
# records are excluded here; the 10-km uncertainty filter is applied LATER,
# after an audit (iNaturalist blurs threatened species by ~20 km, and many
# Andean frogs are threatened). MATERIAL_CITATION is kept (real wild records
# cited in the literature). SIMPLE_CSV keeps 'establishmentMeans', which the
# cleaning script uses to drop introduced bullfrogs and Galapagos tree frogs.
req <- occ_download(
  pred_in("taxonKey", unname(keys)),
  pred_in("country", NCI_ISO2),
  pred("hasCoordinate", TRUE),
  pred("hasGeospatialIssue", FALSE),
  pred("occurrenceStatus", "PRESENT"),
  pred_not(pred_in("basisOfRecord", c("FOSSIL_SPECIMEN", "LIVING_SPECIMEN"))),
  format = "SIMPLE_CSV"
)
print(req)
writeLines(as.character(req), file.path(OUT_DIR, "gbif_download_key.txt"))

#### 3. Wait, download, record the citation ####
# You can close R while waiting. To resume later:
#   req <- readLines("Data/Occurrences/AMPHIBIANS_GBIF/raw/gbif_download_key.txt")
# then run from here.
occ_download_wait(req, status_ping = 60)
zip_path <- occ_download_get(req, path = OUT_DIR, overwrite = FALSE)

meta <- occ_download_meta(req)
cit <- tryCatch(gbif_citation(meta)$download,
                error = function(e) sprintf("GBIF.org (%s) GBIF Occurrence Download https://doi.org/%s",
                                            format(Sys.Date(), "%d %B %Y"), meta$doi))
writeLines(c(paste("Download key:", meta$key), paste("DOI:", meta$doi),
             paste("Records:", meta$totalRecords), paste("Datasets:", meta$numberDatasets),
             paste("Created:", meta$created), "", "Cite as:", cit),
           file.path(OUT_DIR, "gbif_download_citation.txt"))
message(sprintf("\nDone: %s records from %s datasets. DOI %s",
                format(meta$totalRecords, big.mark = ","), meta$numberDatasets, meta$doi))
