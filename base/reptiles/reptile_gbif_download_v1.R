#..............................................................................
#                 NCI BIODIVERSITY DASHBOARD — REPTILE OCCURRENCES
#                        reptile_gbif_download_v1.R
#..............................................................................
#
# WHAT THIS DOES: asks GBIF to prepare ONE citable download (with a DOI) of
# every georeferenced reptile record in Colombia, Ecuador, Peru, Bolivia and
# Mexico, waits for it, saves it, and writes the citation you must put in
# any report. Same method as the mammal pipeline (occ_download, NOT
# occ_search: occ_search stops at 100,000 records and gives no DOI).
#
# This is ONLY step 1 of the occurrence pipeline. Cleaning, taxonomy and the
# predicted-vs-recorded comparison (the equivalent of
# build_master_data_mammals_occ_v6.R) come next, once
# build_master_data_reptiles_v1.R has produced the taxonomy crosswalk.
# Start this now anyway: GBIF can take from minutes to a few hours to
# prepare the file, and it does not depend on anything else.
#
# ONE-TIME SETUP — your GBIF login in .Renviron (you did this for mammals):
#   GBIF_USER=your_username
#   GBIF_PWD=your_password
#   GBIF_EMAIL=your_email
# (usethis::edit_r_environ() opens the file; restart R after saving.)
#..............................................................................

library(rgbif)

setwd("Z:/NCI_2026/")
OUT_DIR  <- "Data/Occurrences/REPTILES_GBIF/raw/"
NCI_ISO2 <- c("CO", "EC", "PE", "BO", "MX")
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

#### 1. Find the GBIF keys for the three reptile groups ####
# We ask for the three groups rather than the class "Reptilia": GBIF is
# migrating to a new taxonomic backbone and reptile classification differs
# between backbones (Oct 2026: GBIF now labels Squamata a CLASS, key 11592253).
# The rank LABEL does not matter for the download — the taxonKey filter takes
# every record below the group, whatever its rank. What matters is (a) an
# EXACT name match and (b) that the group really holds reptile records,
# which the counts printed below let you check by eye.
# (Amphisbaenians — worm lizards — are inside Squamata, so they are included.)
groups <- c("Squamata", "Testudines", "Crocodylia")
keys <- sapply(groups, function(o) {
  r <- name_backbone(name = o)
  message(sprintf("  %-11s key=%s  rank=%s  match=%s  kingdom=%s", o, r$usageKey, r$rank, r$matchType,
                  if (!is.null(r$kingdom)) r$kingdom else "?"))
  if (!identical(toupper(r$matchType), "EXACT") ||
      toupper(r$rank) %in% c("FAMILY", "GENUS", "SPECIES") ||
      (!is.null(r$kingdom) && !identical(r$kingdom, "Animalia")))
    stop("GBIF did not return an exact match for the reptile group ", o,
         " — copy the line printed above to Claude.")
  r$usageKey
})

# Sanity check BEFORE downloading: georeferenced records per group and
# country. Expect tens of thousands for Squamata in each country, fewer for
# turtles and far fewer for crocodilians. Zeros everywhere = wrong key: stop.
cnt <- sapply(keys, function(k) sapply(NCI_ISO2, function(cc)
  occ_search(taxonKey = k, country = cc, hasCoordinate = TRUE, limit = 0)$meta$count))
message("\nGeoreferenced GBIF records per group (columns) and country (rows):")
print(cnt)
if (all(cnt[, "Squamata"] == 0)) stop("Squamata returned no records — wrong key. Tell Claude.")

#### 2. Request the download ####
# Filters applied HERE are only the uncontroversial ones. The coordinate-
# uncertainty filter (<= 10 km for mammals) is deliberately applied LATER,
# in the cleaning script, because for reptiles it needs an audit first:
# iNaturalist automatically blurs the location of threatened and
# trade-targeted species by ~20 km. A blanket 10-km filter would therefore
# remove records preferentially for exactly the threatened species NCI
# reports on. The cleaning script will count that loss per IUCN category.
# basisOfRecord: ONLY fossils and captive (living-specimen) records are
# excluded. MATERIAL_CITATION is a real wild record (a specimen cited in the
# literature) — the mammal handoff (§4.8) found 1,558 valid records would be
# lost by excluding it.
# SIMPLE_CSV includes the 'establishmentMeans' column (native/introduced).
# KEEP it in the cleaning step — the mammal set dropped it and then could not
# screen the invasive hippo automatically (handoff open item 4). For
# reptiles this matters for house geckos (Hemidactylus), the flowerpot snake
# (Indotyphlops braminus) and pet-trade sliders (Trachemys scripta).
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
writeLines(as.character(req), file.path(OUT_DIR, "gbif_download_key.txt"))   # in case R closes

#### 3. Wait, download, record the citation ####
# You can close R while waiting. To resume later, run:
#   req <- readLines("Data/Occurrences/REPTILES_GBIF/raw/gbif_download_key.txt")
# then continue from the next line.
occ_download_wait(req, status_ping = 60)
zip_path <- occ_download_get(req, path = OUT_DIR, overwrite = FALSE)

meta <- occ_download_meta(req)
# (fallback text in case your rgbif version no longer has gbif_citation())
cit <- tryCatch(gbif_citation(meta)$download,
                error = function(e) sprintf("GBIF.org (%s) GBIF Occurrence Download https://doi.org/%s",
                                            format(Sys.Date(), "%d %B %Y"), meta$doi))
writeLines(c(
  paste("Download key:", meta$key),
  paste("DOI:", meta$doi),
  paste("Records:", meta$totalRecords),
  paste("Datasets:", meta$numberDatasets),
  paste("Created:", meta$created),
  "", "Cite as:", cit
), file.path(OUT_DIR, "gbif_download_citation.txt"))

message(sprintf("\nDone: %s records from %s datasets. DOI %s",
                format(meta$totalRecords, big.mark = ","), meta$numberDatasets, meta$doi))
message("Citation saved to gbif_download_citation.txt. Send me that file's contents ",
        "and I'll write the cleaning script against the real column set.")
