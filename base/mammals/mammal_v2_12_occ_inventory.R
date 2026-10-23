# =============================================================================
# mammal_v2_12_occ_inventory.R     PHASE 5, step 1: INVENTORY of the GBIF mammal records.
# READ-ONLY. Changes nothing. Takes 1-3 minutes.
#
# WHY: before rebuilding the occurrence analysis (records vs. range maps, survey effort,
# survey adequacy) I need to see exactly what is in the GBIF cache: which columns, how
# many records, which years, how the names are written, and how well those names match
# the MDD v1.2 species of the rebuild. Same inventory-first rule as for the ranges.
#
# Send me  mammal_v2_12_occ_inventory_log.txt  (v2 folder).
# =============================================================================
suppressPackageStartupMessages({ library(arrow); library(dplyr) })
ROOT <- "Z:/NCI_2026/Data"; LST <- file.path(ROOT, "Lists/List of Mammals"); OUT <- file.path(LST, "v2")
OCC  <- file.path(ROOT, "Occurrences")
norm <- function(x) trimws(gsub("_", " ", x))
rd   <- function(f) read.csv(f, check.names = FALSE, stringsAsFactors = FALSE, encoding = "UTF-8")
say  <- function(...) cat(sprintf(...), "\n", sep = ""); hdr <- function(t) cat("\n=====", t, "=====\n")

main <- function() {
  hdr("1. Files under Occurrences/MAMMALS_GBIF")
  f <- list.files(file.path(OCC, "MAMMALS_GBIF"), recursive = TRUE, full.names = TRUE)
  if (!length(f)) stop("Nothing found in ", file.path(OCC, "MAMMALS_GBIF"), " - tell me where the mammal GBIF files are.")
  inf <- data.frame(file = sub(paste0(file.path(OCC, "MAMMALS_GBIF"), "/"), "", f, fixed = TRUE),
                    MB = round(file.size(f) / 1e6, 1), modified = format(file.mtime(f), "%Y-%m-%d"))
  print(head(inf[order(-inf$MB), ], 60), row.names = FALSE)

  hdr("2. The clean GBIF file")
  cand <- c(list.files(OCC, pattern = "gbif_mammals_clean\\.parquet$", recursive = TRUE, full.names = TRUE),
            list.files(LST, pattern = "gbif_mammals_clean\\.parquet$", recursive = TRUE, full.names = TRUE))
  if (!length(cand)) stop("gbif_mammals_clean.parquet not found under Occurrences or the mammal list folder.")
  say("using: %s", cand[1])
  ds <- arrow::open_dataset(cand[1])
  cat("columns:\n"); print(ds$schema)
  x <- dplyr::collect(ds)
  say("records: %s | columns: %d", format(nrow(x), big.mark = ","), ncol(x))

  hdr("3. What the records look like")
  num <- function(v) suppressWarnings(as.numeric(v))
  if ("year" %in% names(x)) { y <- num(x$year); say("year: min %s | median %s | max %s | missing %.1f%% | from 2000 on: %.1f%% | from 1990 on: %.1f%%",
      min(y, na.rm = TRUE), median(y, na.rm = TRUE), max(y, na.rm = TRUE), 100 * mean(is.na(y)), 100 * mean(y >= 2000, na.rm = TRUE), 100 * mean(y >= 1990, na.rm = TRUE)) }
  for (cc in intersect(c("basisOfRecord", "establishmentMeans", "degreeOfEstablishment", "occurrenceStatus", "pathway"), names(x))) {
    cat(sprintf("\n%s:\n", cc)); print(head(sort(table(x[[cc]], useNA = "ifany"), decreasing = TRUE), 12)) }
  if ("countryCode" %in% names(x)) { cat("\ncountryCode (top 12):\n"); print(head(sort(table(x$countryCode, useNA = "ifany"), decreasing = TRUE), 12)) }
  if ("coordinateUncertaintyInMeters" %in% names(x)) { u <- num(x$coordinateUncertaintyInMeters)
    say("\ncoordinate uncertainty: not given %.1f%% | <= 1 km %.1f%% | <= 10 km %.1f%% | > 10 km %.1f%%",
        100 * mean(is.na(u)), 100 * mean(u <= 1000, na.rm = TRUE), 100 * mean(u <= 10000, na.rm = TRUE), 100 * mean(u > 10000, na.rm = TRUE)) }
  if ("datasetKey" %in% names(x)) { cat("\ndatasetKey (top 5 share of records):\n"); print(round(100 * head(sort(table(x$datasetKey), decreasing = TRUE), 5) / nrow(x), 1)) }

  hdr("4. Do the names match the rebuild? (non-marine species of the five countries)")
  b  <- rd(file.path(OUT, "mammal_v12_backbone.csv"))
  lk <- rd(file.path(OUT, "mammal_v12_iucn_link.csv"))
  sp <- lk[lk$realm_class != "marine", c("name12", "name23", "iucn_name")]
  sp$iucn1 <- sub(";.*$", "", sp$iucn_name)
  say("species in the five countries (non-marine): %d", nrow(sp))
  nc <- names(x)[grepl("species|sci|name", names(x), ignore.case = TRUE) & vapply(x, is.character, TRUE)]
  for (cc in nc) {
    v <- unique(norm(x[[cc]])); v <- v[!is.na(v) & nzchar(v)]
    say("%-28s distinct names %6d | species with >=1 record under this column: v1.2 name %4d | v2.3 name %4d | IUCN name %4d",
        cc, length(v), sum(sp$name12 %in% v), sum(sp$name23 %in% v, na.rm = TRUE), sum(sp$iucn1 %in% v))
  }

  hdr("5. Files already derived from these records (old pipeline)")
  for (nm in c("occ_records_in_areas.csv.gz", "occ_effort_by_area_all_layers.csv", "occ_completeness_by_guild_all_layers.csv")) {
    p <- list.files(OCC, pattern = paste0("^", gsub("\\.", "\\\\.", nm), "$"), recursive = TRUE, full.names = TRUE)
    if (!length(p)) { say("%-42s not found", nm); next }
    z <- tryCatch(read.csv(p[1], nrows = 5, stringsAsFactors = FALSE), error = function(e) NULL)
    say("%-42s %s | columns: %s", nm, sub(paste0(OCC, "/"), "", p[1], fixed = TRUE), if (is.null(z)) "(could not read)" else paste(names(z), collapse = ", "))
  }
  cit <- list.files(OCC, pattern = "gbif_download_citation", recursive = TRUE, full.names = TRUE)
  if (length(cit)) { cat("\ncitation file:\n"); print(readLines(cit[1], n = 6, warn = FALSE)) }
}
LOG <- file.path(OUT, "mammal_v2_12_occ_inventory_log.txt")
sink(LOG, split = TRUE)
tryCatch(main(), error = function(e) cat("\nSTOPPED:", conditionMessage(e), "\n"), finally = sink())
