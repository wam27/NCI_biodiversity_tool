# =============================================================================
# mammal_v2_13_occ_inventory2.R     PHASE 5, step 2: what did the OLD mammal occurrence
# pipeline already do?  READ-ONLY.  Takes 2-4 minutes.
#
# WHY: the folder Occurrences/MAMMALS_GBIF/output holds ~28 small files from the August
# pipeline (funnel, cleaning audit, name crosswalk, suspects, domestic exclusions, pile-up
# check, guilds, adequacy). Before rebuilding on MDD v1.2 I need to see which cleaning
# decisions are already made (and are good) so I do not redo or contradict them.
# Also fixes a bug of script 12: it printed the AMPHIBIAN download citation.
#
# Send me  mammal_v2_13_occ_inventory2_log.txt  (v2 folder).
# =============================================================================
suppressPackageStartupMessages({ library(arrow); library(dplyr) })
ROOT <- "Z:/NCI_2026/Data"; LST <- file.path(ROOT, "Lists/List of Mammals"); OUT <- file.path(LST, "v2")
OCC  <- file.path(ROOT, "Occurrences/MAMMALS_GBIF"); OUTP <- file.path(OCC, "output")
norm <- function(x) trimws(gsub("_", " ", x))
rd   <- function(f) read.csv(f, check.names = FALSE, stringsAsFactors = FALSE, encoding = "UTF-8")
say  <- function(...) cat(sprintf(...), "\n", sep = ""); hdr <- function(t) cat("\n=====", t, "=====\n")

show <- function(nm, n = 4) {
  p <- file.path(OUTP, nm)
  if (!file.exists(p)) { say("\n--- %s : not found", nm); return(invisible()) }
  z <- tryCatch(read.csv(p, stringsAsFactors = FALSE, check.names = FALSE), error = function(e) NULL)
  if (is.null(z)) { say("\n--- %s : could not be read", nm); return(invisible()) }
  say("\n--- %s : %d rows x %d columns", nm, nrow(z), ncol(z))
  z[] <- lapply(z, function(v) if (is.character(v)) substr(v, 1, 38) else v)
  print(head(z, n), row.names = FALSE)
}

main <- function() {
  hdr("1. The right download citation (mammals)")
  for (f in c("gbif_download_citation.csv", "gbif_download_key.txt")) {
    p <- file.path(OCC, f)
    if (file.exists(p)) { say("%s  (file date %s)", f, format(file.mtime(p), "%Y-%m-%d")); print(readLines(p, n = 8, warn = FALSE)) } else say("%s not found", f)
  }

  hdr("2. Funnel and cleaning audit of the old pipeline")
  show("occ_filter_funnel.csv", 40)
  show("gbif_cleaning_audit.csv", 40)

  hdr("3. Flags inside the cache and how well records match MDD v1.2 names")
  ds <- arrow::open_dataset(file.path(OCC, "cache/gbif_mammals_clean.parquet"))
  x <- ds |> dplyr::select(species, verbatimScientificName, sci_name_iucn, match_type, is_domestic_introduced, is_recent,
                           taxonRank, issue, countryCode, establishmentMeans, basisOfRecord) |> dplyr::collect()
  say("records: %s", format(nrow(x), big.mark = ","))
  for (cc in c("match_type", "is_domestic_introduced", "is_recent", "taxonRank")) { cat(sprintf("\n%s:\n", cc)); print(table(x[[cc]], useNA = "ifany")) }
  cat("\nGBIF issue flags (top 12):\n")
  print(head(sort(table(unlist(strsplit(x$issue[!is.na(x$issue) & nzchar(x$issue)], ";"))), decreasing = TRUE), 12))
  b <- rd(file.path(OUT, "mammal_v12_backbone.csv")); n12 <- b$name12; n23 <- b$name23[!is.na(b$name23) & nzchar(b$name23)]
  cat("\nShare of RECORDS whose name equals a v1.2 / v2.3 name (any mammal in the backbone):\n")
  cv <- sapply(c("species", "verbatimScientificName", "sci_name_iucn"), function(cc) { v <- norm(x[[cc]])
    c(equals_v12 = round(100 * mean(v %in% n12), 1), equals_v23 = round(100 * mean(v %in% n23), 1), empty = round(100 * mean(is.na(v) | !nzchar(v)), 1)) })
  print(t(cv))
  sp <- norm(x$species); um <- sp[!is.na(sp) & nzchar(sp) & !(sp %in% n12)]
  say("\n`species` names that are NOT a v1.2 name: %d distinct names, %s records (%.1f%% of records)", length(unique(um)),
      format(length(um), big.mark = ","), 100 * length(um) / nrow(x))
  tb <- sort(table(um), decreasing = TRUE)[1:25]
  print(data.frame(name = names(tb), records = as.integer(tb), is_v23_name = names(tb) %in% n23), row.names = FALSE)

  hdr("4. Small files of the old pipeline (first rows)")
  for (nm in c("occ_taxonomy_crosswalk.csv", "occ_unmatched_taxa.csv", "occ_suspect_taxa.csv", "occ_ambiguous_genera.csv",
               "occ_crosswalk_rejected.csv", "occ_excluded_domestic.csv", "occ_record_pileup_check.csv", "occ_flagged_coordinates.csv",
               "occ_elevation_outliers.csv", "detection_guild_lookup.csv", "occ_adequacy_demoted.csv", "occ_survey_priority.csv",
               "occ_predicted_never_recorded.csv", "occ_recorded_never_predicted.csv"))
    show(nm, 4)

  hdr("5. Records inside the NCI layers (old pipeline)")
  z <- read.csv(file.path(OUTP, "occ_records_in_areas.csv.gz"), stringsAsFactors = FALSE)
  say("rows: %s | records (unique gbifID): %s", format(nrow(z), big.mark = ","), format(length(unique(z$gbifID)), big.mark = ","))
  r <- do.call(rbind, lapply(split(z, z$layer), function(zz) data.frame(layer = zz$layer[1], rows = nrow(zz), records = length(unique(zz$gbifID)),
          species = length(unique(zz$iucn_name)), areas = length(unique(zz$area_code)))))
  print(r, row.names = FALSE)
}
LOG <- file.path(OUT, "mammal_v2_13_occ_inventory2_log.txt")
sink(LOG, split = TRUE)
tryCatch(main(), error = function(e) cat("\nSTOPPED:", conditionMessage(e), "\n"), finally = sink())
