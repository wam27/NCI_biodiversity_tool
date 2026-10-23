# =============================================================================
# mammal_v2_18h_confirm_iucn_threshold.R   READ-ONLY, about 1 minute.
#
# QUESTION: what is the KBA-rule threshold for mammals when the range source is IUCN?
# KBA Guidelines (IUCN 2019, 2.5.1): restricted range = at or below the 25th percentile of the global range
# sizes of the taxonomic group; never below 10,000 and never above 50,000 km2.
# Script 07 gave 16,925 km2 from the IUCN range column of mam_spp_slim.parquet. This script checks that number:
#  A. what exactly is in that column and population (n, marine, categories);
#  B. does the column equal the ranges we measured ourselves from IUCN_ALL_spatial.gpkg (script 18f)?
#  C. how much does the quartile move with reasonable choices (extinct out, DD out, ...)?
# Send me the console output (saved in the v2 folder as mammal_v2_18h_confirm_iucn_threshold_log.txt).
# =============================================================================
suppressPackageStartupMessages({ library(arrow) })
ROOT <- "Z:/NCI_2026/Data"; LST <- file.path(ROOT, "Lists/List of Mammals"); OUT <- file.path(LST, "v2")
LOG <- file.path(OUT, "mammal_v2_18h_confirm_iucn_threshold_log.txt")
FLOOR <- 10000; CAP <- 50000
hdr <- function(t) cat("\n=====", t, "=====\n")
q25 <- function(v) unname(quantile(v[!is.na(v) & v > 0], 0.25, type = 7))
kba <- function(q) min(max(q, FLOOR), CAP)

main <- function() {
  iu <- as.data.frame(arrow::read_parquet(file.path(LST, "mam_spp_slim.parquet")))
  hdr("A. The IUCN table")
  cat("rows:", nrow(iu), "\ncolumns:", paste(names(iu), collapse = ", "), "\n")
  acol <- intersect(c("range_area_km2", "range_km2", "area_km2"), names(iu))[1]
  cat("range area column used:", acol, "\n")
  print(summary(iu[[acol]]))
  if ("category" %in% names(iu)) { cat("\ncategories:\n"); print(table(iu$category, useNA = "ifany")) }
  if ("is_marine_only" %in% names(iu)) { cat("\nmarine-only flag:\n"); print(table(iu$is_marine_only, useNA = "ifany")) }

  hdr("B. Does this column equal the ranges measured from IUCN_ALL_spatial.gpkg?")
  ck <- file.path(OUT, "iucn_range_area_checkpoint.csv")
  if (file.exists(ck)) {
    me <- read.csv(ck, stringsAsFactors = FALSE, encoding = "UTF-8"); me <- me[!is.na(me$area_km2), ]
    j <- match(me$sci_name, iu$sci_name); ok <- !is.na(j)      # the table's name column is sci_name (not name)
    r <- me$area_km2[ok] / iu[[acol]][j[ok]]
    cat(sprintf("species in both: %d | median ratio (gpkg / slim): %.3f | within 5%%: %.0f%% | within 10%%: %.0f%%\n",
                sum(ok), median(r, na.rm = TRUE), 100 * mean(abs(r - 1) < 0.05, na.rm = TRUE), 100 * mean(abs(r - 1) < 0.10, na.rm = TRUE)))
    bad <- data.frame(name = me$sci_name[ok], gpkg_km2 = round(me$area_km2[ok]), slim_km2 = round(iu[[acol]][j[ok]]), ratio = round(r, 3))
    bad <- bad[!is.na(bad$ratio) & abs(bad$ratio - 1) > 0.25, ]
    cat(sprintf("species differing by more than 25%%: %d (first 15)\n", nrow(bad))); print(head(bad[order(bad$ratio), ], 15), row.names = FALSE)
  } else cat("iucn_range_area_checkpoint.csv not found (run script 18f first)\n")

  hdr("C. The quartile under reasonable choices (world, IUCN ranges)")
  base <- iu[!(iu$is_marine_only %in% TRUE) & !is.na(iu[[acol]]) & iu[[acol]] > 0, ]
  pops <- list(
    "all non-marine (as script 07)"            = base,
    "without EX / EW"                           = base[!(base$category %in% c("EX", "EW")), ],
    "without DD (data deficient)"               = base[!(base$category %in% c("DD", "NE")), ],
    "without EX / EW / DD"                      = base[!(base$category %in% c("EX", "EW", "DD", "NE")), ],
    "DD species only"                           = base[base$category %in% "DD", ],
    "threatened + NT + LC only (CR EN VU NT LC)" = base[base$category %in% c("CR", "EN", "VU", "NT", "LC"), ])
  tab <- do.call(rbind, lapply(names(pops), function(n) { v <- pops[[n]][[acol]]
    data.frame(population = n, n = length(v), q25_km2 = round(q25(v)), kba_value = round(kba(q25(v))),
               pct_le_20k = round(100 * mean(v <= 20000), 1), row.names = NULL) }))
  print(tab, row.names = FALSE)
  v <- base[[acol]]
  cat(sprintf("\nShare of the world's non-marine mammals at or below: 10,000 = %.1f%% | 15,000 = %.1f%% | 16,925 = %.1f%% | 20,000 = %.1f%% | 30,000 = %.1f%%\n",
              100 * mean(v <= 1e4), 100 * mean(v <= 15000), 100 * mean(v <= 16925), 100 * mean(v <= 2e4), 100 * mean(v <= 3e4)))
  cat("\nREAD: if the quartile stays between about 15,000 and 19,000 km2 in every row, the KBA value is stable and\n",
      "20,000 is a fair rounding (it covers about a quarter of the world's mammals). A big jump in one row = say so in the report.\n", sep = "")
}
sink(LOG, split = TRUE)
tryCatch(main(), error = function(e) cat("\nSTOPPED:", conditionMessage(e), "\n"), finally = sink())
