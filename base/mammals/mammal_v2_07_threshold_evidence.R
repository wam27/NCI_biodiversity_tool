# =============================================================================
# mammal_v2_07_threshold_evidence.R     READ-ONLY.  Runs in about 1-2 minutes.
#
# QUESTION: what is the right cut-off for "range-restricted" mammals, and is
#           50,000 km2 too high for mammals when birds have larger ranges?
#
# It lays the evidence side by side:
#  1. Range-size distribution of: all mammals worldwide (IUCN ranges), the mammals
#     of the five countries (MDD maps), the mammals of the protected areas, the birds
#     of the dashboard, and the reptile / amphibian thresholds if their files exist.
#  2. The KBA rule (25th percentile, floor 10,000, cap 50,000) applied to each.
#  3. The share of each group that sits below 10,000 / 20,000 / 30,000 / 50,000 km2.
#  4. How much the priority protected areas change with the threshold.
#  5. A picture (png) of the cumulative distributions.
# Send me  mammal_v2_07_threshold_evidence_log.txt  and the png (v2 folder).
# =============================================================================
suppressPackageStartupMessages({ library(arrow) })
ROOT <- "Z:/NCI_2026/Data"; LST <- file.path(ROOT, "Lists/List of Mammals"); OUT <- file.path(LST, "v2")
rd  <- function(f) read.csv(f, check.names = FALSE, stringsAsFactors = FALSE, encoding = "UTF-8")
hdr <- function(t) cat("\n=====", t, "=====\n")
FLOOR <- 10000; CAP <- 50000
TS <- c(10000, 20000, 30000, 50000)

summ <- function(lab, v) {
  v <- v[!is.na(v) & v > 0]
  q25 <- unname(quantile(v, .25, type = 7))
  data.frame(population = lab, n = length(v), q10 = round(quantile(v, .10)), q25 = round(q25),
             median = round(median(v)), pct_le_10k = round(100 * mean(v <= 1e4), 1),
             pct_le_20k = round(100 * mean(v <= 2e4), 1), pct_le_30k = round(100 * mean(v <= 3e4), 1),
             pct_le_50k = round(100 * mean(v <= 5e4), 1), kba_threshold = round(min(max(q25, FLOOR), CAP)),
             row.names = NULL)
}

main <- function() {
  bb <- rd(file.path(OUT, "mammal_v2_backbone_v23.csv"))
  ra <- rd(file.path(OUT, "mammal_v2_range_area_v23.csv"))
  lg <- read.csv(file.path(OUT, "mammal_v2_species_area_long.csv"), stringsAsFactors = FALSE)
  iu <- as.data.frame(arrow::read_parquet(file.path(LST, "mam_spp_slim.parquet")))
  pops <- list()

  hdr("1. Range-size distributions (whole-range area, km2)")
  pops[["Mammals: whole world (IUCN ranges, no marine)"]] <- iu$range_area_km2[iu$is_marine_only %in% FALSE]
  b2 <- merge(ra, bb[, c("id23", "in_nci_country")], by = "id23")
  pops[["Mammals: 5 countries (MDD maps)"]] <- b2$area_km2[b2$in_nci_country %in% TRUE & b2$realm_class != "marine"]
  pa_ids <- unique(lg$id23[lg$layer == "pa" & lg$realm_class != "marine"])
  pops[["Mammals: species of the protected areas (MDD)"]] <- ra$area_km2[ra$id23 %in% pa_ids]

  bpath <- file.path(ROOT, "Lists/List of Birds/spp_slim.parquet")
  if (file.exists(bpath)) {
    bs <- as.data.frame(arrow::read_parquet(bpath))
    cat("bird table columns containing 'range' or 'km':\n"); print(grep("range|km", names(bs), ignore.case = TRUE, value = TRUE))
    cand <- grep("range.*(km|area)|(km|area).*range", names(bs), ignore.case = TRUE, value = TRUE)
    if (length(cand)) { cat("using bird column:", cand[1], "\n"); pops[["Birds: dashboard species (5 countries)"]] <- as.numeric(bs[[cand[1]]]) }
  } else cat("bird table not found at", bpath, "\n")

  tab <- do.call(rbind, lapply(names(pops), function(n) summ(n, pops[[n]])))
  print(tab, row.names = FALSE)

  cat("\nThreshold files from the reptile / amphibian runs (if present):\n")
  for (f in list.files(file.path(ROOT, "Lists"), pattern = "^range_threshold_.*\\.csv$", recursive = TRUE, full.names = TRUE)) {
    cat("\n", sub(ROOT, "", f, fixed = TRUE), "\n"); print(tryCatch(read.csv(f), error = function(e) NULL), row.names = FALSE)
  }

  hdr("2. How the KBA rule reads, by population")
  cat("KBA Guidelines 2.5.1: restricted range = at or below the 25th percentile of the taxonomic group's\n",
      "GLOBAL range sizes, never above 50,000 and never below 10,000 km2.\n", sep = "")
  print(tab[, c("population", "n", "q25", "kba_threshold")], row.names = FALSE)

  hdr("3. Where do the candidate thresholds fall inside each group? (% of species at or below)")
  print(tab[, c("population", "pct_le_10k", "pct_le_20k", "pct_le_30k", "pct_le_50k")], row.names = FALSE)

  hdr("4. Do the priority protected areas depend on the threshold?")
  pa <- lg[lg$layer == "pa" & lg$realm_class != "marine", ]
  thr <- c(10000, 20000, 30000, 50000, 75000)
  M <- sapply(thr, function(t) tapply(pa$range_km2 <= t, pa$area_code, sum, na.rm = TRUE))
  colnames(M) <- format(thr, big.mark = ",", trim = TRUE)
  ref <- M[, "50,000"]
  nsp <- sapply(thr, function(t) length(unique(pa$id23[pa$range_km2 <= t])))
  rr <- data.frame(threshold_km2 = thr, species_in_PAs = nsp,
                   areas_with_any = colSums(M > 0),
                   spearman_vs_50k = round(sapply(seq_along(thr), function(k) cor(M[, k], ref, method = "spearman")), 2),
                   top10_shared_with_50k = sapply(seq_along(thr), function(k)
                     length(intersect(names(sort(M[, k], decreasing = TRUE))[1:10], names(sort(ref, decreasing = TRUE))[1:10]))),
                   top_area = sapply(seq_along(thr), function(k) names(which.max(M[, k]))))
  print(rr, row.names = FALSE)

  hdr("5. Picture")
  png(file.path(OUT, "mammal_v2_threshold_ecdf.png"), width = 1800, height = 1100, res = 200)
  cols <- c("#1b6ca8", "#d1495b", "#2a9d8f", "#7a7a7a")
  plot(NA, xlim = c(3, 8), ylim = c(0, 1), xlab = "Whole-range area (km2, log scale)", ylab = "Share of species at or below",
       xaxt = "n", main = "Range sizes: how many species fall below each cut-off?")
  axis(1, at = 3:8, labels = c("1,000", "10,000", "100,000", "1 million", "10 million", "100 million"))
  for (k in seq_along(pops)) {
    v <- sort(log10(pops[[k]][!is.na(pops[[k]]) & pops[[k]] > 0]))
    lines(v, seq_along(v) / length(v), col = cols[k], lwd = 2.5)
  }
  abline(v = log10(c(1e4, 2e4, 5e4)), lty = c(3, 2, 1), col = "grey30"); abline(h = 0.25, lty = 3, col = "grey60")
  text(log10(c(1e4, 2e4, 5e4)), 0.04, c("10k", "20k", "50k"), pos = 4, cex = 0.8)
  legend("bottomright", legend = names(pops), col = cols[seq_along(pops)], lwd = 2.5, cex = 0.7, bty = "n")
  dev.off()
  cat("saved:", file.path(OUT, "mammal_v2_threshold_ecdf.png"), "\n")
}
LOG <- file.path(OUT, "mammal_v2_07_threshold_evidence_log.txt")
sink(LOG, split = TRUE)
tryCatch(main(), error = function(e) cat("\nSTOPPED:", conditionMessage(e), "\n"), finally = sink())
