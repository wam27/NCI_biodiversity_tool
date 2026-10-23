# =============================================================================
# mammal_v2_03b_global_range_quartile.R
#
# WHY: the KBA rule uses the 25th percentile of range sizes of ALL species of the
#      group worldwide. Script 07 gave 16,925 km2 using IUCN ranges. Our richness uses
#      MDD ranges (on average ~12% larger than IUCN's), so the cut-off should be
#      computed on the SAME source. This measures every non-marine map of
#      MDD_Global.gpkg (6,360 maps, 27 GB) and computes the quartile from them.
# Resumable (progress is saved). Expect 1-3 hours. Keep the computer awake.
# Send me  mammal_v2_03b_global_range_quartile_log.txt  (v2 folder).
# =============================================================================
suppressPackageStartupMessages({ library(sf) })
ROOT <- "Z:/NCI_2026/Data"; LST <- file.path(ROOT, "Lists/List of Mammals"); OUT <- file.path(LST, "v2")
SRC  <- file.path(ROOT, "Ranges/MAMMALS_MDD/MDD_Global.gpkg")
CK   <- file.path(OUT, "range_area_global_checkpoint.csv")
PROG <- file.path(OUT, "range_area_global_progress.txt")
BATCH <- 50
EQUAL_AREA_CRS <- "+proj=eqearth +datum=WGS84 +units=m +no_defs"
FLOOR <- 10000; CAP <- 50000
MARINE_FAMILIES <- tolower(c("Balaenidae", "Balaenopteridae", "Eschrichtiidae", "Neobalaenidae", "Physeteridae",
  "Kogiidae", "Ziphiidae", "Delphinidae", "Phocoenidae", "Monodontidae", "Iniidae", "Pontoporiidae",
  "Platanistidae", "Lipotidae", "Trichechidae", "Dugongidae", "Otariidae", "Phocidae", "Odobenidae"))
FRESHWATER_OVERRIDE <- c("Inia geoffrensis", "Inia boliviensis", "Inia araguaiaensis", "Sotalia fluviatilis", "Trichechus inunguis")
sf::sf_use_s2(FALSE)
say <- function(...) cat(sprintf(...), "\n", sep = "")
hdr <- function(t) cat("\n=====", t, "=====\n")
norm <- function(x) trimws(gsub("_", " ", x))
rd <- function(f) read.csv(f, check.names = FALSE, stringsAsFactors = FALSE, encoding = "UTF-8")

area_one <- function(g) {
  a <- tryCatch(as.numeric(sf::st_area(sf::st_transform(g, EQUAL_AREA_CRS))) / 1e6, error = function(e) NA_real_)
  fb <- 0L
  if (is.na(a) || a <= 0) { fb <- 1L
    a <- tryCatch(as.numeric(sf::st_area(sf::st_transform(sf::st_make_valid(g), EQUAL_AREA_CRS))) / 1e6, error = function(e) NA_real_) }
  c(a, fb)
}

main <- function() {
  hdr("1. Measure the non-marine maps of MDD_Global")
  lay <- sf::st_layers(SRC); lyr <- lay$name[1]
  mx <- as.integer(as.data.frame(sf::st_read(SRC, quiet = TRUE, query = sprintf('SELECT MAX(fid) AS m FROM "%s"', lyr)))$m[1])
  say("layer %s: %d maps, highest fid %d", lyr, lay$features[1], mx)
  batches <- seq(0L, mx, by = BATCH)
  start <- if (file.exists(PROG)) as.integer(readLines(PROG, 1)) + BATCH else 0L
  t0 <- Sys.time()
  for (off in batches[batches >= start]) {
    x <- sf::st_read(SRC, quiet = TRUE, query = sprintf('SELECT * FROM "%s" WHERE fid >= %d AND fid < %d', lyr, off, off + BATCH))
    if (nrow(x)) {
      keep <- !(tolower(x$family) %in% MARINE_FAMILIES) | norm(x$sciname) %in% FRESHWATER_OVERRIDE
      x <- x[keep, ]
    }
    if (nrow(x)) {
      g <- sf::st_geometry(x)
      r <- t(vapply(seq_along(g), function(i) area_one(g[i]), numeric(2)))
      res <- data.frame(sciname = x$sciname, family = x$family, area_km2 = r[, 1], repaired = r[, 2])
      write.table(res, CK, sep = ",", row.names = FALSE, col.names = !file.exists(CK),
                  append = file.exists(CK), qmethod = "double")
    }
    writeLines(as.character(off), PROG)
    say("fid %d-%d done | %.1f min this session", off, off + BATCH - 1, as.numeric(difftime(Sys.time(), t0, units = "mins")))
  }
  ck <- read.csv(CK, stringsAsFactors = FALSE); ck <- ck[!duplicated(ck$sciname), ]; ck$name12 <- norm(ck$sciname)
  say("non-marine maps measured: %d | no area: %d | repaired: %d", nrow(ck), sum(is.na(ck$area_km2)), sum(ck$repaired == 1))

  hdr("2. Global quartile on MDD maps")
  m12 <- rd(file.path(ROOT, "Ranges/MAMMALS_MDD/MDD_v1.2_all_6485species.csv")); m12$name12 <- norm(m12$sciName)
  bad <- m12$name12[m12$extinct %in% 1 | m12$domestic %in% 1]
  say("extinct or domestic species removed from the population: %d", sum(ck$name12 %in% bad))
  v <- ck$area_km2[!ck$name12 %in% bad & !is.na(ck$area_km2) & ck$area_km2 > 0]
  q25 <- unname(quantile(v, .25, type = 7)); used <- min(max(q25, FLOOR), CAP)
  say("species: %d | Q10 %s | Q25 %s | median %s", length(v), format(round(quantile(v, .1)), big.mark = ","),
      format(round(q25), big.mark = ","), format(round(median(v)), big.mark = ","))
  for (t in c(1e4, 2e4, 3e4, 5e4)) say("  share of world mammals at or below %s km2: %.1f%%", format(t, big.mark = ","), 100 * mean(v <= t))
  say("THRESHOLD (KBA rule, MDD global maps): %s km2   [IUCN-based value was 16,925]", format(round(used), big.mark = ","))
  write.csv(data.frame(n = length(v), q25_km2 = round(q25), threshold_km2 = round(used)),
            file.path(OUT, "mammal_v2_range_threshold_global.csv"), row.names = FALSE)

  hdr("3. What it means for the protected areas")
  lg <- read.csv(file.path(OUT, "mammal_v12_species_area_long.csv"), stringsAsFactors = FALSE)   # made by script 09
  pa <- lg[lg$layer == "pa" & lg$realm_class != "marine", ]
  sp <- unique(pa[, c("id12", "sci_name", "range_km2")])
  say("PA species: %d", nrow(sp))
  grid <- sort(unique(c(1e4, round(used), 2e4, 3e4, 5e4)))
  for (t in grid) say("  restricted at %s km2: %d species", format(t, big.mark = ","), sum(sp$range_km2 <= t, na.rm = TRUE))
  # threshold-free ranking: range rarity = sum of 1/range area
  rr <- tapply(1 / pa$range_km2, pa$area_code, sum)
  cnt <- sapply(grid, function(t) tapply(pa$range_km2 <= t, pa$area_code, sum))
  cat("\nSpearman between each area's range rarity (no threshold) and its restricted-species count:\n")
  print(data.frame(threshold_km2 = grid, spearman_with_rarity = round(sapply(seq_along(grid), function(k) cor(rr, cnt[, k], method = "spearman")), 2)), row.names = FALSE)
  cat("\nTop 10 areas by range rarity:\n"); print(round(sort(rr, decreasing = TRUE)[1:10] * 1e5, 2))
  cat("(rarity x 100,000)\n")
  tt <- sp[sp$range_km2 <= used, ]; tt <- tt[order(tt$range_km2), ]
  write.csv(tt, file.path(OUT, "mammal_v2_range_restricted_pa_species.csv"), row.names = FALSE)
  say("list of restricted PA species saved (%d)", nrow(tt))
}
LOG <- file.path(OUT, "mammal_v2_03b_global_range_quartile_log.txt")
sink(LOG, split = TRUE)
tryCatch(main(), error = function(e) cat("\nSTOPPED:", conditionMessage(e), "\n"), finally = sink())
