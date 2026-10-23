# =============================================================================
# mammal_v2_03_range_area.R     PHASE 2 of the mammal rebuild.
#
# WHAT IT DOES
#   1. Measures the area (km2, equal-area projection) of every species' MDD range
#      map in MDD_ALL_spatial.gpkg (1,430 maps, 12.5 GB). This is the SLOW part
#      (expect 1-3 hours over the Z: drive). It saves progress after every batch of
#      25 maps. If it stops (sleep, network, you close R), just Source it again:
#      it continues where it stopped.
#   2. Checks the maps are WHOLE-range maps, not maps cut at country borders, by
#      comparing with the IUCN global range areas of the same species.
#   3. Moves the areas from v1.2 names to v2.3 species with the crosswalk.
#   4. Applies the KBA rule: threshold = lowest quartile of the whole-range areas
#      of the species of the five countries (no marine species), clamped to
#      10,000-50,000 km2. Same rule as the reptile script.
#
# HOW TO RUN   Source it in RStudio (Ctrl+Shift+S). Needs packages sf and arrow.
#   Tip: keep the computer awake. Send me  mammal_v2_03_range_area_log.txt  at the end.
# =============================================================================

suppressPackageStartupMessages({ library(sf); library(arrow) })

ROOT <- "Z:/NCI_2026/Data"
LST  <- file.path(ROOT, "Lists/List of Mammals")
SRC  <- file.path(ROOT, "Ranges/MAMMALS_MDD/MDD_ALL_spatial.gpkg")
OUT  <- file.path(LST, "v2")
CK   <- file.path(OUT, "range_area_checkpoint.csv")     # progress file (do not delete)

BATCH          <- 25
EQUAL_AREA_CRS <- "+proj=eqearth +datum=WGS84 +units=m +no_defs"
KBA_FLOOR_KM2  <- 10000
KBA_CAP_KM2    <- 50000
QUANT          <- 0.25
sf::sf_use_s2(FALSE)      # planar repair on lon/lat is faster and safe for area work

say <- function(...) cat(sprintf(...), "\n", sep = "")
hdr <- function(t) cat("\n=====", t, "=====\n")
norm <- function(x) trimws(gsub("_", " ", x))
rd  <- function(f) read.csv(f, check.names = FALSE, stringsAsFactors = FALSE, encoding = "UTF-8")

area_one <- function(g) {
  a <- tryCatch(as.numeric(sf::st_area(sf::st_transform(g, EQUAL_AREA_CRS))) / 1e6,
                error = function(e) NA_real_)
  fb <- 0L
  if (is.na(a) || a <= 0) {                       # repair only when the quick way fails
    fb <- 1L
    a <- tryCatch(as.numeric(sf::st_area(sf::st_transform(sf::st_make_valid(g), EQUAL_AREA_CRS))) / 1e6,
                  error = function(e) NA_real_)
  }
  c(a, fb)
}

main <- function() {
  # ---- 1. MEASURE (resumable) ------------------------------------------------
  hdr("1. Measure the areas of the MDD range maps")
  lay   <- sf::st_layers(SRC); lyr <- lay$name[1]; n_feat <- lay$features[1]
  say("layer %s: %d maps", lyr, n_feat)
  mx <- tryCatch(as.integer(as.data.frame(sf::st_read(SRC, quiet = TRUE,
          query = sprintf('SELECT MAX(fid) AS m FROM "%s"', lyr)))$m[1]), error = function(e) NA_integer_)
  if (is.na(mx)) mx <- n_feat * 2L
  done <- if (file.exists(CK)) read.csv(CK, stringsAsFactors = FALSE) else NULL
  start <- if (is.null(done) || !nrow(done)) 0L else max(done$batch_start) + BATCH
  say("highest fid: %d | already measured: %d maps | resuming at fid %d",
      mx, if (is.null(done)) 0L else nrow(done), start)
  t0 <- Sys.time()
  for (off in seq(start, mx, by = BATCH)) {
    x <- sf::st_read(SRC, quiet = TRUE,
                     query = sprintf('SELECT * FROM "%s" WHERE fid >= %d AND fid < %d', lyr, off, off + BATCH))
    if (!nrow(x)) next
    g <- sf::st_geometry(x)
    r <- t(vapply(seq_along(g), function(i) area_one(g[i]), numeric(2)))
    res <- data.frame(batch_start = off, sciname = x$sciname, area_km2 = r[, 1], repaired = r[, 2])
    write.table(res, CK, sep = ",", row.names = FALSE, col.names = !file.exists(CK),
                append = file.exists(CK), qmethod = "double")
    el <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
    say("fid %d-%d done | %.1f min elapsed this session", off, off + BATCH - 1, el)
  }
  ck <- read.csv(CK, stringsAsFactors = FALSE)
  ck <- ck[!duplicated(ck$sciname), ]
  say("maps measured: %d of %d | repaired geometries: %d | no area: %d",
      nrow(ck), n_feat, sum(ck$repaired == 1), sum(is.na(ck$area_km2)))
  if (nrow(ck) < n_feat) {
    cat("INCOMPLETE - Source the script again to continue.\n"); return(invisible())
  }
  ck$name12 <- norm(ck$sciname)

  # ---- 2. ARE THEY WHOLE-RANGE MAPS? --------------------------------------------
  hdr("2. Check against IUCN global range areas (same species names)")
  ia <- as.data.frame(arrow::read_parquet(file.path(LST, "mam_spp_slim.parquet"),
                                          col_select = c("sci_name", "range_area_km2")))
  ia$name12 <- norm(ia$sci_name)
  cmp <- merge(ck[, c("name12", "area_km2")], ia[, c("name12", "range_area_km2")], by = "name12")
  cmp <- cmp[cmp$area_km2 > 0 & cmp$range_area_km2 > 0, ]
  cmp$ratio <- cmp$area_km2 / cmp$range_area_km2
  say("species in both: %d", nrow(cmp))
  cat("MDD area / IUCN area, quantiles:\n"); print(round(quantile(cmp$ratio, c(.05, .25, .5, .75, .95)), 2))
  big <- cmp[order(-cmp$range_area_km2), ][1:15, ]
  cat("15 widest-ranging species (a cut-at-borders map would show ratio far below 1):\n")
  print(data.frame(species = big$name12, mdd_km2 = round(big$area_km2), iucn_km2 = round(big$range_area_km2),
                   ratio = round(big$ratio, 2)), row.names = FALSE)
  if (median(big$ratio) < 0.7)
    cat("WARNING: wide-ranging species look CUT at borders. Do NOT use this threshold; tell me.\n")

  # ---- 3. FROM v1.2 MAPS TO v2.3 SPECIES -------------------------------------------
  hdr("3. Areas for v2.3 species")
  bb <- rd(file.path(OUT, "mammal_v2_backbone_v23.csv"))
  pa <- rd(file.path(OUT, "mammal_v2_pa_universe.csv"))
  ar <- setNames(ck$area_km2, ck$name12)
  parts <- strsplit(bb$v12_names, "; ", fixed = TRUE)
  bb$n_maps  <- vapply(parts, function(v) sum(v %in% names(ar)), integer(1))
  bb$area_km2 <- vapply(parts, function(v) { v <- v[v %in% names(ar)]; if (length(v)) sum(ar[v]) else NA_real_ }, numeric(1))
  bb$area_basis <- ifelse(bb$n_maps == 0, "no_map", ifelse(bb$n_maps == 1, "single_v1.2_map", "sum_of_maps_upper_bound"))
  print(table(bb$area_basis))
  p <- bb[bb$id23 %in% pa$id23, ]
  say("protected-area species (v2.3): %d | with a measured range: %d | without: %d",
      nrow(p), sum(!is.na(p$area_km2)), sum(is.na(p$area_km2)))
  nomap <- p[is.na(p$area_km2), c("name", "realm_class")]
  if (nrow(nomap)) { cat("PA species with no measured map (marine ones are expected):\n"); print(nomap, row.names = FALSE) }

  # ---- 4. KBA THRESHOLD ---------------------------------------------------------------
  hdr("4. Range-restricted threshold (KBA rule, as in the reptile script)")
  q <- function(v) unname(quantile(v, QUANT, type = 7))
  pop_country <- bb$area_km2[bb$in_nci_country %in% TRUE & bb$realm_class != "marine" & !is.na(bb$area_km2)]
  pop_pa      <- p$area_km2[p$realm_class != "marine" & !is.na(p$area_km2)]
  q_country <- q(pop_country); q_pa <- q(pop_pa)
  used <- min(max(q_country, KBA_FLOOR_KM2), KBA_CAP_KM2)
  rule <- if (q_country < KBA_FLOOR_KM2) "KBA floor (quartile below 10,000)" else
          if (q_country > KBA_CAP_KM2) "KBA cap (quartile above 50,000)" else "measured lowest quartile"
  tb <- data.frame(population = c("species of the 5 countries (USED)", "species of the protected areas"),
                   n = c(length(pop_country), length(pop_pa)),
                   q25_km2 = round(c(q_country, q_pa)), median_km2 = round(c(median(pop_country), median(pop_pa))))
  print(tb, row.names = FALSE)
  say("THRESHOLD USED: %s km2  (%s)", format(round(used), big.mark = ","), rule)
  bb$range_restricted <- ifelse(is.na(bb$area_km2) | bb$realm_class == "marine", NA, bb$area_km2 <= used)
  p <- bb[bb$id23 %in% pa$id23 & bb$realm_class != "marine", ]
  say("range-restricted PA species at the threshold: %d of %d", sum(p$range_restricted, na.rm = TRUE), sum(!is.na(p$range_restricted)))
  cat("sensitivity (PA species):\n")
  for (f in c(0.5, 0.75, 1, 1.5, 2))
    say("  x%.2f = %s km2 -> %d species", f, format(round(used * f), big.mark = ","), sum(p$area_km2 <= used * f, na.rm = TRUE))
  cat("10 smallest ranges among PA species (check for odd values):\n")
  sm <- p[order(p$area_km2), ][1:10, c("name", "area_km2", "area_basis")]; sm$area_km2 <- round(sm$area_km2); print(sm, row.names = FALSE)
  cat("by country of endemism (range-restricted PA species):\n")
  print(table(p$endemic_country[p$range_restricted %in% TRUE], useNA = "ifany"))

  write.csv(ck[, c("sciname", "name12", "area_km2", "repaired")], file.path(OUT, "mammal_v2_range_area_v12.csv"), row.names = FALSE)
  write.csv(bb[, c("id23", "name", "realm_class", "area_km2", "area_basis", "n_maps", "range_restricted")],
            file.path(OUT, "mammal_v2_range_area_v23.csv"), row.names = FALSE)
  write.csv(cbind(tb, threshold_used_km2 = round(used), rule = rule), file.path(OUT, "mammal_v2_range_threshold.csv"), row.names = FALSE)
  hdr("DONE"); say("Files are in: %s", OUT)
}

sink(file.path(OUT, "mammal_v2_03_range_area_log.txt"), split = TRUE)
tryCatch(main(), error = function(e) cat("\nSTOPPED:", conditionMessage(e), "\n"), finally = sink())
