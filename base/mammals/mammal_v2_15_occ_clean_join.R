# =============================================================================
# mammal_v2_15_occ_clean_join.R     PHASE 5, step 4: CLEAN RECORDS + JOIN TO THE 6 NCI LAYERS.
# Reads the GBIF cache and the name table of script 14c; writes NEW files only.
# Takes roughly 10-25 minutes (the point-in-polygon step is the slow part).
#
# WHAT IT DOES (same logic as the reptile occurrence pipeline, v1.4)
#   1  read the cache (already filtered by the old pipeline: <= 10 km uncertainty, artefact
#      uncertainty values, CoordinateCleaner)  and drop the 205,521 records the old cleaning
#      flagged as domestic / introduced / suspect (all 17 species are domestic or commensal)
#   2  names -> MDD v1.2 species (table of script 14c). Fossil / unknown names, and species that
#      MDD v1.2 flags as extinct or domestic, are dropped
#   3  records tagged introduced / invasive / naturalised / managed (establishmentMeans) dropped
#   4  COUNTRY PLAUSIBILITY: a record counts only if the species is expected in the record's
#      country = listed for that country in MDD v1.2, OR its range map touches that country.
#        - records outside the expected countries are NOT counted (any record type); they are listed
#          in mammal_v12_occ_country_review.csv. A verified pair can be counted again through the
#          optional decisions file  mammal_v12_occ_country_decisions.csv  (columns: name12 , iso2 , decision)
#             decision = keep_all (count everything of that pair) | reject | check | keep
#        - (RESCUE_BASIS below can switch on the reptile rule: observations counted unless rejected)
#   5  point-in-polygon join to country, pa, programs, potenciales, wdpa, kba
#   6  1-km equal-area cell for each record (used by script 16 for effort and adequacy)
#
# Send me  mammal_v2_15_occ_clean_join_log.txt  (v2 folder).
# =============================================================================
suppressPackageStartupMessages({ library(arrow); library(dplyr); library(sf); library(data.table) })
ROOT <- "Z:/NCI_2026/Data"; LST <- file.path(ROOT, "Lists/List of Mammals"); OUT <- file.path(LST, "v2")
OCC  <- file.path(ROOT, "Occurrences/MAMMALS_GBIF"); RDS_DIR <- file.path(ROOT, "RDS")
EQUAL_AREA_CRS <- "+proj=eqearth +datum=WGS84 +units=m +no_defs"
GRID_KM       <- 1
# v2 of this script (20 Oct, after the first run): outside-country observations are NO LONGER counted for mammals.
# Reason (see the review file of the first run): the 13,917 rescued observations were almost all old broad names
# (Philander opossum, Metachirus nudicaudatus, Saimiri sciureus in Colombia/Ecuador/Peru), introduced animals
# (Equus ferus, Hippopotamus amphibius, Ammotragus lervia, Macaca arctoides, Lepus europaeus, Cervus elaphus) or
# impossible identifications (Sorex araneus in Ecuador). To count a verified pair anyway, put it in the decisions
# file with decision = keep_all. To go back to the reptile rule use c("HUMAN_OBSERVATION", "MACHINE_OBSERVATION").
RESCUE_BASIS  <- character(0)
SPECIMEN_BASIS <- c("PRESERVED_SPECIMEN", "MATERIAL_CITATION", "MATERIAL_SAMPLE")
INTRO_MEANS   <- c("INTRODUCED", "INVASIVE", "NATURALISED", "NATURALIZED", "MANAGED")
DEC_FILE      <- file.path(OUT, "mammal_v12_occ_country_decisions.csv")
LAYER_FILES <- c(country = "countries_sf.rds", pa = "pa_sf.rds", programs = "programs_sf.rds",
                 potenciales = "potenciales_sf.rds", wdpa = "wdpa_sf.rds", kba = "kba_sf.rds")
ISO_OF <- c(colombia = "CO", ecuador = "EC", peru = "PE", bolivia = "BO", mexico = "MX")
sf::sf_use_s2(FALSE)
norm <- function(x) trimws(gsub("[_ ]+", " ", x))
cn   <- function(x) tolower(trimws(iconv(x, to = "ASCII//TRANSLIT")))
rd   <- function(f) read.csv(f, check.names = FALSE, stringsAsFactors = FALSE, encoding = "UTF-8")
say  <- function(...) cat(sprintf(...), "\n", sep = ""); hdr <- function(t) cat("\n=====", t, "=====\n")

main <- function() {
  t0 <- proc.time()[["elapsed"]]; tm <- function(...) say("[%5.0fs] %s", proc.time()[["elapsed"]] - t0, sprintf(...))
  funnel <- list(); step <- function(l, n) { funnel[[length(funnel) + 1]] <<- data.frame(step = l, records = n); say("%-62s %s", l, format(n, big.mark = ",")) }

  hdr("1. Read the cache")
  fin <- rd(file.path(OUT, "mammal_v12_occ_name_final.csv"))
  b   <- rd(file.path(OUT, "mammal_v12_backbone.csv"))
  ds  <- arrow::open_dataset(file.path(OCC, "cache/gbif_mammals_clean.parquet")); have <- ds$schema$names
  pick <- function(v) { h <- v[v %in% have]; if (length(h)) h[1] else NA_character_ }
  col <- c(gbifID = "gbifID", species = "species", countryCode = "countryCode", basisOfRecord = "basisOfRecord",
           flag = "is_domestic_introduced", est = pick("establishmentMeans"),
           lat = pick(c("decimalLatitude", "latitude")), lon = pick(c("decimalLongitude", "longitude")),
           year = pick("year"), dataset = pick("datasetKey"), inst = pick("institutionCode"),
           unc = pick("coordinateUncertaintyInMeters"))
  print(col)
  if (anyNA(col[c("lat", "lon")])) stop("No latitude/longitude column in the cache. Columns present: ", paste(have, collapse = ", "))
  use <- col[!is.na(col)]
  x <- as.data.frame(dplyr::collect(dplyr::select(ds, dplyr::all_of(unname(use)))))
  names(x) <- names(use); x$gbifID <- as.character(x$gbifID)
  step("cache (old pipeline: <=10 km, artefacts out, CoordinateCleaner)", nrow(x))

  hdr("2. Flags of the old cleaning, names, extinct / domestic")
  x <- x[!(x$flag %in% TRUE), ]; step("not domestic / introduced / suspect (old flag)", nrow(x))
  x$sp <- norm(x$species); x <- x[!is.na(x$lat) & !is.na(x$lon), ]; step("with coordinates", nrow(x))
  j <- match(x$sp, fin$gbif_name); x$id12 <- fin$id12[j]; x$name_rule <- fin$rule_final[j]
  cat("\nRecords by naming rule (before dropping):\n"); print(table(ifelse(is.na(x$name_rule), "genus-level or not in name table", x$name_rule), useNA = "ifany"))
  x <- x[!is.na(x$id12), ]; step("name resolved to ONE MDD v1.2 species (script 14c)", nrow(x))
  bx <- b$id12[b$extinct %in% 1 | b$domestic %in% 1]
  say("   (species flagged extinct or domestic in MDD v1.2 that have records: %d)", length(intersect(bx, unique(x$id12))))
  x <- x[!x$id12 %in% bx, ]; step("species not flagged extinct / domestic in MDD v1.2", nrow(x))
  x$name12 <- b$name12[match(x$id12, b$id12)]; x$realm_class <- b$realm_class[match(x$id12, b$id12)]

  hdr("3. Introduced / invasive records (establishmentMeans)")
  if ("est" %in% names(x)) {
    intro <- toupper(trimws(x$est)) %in% INTRO_MEANS & !is.na(x$est)
    it <- sort(table(x$name12[intro]), decreasing = TRUE); say("records tagged introduced: %s | species: %d", format(sum(intro), big.mark = ","), length(it))
    if (length(it)) print(head(it, 15))
    write.csv(data.frame(name12 = names(it), records = as.integer(it)), file.path(OUT, "mammal_v12_occ_introduced_removed.csv"), row.names = FALSE)
    x <- x[!intro, ]
  } else say("no establishmentMeans column - step skipped")
  step("not tagged introduced / invasive / naturalised / managed", nrow(x))

  hdr("4. Country plausibility")
  cl <- lapply(b$countryDistribution, function(s) if (is.na(s) || !nzchar(s)) character(0) else unique(trimws(gsub("\\?", "", unlist(strsplit(s, "\\|"))))))
  p1 <- data.frame(id12 = rep(b$id12, lengths(cl)), iso2 = unname(ISO_OF[cn(unlist(cl))]), stringsAsFactors = FALSE)
  cty <- readRDS(file.path(RDS_DIR, "countries_sf.rds")); cty <- sf::st_drop_geometry(cty)
  say("country layer 'pais' values: %s", paste(unique(cty$pais), collapse = ", "))
  cmap <- setNames(unname(ISO_OF[cn(cty$pais)]), as.character(cty$area_code))
  lg <- read.csv(file.path(OUT, "mammal_v12_species_area_long.csv"), stringsAsFactors = FALSE)
  p2 <- unique(data.frame(id12 = lg$id12[lg$layer == "country"], iso2 = unname(cmap[as.character(lg$area_code[lg$layer == "country"])]), stringsAsFactors = FALSE))
  dec <- if (file.exists(DEC_FILE)) rd(DEC_FILE) else data.frame(name12 = character(), iso2 = character(), decision = character())
  dec$decision <- tolower(trimws(dec$decision)); dec$id12 <- b$id12[match(dec$name12, b$name12)]
  bad <- setdiff(unique(dec$decision), c("keep", "check", "reject", "keep_all")); if (length(bad)) stop("Unknown decision(s): ", paste(bad, collapse = ", "))
  say("MDD country lists: %d species x country pairs | range maps touching a country: %d | decisions file: %d rows", nrow(p1[!is.na(p1$iso2), ]), nrow(p2[!is.na(p2$iso2), ]), nrow(dec))
  ok <- unique(c(paste(p1$id12, p1$iso2), paste(p2$id12, p2$iso2), paste(dec$id12[dec$decision == "keep_all"], dec$iso2[dec$decision == "keep_all"])))
  key <- paste(x$id12, x$countryCode); x$expected <- key %in% ok | is.na(x$countryCode) | !nzchar(x$countryCode)
  x$pair_decision <- dec$decision[match(key, paste(dec$id12, dec$iso2))]
  x$rescued <- !x$expected & x$basisOfRecord %in% RESCUE_BASIS & !(x$pair_decision %in% "reject")
  say("records in an expected country: %s | outside: %s (rescued observations %s, specimens/others never counted %s)",
      format(sum(x$expected), big.mark = ","), format(sum(!x$expected), big.mark = ","), format(sum(x$rescued), big.mark = ","),
      format(sum(!x$expected & !x$rescued), big.mark = ","))
  cat("\nOutside-country records by naming rule (R5/R6 rules should be near 0 = parent species was well chosen):\n")
  print(table(x$name_rule, ifelse(x$expected, "expected", "outside")))
  o <- x[!x$expected, ]
  if (nrow(o)) {
    rv <- o %>% group_by(name12, iso2 = countryCode) %>% summarise(records = n(), counted = sum(rescued),
            n_obs = sum(basisOfRecord %in% c("HUMAN_OBSERVATION", "MACHINE_OBSERVATION")), n_specimens = sum(basisOfRecord %in% SPECIMEN_BASIS),
            decision = dplyr::first(ifelse(is.na(pair_decision), ifelse(length(RESCUE_BASIS) > 0 && sum(basisOfRecord %in% RESCUE_BASIS) > 0, "not reviewed", "not counted"), pair_decision)),
            example_gbifID = dplyr::first(gbifID), .groups = "drop") %>% arrange(desc(records))
    rv$expected_in <- vapply(rv$name12, function(s) paste(sort(unique(c(p1$iso2[p1$id12 == b$id12[match(s, b$name12)]], p2$iso2[p2$id12 == b$id12[match(s, b$name12)]]))), collapse = "; "), "")
    rv$check_url <- paste0("https://www.gbif.org/occurrence/", rv$example_gbifID)
    write.csv(rv, file.path(OUT, "mammal_v12_occ_country_review.csv"), row.names = FALSE)
    say("species x country pairs outside the expected countries: %d (file mammal_v12_occ_country_review.csv)", nrow(rv))
    print(as.data.frame(rv %>% group_by(decision) %>% summarise(pairs = n(), records = sum(records), counted = sum(counted))))
    cat("\nTop 25 outside-country pairs:\n"); print(as.data.frame(head(rv[, c("name12", "iso2", "records", "counted", "n_obs", "n_specimens", "decision", "expected_in")], 25)), row.names = FALSE)
  }
  x <- x[x$expected | x$rescued, ]; step("expected in the record's country, or an observation not rejected", nrow(x))

  hdr("5. Cells and point-in-polygon join")
  x$rid <- seq_len(nrow(x)); x$ckey <- paste(round(x$lon, 5), round(x$lat, 5))
  u <- x[!duplicated(x$ckey), c("ckey", "lon", "lat")]; u$u <- seq_len(nrow(u)); x$u <- u$u[match(x$ckey, u$ckey)]
  tm("%s records at %s distinct coordinates", format(nrow(x), big.mark = ","), format(nrow(u), big.mark = ","))
  pts <- sf::st_as_sf(u, coords = c("lon", "lat"), crs = 4326, remove = FALSE)
  xy  <- sf::st_coordinates(sf::st_transform(pts, EQUAL_AREA_CRS))
  u$cx <- floor(xy[, 1] / (GRID_KM * 1000)); u$cy <- floor(xy[, 2] / (GRID_KM * 1000))
  x$cx <- u$cx[x$u]; x$cy <- u$cy[x$u]
  pairs <- rbindlist(lapply(names(LAYER_FILES), function(lid) {
    poly <- readRDS(file.path(RDS_DIR, LAYER_FILES[[lid]])); poly <- poly[!sf::st_is_empty(poly), ]
    poly <- sf::st_make_valid(sf::st_transform(poly, 4326))
    h <- suppressMessages(sf::st_intersects(pts, poly)); idx <- rep(seq_along(h), lengths(h))
    tm("layer %-11s %s coordinate-area pairs", lid, format(length(idx), big.mark = ","))
    if (!length(idx)) return(NULL)
    unique(data.table(layer = lid, area_code = as.character(poly$area_code[unlist(h)]), u = idx))
  }))
  rec <- as.data.table(x[, c("rid", "u")])
  rp  <- merge(rec, pairs, by = "u", allow.cartesian = TRUE)[, .(rid, layer, area_code)]
  tm("record-area pairs: %s", format(nrow(rp), big.mark = ","))

  hdr("6. Save")
  keepc <- intersect(c("rid", "gbifID", "id12", "name12", "realm_class", "countryCode", "lat", "lon", "cx", "cy", "year", "basisOfRecord", "dataset", "inst", "unc", "name_rule", "rescued"), names(x))
  arrow::write_parquet(x[, keepc], file.path(OUT, "mammal_v12_occ_clean.parquet"))
  arrow::write_parquet(as.data.frame(rp), file.path(OUT, "mammal_v12_occ_in_areas.parquet"))
  write.csv(bind_rows(funnel), file.path(OUT, "mammal_v12_occ_funnel.csv"), row.names = FALSE)
  say("written: mammal_v12_occ_clean.parquet (%s records), mammal_v12_occ_in_areas.parquet, mammal_v12_occ_funnel.csv", format(nrow(x), big.mark = ","))

  hdr("7. First results by layer (species = union, never a sum)")
  rr <- merge(rp, as.data.table(x[, c("rid", "id12")]), by = "rid")
  pred <- unique(as.data.table(lg[, c("layer", "area_code", "id12")])[, area_code := as.character(area_code)])
  old <- data.frame(layer = c("country", "pa", "programs", "potenciales", "wdpa", "kba"),
                    old_records = c(1117854, 16696, 66587, 9280, 330926, 366747), old_areas_with_records = c(5, 112, 14, 25, 1581, 736))
  tab <- rr[, .(records = uniqueN(rid), species_recorded = uniqueN(id12), areas_with_records = uniqueN(area_code)), by = layer]
  pr  <- pred[, .(species_predicted = uniqueN(id12)), by = layer]
  # AREA-MATCHED (same as the reptile pipeline): a species counts as "both" only in an area where it is predicted AND recorded
  bo  <- merge(unique(rr[, .(layer, area_code, id12)]), pred, by = c("layer", "area_code", "id12"))[, .(both = uniqueN(id12)), by = layer]
  tab <- Reduce(function(a, c) merge(a, c, by = "layer", all = TRUE), list(tab, pr, bo, old))
  tab$precision <- round(tab$both / tab$species_recorded, 3); tab$recovery <- round(tab$both / tab$species_predicted, 3)
  print(as.data.frame(tab[match(names(LAYER_FILES), tab$layer), ]), row.names = FALSE)
  say("\n(old pipeline numbers for comparison: different cleaning and names, so differences are expected)")
  npa <- nrow(readRDS(file.path(RDS_DIR, "pa_sf.rds")))
  say("NCI protected areas with at least one record: %d of %d", tab$areas_with_records[tab$layer == "pa"], npa)
  tm("done")
}
LOG <- file.path(OUT, "mammal_v2_15_occ_clean_join_log.txt")
sink(LOG, split = TRUE)
tryCatch(main(), error = function(e) cat("\nSTOPPED:", conditionMessage(e), "\n"), finally = sink())
