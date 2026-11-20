# =============================================================================
# mammal_v2_11_metrics.R     PHASE 4 of the mammal rebuild: ALL area metrics in one place.
# READ-ONLY on inputs.  Takes about 3-8 minutes (it reads the six layer files).
#
# RUN ORDER BEFORE THIS:  09 (with the sliver rule)  ->  10   (10 refreshes the IUCN link)
#
# WHAT IT PRODUCES  (Lists/List of Mammals/v2/)
#   mammal_v12_metrics_by_area.csv      one row per layer x area (areas with no species = 0)
#   mammal_v12_metrics_by_layer.csv     layer totals = UNIONS of species (never sums of areas)
#   mammal_v12_metrics_pa_by_country.csv  the 185 NCI protected areas, union per country
#   mammal_v12_range_restricted_pa_species.csv   species at or below the threshold in the PAs
#   mammal_v12_threshold_sensitivity.csv  restricted PA species at several thresholds
#   mammal_v12_metrics_codebook.csv     what every column means and on which basis
#
# DEFINITIONS (one basis per column, written in the codebook too)
#   richness              distinct MDD v1.2 species whose MAP touches the area (overlap >= 0.01 km2;
#                         marine species: presence only)
#   n_threatened          IUCN CR+EN+VU (category from the IUCN link, script 10)
#   n_DD / n_NE           IUCN Data Deficient / no IUCN assessment found (not linked)
#   n_endemic_country     MDD country list = exactly ONE country, and it is one of the five
#   n_endemic_regional    MDD country list entirely inside the five countries
#   n_range_restricted    non-marine, whole-range MAP area <= THRESHOLD_KM2
#   range_rarity          sum of 1/(whole-range map area km2), non-marine species
#   wege                  Farooq et al. 2020, exact version (Nov 2026, after Simon's review): sum over
#                         ALL assessed NON-MARINE species present of sqrt(1 / whole global range km2)
#                         x extinction weight: CR 0.9688, EN 0.4276, VU 0.0513, NT 0.0071, LC 0.0009,
#                         and DD = VU (0.0513), as in the authors' WEGE package. Not assessed (NE) = 0.
#                         Only pa, programs, potenciales.
#   wege_threatened       same formula, CR/EN/VU species only (for comparison)
#   wege_range_share      earlier formula, sqrt(share of range inside the area) x weight (internal check)
#   wege_share_dd_pct     % of the area's WEGE that comes from Data Deficient species
#   wege_top_species      the 3 species that add most to the area's WEGE
#   n_map_conflict        species whose MDD country list has none of the five countries
#                         (map follows an older, broader species concept) - flagged, kept
#
# Send me  mammal_v2_11_metrics_log.txt  (v2 folder).
# =============================================================================
suppressPackageStartupMessages({ library(sf); library(dplyr) })
ROOT <- "Z:/NCI_2026/Data"; LST <- file.path(ROOT, "Lists/List of Mammals"); OUT <- file.path(LST, "v2")
RDS_DIR <- file.path(ROOT, "RDS")
EQUAL_AREA_CRS <- "+proj=eqearth +datum=WGS84 +units=m +no_defs"
THRESHOLD_KM2 <- 30000      # KBA rule on the global MDD quartile gives 27,299; rounded to 30,000 (decision 20 Oct)
# Nov 2026: full Farooq et al. (2020) weights. DD is weighted as VU, as in Farooq et al.
EP_WEGE <- c(LC = 0.0009, NT = 0.0071, VU = 0.0513, EN = 0.4276, CR = 0.9688, DD = 0.0513)
THREAT  <- c("VU", "EN", "CR")       # threatened = CR/EN/VU (unchanged)
WEGE_LAYERS <- c("pa", "programs", "potenciales")
NCI_COUNTRIES <- c("Colombia", "Ecuador", "Peru", "Bolivia", "Mexico")
LAYER_FILES <- c(country = "countries_sf.rds", pa = "pa_sf.rds", programs = "programs_sf.rds",
                 potenciales = "potenciales_sf.rds", wdpa = "wdpa_sf.rds", kba = "kba_sf.rds")
sf::sf_use_s2(FALSE)
rd  <- function(f) read.csv(f, check.names = FALSE, stringsAsFactors = FALSE, encoding = "UTF-8")
say <- function(...) cat(sprintf(...), "\n", sep = ""); hdr <- function(t) cat("\n=====", t, "=====\n")

main <- function() {
  b  <- rd(file.path(OUT, "mammal_v12_backbone.csv"))
  lk <- rd(file.path(OUT, "mammal_v12_iucn_link.csv"))
  lg <- read.csv(file.path(OUT, "mammal_v12_species_area_long.csv"), stringsAsFactors = FALSE)

  hdr("1. Species table")
  miss <- setdiff(unique(lg$id12), lk$id12)
  if (length(miss)) stop(sprintf("%d species of the species x area table are missing from the IUCN link table. Run script 09, then script 10, then this one.", length(miss)))
  sp <- b[b$id12 %in% lg$id12, c("id12", "name12", "family", "order", "realm_class", "countryDistribution",
                                 "endemic_nci", "in_nci_country", "map_area_km2", "mdd_status")]
  sp$category     <- lk$iucn_category[match(sp$id12, lk$id12)]
  sp$status_basis <- lk$status_basis[match(sp$id12, lk$id12)]
  sp$cat_group    <- ifelse(sp$status_basis %in% "not_linked", "NE", sp$category)
  sp$cat_group[is.na(sp$cat_group)] <- "unknown"
  cl <- lapply(sp$countryDistribution, function(s) if (is.na(s) || !nzchar(s)) character(0) else
        unique(trimws(gsub("\\?", "", unlist(strsplit(s, "\\|"))))))
  sp$endemic_country  <- sp$endemic_nci %in% TRUE
  sp$endemic_regional <- vapply(cl, function(v) length(v) > 0 && all(v %in% NCI_COUNTRIES), TRUE)
  sp$map_conflict     <- !(sp$in_nci_country %in% TRUE)
  sp$threatened       <- sp$category %in% THREAT
  sp$ep               <- unname(EP_WEGE[sp$cat_group])   # NE / not linked / unknown -> NA = not in WEGE
  sp$range_km2        <- sp$map_area_km2
  sp$restricted       <- sp$realm_class != "marine" & !is.na(sp$range_km2) & sp$range_km2 <= THRESHOLD_KM2
  say("species in the table: %d | non-marine %d | marine %d", nrow(sp), sum(sp$realm_class != "marine"), sum(sp$realm_class == "marine"))
  say("non-marine species without a map area: %d", sum(sp$realm_class != "marine" & is.na(sp$range_km2)))
  cat("IUCN group of all these species:\n"); print(table(sp$cat_group))
  say("range-restricted threshold used: %s km2 -> %d non-marine species (whole table)",
      format(THRESHOLD_KM2, big.mark = ","), sum(sp$restricted))

  d <- lg[, c("layer", "area_code", "id12", "overlap_km2", "range_fraction")] |>
    left_join(sp[, c("id12", "name12", "realm_class", "cat_group", "status_basis", "threatened", "ep", "range_km2",
                     "restricted", "endemic_country", "endemic_regional", "map_conflict")], by = "id12")

  hdr("2. Per-area metrics")
  m <- d |> group_by(layer, area_code) |> summarise(
    richness = n(),
    richness_nonmarine = sum(realm_class != "marine"),
    richness_marine = sum(realm_class == "marine"),
    n_threatened = sum(threatened),
    n_CR = sum(cat_group %in% "CR"), n_EN = sum(cat_group %in% "EN"), n_VU = sum(cat_group %in% "VU"),
    n_NT = sum(cat_group %in% "NT"), n_LC = sum(cat_group %in% "LC"),
    n_DD = sum(cat_group %in% "DD"), n_NE = sum(cat_group %in% "NE"),
    n_threatened_broader = sum(threatened & status_basis %in% "assessed_broader_concept"),
    n_endemic_country = sum(endemic_country), n_endemic_regional = sum(endemic_regional),
    n_range_restricted = sum(restricted),
    range_rarity = sum(1 / range_km2[realm_class != "marine" & !is.na(range_km2) & range_km2 > 0]),
    n_map_conflict = sum(map_conflict), .groups = "drop")
  # WEGE exactly as Farooq et al. (2020) and their WEGE R package (get_wege): each species
  # present adds sqrt(1 / its WHOLE global range, km2) x extinction weight. The part of the
  # range inside the area is NOT used. wege_range_share keeps the earlier formula
  # (sqrt(share of range inside the area)) with the same weights, for internal checks only.
  w <- d[d$layer %in% WEGE_LAYERS & !is.na(d$ep) & d$realm_class != "marine" & !is.na(d$range_km2) & d$range_km2 > 0, ] |>
    mutate(wt = sqrt(1 / range_km2) * ep) |>
    group_by(layer, area_code) |>
    summarise(wege = sum(wt),
              wege_threatened = sum(ifelse(threatened, wt, 0)),
              wege_share_dd_pct = round(100 * sum(ifelse(cat_group %in% "DD", wt, 0)) / sum(wt), 1),
              wege_top_species = paste(head(name12[order(-wt)], 3), collapse = "; "),
              wege_range_share = sum(ifelse(is.na(range_fraction), 0, sqrt(range_fraction) * ep)),
              n_wege_species = n(), .groups = "drop")

  cat("Reading the layer files (this is the slow part)...\n")
  areas <- do.call(rbind, lapply(names(LAYER_FILES), function(lid) {
    x <- readRDS(file.path(RDS_DIR, LAYER_FILES[[lid]]))
    cat(sprintf("   %-11s columns: %s\n", lid, paste(names(x), collapse = ", ")))
    ne <- sf::st_is_empty(x)       # features with no geometry were never overlaid (scripts 04/04b drop them)
    if (any(ne)) cat(sprintf("   %-11s %d features have an EMPTY geometry and are left out of the metrics table\n", lid, sum(ne)))
    x <- x[!ne, ]
    x <- sf::st_transform(x, EQUAL_AREA_CRS)
    ar <- tapply(as.numeric(sf::st_area(x)) / 1e6, x$area_code, sum)
    at <- sf::st_drop_geometry(x)
    for (cc in c("norm_name", "pais")) if (!cc %in% names(at)) at[[cc]] <- NA_character_
    at <- at[!duplicated(at$area_code), c("area_code", "norm_name", "pais"), drop = FALSE]
    at$norm_name <- as.character(at$norm_name); at$pais <- as.character(at$pais)
    at$layer <- lid; at$area_km2 <- as.numeric(ar[as.character(at$area_code)])
    at[, c("layer", "area_code", "norm_name", "pais", "area_km2")]
  }))
  M <- merge(areas, as.data.frame(m), by = c("layer", "area_code"), all.x = TRUE)
  M <- merge(M, as.data.frame(w), by = c("layer", "area_code"), all.x = TRUE)
  cnt <- setdiff(names(m), c("layer", "area_code"))
  for (cc in cnt) M[[cc]][is.na(M[[cc]])] <- 0
  inw <- M$layer %in% WEGE_LAYERS
  M$wege[inw & is.na(M$wege)] <- 0; M$n_wege_species[inw & is.na(M$n_wege_species)] <- 0
  M$wege_threatened[inw & is.na(M$wege_threatened)] <- 0; M$wege_range_share[inw & is.na(M$wege_range_share)] <- 0
  M$pct_threatened   <- ifelse(M$richness > 0, 100 * M$n_threatened / M$richness, 0)
  M$richness_per_km2 <- ifelse(M$area_km2 > 0, M$richness / M$area_km2, 0)
  M <- M[order(M$layer, M$area_code), ]
  write.csv(M, file.path(OUT, "mammal_v12_metrics_by_area.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  say("rows: %d (areas per layer below)", nrow(M)); print(table(M$layer))
  say("areas with no species at all: %d", sum(M$richness == 0)); print(table(M$layer[M$richness == 0]))

  # self-check: the IUCN groups must add up to richness
  chk <- M$richness - (M$n_CR + M$n_EN + M$n_VU + M$n_NT + M$n_LC + M$n_DD + M$n_NE)
  say("CHECK categories add up to richness: %s (areas off: %d)", if (all(chk == 0)) "OK" else "NOT OK", sum(chk != 0))

  hdr("3. Layer totals (unions of species)")
  tot <- do.call(rbind, lapply(names(LAYER_FILES), function(lid) {
    z <- d[d$layer == lid, ]; u <- z[!duplicated(z$id12), ]
    data.frame(layer = lid, n_areas = sum(areas$layer == lid), n_areas_with_species = length(unique(z$area_code)),
               species = nrow(u), nonmarine = sum(u$realm_class != "marine"), marine = sum(u$realm_class == "marine"),
               threatened = sum(u$threatened), CR = sum(u$cat_group %in% "CR"), EN = sum(u$cat_group %in% "EN"),
               VU = sum(u$cat_group %in% "VU"), DD = sum(u$cat_group %in% "DD"), NE = sum(u$cat_group %in% "NE"),
               endemic_country = sum(u$endemic_country), endemic_regional = sum(u$endemic_regional),
               range_restricted = sum(u$restricted), map_conflict = sum(u$map_conflict))
  }))
  write.csv(tot, file.path(OUT, "mammal_v12_metrics_by_layer.csv"), row.names = FALSE)
  print(tot, row.names = FALSE)
  say("\nCHECK protected-area layer = 815 species: %s", if (tot$species[tot$layer == "pa"] == 815) "OK" else "NOT 815 - tell me")
  say("Old report for comparison: 76 threatened | 117 endemic (IUCN basis) | range-restricted counted 107 / 104 / 69 (three ways)")

  hdr("4. The 185 protected areas, union per country")
  pa_ar <- areas[areas$layer == "pa", c("area_code", "pais")]
  if (all(is.na(pa_ar$pais))) cat("No 'pais' column in the PA layer - country split skipped.\n") else {
    z <- merge(d[d$layer == "pa", ], pa_ar, by = "area_code")
    pc <- do.call(rbind, lapply(split(z, z$pais), function(zz) { u <- zz[!duplicated(zz$id12), ]
      data.frame(pais = zz$pais[1], n_areas = sum(pa_ar$pais == zz$pais[1], na.rm = TRUE), species = nrow(u),
                 nonmarine = sum(u$realm_class != "marine"), threatened = sum(u$threatened),
                 endemic_country = sum(u$endemic_country), range_restricted = sum(u$restricted)) }))
    write.csv(pc, file.path(OUT, "mammal_v12_metrics_pa_by_country.csv"), row.names = FALSE)
    print(pc, row.names = FALSE)
  }

  hdr("5. Top protected areas")
  pa <- M[M$layer == "pa", ]
  top <- function(col, n = 10) { o <- pa[order(-pa[[col]]), unique(c("area_code", "norm_name", "pais", "area_km2", "richness", col))]
    o$area_km2 <- round(o$area_km2); print(head(o, n), row.names = FALSE) }
  cat("\nBy range rarity (primary priority index):\n"); top("range_rarity")
  cat("\nBy WEGE:\n"); top("wege")
  cat("\nBy richness:\n"); top("richness")
  cat("\nBy threatened species:\n"); top("n_threatened")
  say("\nSpearman, range rarity vs restricted-species count (PAs): %.2f", cor(pa$range_rarity, pa$n_range_restricted, method = "spearman"))
  say("Spearman, range rarity vs WEGE (PAs): %.2f", cor(pa$range_rarity, pa$wege, method = "spearman"))
  say("Spearman, unit area vs WEGE (PAs): %.2f (near 0 = WEGE does not simply follow unit size)", cor(pa$area_km2, pa$wege, method = "spearman"))
  say("Spearman, full WEGE vs threatened-only WEGE (PAs): %.3f | top-10 shared: %d", cor(pa$wege, pa$wege_threatened, method = "spearman"),
      length(intersect(head(pa$area_code[order(-pa$wege)], 10), head(pa$area_code[order(-pa$wege_threatened)], 10))))
  say("Median share of WEGE from Data Deficient species (PAs with WEGE > 0): %.1f%%", median(pa$wege_share_dd_pct[pa$wege > 0], na.rm = TRUE))
  say("PAs holding at least one map-conflict species: %d of %d (largest count in one PA: %d)",
      sum(pa$n_map_conflict > 0), nrow(pa), max(pa$n_map_conflict))

  hdr("6. Range-restricted species in the protected areas and threshold sensitivity")
  pas <- sp[sp$id12 %in% d$id12[d$layer == "pa"] & sp$realm_class != "marine", ]
  say("non-marine PA species: %d", nrow(pas))
  grid <- c(10000, 20000, 27299, 30000, 50000)
  sens <- data.frame(threshold_km2 = grid, restricted_PA_species = sapply(grid, function(t) sum(pas$range_km2 <= t, na.rm = TRUE)),
                     share_of_world_mammals_pct = c(13.6, 21.4, 25.0, 26.4, 33.3))
  write.csv(sens, file.path(OUT, "mammal_v12_threshold_sensitivity.csv"), row.names = FALSE)
  print(sens, row.names = FALSE)
  npa <- table(d$id12[d$layer == "pa"])
  rs <- pas[pas$restricted, c("name12", "family", "range_km2", "category", "status_basis", "endemic_country")]
  rs$n_PAs <- as.integer(npa[as.character(pas$id12[pas$restricted])])
  rs <- rs[order(rs$range_km2), ]
  write.csv(rs, file.path(OUT, "mammal_v12_range_restricted_pa_species.csv"), row.names = FALSE)
  say("\nrestricted species saved: %d. Their IUCN groups (a high DD/NE share = small range partly reflects few surveys):", nrow(rs))
  print(table(ifelse(rs$status_basis %in% "not_linked", "NE", rs$category), useNA = "ifany"))
  cat("the 15 smallest ranges:\n"); print(head(rs, 15), row.names = FALSE)

  cb <- data.frame(column = c("richness", "richness_nonmarine", "richness_marine", "n_threatened", "n_CR/n_EN/n_VU/n_NT/n_LC",
        "n_DD", "n_NE", "n_threatened_broader", "n_endemic_country", "n_endemic_regional", "n_range_restricted",
        "range_rarity", "wege", "n_map_conflict", "pct_threatened", "richness_per_km2"),
    meaning = c("distinct species whose map touches the area", "of which not marine", "of which marine (presence only)",
        "IUCN CR+EN+VU", "IUCN category counts", "IUCN Data Deficient", "no IUCN assessment found (not linked)",
        "threatened species whose IUCN assessment covers a broader species", "exactly one MDD country, one of the five",
        "all MDD countries inside the five", sprintf("non-marine, whole-range map area <= %s km2", format(THRESHOLD_KM2, big.mark = ",")),
        "sum of 1/whole-range map area (km2), non-marine", "Farooq et al. 2020 exact: sum of sqrt(1/whole global range km2) x weight (CR .9688, EN .4276, VU .0513, NT .0071, LC .0009, DD = VU), non-marine species; pa/programs/potenciales only",
        "species whose MDD country list has none of the five (map follows an older concept)", "100 x n_threatened / richness", "richness / area_km2"),
    basis = c(rep("MDD v1.2 maps", 3), rep("IUCN Red List (via link, script 10)", 5), "MDD v1.2 country lists", "MDD v1.2 country lists",
        "MDD v1.2 maps", "MDD v1.2 maps", "MDD v1.2 maps + IUCN", "MDD v1.2", "derived", "derived"))
  write.csv(cb, file.path(OUT, "mammal_v12_metrics_codebook.csv"), row.names = FALSE)
  cat("\nDone. Files written to the v2 folder.\n")
}
LOG <- file.path(OUT, "mammal_v2_11_metrics_log.txt")
sink(LOG, split = TRUE)
tryCatch(main(), error = function(e) cat("\nSTOPPED:", conditionMessage(e), "\n"), finally = sink())
