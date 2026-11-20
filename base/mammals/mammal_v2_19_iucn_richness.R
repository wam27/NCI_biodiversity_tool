# =============================================================================
# mammal_v2_19_iucn_richness.R    Mammal richness on the IUCN RANGES (second basis for Table 1)
#
# WHY: Table 1 of Report 03 uses the MDD v1.2 maps (815 species in NCI areas). This script repeats the
#      count with the IUCN range maps, so the report can show both ("Species (MDD)" and "Species (IUCN)").
#
# WHAT IT DOES
#  1. Takes every species of the five countries INCLUDING MARINE ones (MDD v1.2 backbone, the 815 of the NCI areas
#     are counted this way) and its IUCN name(s) (mammal_v12_iucn_link.csv). Marine species count in the richness
#     and threatened columns; they are NOT counted as country-endemic or range-restricted (as in the report).
#  2. For each IUCN name reads the polygons from IUCN_ALL_spatial.gpkg, keeps only NATIVE + EXTANT polygons
#     (presence 1, origin 1: the same filter as script 18f), merges them and, in an equal-area projection:
#        - measures the global range (km2)                      -> range-restricted if <= 20,000 km2
#        - lists the areas it touches in the six layers          -> richness per area and per layer
#        - measures how much of the range lies in each country   -> country-endemic if >= ENDEMIC_FRAC of the
#                                                                   range lies in ONE country
#     Progress is saved after every batch: if it stops, Source it again and it resumes.
#  3. Builds the layer table with the same columns as Table 1 (units, species, threatened, endemic,
#     range-restricted) on the IUCN basis, next to the MDD non-marine numbers.
#
# DEFINITIONS (say so in the report):
#  - A species is "in" an area when its IUCN range touches the area (st_intersects, as script 04 did for MDD).
#  - Threatened = IUCN category CR, EN or VU of the linked assessment (mammal_v12_iucn_link.csv).
#  - Country-endemic = at least ENDEMIC_FRAC (95%) of the IUCN range falls inside a single country polygon
#    (the five countries only, so a species that also lives in Brazil is NOT endemic). The log shows how
#    the result changes at 90% and 99%.
#
# 18 Nov 2026 (FULL RULE, user decision): MDD v1.2 for taxonomy and "what lives where" (richness, families,
#   global responsibility, occurrences, country endemism); IUCN ranges for everything tied to a Red List
#   status or an IUCN threshold (threatened counts, WEGE, range rarity, range-restricted, AOH map).
#   This script therefore now ALSO writes the two files that scripts 11, 17, 18f, 18g and the figure
#   scripts read for those metrics:
#     Data/Lists/List of Mammals/v2/mammal_v12_iucn_area_long.csv   id12 x layer x area_code (IUCN range touches the area)
#     Data/Lists/List of Mammals/v2/mammal_v12_iucn_species.csv     id12, iucn_range_km2, rr_iucn_20k, endemic_iucn ...
#   RUN ORDER NOW: 09 -> 10 -> 19 -> 11 -> 15 -> 16 -> 18f -> 17 -> 18g -> figure scripts.
#   (19 is fast on a re-run: the IUCN polygons are already processed in the checkpoint files.)
#
# OUTPUTS
#   Docs/Report_supp/Mammals/report_tables_v2/T01b_layers_iucn_basis.csv      (the table you asked for)
#   Docs/Report_supp/Mammals/report_tables_v2/T01c_iucn_vs_mdd_species_pa.csv (species in one basis only, NCI areas)
#   Docs/Report_supp/Mammals/report_tables_v2/iucn_richness_by_area.csv       (species per area, both bases)
#   Data/Lists/List of Mammals/v2/iucn_presence_checkpoint.csv, iucn_species_done.csv (progress files: do not delete)
#   Log: Data/Lists/List of Mammals/v2/mammal_v2_19_iucn_richness_log.txt  -> send me this file.
#
# RUN in a fresh R session (restart R first), then Source. Needs sf and dplyr. Expect 40-120 min (the large whale and dolphin ranges are slow) the first time.
# R is not installed where I write the scripts, so this has NOT been run: if anything fails, send the console text.
# =============================================================================
suppressPackageStartupMessages({ library(sf); library(dplyr) })

#### 0. SETTINGS ####
PROJECT_DIR   <- "Z:/NCI_2026/"
IN            <- "Data/Lists/List of Mammals/v2/"
OUT_DIR       <- "Docs/Report_supp/Mammals/report_tables_v2/"
RDS_DIR       <- "Data/RDS/"
SRC_IUCN      <- "Data/Ranges/MAMMALS_IUCN/IUCN_ALL_spatial.gpkg"
LAYER_FILES   <- c(country = "countries_sf.rds", pa = "pa_sf.rds", programs = "programs_sf.rds",
                   potenciales = "potenciales_sf.rds", wdpa = "wdpa_sf.rds", kba = "kba_sf.rds")
LAYER_LABEL   <- c(country = "Five-country total", pa = "NCI Protected Areas", programs = "NCI Programs",
                   potenciales = "Projected 2030", wdpa = "WDPA network", kba = "Key Biodiversity Areas")
THRESHOLD_KM2 <- 20000          # range-restricted (same rule as script 18f)
PRESENCE_OK   <- 1              # Extant
ORIGIN_OK     <- 1              # Native
ENDEMIC_FRAC  <- 0.95           # share of the range inside ONE country to call a species country-endemic
THREAT        <- c("CR", "EN", "VU")
BATCH         <- 25
EA            <- "+proj=eqearth +datum=WGS84 +units=m +no_defs"
LOG <- file.path(PROJECT_DIR, IN, "mammal_v2_19_iucn_richness_log.txt")
setwd(PROJECT_DIR); dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
sf::sf_use_s2(FALSE)
rd  <- function(f) read.csv(file.path(IN, f), check.names = FALSE, stringsAsFactors = FALSE, encoding = "UTF-8")
hdr <- function(t) cat("\n=====", t, "=====\n")
CK_P <- file.path(IN, "iucn_presence_checkpoint.csv")   # one row per IUCN name x layer x area
CK_D <- file.path(IN, "iucn_species_done.csv")          # one row per IUCN name already processed (range km2, polygons, country shares)

main <- function() {
  cat("SCRIPT mammal_v2_19 | polygons kept: presence", PRESENCE_OK, "| origin", ORIGIN_OK, "| threshold", THRESHOLD_KM2, "km2 | endemic share", ENDEMIC_FRAC, "\n")

  hdr("1. Species and IUCN names")
  b  <- rd("mammal_v12_backbone.csv"); lk <- rd("mammal_v12_iucn_link.csv"); lg <- rd("mammal_v12_species_area_long.csv")
  pop <- b[b$id12 %in% lg$id12[lg$layer == "country"], c("id12", "name12", "family", "realm_class")]
  pop$iucn_name     <- trimws(lk$iucn_name[match(pop$id12, lk$id12)])
  pop$iucn_category <- lk$iucn_category[match(pop$id12, lk$id12)]
  pop$has_name      <- !is.na(pop$iucn_name) & nzchar(pop$iucn_name)
  cat(sprintf("species of the five countries: %d (%d marine) | with an IUCN name: %d | without: %d (%d of them marine)\n", nrow(pop), sum(pop$realm_class == "marine"), sum(pop$has_name), sum(!pop$has_name), sum(!pop$has_name & pop$realm_class == "marine")))
  nm_all <- unique(trimws(unlist(strsplit(pop$iucn_name[pop$has_name], ";"))))
  nm_all <- nm_all[nzchar(nm_all)]
  cat(sprintf("distinct IUCN names to process: %d\n", length(nm_all)))

  hdr("2. Layers")
  nci <- lapply(names(LAYER_FILES), function(lid) {
    x <- readRDS(file.path(RDS_DIR, LAYER_FILES[[lid]]))
    if (!"area_code" %in% names(x)) stop("Layer ", lid, " has no area_code column")
    x <- sf::st_make_valid(x); x <- x[!sf::st_is_empty(x), ]
    sf::st_make_valid(sf::st_transform(x, EA))[, "area_code"]
  })
  names(nci) <- names(LAYER_FILES)
  for (lid in names(nci)) cat(sprintf("layer %-11s %5d polygons\n", lid, nrow(nci[[lid]])))
  cat("country area codes:", paste(nci$country$area_code, collapse = " | "), "\n")
  if (nrow(nci$pa) != 190) warning("The pa layer has ", nrow(nci$pa), " polygons, not 190 (Nov 2026 layer).")

  hdr("3. IUCN polygons -> range, areas touched, country shares (resumable)")
  ckd <- if (file.exists(CK_D)) read.csv(CK_D, stringsAsFactors = FALSE, encoding = "UTF-8") else
    data.frame(sci_name = character(), range_km2 = numeric(), n_poly = integer(), stringsAsFactors = FALSE)
  todo <- setdiff(nm_all, ckd$sci_name)
  lyr <- sf::st_layers(SRC_IUCN)$name[1]
  cat(sprintf("layer %s | already processed %d | to process %d\n", lyr, nrow(ckd), length(todo)))
  t0 <- Sys.time()
  for (i in seq(1, max(length(todo), 1), by = BATCH)) {
    if (!length(todo)) break
    nm <- todo[i:min(i + BATCH - 1, length(todo))]
    g <- tryCatch(sf::st_read(SRC_IUCN, quiet = TRUE, query = sprintf('SELECT * FROM "%s" WHERE sci_name IN (%s)', lyr,
              paste0("'", gsub("'", "''", nm), "'", collapse = ","))), error = function(e) { cat("  query failed:", conditionMessage(e), "\n"); NULL })
    if (!is.null(g) && nrow(g)) {
      names(g) <- ifelse(names(g) == attr(g, "sf_column"), names(g), tolower(names(g)))
      if ("presence" %in% names(g)) g <- g[g$presence %in% PRESENCE_OK, ]
      if ("origin"   %in% names(g)) g <- g[g$origin   %in% ORIGIN_OK, ]
    }
    done <- data.frame(sci_name = nm, range_km2 = NA_real_, n_poly = 0L, stringsAsFactors = FALSE)
    prow <- list()
    for (k in seq_along(nm)) {
      gk <- if (!is.null(g) && nrow(g)) g[g$sci_name == nm[k], ] else NULL
      if (is.null(gk) || !nrow(gk)) next
      u <- tryCatch(sf::st_union(sf::st_make_valid(sf::st_transform(sf::st_geometry(gk), EA))), error = function(e) NULL)
      if (is.null(u)) next
      done$range_km2[k] <- as.numeric(sf::st_area(u)) / 1e6; done$n_poly[k] <- nrow(gk)
      for (lid in names(nci)) {
        h <- sf::st_intersects(u, nci[[lid]])[[1]]
        if (!length(h)) next
        shr <- rep(NA_real_, length(h))
        if (lid == "country") shr <- vapply(h, function(j) {
          it <- tryCatch(suppressWarnings(sf::st_intersection(u, sf::st_geometry(nci$country)[j])), error = function(e) NULL)
          if (is.null(it) || !length(it) || all(sf::st_is_empty(it))) 0 else sum(as.numeric(sf::st_area(it))) / 1e6 }, numeric(1))
        prow[[length(prow) + 1]] <- data.frame(sci_name = nm[k], layer = lid, area_code = nci[[lid]]$area_code[h],
                                               km2_in_area = shr, stringsAsFactors = FALSE)
      }
    }
    if (length(prow)) { p <- do.call(rbind, prow)
      write.table(p, CK_P, sep = ",", row.names = FALSE, col.names = !file.exists(CK_P), append = file.exists(CK_P), fileEncoding = "UTF-8") }
    ckd <- rbind(ckd, done); write.csv(ckd, CK_D, row.names = FALSE, fileEncoding = "UTF-8")
    cat(sprintf("  %d / %d names  (%.1f min)\n", min(i + BATCH - 1, length(todo)), length(todo), as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  }
  ckd <- ckd[!duplicated(ckd$sci_name), ]
  cat(sprintf("IUCN names with a native-extant range: %d of %d | with none: %d\n", sum(!is.na(ckd$range_km2)), nrow(ckd), sum(is.na(ckd$range_km2))))
  pr <- read.csv(CK_P, stringsAsFactors = FALSE, encoding = "UTF-8")
  pr <- pr[pr$sci_name %in% nm_all, ]

  hdr("4. From IUCN names to MDD v1.2 species")
  # one MDD species can be linked to several IUCN names (separated by ';'): its range/areas are the union of them
  map <- do.call(rbind, lapply(seq_len(nrow(pop)), function(i) {
    if (!pop$has_name[i]) return(NULL)
    v <- trimws(strsplit(pop$iucn_name[i], ";")[[1]]); v <- v[nzchar(v)]
    if (!length(v)) NULL else data.frame(id12 = pop$id12[i], sci_name = v, stringsAsFactors = FALSE) }))
  pop$range_km2 <- vapply(pop$id12, function(id) { v <- map$sci_name[map$id12 == id]
    a <- ckd$range_km2[match(v, ckd$sci_name)]; if (!length(a) || all(is.na(a))) NA_real_ else sum(a, na.rm = TRUE) }, 1)
  pop$has_range <- !is.na(pop$range_km2)
  pop$marine <- pop$realm_class == "marine"
  pop$rr <- pop$has_range & pop$range_km2 <= THRESHOLD_KM2 & !pop$marine
  pop$threatened <- pop$iucn_category %in% THREAT
  cat(sprintf("species with a native-extant IUCN range: %d of %d (no range: %d: %d without an IUCN name, %d with a name but no polygon)\n",
              sum(pop$has_range), nrow(pop), sum(!pop$has_range), sum(!pop$has_name), sum(pop$has_name & !pop$has_range)))

  # species x layer x area (IUCN basis)
  pm <- merge(map, pr[, c("sci_name", "layer", "area_code")], by = "sci_name")
  pm <- unique(pm[, c("id12", "layer", "area_code")])
  # country shares -> endemic
  cs <- merge(map, pr[pr$layer == "country", c("sci_name", "area_code", "km2_in_area")], by = "sci_name")
  cs <- aggregate(km2_in_area ~ id12 + area_code, cs, sum)
  mx <- aggregate(km2_in_area ~ id12, cs, max); names(mx)[2] <- "km2_top_country"
  pop$km2_top_country <- mx$km2_top_country[match(pop$id12, mx$id12)]
  pop$top_share <- pop$km2_top_country / pop$range_km2
  pop$top_country <- cs$area_code[order(-cs$km2_in_area)][match(pop$id12, cs$id12[order(-cs$km2_in_area)])]
  pop$endemic <- !is.na(pop$top_share) & pop$top_share >= ENDEMIC_FRAC & !pop$marine

  # 18 Nov 2026: the two files that carry the IUCN basis to scripts 11, 17, 18f, 18g and the figures
  write.csv(pm, file.path(IN, "mammal_v12_iucn_area_long.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  isp <- pop[, c("id12", "name12", "family", "realm_class", "iucn_name", "iucn_category", "has_range", "range_km2", "rr", "endemic", "top_share")]
  names(isp)[names(isp) == "range_km2"] <- "iucn_range_km2"; names(isp)[names(isp) == "rr"] <- "rr_iucn_20k"
  names(isp)[names(isp) == "endemic"] <- "endemic_iucn"; names(isp)[names(isp) == "top_share"] <- "iucn_top_country_share"
  write.csv(isp, file.path(IN, "mammal_v12_iucn_species.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  cat(sprintf("written: mammal_v12_iucn_area_long.csv (%d species x area rows) and mammal_v12_iucn_species.csv (%d species, %d with an IUCN range)\n",
              nrow(pm), nrow(isp), sum(isp$has_range)))

  hdr("5. Layer table (Table 1, IUCN basis)")
  mdd <- lg[lg$id12 %in% pop$id12, ]                                  # MDD presence (marine included), same species set
  mar_ids <- pop$id12[pop$marine]
  res <- lapply(names(nci), function(lid) {
    ids <- unique(pm$id12[pm$layer == lid]); im <- unique(mdd$id12[mdd$layer == lid])
    p <- pop[pop$id12 %in% ids, ]
    data.frame(layer = lid, layer_name = LAYER_LABEL[[lid]], units = nrow(nci[[lid]]),
               species_mdd = length(im), species_mdd_nonmarine = length(setdiff(im, mar_ids)),
               species_iucn = length(ids), species_iucn_nonmarine = length(setdiff(ids, mar_ids)), species_iucn_marine = length(intersect(ids, mar_ids)),
               in_both = length(intersect(ids, im)), only_iucn = length(setdiff(ids, im)), only_mdd = length(setdiff(im, ids)),
               threatened_iucn = sum(p$threatened), threatened_iucn_nonmarine = sum(p$threatened & !p$marine), endemic_country_iucn = sum(p$endemic), range_restricted_iucn = sum(p$rr),
               stringsAsFactors = FALSE) })
  t1 <- do.call(rbind, res)
  print(t1[, c("layer_name", "units", "species_mdd", "species_iucn", "species_iucn_marine", "in_both", "only_iucn", "only_mdd",
               "threatened_iucn", "endemic_country_iucn", "range_restricted_iucn")], row.names = FALSE)
  write.csv(t1, file.path(OUT_DIR, "T01b_layers_iucn_basis.csv"), row.names = FALSE, fileEncoding = "UTF-8")

  hdr("   Same table in the layout of Table 1 (copy into Word)")
  cat("Spatial layer\tUnits\tSpecies (MDD)\tSpecies (IUCN ranges)\tThreatened (IUCN ranges)\tEndemic (IUCN ranges)\tRange-restricted\n")
  for (k in seq_len(nrow(t1))) cat(sprintf("%s\t%d\t%s\t%s\t%d\t%d\t%d\n", t1$layer_name[k], t1$units[k], format(t1$species_mdd[k], big.mark = ","), format(t1$species_iucn[k], big.mark = ","),
                                           t1$threatened_iucn[k], t1$endemic_country_iucn[k], t1$range_restricted_iucn[k]))

  hdr("6. Checks and sensitivity")
  ids_pa <- unique(pm$id12[pm$layer == "pa"])
  cat(sprintf("NCI areas: IUCN basis %d species | MDD (marine included) %d | both %d | only IUCN %d | only MDD %d\n",
              length(ids_pa), length(unique(mdd$id12[mdd$layer == "pa"])), t1$in_both[t1$layer == "pa"], t1$only_iucn[t1$layer == "pa"], t1$only_mdd[t1$layer == "pa"]))
  rr_pa <- pop$id12[pop$rr & pop$id12 %in% ids_pa]
  cat(sprintf("range-restricted in NCI areas on the IUCN-touch basis: %d (this is the number the report uses since 18 Nov 2026 (full rule))\n", length(rr_pa)))
  for (f in c(0.90, 0.95, 0.99)) cat(sprintf("country-endemic in NCI areas at share >= %.2f: %d (five countries: %d)\n", f,
        sum(pop$id12 %in% ids_pa & !is.na(pop$top_share) & pop$top_share >= f), sum(!is.na(pop$top_share) & pop$top_share >= f)))
  cat(sprintf("threatened (CR/EN/VU) in NCI areas, IUCN basis: %d (of which marine %d) | the report uses this IUCN number since 18 Nov 2026\n", sum(pop$threatened[pop$id12 %in% ids_pa]), sum(pop$threatened[pop$id12 %in% ids_pa] & pop$marine[pop$id12 %in% ids_pa])))
  nm0 <- pop[!pop$has_range & pop$id12 %in% unique(mdd$id12[mdd$layer == "pa"]), ]
  cat(sprintf("MDD species of NCI areas with NO IUCN range (cannot be counted on this basis): %d (marine: %d)\n", nrow(nm0), sum(nm0$marine)))
  mar_pa <- pop[pop$marine & pop$id12 %in% unique(mdd$id12[mdd$layer == "pa"]), ]
  cat(sprintf("marine species of NCI areas (MDD): %d | of them with an IUCN range polygon: %d  <- if this is 0 or very low, the gpkg has no marine polygons: tell me\n", nrow(mar_pa), sum(mar_pa$has_range)))

  hdr("7. Species in one basis only (NCI areas)")
  mm <- unique(mdd$id12[mdd$layer == "pa"])
  one <- pop[pop$id12 %in% union(setdiff(ids_pa, mm), setdiff(mm, ids_pa)), c("id12", "name12", "family", "iucn_name", "iucn_category", "range_km2")]
  one$basis <- ifelse(one$id12 %in% ids_pa, "only IUCN range touches NCI areas", "only MDD map touches NCI areas")
  one <- one[order(one$basis, one$family, one$name12), ]
  cat(sprintf("%d species; first 25:\n", nrow(one))); print(head(one, 25), row.names = FALSE)
  write.csv(one, file.path(OUT_DIR, "T01c_iucn_vs_mdd_species_pa.csv"), row.names = FALSE, fileEncoding = "UTF-8")

  hdr("8. Species per area (both bases)")
  ia <- pm %>% count(layer, area_code, name = "n_species_iucn")
  ma <- mdd %>% count(layer, area_code, name = "n_species_mdd")
  ba <- merge(ia, ma, by = c("layer", "area_code"), all = TRUE)
  ba[is.na(ba)] <- 0
  write.csv(ba, file.path(OUT_DIR, "iucn_richness_by_area.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  pa_b <- ba[ba$layer == "pa", ]
  cat(sprintf("NCI areas: mean species per area IUCN %.1f vs MDD %.1f | median %.0f vs %.0f | correlation %.2f\n",
              mean(pa_b$n_species_iucn), mean(pa_b$n_species_mdd), median(pa_b$n_species_iucn), median(pa_b$n_species_mdd),
              cor(pa_b$n_species_iucn, pa_b$n_species_mdd)))
  cat("\nDONE. Files in", OUT_DIR, "\n")
}

dir.create(dirname(LOG), showWarnings = FALSE, recursive = TRUE)
sink(LOG, split = TRUE)
tryCatch(main(), error = function(e) cat("\nERROR:", conditionMessage(e), "\n"), finally = sink())
