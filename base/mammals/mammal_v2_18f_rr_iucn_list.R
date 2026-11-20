# =============================================================================
# mammal_v2_18f_rr_iucn_list.R   Range-restricted mammals on the IUCN range (threshold 20,000 km2)
#
# DECISION (user, 21 Oct): MDD is used for RICHNESS only; range size, range-restriction and the AOH map
# come from IUCN (the Lumbierres AOH is built from the IUCN range). KBA rule on IUCN ranges gave 16,925 km2
# (script 07) -> rounded up to 20,000 km2, the same step used before (27,299 -> 30,000 on MDD).
#
# WHAT IT DOES
#  1. Takes every non-marine species of the five countries (MDD v1.2 backbone) and its IUCN name(s)
#     (mammal_v12_iucn_link.csv).
#  2. Measures the IUCN GLOBAL range area (km2, equal-area projection) of each, from IUCN_ALL_spatial.gpkg,
#     keeping only Extant (presence 1) and Native (origin 1) polygons.
#     Saved in a checkpoint (iucn_range_area_checkpoint.csv): re-running is fast.
#  3. Flags range-restricted = IUCN range <= 20,000 km2. Compares with the previous MDD <= 30,000 list.
#  4. Lists the species that CANNOT be classified (no IUCN range): they are reported separately.
# Outputs (Docs/Report_supp/Mammals/figures_v2/): rr_iucn_species.csv, rr_iucn_unassessable.csv,
#                                                 rr_iucn_changes.csv
# 18 Nov 2026 (FULL RULE): "in NCI areas" now means the species' IUCN range touches an NCI area (file
#   mammal_v12_iucn_area_long.csv from script 19; run 19 BEFORE this script). in_nci_areas_mdd keeps the old
#   MDD-map version, used only for species with no IUCN range (they cannot be placed by IUCN).
# RUN in a fresh R session (Source). Needs sf, dplyr. Takes about 5-20 min the first time.
# Send me the console output (also saved in Data/Lists/List of Mammals/v2/mammal_v2_18f_rr_iucn_list_log.txt).
# =============================================================================
suppressPackageStartupMessages({ library(sf); library(dplyr) })

#### 0. SETTINGS ####
PROJECT_DIR   <- "Z:/NCI_2026/"
IN            <- "Data/Lists/List of Mammals/v2/"
OUT_DIR       <- "Docs/Report_supp/Mammals/figures_v2/"
SRC_IUCN      <- "Data/Ranges/MAMMALS_IUCN/IUCN_ALL_spatial.gpkg"
OLD_AOH_CSV   <- "Docs/Report_supp/Mammals/aoh_measured_areas.csv"   # optional cross-check (IUCN range per species); skipped if missing
THRESHOLD_KM2 <- 20000
# IUCN polygon codes kept (IUCN range-map coding): presence 1 = Extant, 2 = Probably extant, 3 = Possibly extant, 4 = Possibly extinct,
# 5 = Extinct, 6 = Presence uncertain. origin 1 = Native, 2 = Reintroduced, 3 = Introduced, 4 = Vagrant, 5 = Origin uncertain.
# DECISION (user, 21 Oct): "native extant" = presence 1 (Extant) and origin 1 (Native) ONLY.
# If you ever change these two lines, delete iucn_range_area_checkpoint.csv (v2 folder) first: it stores the areas
# measured under the filter that was active when it was made.
PRESENCE_OK   <- 1
ORIGIN_OK     <- 1
OLD_MDD_KM2   <- 30000          # previous rule, only for the comparison
SCRIPT07_Q25  <- 16925          # KBA quartile of the IUCN ranges of all mammals worldwide (script 07)
BATCH         <- 40
EA            <- "+proj=eqearth +datum=WGS84 +units=m +no_defs"
LOG <- file.path(PROJECT_DIR, IN, "mammal_v2_18f_rr_iucn_list_log.txt")
setwd(PROJECT_DIR); dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
sf::sf_use_s2(FALSE)
rd <- function(f) read.csv(file.path(IN, f), check.names = FALSE, stringsAsFactors = FALSE, encoding = "UTF-8")
hdr <- function(t) cat("\n=====", t, "=====\n")

main <- function() {
  cat("SCRIPT VERSION 21 Oct (strict filter) | polygons kept: presence", paste(PRESENCE_OK, collapse = ","), "| origin", paste(ORIGIN_OK, collapse = ","), "| threshold", THRESHOLD_KM2, "km2\n")
  hdr("1. Species and IUCN names")
  b <- rd("mammal_v12_backbone.csv"); lk <- rd("mammal_v12_iucn_link.csv"); lg <- rd("mammal_v12_species_area_long.csv")
  pop <- b[b$id12 %in% lg$id12[lg$layer == "country"] & b$realm_class != "marine", c("id12", "name12", "family", "realm_class", "map_area_km2")]
  pop$iucn_name    <- trimws(lk$iucn_name[match(pop$id12, lk$id12)])
  pop$status_basis <- lk$status_basis[match(pop$id12, lk$id12)]
  f_il <- file.path(IN, "mammal_v12_iucn_area_long.csv")
  if (!file.exists(f_il)) stop("mammal_v12_iucn_area_long.csv not found: run script 19 first (full rule, 18 Nov 2026)")
  il <- rd("mammal_v12_iucn_area_long.csv")
  pop$in_nci_areas     <- pop$id12 %in% il$id12[il$layer == "pa"]     # IUCN range touches an NCI area
  pop$in_nci_areas_mdd <- pop$id12 %in% lg$id12[lg$layer == "pa"]     # MDD map touches an NCI area (old basis)
  cat(sprintf("non-marine species of the five countries: %d (%d in NCI areas) | with an IUCN link: %d\n",
              nrow(pop), sum(pop$in_nci_areas), sum(!is.na(pop$iucn_name) & nzchar(pop$iucn_name))))
  nm_all <- unique(trimws(unlist(strsplit(pop$iucn_name[!is.na(pop$iucn_name) & nzchar(pop$iucn_name)], ";"))))
  cat(sprintf("distinct IUCN species names to measure: %d\n", length(nm_all)))

  hdr("2. IUCN range areas")
  CK <- file.path(IN, "iucn_range_area_checkpoint.csv")
  ck <- if (file.exists(CK)) read.csv(CK, stringsAsFactors = FALSE, encoding = "UTF-8") else data.frame(sci_name = character(), area_km2 = numeric(), n_poly = integer())
  todo <- setdiff(nm_all, ck$sci_name)
  lyr <- sf::st_layers(SRC_IUCN)$name[1]
  cat(sprintf("layer %s | already measured %d | to measure %d\n", lyr, nrow(ck), length(todo)))
  t0 <- Sys.time()
  for (i in seq(1, max(length(todo), 1), by = BATCH)) {
    if (!length(todo)) break
    nm <- todo[i:min(i + BATCH - 1, length(todo))]
    g <- tryCatch(sf::st_read(SRC_IUCN, quiet = TRUE, query = sprintf('SELECT * FROM "%s" WHERE sci_name IN (%s)', lyr,
              paste0("'", gsub("'", "''", nm), "'", collapse = ","))), error = function(e) { cat("  query failed:", conditionMessage(e), "\n"); NULL })
    res <- data.frame(sci_name = nm, area_km2 = NA_real_, n_poly = 0L, stringsAsFactors = FALSE)
    if (!is.null(g) && nrow(g)) {
      names(g) <- ifelse(names(g) == attr(g, "sf_column"), names(g), tolower(names(g)))
      if ("presence" %in% names(g)) g <- g[g$presence %in% PRESENCE_OK, ]
      if ("origin"   %in% names(g)) g <- g[g$origin   %in% ORIGIN_OK, ]
      for (k in seq_len(nrow(res))) {
        gk <- g[g$sci_name == res$sci_name[k], ]
        if (!nrow(gk)) next
        u <- tryCatch(sf::st_union(sf::st_make_valid(sf::st_transform(sf::st_geometry(gk), EA))), error = function(e) NULL)
        if (!is.null(u)) { res$area_km2[k] <- as.numeric(sf::st_area(u)) / 1e6; res$n_poly[k] <- nrow(gk) }
      }
    }
    ck <- rbind(ck, res); write.csv(ck, CK, row.names = FALSE, fileEncoding = "UTF-8")
    cat(sprintf("  %d / %d names  (%.1f min)\n", min(i + BATCH - 1, length(todo)), length(todo), as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  }
  ck <- ck[!duplicated(ck$sci_name), ]
  cat(sprintf("IUCN names with a measured range: %d of %d | with NO polygon (after presence/origin filter): %d\n",
              sum(!is.na(ck$area_km2)), nrow(ck), sum(is.na(ck$area_km2))))

  # species-level IUCN range = sum of the ranges of its linked IUCN species (usually 1)
  sum_area <- function(nm_str, tab) vapply(strsplit(ifelse(is.na(nm_str), "", nm_str), ";"), function(v) {
    v <- trimws(v); v <- v[nzchar(v)]; if (!length(v)) return(NA_real_)
    a <- tab$area_km2[match(v, tab$sci_name)]; if (all(is.na(a))) NA_real_ else sum(a, na.rm = TRUE) }, 1)
  pop$iucn_range_gpkg_km2 <- sum_area(pop$iucn_name, ck)
  # Comparison only: the threshold (16,925 km2) was computed on the range_area_km2 column of mam_spp_slim.parquet. It equals
  # our native-extant gpkg measurement for 99% of species (script 18h, part B). Species where the two differ by more than 25%
  # are listed below (script 18i shows which polygon codes explain the difference).
  iu <- as.data.frame(arrow::read_parquet(file.path("Data/Lists/List of Mammals", "mam_spp_slim.parquet")))
  slim_tab <- data.frame(sci_name = iu$sci_name, area_km2 = ifelse(!is.na(iu$range_area_km2) & iu$range_area_km2 > 0, iu$range_area_km2, NA_real_))
  pop$iucn_range_slim_km2 <- sum_area(pop$iucn_name, slim_tab)
  # DECISION (user, 21 Oct): only NATIVE, EXTANT polygons count. The gpkg is filtered (PRESENCE_OK / ORIGIN_OK, section 0),
  # so the gpkg area is THE range; the table column is kept only as a comparison (its coding of presence/origin is unknown).
  pop$iucn_range_km2  <- pop$iucn_range_gpkg_km2
  pop$range_source    <- ifelse(!is.na(pop$iucn_range_gpkg_km2), "IUCN gpkg, native extant", NA)
  dif <- pop[!is.na(pop$iucn_range_slim_km2) & !is.na(pop$iucn_range_gpkg_km2) &
             abs(pop$iucn_range_gpkg_km2 / pop$iucn_range_slim_km2 - 1) > 0.25, c("name12", "iucn_name", "iucn_range_slim_km2", "iucn_range_gpkg_km2", "in_nci_areas")]
  cat(sprintf("\nIUCN range: from the table for %d species, gpkg only for %d, none for %d. Slim vs gpkg differ by >25%% for %d species (class can flip near 20,000):\n",
              sum(pop$range_source %in% "IUCN table (slim)"), sum(pop$range_source %in% "IUCN gpkg"), sum(is.na(pop$range_source)), nrow(dif)))
  if (nrow(dif)) print(dif, row.names = FALSE)
  pop$n_iucn <- vapply(strsplit(ifelse(is.na(pop$iucn_name), "", pop$iucn_name), ";"), function(v) sum(nzchar(trimws(v))), 1L)

  if (file.exists(OLD_AOH_CSV)) {
    old <- read.csv(OLD_AOH_CSV, stringsAsFactors = FALSE, encoding = "UTF-8")
    j <- match(trimws(sub(";.*", "", pop$iucn_name)), old$BINOMIAL); ok <- which(!is.na(j) & !is.na(pop$iucn_range_km2) & pop$n_iucn == 1)
    r <- pop$iucn_range_km2[ok] / old$range_area_km2[j[ok]]
    cat(sprintf("\nCross-check against range_area_km2 of aoh_measured_areas.csv (%d species): median ratio new/old = %.3f; within 10%%: %.0f%%\n",
                length(ok), median(r, na.rm = TRUE), 100 * mean(abs(r - 1) < 0.1, na.rm = TRUE)))
    cat("   (about 1.00 = same IUCN ranges; far from 1 = the gpkg ranges are clipped or filtered differently - tell me)\n")
  }

  hdr("3. Threshold")
  q <- unname(quantile(pop$iucn_range_km2[!is.na(pop$iucn_range_km2)], 0.25, type = 7))
  cat(sprintf("25th percentile of the IUCN ranges of the five-country species (for reference): %.0f km2\n", q))
  cat(sprintf("KBA rule on all mammals worldwide (script 07): %d km2 -> rounded up to %d km2 (the rule used before: 27,299 -> 30,000)\n", SCRIPT07_Q25, THRESHOLD_KM2))

  pop$rr_iucn_20k <- !is.na(pop$iucn_range_km2) & pop$iucn_range_km2 <= THRESHOLD_KM2
  pop$rr_mdd_30k  <- !is.na(pop$map_area_km2) & pop$map_area_km2 <= OLD_MDD_KM2
  pop$no_iucn_range <- is.na(pop$iucn_range_km2)
  pop$mdd_le_20k_unassessable <- pop$no_iucn_range & !is.na(pop$map_area_km2) & pop$map_area_km2 <= THRESHOLD_KM2

  hdr("4. Result")
  for (sc in c("in NCI areas", "five countries")) {
    p <- if (sc == "in NCI areas") pop[pop$in_nci_areas, ] else pop
    cat(sprintf("\n%s (%d species):\n  range-restricted on IUCN range <= %d km2: %d\n  old rule (MDD map <= %d km2): %d | in both: %d | only IUCN: %d | only old MDD rule: %d\n  no IUCN range, cannot be classified: %d (of which MDD map <= %d km2: %d)\n",
        sc, nrow(p), THRESHOLD_KM2, sum(p$rr_iucn_20k), OLD_MDD_KM2, sum(p$rr_mdd_30k), sum(p$rr_iucn_20k & p$rr_mdd_30k),
        sum(p$rr_iucn_20k & !p$rr_mdd_30k), sum(!p$rr_iucn_20k & p$rr_mdd_30k), sum(p$no_iucn_range), THRESHOLD_KM2, sum(p$mdd_le_20k_unassessable)))
  }
  ch <- pop[(pop$rr_iucn_20k != pop$rr_mdd_30k) & pop$in_nci_areas, c("name12", "family", "map_area_km2", "iucn_name", "iucn_range_km2", "rr_iucn_20k", "rr_mdd_30k", "status_basis")]
  ch <- ch[order(ch$rr_iucn_20k, ch$map_area_km2), ]
  cat("\nNCI-area species whose classification CHANGES (IUCN-based vs old MDD-based):\n"); print(ch, row.names = FALSE)
  cat("\nMarmosa regina:\n"); print(pop[grepl("regina", pop$name12), c("name12", "map_area_km2", "iucn_name", "iucn_range_km2", "rr_iucn_20k", "rr_mdd_30k")], row.names = FALSE)
  cat("\nIUCN-restricted species of the NCI areas, by family:\n"); print(sort(table(pop$family[pop$rr_iucn_20k & pop$in_nci_areas]), decreasing = TRUE))

  write.csv(pop, file.path(OUT_DIR, "rr_iucn_species.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(pop[pop$no_iucn_range, ], file.path(OUT_DIR, "rr_iucn_unassessable.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(ch, file.path(OUT_DIR, "rr_iucn_changes.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  cat("\nwritten: rr_iucn_species.csv, rr_iucn_unassessable.csv, rr_iucn_changes.csv in ", OUT_DIR, "\n", sep = "")
}

sink(LOG, split = TRUE)
tryCatch(main(), error = function(e) cat("\nSTOPPED:", conditionMessage(e), "\n"), finally = sink())
