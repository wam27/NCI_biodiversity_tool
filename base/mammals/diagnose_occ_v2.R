# =============================================================================
# diagnose_occ_v2.R
# SELF-CONTAINED. Reads everything from disk - no session objects required.
# =============================================================================
# v1 depended on `met`, `xw`, `surprise` etc. being in memory. That was a bad
# design for a diagnostic: it fails exactly when a run has gone wrong, which is
# when you most need it. This version loads from the saved files and says
# clearly which are missing.
#
# TWO QUESTIONS
#   (a) layer `pa` reported 46 areas with a median of 1 sampled cell, while
#       `programs` reported 14 areas with a median of 183. That gap is
#       structural, not sampling.
#   (b) 673 species came back "recorded but never predicted", including
#       Pecari tajacu, Cuniculus paca and Nasua narica - common, wide-ranging
#       species that IUCN range maps certainly do predict.
# =============================================================================

setwd("Z:/NCI_2026")
suppressPackageStartupMessages({
  library(data.table); library(dplyr); library(sf); library(arrow)
})
sf_use_s2(FALSE)

say <- function(...) cat(sprintf(...), "\n", sep = "")
hr  <- function(t) cat("\n", strrep("=", 76), "\n ", t, "\n", strrep("=", 76), "\n", sep = "")

OUT   <- "Data/Occurrences/MAMMALS_GBIF/output"
RANGE <- "Data/Ranges/MAMMALS_IUCN/output_ranges/master_mammal_ranges_iucn.parquet"
SPP   <- "Data/Lists/List of Mammals/mam_spp_slim.parquet"
PA_GPKG <- "Data/Protected_Areas/NCI_CA/202510_NCI_UdC_clean.gpkg"

need <- function(p, what) {
  if (!file.exists(p)) { say("[MISSING] %s  (%s)", p, what); return(FALSE) }
  TRUE
}

hr("0. INPUTS")
ok_range <- need(RANGE, "range metrics")
ok_spp   <- need(SPP,   "IUCN species table")
ok_recs  <- need(file.path(OUT, "occ_records_in_areas.csv.gz"), "assigned records")
ok_xw    <- need(file.path(OUT, "occ_taxonomy_crosswalk.csv"),  "name crosswalk")
if (!all(ok_range, ok_spp)) stop("Range or species table missing - cannot proceed.")

met <- read_parquet(RANGE)
spp <- read_parquet(SPP)
say("Range metrics : %s rows", format(nrow(met), big.mark = ","))
say("IUCN species  : %s", format(nrow(spp), big.mark = ","))

occ_area <- if (ok_recs) fread(file.path(OUT, "occ_records_in_areas.csv.gz")) else NULL
if (!is.null(occ_area)) say("Assigned records: %s", format(nrow(occ_area), big.mark = ","))

xw <- if (ok_xw) fread(file.path(OUT, "occ_taxonomy_crosswalk.csv")) else NULL
if (!is.null(xw)) say("Crosswalk rows  : %s", format(nrow(xw), big.mark = ","))


# =============================================================================
# 1. AREA CODES - DO THE TWO PIPELINES JOIN AT ALL?
# =============================================================================
hr("1. WHY DOES `pa` ONLY HAVE 46 AREAS?")

if (is.null(occ_area)) {
  say("No assigned-records file. Rerun the occurrence pipeline to section 9.")
} else {
  pa_occ  <- occ_area[layer == "pa"]
  ac_occ  <- unique(as.character(pa_occ$area_code))
  ac_pred <- unique(as.character(met$area_code[met$layer == "pa"]))

  say("Areas in the RANGE metrics (pa)  : %d", length(ac_pred))
  say("Areas with >=1 GBIF record       : %d", length(ac_occ))
  say("Records assigned to pa           : %s", format(nrow(pa_occ), big.mark = ","))
  say("\nCodes matching between the two   : %d", length(intersect(ac_occ, ac_pred)))
  say("In occurrences but not in ranges : %d", length(setdiff(ac_occ, ac_pred)))
  say("In ranges but not in occurrences : %d", length(setdiff(ac_pred, ac_occ)))
  say("\nExample codes, occurrences : %s", paste(head(sort(ac_occ), 6), collapse = " | "))
  say("Example codes, ranges      : %s", paste(head(sort(ac_pred), 6), collapse = " | "))

  n_match <- length(intersect(ac_occ, ac_pred))
  if (n_match == 0) {
    say("\n>>> VERDICT: area codes DO NOT MATCH. pick_id() chose a different field")
    say(">>> than RANGES_MULTI used. Every downstream comparison is misjoined.")
  } else if (n_match < length(ac_occ) * 0.9) {
    say("\n>>> VERDICT: codes only PARTLY match - compare the two formats above.")
  } else {
    say("\n>>> Codes match. So only %d of %d protected areas contain any GBIF",
        length(ac_occ), length(ac_pred))
    say(">>> record at all. Section 2 tests whether the join was too strict.")
  }
}


# =============================================================================
# 2. IS st_within TOO STRICT?
# =============================================================================
hr("2. WOULD st_intersects KEEP MORE RECORDS?")
# st_within excludes points lying exactly on a boundary and behaves awkwardly
# with multipart polygons. st_intersects is the more forgiving predicate.

if (!file.exists(PA_GPKG)) {
  say("[MISSING] %s", PA_GPKG)
} else {
  pa_poly <- st_make_valid(st_transform(st_read(PA_GPKG, quiet = TRUE), 4326))
  say("pa polygons: %d | geometry types: %s", nrow(pa_poly),
      paste(unique(as.character(st_geometry_type(pa_poly))), collapse = ", "))
  ar <- as.numeric(st_area(pa_poly)) / 1e6
  say("Total area: %s km2 | median polygon: %s km2 | smallest: %s km2",
      format(round(sum(ar)), big.mark = ","),
      format(round(median(ar), 1), big.mark = ","),
      format(round(min(ar), 2), big.mark = ","))

  if (!is.null(occ_area)) {
    set.seed(1)
    src <- occ_area[!is.na(decimalLongitude) & !is.na(decimalLatitude)]
    samp <- src[sample(.N, min(50000L, .N))]
    sp <- st_as_sf(samp, coords = c("decimalLongitude","decimalLatitude"), crs = 4326)
    n_w <- nrow(st_join(sp, pa_poly, join = st_within,     left = FALSE))
    n_i <- nrow(st_join(sp, pa_poly, join = st_intersects, left = FALSE))
    say("\nOn a %s-record sample:", format(nrow(sp), big.mark = ","))
    say("  st_within     : %s", format(n_w, big.mark = ","))
    say("  st_intersects : %s", format(n_i, big.mark = ","))
    if (n_i > n_w * 1.05) {
      say("  >>> st_intersects keeps %.1f%% more. Change the join in section 5.",
          100 * (n_i - n_w) / max(n_w, 1))
    } else {
      say("  >>> No meaningful difference. The predicate is not the problem.")
    }
  }
}


# =============================================================================
# 3. THE NAME-MATCHING FAILURE
# =============================================================================
hr("3. WHY IS Pecari tajacu 'NEVER PREDICTED'?")
# IUCN uses Dicotyles tajacu; GBIF uses Pecari tajacu. Both names exist
# independently in their own taxonomies, so the crosswalk's already-claimed
# guard refuses the match - correct by its own rule, wrong in fact.

check <- c("Pecari tajacu","Cuniculus paca","Dasyprocta punctata","Nasua narica",
           "Sylvilagus brasiliensis","Mazama americana","Leopardus pardalis",
           "Puma concolor","Tamandua mexicana","Didelphis marsupialis")

tbl <- data.frame(
  gbif_name  = check,
  in_iucn    = check %in% spp$sci_name,
  crosswalk  = if (!is.null(xw)) xw$match_type[match(check, xw$sci_name)] else NA,
  matched_to = if (!is.null(xw)) xw$matched_name[match(check, xw$sci_name)] else NA)
print(tbl, row.names = FALSE)

say("\nIUCN names sharing those epithets:")
for (nm in c("tajacu","paca","punctata","narica","brasiliensis")) {
  hits <- spp$sci_name[grepl(paste0("\\b", nm, "$"), spp$sci_name)]
  say("  %-14s -> %s", nm, if (length(hits)) paste(hits, collapse = ", ") else "(none)")
}

if (!is.null(xw)) {
  say("\nCrosswalk outcome across all %s GBIF species:", format(nrow(xw), big.mark = ","))
  print(as.data.frame(xw[, .N, by = match_type][order(-N)]), row.names = FALSE)
}


# =============================================================================
# 4. HOW MUCH OF THE 673 IS JUST NOMENCLATURE?
# =============================================================================
hr("4. RENAME CANDIDATES")

sur_file <- file.path(OUT, "occ_recorded_never_predicted.csv")
if (!file.exists(sur_file)) {
  say("[MISSING] %s", sur_file)
} else {
  surprise <- fread(sur_file)
  say("Species recorded but never predicted: %d", nrow(surprise))

  epi <- function(x) sub("^\\S+\\s+", "", x)
  iucn_epi <- data.table(iucn_name = spp$sci_name, epi = epi(spp$sci_name))
  s_epi    <- data.table(gbif_name = surprise$sci_name, epi = epi(surprise$sci_name))

  cand <- merge(s_epi, iucn_epi, by = "epi", allow.cartesian = TRUE)[gbif_name != iucn_name]

  say("Of those, %d have an epithet that exists in IUCN under another genus:",
      uniqueN(cand$gbif_name))
  print(as.data.frame(head(cand[, .(gbif_name, iucn_name)], 25)), row.names = FALSE)

  write.csv(as.data.frame(cand[, .(sci_name_query = gbif_name,
                                   sci_name_ref   = iucn_name,
                                   note = "CANDIDATE - verify before use")]),
            file.path(OUT, "occ_rename_candidates.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  say("\n>>> Written to occ_rename_candidates.csv.")
  say(">>> DO NOT paste this wholesale into the synonym file. A shared epithet")
  say(">>> is not proof of identity - Peromyscus oaxacensis and Microtus")
  say(">>> oaxacensis are different animals. Check common names first.")
}

cat("\n=== DIAGNOSIS COMPLETE ===\n")
