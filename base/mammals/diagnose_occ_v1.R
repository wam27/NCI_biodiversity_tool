# =============================================================================
# diagnose_occ_v1.R
# Two results from the occurrence run need explaining before anything is used:
#   (a) layer `pa` has 46 areas with a median of 1 cell, while `programs` has
#       14 areas with a median of 183. That is structural, not sampling.
#   (b) 673 species are "recorded but never predicted", including Pecari
#       tajacu, Cuniculus paca and Nasua narica - common, wide-ranging species
#       that IUCN range maps certainly do predict.
#
# Run in the session that just finished. Needs: occ_area, cmp, spp, met, xw.
# No recomputation. ~20 seconds.
# =============================================================================

suppressPackageStartupMessages({
  library(data.table); library(dplyr); library(sf); library(arrow)
})
say <- function(...) cat(sprintf(...), "\n", sep = "")
hr  <- function(t) cat("\n", strrep("=", 76), "\n ", t, "\n", strrep("=", 76), "\n", sep = "")


# =============================================================================
# 1. IS IT THE AREA CODES, OR THE SPATIAL JOIN?
# =============================================================================
hr("1. WHY DOES `pa` ONLY HAVE 46 AREAS?")

pa_occ  <- occ_area[layer == "pa"]
pa_pred <- met |> filter(layer == "pa")

say("Areas in the RANGE metrics (pa)      : %d", nrow(pa_pred))
say("Areas with >=1 occurrence record     : %d", uniqueN(pa_occ$area_code))
say("Records assigned to pa               : %s", format(nrow(pa_occ), big.mark = ","))

ac_occ  <- unique(as.character(pa_occ$area_code))
ac_pred <- unique(as.character(pa_pred$area_code))
say("\nArea codes that MATCH between the two: %d", length(intersect(ac_occ, ac_pred)))
say("In occurrences but not in ranges     : %d", length(setdiff(ac_occ, ac_pred)))
say("In ranges but not in occurrences     : %d", length(setdiff(ac_pred, ac_occ)))

say("\nExample codes, occurrences side: %s",
    paste(head(sort(ac_occ), 6), collapse = " | "))
say("Example codes, ranges side     : %s",
    paste(head(sort(ac_pred), 6), collapse = " | "))

if (length(intersect(ac_occ, ac_pred)) == 0) {
  say("\n>>> VERDICT: the area codes DO NOT MATCH. pick_id() chose a different")
  say(">>> field than RANGES_MULTI used. Everything downstream is misjoined.")
} else if (length(intersect(ac_occ, ac_pred)) < length(ac_occ) * 0.9) {
  say("\n>>> VERDICT: codes only PARTLY match - inspect the two formats above.")
} else {
  say("\n>>> Codes match. The 46-area figure is therefore real: only 46 of the")
  say(">>> 185 protected areas contain any GBIF record at all. Check section 2.")
}


# =============================================================================
# 2. IS st_within TOO STRICT?
# =============================================================================
hr("2. WOULD st_intersects KEEP MORE RECORDS?")
# st_within excludes points exactly on a boundary and behaves awkwardly with
# multipart polygons. st_intersects is the more forgiving test. If the counts
# differ a lot, that is the cause.

pa_poly <- st_make_valid(st_transform(
  st_read("Data/Protected_Areas/NCI_CA/202510_NCI_UdC_clean.gpkg", quiet = TRUE), 4326))
say("pa polygons: %d | geometry types: %s", nrow(pa_poly),
    paste(unique(as.character(st_geometry_type(pa_poly))), collapse = ", "))

tot_km2 <- sum(as.numeric(st_area(pa_poly))) / 1e6
say("Total pa area: %s km2 | median polygon: %s km2",
    format(round(tot_km2), big.mark = ","),
    format(round(median(as.numeric(st_area(pa_poly)) / 1e6), 1), big.mark = ","))

# Compare on a sample of records to keep it quick
set.seed(1)
samp <- occ[!is.na(iucn_name)][sample(.N, min(50000, .N))]
sp   <- st_as_sf(samp, coords = c("decimalLongitude","decimalLatitude"), crs = 4326)

n_within  <- nrow(st_join(sp, pa_poly, join = st_within,     left = FALSE))
n_inters  <- nrow(st_join(sp, pa_poly, join = st_intersects, left = FALSE))
say("\nOn a %s-record sample:", format(nrow(sp), big.mark = ","))
say("  st_within     : %s", format(n_within, big.mark = ","))
say("  st_intersects : %s", format(n_inters, big.mark = ","))
# NOTE the braces. At top level R terminates the statement at the newline, so
# a bare `else` on its own line is a syntax error. Inside {} it parses fine.
if (n_inters > n_within * 1.05) {
  say("  >>> st_intersects keeps %.1f%% more. Switch the join in section 5.",
      100 * (n_inters - n_within) / max(n_within, 1))
} else {
  say("  >>> No meaningful difference. The join predicate is not the problem.")
}


# =============================================================================
# 3. THE NAME-MATCHING FAILURE
# =============================================================================
hr("3. WHY IS Pecari tajacu 'NEVER PREDICTED'?")
# IUCN uses Dicotyles tajacu; GBIF uses Pecari tajacu. Both names exist
# independently, so the crosswalk's already-claimed guard refuses the match -
# correctly by its own rule, but the result is wrong.

check <- c("Pecari tajacu","Cuniculus paca","Dasyprocta punctata",
           "Nasua narica","Sylvilagus brasiliensis","Mazama americana",
           "Leopardus pardalis","Puma concolor","Tamandua mexicana",
           "Didelphis marsupialis")

tbl <- data.frame(
  gbif_name  = check,
  in_iucn    = check %in% spp$sci_name,
  crosswalk  = xw$match_type[match(check, xw$sci_name)],
  matched_to = xw$matched_name[match(check, xw$sci_name)])
print(tbl, row.names = FALSE)

say("\nIUCN names containing the same epithets:")
for (nm in c("tajacu","paca","punctata","narica")) {
  hits <- spp$sci_name[grepl(paste0("\\b", nm, "$"), spp$sci_name)]
  say("  %-10s -> %s", nm, if (length(hits)) paste(hits, collapse = ", ") else "(none in IUCN)")
}

nm_stats <- as.data.frame(table(xw$match_type))
names(nm_stats) <- c("match_type","n")
say("\nCrosswalk outcome across all %s GBIF species:", format(nrow(xw), big.mark = ","))
print(nm_stats[order(-nm_stats$n), ], row.names = FALSE)

no_match <- xw |> filter(is.na(matched_name))
say("\nUnmatched GBIF species: %d", nrow(no_match))
say("Top 20 by record count in the study region:")
rc <- occ[, .N, by = .(sci_gbif)][order(-N)]
print(as.data.frame(head(
  no_match |> left_join(as_tibble(rc), by = c("sci_name" = "sci_gbif")) |>
    arrange(desc(N)) |> select(sci_name, N), 20)), row.names = FALSE)


# =============================================================================
# 4. HOW MANY OF THE 673 ARE JUST RENAMES?
# =============================================================================
hr("4. HOW MUCH OF THE PROBLEM IS NOMENCLATURE?")

surprise_names <- surprise$sci_name
say("Species recorded but never predicted: %d", length(surprise_names))

# An epithet that exists in IUCN under a different genus is almost certainly
# the same animal under a different name.
epi <- function(x) sub("^\\S+\\s+", "", x)
iucn_epi <- data.table(iucn_name = spp$sci_name, epi = epi(spp$sci_name))

s_epi <- data.table(gbif_name = surprise_names, epi = epi(surprise_names))
cand  <- merge(s_epi, iucn_epi, by = "epi", allow.cartesian = TRUE)
cand  <- cand[gbif_name != iucn_name]

say("Of those, %d have an epithet that exists in IUCN under another genus:",
    uniqueN(cand$gbif_name))
print(as.data.frame(head(cand[, .(gbif_name, iucn_name)], 25)), row.names = FALSE)

say("\n>>> These are LIKELY RENAMES the crosswalk refused. Each needs one line")
say(">>> in mammal_gbif_synonyms.csv (sci_name_query, sci_name_ref, note).")
write.csv(as.data.frame(cand[, .(sci_name_query = gbif_name,
                                 sci_name_ref = iucn_name,
                                 note = "candidate - VERIFY before using")]),
          "Data/Occurrences/MAMMALS_GBIF/output/occ_rename_candidates.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
say(">>> Candidates written to occ_rename_candidates.csv - VERIFY BY NAME.")
say(">>> A shared epithet is not proof: Peromyscus oaxacensis and Microtus")
say(">>> oaxacensis are different animals. Check the common names.")

cat("\n=== DIAGNOSIS COMPLETE ===\n")
