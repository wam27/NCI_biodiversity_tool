# =============================================================================
# verify_occ_logic_v2.R
# SELF-CONTAINED. Traces one common species end to end, and characterises the
# 645 GBIF names that did not match IUCN.
# =============================================================================
# WHY
#   The earlier run reported ~673 species "recorded but never predicted",
#   including Pecari tajacu. But the crosswalk shows Pecari tajacu matching
#   IUCN EXACTLY, so unmatched names cannot be the explanation. Either the
#   predicted-vs-recorded comparison is wrong, or that output came from an
#   incomplete run. This traces the logic on real data.
# =============================================================================

setwd("Z:/NCI_2026")
suppressPackageStartupMessages({
  library(data.table); library(dplyr); library(arrow)
})
say <- function(...) cat(sprintf(...), "\n", sep = "")
hr  <- function(t) cat("\n", strrep("=", 76), "\n ", t, "\n", strrep("=", 76), "\n", sep = "")

OUT   <- "Data/Occurrences/MAMMALS_GBIF/output"
met   <- read_parquet("Data/Ranges/MAMMALS_IUCN/output_ranges/master_mammal_ranges_iucn.parquet")
spp   <- read_parquet("Data/Lists/List of Mammals/mam_spp_slim.parquet")
occ_a <- fread(file.path(OUT, "occ_records_in_areas.csv.gz"))
xw    <- fread(file.path(OUT, "occ_taxonomy_crosswalk.csv"))

split_spp <- function(x) {
  s <- trimws(unlist(strsplit(paste(x, collapse = "; "), ";\\s*"))); s[nchar(s) > 0]
}


# =============================================================================
# 1. TRACE ONE SPECIES END TO END
# =============================================================================
hr("1. Pecari tajacu, TRACED THROUGH EVERY STAGE")

TARGET <- "Pecari tajacu"

say("In the IUCN species table            : %s", TARGET %in% spp$sci_name)
say("Crosswalk verdict                    : %s",
    xw$match_type[match(TARGET, xw$sci_name)])

tr <- occ_a[iucn_name == TARGET & layer == "pa"]
say("Records assigned to pa layer         : %s", format(nrow(tr), big.mark = ","))
say("Distinct protected areas with records: %d", uniqueN(tr$area_code))

pa_met <- met |> filter(layer == "pa")
pred_in <- vapply(pa_met$spp_list, function(s) TARGET %in% split_spp(s), logical(1))
say("Protected areas where IUCN range predicts it: %d of %d",
    sum(pred_in), nrow(pa_met))

if (nrow(tr) > 0) {
  rec_ac  <- unique(as.character(tr$area_code))
  pred_ac <- as.character(pa_met$area_code[pred_in])
  say("\nAreas RECORDED : %d | PREDICTED : %d | BOTH : %d",
      length(rec_ac), length(pred_ac), length(intersect(rec_ac, pred_ac)))
  if (length(intersect(rec_ac, pred_ac)) == 0) {
    say(">>> ZERO overlap. Either the range polygon genuinely excludes every")
    say(">>> area where it was recorded, or spp_list does not contain what we")
    say(">>> think. First five predicted-area species lists:")
    for (i in head(which(pred_in), 2))
      say("    %s: %s ...", pa_met$area_code[i],
          paste(head(split_spp(pa_met$spp_list[i]), 8), collapse = ", "))
  } else {
    say(">>> The comparison logic WORKS. %d areas both predict and record it.",
        length(intersect(rec_ac, pred_ac)))
  }
}


# =============================================================================
# 2. REBUILD THE COMPARISON PROPERLY
# =============================================================================
hr("2. PREDICTED vs RECORDED, RECOMPUTED FROM DISK")

pred <- pa_met |>
  transmute(area_code = as.character(area_code), norm_name, pais,
            predicted = lapply(spp_list, split_spp))

rec <- occ_a[layer == "pa" & !is.na(iucn_name),
             .(recorded = list(unique(iucn_name))), by = .(area_code)] |>
  as_tibble() |> mutate(area_code = as.character(area_code))

cmp <- pred |> left_join(rec, by = "area_code") |>
  mutate(recorded    = lapply(recorded, function(x) if (is.null(x)) character(0) else x),
         n_predicted = lengths(predicted),
         n_recorded  = lengths(recorded),
         n_confirmed = mapply(function(p, r) length(intersect(p, r)), predicted, recorded),
         # v2: v1 passed (recorded, predicted) AND used setdiff(r, p), which
         # cancels out to setdiff(predicted, recorded) - the same value as
         # n_pred_only. Hence "112 recorded but not predicted" in areas where
         # only 5 species were recorded. Both lines now pass (predicted,
         # recorded); only the setdiff differs.
         n_rec_only  = mapply(function(p, r) length(setdiff(r, p)),   predicted, recorded),
         pct_confirmed = round(100 * n_confirmed / pmax(n_predicted, 1), 1))

with_data <- cmp |> filter(n_recorded > 0)
say("Protected areas total              : %d", nrow(cmp))
say("With at least one record           : %d", nrow(with_data))
say("With NO records at all             : %d", nrow(cmp) - nrow(with_data))

say("\nAMONG THE %d AREAS THAT HAVE DATA (medians):", nrow(with_data))
say("  Species predicted by range maps  : %.0f", median(with_data$n_predicted))
say("  Species recorded                 : %.0f", median(with_data$n_recorded))
say("  Confirmed (both)                 : %.0f", median(with_data$n_confirmed))
say("  Percent of predicted confirmed   : %.1f%%", median(with_data$pct_confirmed))
say("  Recorded but not predicted       : %.0f", median(with_data$n_rec_only))

all_pred <- unique(unlist(cmp$predicted))
all_rec  <- unique(unlist(cmp$recorded))
say("\nNETWORK TOTALS (distinct species):")
say("  Predicted : %d", length(all_pred))
say("  Recorded  : %d", length(all_rec))
say("  Confirmed : %d (%.1f%% of predicted)",
    length(intersect(all_pred, all_rec)),
    100 * length(intersect(all_pred, all_rec)) / max(length(all_pred), 1))
say("  Recorded, never predicted : %d", length(setdiff(all_rec, all_pred)))

say("\nBest-sampled areas - where confirmation is meaningful:")
print(as.data.frame(with_data |> arrange(desc(n_recorded)) |>
  select(norm_name, pais, n_predicted, n_recorded, n_confirmed, pct_confirmed) |>
  head(12)), row.names = FALSE)

odd <- setdiff(all_rec, all_pred)
if (length(odd)) {
  cnt <- occ_a[layer == "pa" & iucn_name %in% odd, .N, by = .(sci_name = iucn_name)][order(-N)]
  say("\nRECORDED BUT NOT PREDICTED - top 20 by record count:")
  print(as.data.frame(head(merge(cnt,
        as.data.table(spp)[, .(sci_name, comm_name, family, category)],
        by = "sci_name", all.x = TRUE)[order(-N)], 20)), row.names = FALSE)
  write.csv(as.data.frame(cnt), file.path(OUT, "occ_recorded_not_predicted_v2.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
}


# =============================================================================
# 3. THE 645 UNMATCHED GBIF NAMES
# =============================================================================
hr("3. WHAT ARE THE 645 UNMATCHED GBIF SPECIES?")

nm <- xw[is.na(matched_name) | matched_name == ""]
say("Unmatched GBIF species: %d of %d", nrow(nm), nrow(xw))

# How many even reach an NCI protected area? An unmatched name that never
# occurs in a reserve costs nothing.
in_pa <- occ_a[layer == "pa", unique(sci_gbif)]
say("Of those, occurring inside a protected area: %d",
    sum(nm$sci_name %in% in_pa))

say("\nUnmatched names that DO occur in protected areas:")
if (any(nm$sci_name %in% in_pa)) {
  sub <- occ_a[layer == "pa" & sci_gbif %in% nm$sci_name,
               .N, by = .(sci_gbif, family)][order(-N)]
  print(as.data.frame(head(sub, 25)), row.names = FALSE)
  write.csv(as.data.frame(sub), file.path(OUT, "occ_unmatched_in_pa.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  say("\n>>> occ_unmatched_in_pa.csv - THESE are the ones worth fixing.")
  say(">>> The rest never reach an NCI area and can be ignored.")
} else {
  say("  (none - every unmatched name falls outside the protected areas)")
}

cat("\n=== VERIFICATION COMPLETE ===\n")
