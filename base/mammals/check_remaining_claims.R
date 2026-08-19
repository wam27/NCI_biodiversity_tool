# =============================================================================
# check_remaining_claims.R
# Verify every remaining headline number before it enters the report.
# =============================================================================
# WHY THIS EXISTS
#   The "202 threatened species" figure carried through this whole project was
#   WRONG. The pipeline says 65 (3 CR, 19 EN, 43 VU) = 9.6%, which agrees with
#   Report No. 01's 10%. That error survived because it was quoted from notes
#   instead of printed from the data.
#   Every other unprinted claim is now suspect by the same standard. This script
#   prints them all. Nothing goes in the report until it appears below.
# =============================================================================

setwd("Z:/NCI_2026")
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(stringr); library(arrow); library(data.table)
})
say <- function(...) cat(sprintf(...), "\n", sep = "")

met <- as_tibble(read_parquet(
  "Data/Ranges/MAMMALS_IUCN/output_ranges/master_mammal_ranges_iucn.parquet"))
spp <- as_tibble(read_parquet("Data/Lists/List of Mammals/mam_spp_slim.parquet"))
pa  <- met |> filter(layer == "pa")

pa_names <- unique(trimws(unlist(strsplit(paste(pa$spp_list, collapse = "; "), ";\\s*"))))
pa_names <- pa_names[nchar(pa_names) > 0]
net <- spp |> filter(sci_name %in% pa_names)

say("\n=================================================================")
say(" CLAIM-BY-CLAIM VERIFICATION   (n = %d species in %d areas)", nrow(net), nrow(pa))
say("=================================================================")

chk <- function(claim, value) say("  %-52s %s", claim, value)

# --- 1. status ---------------------------------------------------------------
say("\n--- STATUS ---")
chk("CLAIMED threatened (WRONG, do not use)", "202")
chk("ACTUAL threatened (CR+EN+VU)",
    sprintf("%d (%.1f%%)", sum(net$category %in% c("CR","EN","VU")),
            100*mean(net$category %in% c("CR","EN","VU"))))
chk("  of which CR / EN / VU",
    paste(sum(net$category=="CR"), sum(net$category=="EN"), sum(net$category=="VU"), sep=" / "))
chk("Near Threatened", sum(net$category == "NT"))
chk("Data Deficient (within the 674)", sum(net$category == "DD"))

gapf <- "Data/Lists/List of Mammals/mammal_assessment_gap_species.csv"
if (file.exists(gapf)) {
  gs <- read.csv(gapf, stringsAsFactors = FALSE)
  chk("Never assessed (MDD-only, NCI layers)", sum(gs$gap_type != "Data Deficient"))
  chk("Data Deficient (gap file, WIDER denominator)", sum(gs$gap_type == "Data Deficient"))
  say("  >> 72 vs %d DD is not a contradiction: different denominators.",
      sum(gs$gap_type == "Data Deficient"))
  say("     Pick ONE framing for the report and use it throughout.")
}

# --- 2. endemism -------------------------------------------------------------
say("\n--- ENDEMISM ---")
chk("CLAIMED endemic to one NCI country", "311  (VERIFY)")
chk("ACTUAL endemic (spp_slim endemic flag)", sum(net$endemic %in% TRUE))
if ("n_endemic" %in% names(pa)) {
  chk("Max endemics in a single area", max(pa$n_endemic, na.rm = TRUE))
  chk("  that area", pa$norm_name[which.max(pa$n_endemic)])
  chk("Median endemics per area", median(pa$n_endemic, na.rm = TRUE))
}

# --- 3. range restriction ----------------------------------------------------
say("\n--- RANGE RESTRICTION ---")
rr <- net |> filter(!is.na(range_area_km2))
chk("Species with a range area", nrow(rr))
chk("Range-restricted (< 50,000 km2)",
    sprintf("%d (%.1f%%)", sum(rr$range_area_km2 < 50000),
            100*mean(rr$range_area_km2 < 50000)))
chk("Very narrow (< 10,000 km2)", sum(rr$range_area_km2 < 10000))
chk("Median global range (km2)",
    format(round(median(rr$range_area_km2)), big.mark = ","))

# Triple-flag species, as the bird report did: restricted + threatened + declining
tf <- rr |> filter(range_area_km2 < 50000,
                   category %in% c("CR","EN","VU"),
                   population_trend == "Decreasing")
chk("TRIPLE-FLAG (restricted + threatened + declining)", nrow(tf))
if (nrow(tf)) {
  say("\n  Triple-flag species (these are the report's named examples):")
  print(as.data.frame(tf |> arrange(range_area_km2) |>
    transmute(sci_name, comm_name, category,
              range_km2 = round(range_area_km2), countries) |> head(10)),
    row.names = FALSE)
}

# --- 4. WEGE -----------------------------------------------------------------
say("\n--- WEGE / IRREPLACEABILITY ---")
chk("CLAIMED leader", "ACUS Zamora Chinchipe 0.896  (VERIFY)")
if ("wege" %in% names(pa)) {
  say("\n  Top 10 by WEGE (Table 5 equivalent):")
  print(as.data.frame(pa |> arrange(desc(wege)) |>
    transmute(norm_name, pais, richness, n_threatened, wege = round(wege, 3)) |>
    head(10)), row.names = FALSE)
} else say("  [!] no 'wege' column - check compute_intersections ran for mammals.")

# --- 5. conservation value (bird report section 7.1) -------------------------
say("\n--- CONSERVATION VALUE (z-score) ---")
cv <- grep("conservation_value|cons_value|zscore|z_score", names(pa),
           ignore.case = TRUE, value = TRUE)
if (length(cv)) {
  say("  Column found: %s", paste(cv, collapse = ", "))
  print(as.data.frame(pa |> arrange(desc(.data[[cv[1]]])) |>
    transmute(norm_name, pais, richness, value = round(.data[[cv[1]]], 2)) |>
    head(5)), row.names = FALSE)
} else say("  [!] NOT PRESENT. The bird report's section 7.1 cannot be reproduced\n      unless compute_metrics is extended. Drop it or add it deliberately.")

# --- 6. threats and actions --------------------------------------------------
say("\n--- THREATS AND ACTIONS ---")
if ("dominant_threat" %in% names(pa)) {
  chk("CLAIMED agriculture dominant in", "155 of 185  (VERIFY)")
  print(as.data.frame(count(filter(pa, !is.na(dominant_threat)),
                            dominant_threat, name = "n_areas") |>
                      arrange(desc(n_areas))), row.names = FALSE)
}
if ("n_needs_site_protect" %in% names(pa)) {
  chk("CLAIMED median needing site protection", "20  (VERIFY)")
  chk("ACTUAL median n_needs_site_protect", median(pa$n_needs_site_protect, na.rm = TRUE))
  chk("ACTUAL median n_needs_protection",
      if ("n_needs_protection" %in% names(pa))
        median(pa$n_needs_protection, na.rm = TRUE) else NA)
}
if ("n_hunted" %in% names(pa))
  chk("Areas where >=1 species is hunted for food", sum(pa$n_hunted > 0, na.rm = TRUE))

# --- 7. migration (bird report Table 3) --------------------------------------
say("\n--- MIGRATION ---")
print(as.data.frame(count(net, migration, name = "n") |> arrange(desc(n))),
      row.names = FALSE)
say("  NOTE: 'no data' defaults to Not a Migrant, so migrant counts are a FLOOR.")

# --- 8. the Pisaca duplicate -------------------------------------------------
say("\n--- DATA INTEGRITY: DUPLICATE AREA NAMES ---")
dup <- pa |> count(norm_name, name = "n_rows") |> filter(n_rows > 1) |> arrange(desc(n_rows))
if (nrow(dup)) {
  say("  %d area NAMES appear more than once in the pa layer:", nrow(dup))
  print(as.data.frame(dup), row.names = FALSE)
  say("\n  Detail for those rows:")
  print(as.data.frame(pa |> filter(norm_name %in% dup$norm_name) |>
    transmute(area_code, norm_name, pais, richness, n_threatened) |>
    arrange(norm_name)), row.names = FALSE)
  say("  >> Report No.01 lists Pisaca once at 245. Resolve before the top-20 bar.")
} else say("  No duplicate area names.")

# --- 9. KBA overlap (bird report section 8) ----------------------------------
say("\n--- KBA LAYER (for the section 8 equivalent) ---")
kb <- met |> filter(layer == "kba")
chk("KBA rows in the metrics table", nrow(kb))
if (nrow(kb)) chk("Median richness per KBA", median(kb$richness, na.rm = TRUE))
say("  Spatial KBA overlap %% must come from the polygons, not this table.")

say("\n=================================================================")
say("Paste this back. Anything marked VERIFY that does not match gets")
say("corrected at the source, not in the prose.")
say("=================================================================")
