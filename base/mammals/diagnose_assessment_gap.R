# =============================================================================
# diagnose_assessment_gap.R
# How much of the 258 "never assessed" figure is real?
# =============================================================================
# RUN IN THE SESSION that just finished build_master_data_mammals_v9.R.
# Needs: xwalk, gap_species, mdd_stub_full, mdd_checklist, iucn_backbone,
#        mdd_metrics, metrics_save, spp_slim_all, mdd_spatial_names
# No recomputation. ~10 seconds.
#
# WHY: section 5 of the MDD summary listed beaked whales, American Bison and
# Collared Peccary among "never assessed" taxa. None of those is an unassessed
# Andean species. This quantifies each contamination route so the reportable
# number can be corrected rather than caveated.
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(stringr) })

need <- c("xwalk","gap_species","mdd_stub_full","mdd_checklist","iucn_backbone",
          "mdd_metrics","metrics_save","mdd_spatial_names")
miss <- need[!vapply(need, exists, logical(1))]
if (length(miss)) stop("Missing from session: ", paste(miss, collapse = ", "))

hr  <- function(t) cat("\n", strrep("=", 76), "\n ", t, "\n", strrep("=", 76), "\n", sep = "")
say <- function(...) cat(sprintf(...), "\n", sep = "")

# Families that are STRICTLY marine. Trichechidae, Iniidae and Pontoporiidae
# are deliberately EXCLUDED: manatees and river dolphins use fresh water and
# belong in an Amazonian dataset.
MARINE_FAM <- c("Delphinidae","Phocoenidae","Monodontidae","Physeteridae",
                "Kogiidae","Ziphiidae","Balaenidae","Balaenopteridae",
                "Eschrichtiidae","Neobalaenidae","Cetotheriidae",
                "Phocidae","Otariidae","Odobenidae","Dugongidae")

mdd_only <- gap_species |> filter(gap_type != "Data Deficient")


# =============================================================================
# 1. CATEGORISE THE 258
# =============================================================================
hr("1. WHAT THE 'NEVER ASSESSED' LIST ACTUALLY CONTAINS")

# Epithet index over the IUCN backbone, for detecting genus renames.
# Only epithets that are UNIQUE within a family are used, to avoid collisions.
iucn_ep <- iucn_backbone |>
  mutate(epithet = sub("^\\S+\\s+", "", sci_name)) |>
  count(family, epithet, name = "n_in_fam") |>
  filter(n_in_fam == 1) |>
  select(family, epithet)

diag <- mdd_only |>
  mutate(
    epithet     = sub("^\\S+\\s+", "", sci_name),
    is_marine   = family %in% MARINE_FAM,
    is_unknown  = family == "Unknown" | order == "Unknown"
  ) |>
  left_join(iucn_ep |> mutate(rename_hit = TRUE), by = c("family","epithet")) |>
  mutate(
    likely_rename = !is.na(rename_hit) & !is_marine & !is_unknown,
    category = case_when(
      is_marine     ~ "1. Marine - should have been excluded",
      is_unknown    ~ "2. Unknown taxonomy - name not in MDD checklist",
      likely_rename ~ "3. Probable genus rename - crosswalk missed it",
      TRUE          ~ "4. GENUINE - recent split or new description")
  )

print(as.data.frame(count(diag, category, name = "n") |> arrange(category)),
      row.names = FALSE)

genuine <- sum(diag$category == "4. GENUINE - recent split or new description")
say("\nCORRECTED ESTIMATE: %d genuinely unassessed taxa, not %d.",
    genuine, nrow(mdd_only))
say("Reported gap was overstated by %d species (%.0f%%).",
    nrow(mdd_only) - genuine,
    100 * (nrow(mdd_only) - genuine) / nrow(mdd_only))

for (ct in sort(unique(diag$category))) {
  sub <- diag |> filter(category == ct)
  say("\n-- %s (%d) --", ct, nrow(sub))
  print(as.data.frame(sub |> select(sci_name, comm_name, family) |> head(8)),
        row.names = FALSE)
}

say("\nFamilies in the GENUINE group:")
print(as.data.frame(
  diag |> filter(grepl("^4", category)) |>
    count(family, family_english_name, name = "n") |>
    arrange(desc(n)) |> head(12)), row.names = FALSE)


# =============================================================================
# 2. MARINE CONTAMINATION OF MDD RICHNESS
# =============================================================================
hr("2. ARE MARINE SPECIES INFLATING richness_mdd?")

mdd_marine_left <- mdd_stub_full |> filter(family %in% MARINE_FAM) |> pull(sci_name)
say("Strictly-marine species still in the MDD table: %d", length(mdd_marine_left))
if (length(mdd_marine_left))
  print(as.data.frame(mdd_stub_full |> filter(sci_name %in% mdd_marine_left) |>
          count(family, name = "n") |> arrange(desc(n))), row.names = FALSE)

if (length(mdd_marine_left)) {
  say("\nHow many appear in each layer, and the effect on median richness:")
  for (lyr in unique(mdd_metrics$layer)) {
    sl  <- mdd_metrics$spp_list[mdd_metrics$layer == lyr]
    hits <- vapply(strsplit(as.character(sl), ";\\s*"),
                   function(x) sum(trimws(x) %in% mdd_marine_left), integer(1))
    say("  %-12s present in %4d of %4d areas | median inflation %.0f spp | max %d",
        lyr, sum(hits > 0), length(hits), median(hits), max(hits))
  }
  say("\n  Subtract these to get a clean MDD richness. The IUCN side already")
  say("  excludes them, so any area with hits > 0 has an inflated delta.")
}


# =============================================================================
# 3. THE UNMATCHED MDD NAMES
# =============================================================================
hr("3. MDD POLYGON NAMES NOT IN THE MDD CHECKLIST")

unmatched <- setdiff(mdd_spatial_names, mdd_checklist$sci_name)
say("%d of %d MDD polygon names have no checklist entry (%.1f%%)",
    length(unmatched), length(mdd_spatial_names),
    100 * length(unmatched) / length(mdd_spatial_names))
say("These carry family = Unknown and inflate the gap. First 25:")
print(head(sort(unmatched), 25))

# Do any of them match IUCN directly? If so the crosswalk simply lost them.
say("\nOf these, %d DO match an IUCN name exactly:",
    sum(unmatched %in% iucn_backbone$sci_name))
print(head(sort(intersect(unmatched, iucn_backbone$sci_name)), 15))


# =============================================================================
# 4. THE FIX
# =============================================================================
hr("4. RECOMMENDED CHANGES")

say("A. MDD marine strip must not depend on the crosswalk.")
say("   Add a family-based rule for MDD-only taxa, using the strictly-marine")
say("   family list (Trichechidae / Iniidae / Pontoporiidae EXCLUDED).")
say("")
say("B. Add a third crosswalk pass on the species epithet within family,")
say("   restricted to epithets unique in that family. Catches Bos bison ->")
say("   Bison bison and Dicotyles tajacu -> Pecari tajacu.")
say("")
say("C. Match MDD polygon names against the checklist before the gap is")
say("   computed. %d names currently fall through as Unknown.", length(unmatched))
say("")
say("D. Report the gap as GENUINE-only (%d), and state the definition:", genuine)
say("   'taxa recognised by MDD v2.3 with no corresponding IUCN assessment,")
say("    excluding marine species and nomenclatural differences'.")

write.csv(diag |> select(sci_name, comm_name, family, family_english_name,
                         order, category),
          "Data/Lists/List of Mammals/mammal_gap_diagnosis.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
say("\nFull categorisation -> mammal_gap_diagnosis.csv")

cat("\n=== DIAGNOSIS COMPLETE ===\n")
