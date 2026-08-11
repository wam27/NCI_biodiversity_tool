# =============================================================================
# report_mammal_richness_by_system.R
# TOTAL mammal richness per area, decomposed into terrestrial / freshwater /
# marine-coastal / marine-only, for BOTH taxonomic sources.
# =============================================================================
# Runs standalone from the saved outputs. No API, no spatial work. ~15 seconds.
#
# WHY THIS EXISTS
#   The pipeline's `richness` column deliberately excludes marine-only taxa so
#   that richness, WEGE and threat counts stay comparable between coastal and
#   inland areas. For REPORTING, the total including marine is often what you
#   want - provided the marine share is shown alongside it rather than hidden.
#   This produces both, plus the breakdown.
#
# THE TWO TOTALS ARE NOT INTERCHANGEABLE
#   IUCN: 674 excluding marine-only, ~700 including
#   MDD : ~789 excluding marine-only, 815 including
#   Compare like with like. 815 against 674 overstates the taxonomic gap by
#   the marine species, which sit in one column and not the other.
#
# WHAT DOES *NOT* CHANGE
#   wege, n_threatened, biodiv_surplus, range_rarity and every other metric
#   remain computed WITHOUT marine-only taxa. Only richness is restated.
# =============================================================================

setwd("Z:/NCI_2026")
suppressPackageStartupMessages({
  library(arrow); library(dplyr); library(tidyr); library(stringr)
})

LIST_DIR  <- "Data/Lists/List of Mammals"
RANGE_DIR <- "Data/Ranges/MAMMALS_IUCN/output_ranges"

spp   <- read_parquet(file.path(LIST_DIR, "mam_spp_slim.parquet"))
met   <- read_parquet(file.path(RANGE_DIR, "master_mammal_ranges_iucn.parquet"))
xwalk <- read.csv(file.path(LIST_DIR, "mammal_taxonomy_reconciliation.csv"),
                  stringsAsFactors = FALSE)

# Pre-marine-strip MDD summary, so the MDD total is the full 815
mdd_cache <- file.path(LIST_DIR, "cache", "mdd_richness_summary.parquet")
rsum_mdd  <- if (file.exists(mdd_cache)) read_parquet(mdd_cache) else NULL

hr  <- function(t) cat("\n", strrep("=", 76), "\n ", t, "\n", strrep("=", 76), "\n", sep = "")
say <- function(...) cat(sprintf(...), "\n", sep = "")
split_spp <- function(x) {
  s <- trimws(unlist(strsplit(as.character(x), ";\\s*"))); s[nchar(s) > 0]
}

MARINE_FAM <- c("Delphinidae","Phocoenidae","Monodontidae","Physeteridae",
                "Kogiidae","Ziphiidae","Balaenidae","Balaenopteridae",
                "Eschrichtiidae","Neobalaenidae","Cetotheriidae",
                "Phocidae","Otariidae","Odobenidae","Dugongidae")
FRESHWATER_KEEP <- c("Sotalia fluviatilis","Inia geoffrensis","Inia boliviensis",
                     "Inia araguaiaensis","Trichechus inunguis","Trichechus manatus")

if (!"marine_class" %in% names(spp))
  stop("mam_spp_slim.parquet has no marine_class column - rerun the pipeline (v11+).")


# =============================================================================
# 1. CLASS LOOKUPS
# =============================================================================
iucn_class <- spp |> select(sci_name, marine_class)

# MDD names inherit the class of their IUCN counterpart. MDD-only taxa fall
# back to their family: strictly-marine families -> marine_only, otherwise
# terrestrial. The freshwater exceptions override both.
mdd_class <- xwalk |>
  left_join(iucn_class, by = c("sci_name_iucn" = "sci_name")) |>
  mutate(marine_class = case_when(
    sci_name_mdd %in% FRESHWATER_KEEP ~ "freshwater",
    !is.na(marine_class)              ~ marine_class,
    family %in% MARINE_FAM            ~ "marine_only",
    TRUE                              ~ "terrestrial")) |>
  select(sci_name = sci_name_mdd, marine_class)

CLASSES <- c("terrestrial", "freshwater", "marine_coastal", "marine_only")

count_classes <- function(spp_list_vec, lookup) {
  lut <- setNames(lookup$marine_class, lookup$sci_name)
  t(vapply(spp_list_vec, function(sl) {
    cl <- lut[split_spp(sl)]
    cl[is.na(cl)] <- "terrestrial"
    vapply(CLASSES, function(k) sum(cl == k), integer(1))
  }, integer(length(CLASSES))))
}


# =============================================================================
# 2. IUCN — per area, all four classes
# =============================================================================
hr("1. IUCN - TOTAL MAMMAL RICHNESS PER AREA, BY SYSTEM")

# metrics$spp_list holds the PRIMARY set (marine-only already separated out),
# so terrestrial / freshwater / marine_coastal come from there, and the
# marine-only count is the column the pipeline computed in its own pass.
ic <- as.data.frame(count_classes(met$spp_list, iucn_class))
names(ic) <- paste0("n_", CLASSES)
ic$n_marine_only <- met$n_marine_only

iucn_area <- bind_cols(
  met |> select(layer, area_code, norm_name, pais, richness, richness_incl_marine),
  ic |> select(-n_marine_only)) |>
  mutate(n_marine_only = met$n_marine_only,
         total_all_systems = n_terrestrial + n_freshwater +
                             n_marine_coastal + n_marine_only)

# Integrity: the decomposition must reproduce richness_incl_marine exactly
bad <- sum(iucn_area$total_all_systems != iucn_area$richness_incl_marine)
say("Decomposition check: %d of %s rows disagree with richness_incl_marine",
    bad, format(nrow(iucn_area), big.mark = ","))
if (bad > 0) warning("Class counts do not reconcile - investigate before reporting.")

iucn_layer <- iucn_area |> group_by(layer) |>
  summarise(n_areas = n(),
            spp_total       = length(unique(c(
                                split_spp(paste(met$spp_list[met$layer == cur_group()$layer],
                                                collapse = "; "))))) ,
            median_total    = median(total_all_systems),
            median_terr     = median(n_terrestrial),
            median_fresh    = median(n_freshwater),
            median_coastal  = median(n_marine_coastal),
            median_marine   = median(n_marine_only),
            .groups = "drop")
print(as.data.frame(iucn_layer |> select(-spp_total)), row.names = FALSE)

pa <- iucn_area |> filter(layer == "pa")
pa_all  <- length(unique(split_spp(paste(met$spp_list[met$layer == "pa"], collapse = "; "))))

# DISTINCT marine-only species across the layer - NOT max(n_marine_only).
# max() is the largest count in a SINGLE area (25, Bajo Baudo); the distinct
# total across all six areas is 26, because Santa Elena's species is not in
# Bajo Baudo's set. Read the species lists, do not aggregate the counts.
mar_file <- file.path(LIST_DIR, "mammal_marine_by_area.csv")
marine_distinct_by_layer <- function(lyr) {
  if (!file.exists(mar_file)) return(NA_integer_)
  mb <- read.csv(mar_file, stringsAsFactors = FALSE)
  mb <- mb[mb$layer == lyr, , drop = FALSE]
  if (!nrow(mb)) return(0L)
  length(unique(split_spp(paste(mb$marine_spp_list, collapse = "; "))))
}
pa_marine <- marine_distinct_by_layer("pa")

say("\nACROSS ALL %d NCI PROTECTED AREAS (distinct species):", nrow(pa))
say("  Terrestrial + freshwater + marine-coastal : %d", pa_all)
say("  Marine-only (range polygon overlaps only) : %d  [distinct, max in one area = %d]",
    pa_marine, max(pa$n_marine_only))
say("  TOTAL, every mammal whose range overlaps  : %d", pa_all + pa_marine)
say("\n  These are EXACT counts of distinct species, not sums of per-area")
say("  richness. Summing n_marine_only across areas would double-count the")
say("  species that appear in more than one reserve.")


# =============================================================================
# 3. MDD — the same decomposition
# =============================================================================
hr("2. MDD - TOTAL MAMMAL RICHNESS PER AREA, BY SYSTEM")

if (is.null(rsum_mdd)) {
  say("Cached MDD summary not found at %s - MDD section skipped.", mdd_cache)
} else {
  mc <- as.data.frame(count_classes(rsum_mdd$spp_list, mdd_class))
  names(mc) <- paste0("n_", CLASSES)

  mdd_area <- bind_cols(
    rsum_mdd |> select(layer, area_code, norm_name, pais),
    mc) |>
    mutate(total_all_systems = n_terrestrial + n_freshwater +
                               n_marine_coastal + n_marine_only,
           richness_no_marine = n_terrestrial + n_freshwater + n_marine_coastal)

  print(as.data.frame(
    mdd_area |> group_by(layer) |>
      summarise(n_areas = n(),
                median_total   = median(total_all_systems),
                median_terr    = median(n_terrestrial),
                median_fresh   = median(n_freshwater),
                median_coastal = median(n_marine_coastal),
                median_marine  = median(n_marine_only),
                .groups = "drop")), row.names = FALSE)

  mdd_pa_all <- length(unique(split_spp(
    paste(rsum_mdd$spp_list[rsum_mdd$layer == "pa"], collapse = "; "))))
  mdd_pa_cls <- mdd_class |> filter(sci_name %in% split_spp(
    paste(rsum_mdd$spp_list[rsum_mdd$layer == "pa"], collapse = "; ")))

  say("\nACROSS ALL NCI PROTECTED AREAS (distinct MDD species): %d", mdd_pa_all)
  print(as.data.frame(count(mdd_pa_cls, marine_class, name = "n_species") |>
                        arrange(desc(n_species))), row.names = FALSE)
  say("\n  This is the 815 figure from the earlier run, now itemised.")
}


# =============================================================================
# 4. SIDE BY SIDE — the two totals, like for like
# =============================================================================
hr("3. THE TWO TOTALS, COMPARED CORRECTLY")

if (!is.null(rsum_mdd)) {
  iucn_marine_pa <- pa_marine   # distinct, not max - see section 1
  cmp <- tibble::tibble(
    measure = c("Excluding marine-only", "Including marine-only"),
    IUCN    = c(pa_all, pa_all + iucn_marine_pa),
    MDD     = c(mdd_pa_all - sum(mdd_pa_cls$marine_class == "marine_only"), mdd_pa_all)) |>
    mutate(difference = MDD - IUCN,
           pct = round(100 * difference / IUCN, 1))
  print(as.data.frame(cmp), row.names = FALSE)
  say("\n  Use ONE ROW or the other. Pairing 815 with 674 mixes the two and")
  say("  overstates the taxonomic difference by the marine species.")
}


# =============================================================================
# 5. THE COASTAL AREAS
# =============================================================================
hr("4. WHERE THE MARINE SPECIES ARE")

coastal <- pa |> filter(n_marine_only > 0) |> arrange(desc(n_marine_only))
say("NCI protected areas whose boundary is reached by a marine range: %d of %d",
    nrow(coastal), nrow(pa))
print(as.data.frame(coastal |>
  select(norm_name, pais, n_terrestrial, n_freshwater,
         n_marine_coastal, n_marine_only, total_all_systems)), row.names = FALSE)

if (file.exists(mar_file)) {
  say("\nSpecies-level detail is in mammal_marine_by_area.csv")
  mb <- read.csv(mar_file, stringsAsFactors = FALSE) |> filter(layer == "pa")
  if (nrow(mb)) {
    say("Example - %s:", mb$norm_name[1])
    cat("  ", paste(head(split_spp(mb$marine_spp_list[1]), 8), collapse = ", "), " ...\n")
  }
}

say("\nINTERPRETATION - three different situations here:")
say("  Mar Tropical de Grau is a MARINE protected area. Its marine species are")
say("  the point of the reserve; the total is the right headline number.")
say("  Bajo Baudo mangroves and Estuario de Virrila are coastal/estuarine, so")
say("  coastal taxa (manatees, otters, sea lions) genuinely occur there.")
say("  For the rest, an ocean-basin range polygon clipping the coastline is a")
say("  property of the MAPPING, not a record of the animal being present.")


# =============================================================================
# 6. OUTPUT + PHRASING
# =============================================================================
hr("5. REPORT TABLE AND WORDING")

out <- iucn_area |> filter(layer == "pa") |>
  select(area_code, norm_name, pais,
         terrestrial = n_terrestrial, freshwater = n_freshwater,
         marine_coastal = n_marine_coastal, marine_only = n_marine_only,
         total = total_all_systems, richness_excl_marine = richness) |>
  arrange(desc(total))
write.csv(out, file.path(LIST_DIR, "mammal_richness_by_system.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
say("Written: mammal_richness_by_system.csv (%d areas)", nrow(out))
print(as.data.frame(head(out, 10)), row.names = FALSE)

say("\nSUGGESTED TEXT")
say("  \"Across NCI's %d protected areas, the ranges of %d mammal species", nrow(pa), pa_all + pa_marine)
say("   overlap the reserve boundaries under IUCN taxonomy%s.",
    if (!is.null(rsum_mdd)) sprintf(", or %d under the current\n   Mammal Diversity Database", mdd_pa_all) else "")
say("   Of these, %d are terrestrial or freshwater species and a further",
    pa_all)
say("   %d are marine mammals whose ocean-basin range polygons reach %d",
    pa_marine, nrow(coastal))
say("   coastal reserves. Analyses of threat, endemism and irreplaceability")
say("   use the terrestrial and freshwater fauna only, so that comparisons")
say("   between coastal and inland areas are not driven by coastline length.\"")

cat("\n=== COMPLETE ===\n")
