# =============================================================================
# PATCH: build_master_data_mammals_occ_v6.R  ->  v7
# THREE replacements, all in section 8b. Nothing else in the script changes.
# =============================================================================
# WHY
#   v6 reduced the commission-error candidates from 115 to 23 by requiring the
#   species' own group to be well sampled AND the area to hold >= 20 observed
#   species. But 17 of the surviving 20 are SMALL MAMMALS - Monodelphis,
#   Hyladelphys, six Cricetidae, four Echimyidae, two Cavia. A Sherman-trap
#   grid is as specialised a method as a mist net, so "non_volant" reproduces
#   for rodents and opossums exactly the bias v4 fixed for bats.
#
#   Two further disqualifications, both visible in the v6 output:
#     - Six of twenty are DATA DEFICIENT. A species is DD because nobody has
#       enough records; treating its absence as map error is circular.
#     - Trichechus inunguis is AQUATIC. The v6 caveat text names it, but a
#       caveat printed after the table does not remove it from the table.
# =============================================================================


# --- REPLACEMENT 1 -----------------------------------------------------------
# Replace the `bat_of` function and the two lines that follow it
# (occ_pa <- ... ; occ_pa[, grp := ...]) with everything below.

# Families whose species are detected almost exclusively by live-trapping.
# The same logic as bats: absence from general collecting records says nothing
# about whether the animal is present.
SMALL_FAM <- c("Cricetidae","Muridae","Heteromyidae","Geomyidae","Echimyidae",
               "Abrocomidae","Ctenomyidae","Octodontidae","Soricidae",
               "Caenolestidae","Cyclopedidae")

# Didelphidae and Caviidae split by genus: Didelphis and Philander are large
# and frequently recorded, Monodelphis and Hyladelphys are not; Hydrochoerus
# is unmissable, Cavia is trapped.
SMALL_GEN <- c("Marmosa","Marmosops","Monodelphis","Gracilinanus","Hyladelphys",
               "Thylamys","Cryptonanus","Chacodelphys","Lestodelphys","Glironia",
               "Cavia","Galea","Microcavia")

BAT_FAM <- c("Phyllostomidae","Vespertilionidae","Molossidae","Emballonuridae",
             "Mormoopidae","Noctilionidae","Natalidae","Thyropteridae",
             "Furipteridae")

# Aquatic and semi-aquatic taxa are not detectable by terrestrial sampling at
# all, so their absence carries no information either way.
AQUATIC_FAM <- c("Trichechidae","Iniidae","Pontoporiidae")
AQUATIC_GEN <- c("Chironectes","Ichthyomys","Amphinectomys","Neusticomys",
                 "Rheomys","Anotomys","Lontra","Pteronura")

gen_of2 <- function(x) sub(" .*", "", x)

group_of <- function(sci) {
  fam <- spp$family[match(sci, spp$sci_name)]
  gen <- gen_of2(sci)
  ifelse(!is.na(fam) & fam %in% BAT_FAM, "bats",
    ifelse((!is.na(fam) & fam %in% SMALL_FAM) | gen %in% SMALL_GEN,
           "small_mammal", "large_mammal"))
}

is_aquatic <- function(sci) {
  fam <- spp$family[match(sci, spp$sci_name)]
  (!is.na(fam) & fam %in% AQUATIC_FAM) | gen_of2(sci) %in% AQUATIC_GEN
}

occ_pa <- occ_area[layer == "pa" & !is.na(iucn_name)]
occ_pa[, grp := group_of(iucn_name)]


# --- REPLACEMENT 2 -----------------------------------------------------------
# Replace the `cov_grp <- rbindlist(lapply(c("bats","non_volant"), ...))` block
# with this. Only the group vector changes.

GROUPS <- c("bats", "small_mammal", "large_mammal")

cov_grp <- rbindlist(lapply(GROUPS, function(gp) {
  d <- occ_pa[grp == gp]
  if (!nrow(d)) return(NULL)
  r <- rare_one(d, paste0("cell_", min(CFG$grid_km), "km"))
  if (is.null(r)) return(NULL)
  r[, grp := gp][]
}), fill = TRUE)

say("\nCOVERAGE BY DETECTION GROUP (protected areas, %d km grid):",
    min(CFG$grid_km))
print(as.data.frame(cov_grp[, .(n_areas = as.integer(.N),
    med_species  = as.numeric(median(n_species_obs)),
    med_coverage = as.numeric(round(median(coverage, na.rm = TRUE), 3)),
    n_well       = as.integer(sum(coverage >= CFG$well_sampled, na.rm = TRUE))),
  by = grp]), row.names = FALSE)
say("  Three groups, not two. Bats need mist nets; small mammals need trap")
say("  grids; large mammals appear in general collecting and citizen science.")
say("  Absence only means something within a group that was actually surveyed.")


# --- REPLACEMENT 3 -----------------------------------------------------------
# Replace the `ghost_scored <- ghost |> mutate(...)` block with this.
# Adds the three-way group, and two verdicts that must be tested BEFORE the
# commission-error verdict.

ghost_scored <- ghost |>
  mutate(
    group = group_of(sci_name),
    aquatic = is_aquatic(sci_name),
    n_areas_own_group_well_sampled = mapply(function(sn, gp) {
      idx <- vapply(pa_cmp$predicted, function(p) sn %in% p, logical(1))
      sum(pa_ac[idx] %in% (well_by_grp[[gp]] %||% character(0)))
    }, sci_name, group),
    genus_ambiguous  = gen_of(sci_name) %in% genera_ambiguous,
    congener_present = vapply(sci_name, has_local_congener, logical(1)),
    verdict = case_when(
      genus_ambiguous  ~ "taxonomic - genus limits differ between GBIF and IUCN",
      congener_present ~ "taxonomic - a congener IS recorded where this is predicted",
      aquatic          ~ "aquatic - not detectable by terrestrial sampling",
      # A species is Data Deficient BECAUSE records are lacking. Treating that
      # same absence as evidence of range-map error is circular.
      category %in% "DD" ~ "Data Deficient - absence of records is why it is DD",
      n_areas_own_group_well_sampled > 0 ~ "CANDIDATE range-map commission error",
      TRUE ~ "under-sampled - its detection group has not been surveyed there")) |>
  arrange(desc(n_areas_own_group_well_sampled), family, sci_name)
