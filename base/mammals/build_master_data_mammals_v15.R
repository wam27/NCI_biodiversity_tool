# =============================================================================
# build_master_data_mammals_v4.R
# NCI Biodiversity Tool — MAMMAL Master Data Pipeline  (RANGE DATA ONLY)
# =============================================================================
# ARCHITECTURE
#   IUCN Red List = ANALYTICAL BACKBONE
#     range polygons  -> richness, range area, WEGE, spatial intersections
#     rredlist API    -> category, endemism, elevation, threats, actions,
#                        use & trade, population trend, assessment currency
#   MDD = REPORTING ONLY
#     a second richness figure (sensitivity band) + the assessment gap
#
#   Occurrences (GBIF) are NOT handled here — separate script.
#
# WHAT CHANGED FROM v14  (reporting only - no output metric moves)
#   Pass-3 rejections reported would_have_matched = NA, because v14 set the
#   rejection flag and THEN overwrote hit3 with NA before the report read it.
#   The value is now preserved in hit3_raw. Third consecutive error in this
#   block with the same shape: guard correct, reporting wrong.
#
# WHAT CHANGED FROM v13  (reporting only - no output metric moves)
#   1. The v13 rejection report was 94% noise: 638 of 663 entries were SELF
#      MATCHES (Lama guanicoe -> Lama guanicoe), produced because a globally
#      unique epithet trivially "matches" its own species. All had already
#      matched at pass 1, so coalesce() never saw them. Rejections are now
#      reported only where the pass was actually needed.
#   2. PASS-3 REJECTIONS ARE NOW REPORTED. v13 added the already-claimed guard
#      to pass 3 as well but printed nothing, so 8 matches disappeared unseen
#      (rename_family_epithet 35 -> 27). A guard that drops matches silently is
#      the exact pattern behind every earlier bug in this pipeline.
#      Output file renamed: mammal_pass4_rejected.csv -> mammal_rename_rejected.csv
#
# WHAT CHANGED FROM v12  (found by reading the 11 accepted pass-4 matches)
#   1. "ALREADY CLAIMED" GUARD. v12 still accepted
#        Peromyscus oaxacensis -> Microtus oaxacensis
#      because both are Cricetidae - a family far too large to be evidence of
#      identity. But Microtus oaxacensis is a VALID MDD SPECIES in its own
#      right, and a name that exists independently on the MDD side cannot also
#      be a synonym of a different MDD name. That test is sharper than any
#      taxonomic rule and requires no judgement. Applied to passes 3 and 4.
#   2. MANUAL SYNONYM FILE (pass 0), seeded on first run. Some renames cannot
#      be verified automatically because the MDD name has no family at all -
#      Arctophoca -> Arctocephalus, Sagmatias -> Lagenorhynchus. Rather than
#      loosen the guard and readmit false matches, those go in a file you
#      control. Rejections now print WHY, so real renames can be promoted.
#
# WHAT CHANGED FROM v11  (found by reading the pass-4 printout)
#   PASS-4 FAMILY GUARD. v11 accepted any globally unique species epithet as a
#   genus rename. About half those matches were wrong, because Latin epithets
#   are reused across unrelated genera:
#     Leopardus garleppi     -> Galenomys garleppi   (a cat  -> a rodent)
#     Artibeus toltecus      -> Sigmodon toltecus    (a bat  -> a cotton rat)
#     Lasiurus villosissimus -> Rattus villosissimus (a bat  -> a rat)
#     Natalus lanatus        -> Caluromys lanatus    (a bat  -> an opossum)
#   Those species then inherited the WRONG Red List category, which is why
#   n_mdd_dd rose from 137 to 151. A pass-4 match now requires the IUCN match
#   to be in the same FAMILY as the MDD name, using the MDD checklist family or,
#   where absent, the family inferred from other species in the same MDD genus.
#   Rejected candidates are printed and written to mammal_pass4_rejected.csv.
#
# WHAT CHANGED FROM v10
#   MARINE SPECIES ARE NO LONGER DELETED. Every species now carries a
#   `marine_class` (terrestrial / freshwater / marine_coastal / marine_only)
#   and stays in spp_slim. Only marine_only taxa are held out of the PRIMARY
#   metrics, because IUCN cetacean ranges are coarse ocean-basin polygons and
#   their overlap with a terrestrial reserve is a polygon-edge artefact, not an
#   occurrence - folding them into `richness` would make richness partly a
#   function of coastline length. They are counted per area in a second cheap
#   RANGES_MULTI pass (section 9c) and written to mammal_marine_by_area.csv,
#   with `richness_incl_marine` provided for anyone who wants the other total.
#   Nothing is discarded; the decision moves to the presentation layer.
#
# WHAT CHANGED FROM v9  (found by listing the gap species by NAME)
#   The "258 never assessed" figure was ~34% contamination. Five routes:
#     marine taxa, genus renames with a family, genus renames WITHOUT a family
#     (94 MDD names have no checklist entry), and taxa IUCN assesses that our
#     own origin/presence filter excluded (Mustela nigripes, EN, reintroduced).
#   1. Crosswalk rewritten with FIVE passes (was two): exact name, common name,
#      epithet-within-family, globally-unique epithet, and a check against the
#      UNFILTERED IUCN range file. Pass-4 hits are printed for verification.
#   2. The gap now counts ONLY match_type == "mdd_only". v9 also counted
#      is.na(category), which swept in every rename.
#   3. MDD marine strip uses three routes (crosswalk, MDD family, family of the
#      resolved IUCN name) instead of the crosswalk alone. v9 left 10 marine
#      species in, inflating richness_mdd in 287 WDPA and 125 KBA areas.
#   4. FRESHWATER_KEEP exception list. The family rule would have dropped
#      Sotalia fluviatilis (Tucuxi) - Delphinidae, but a strictly freshwater
#      Amazon/Orinoco dolphin. Caught by reading an old 815-species list, not
#      by reasoning about families. Guards both the MDD and IUCN routes.
#
# WHAT CHANGED FROM v8
#   1. NO BIRD-NAMED COLUMNS IN THE OUTPUTS. `is_boreal` and `is_endemic_ebird`
#      are still built (the shared bird helpers require them) but are stripped
#      before the parquet is written, along with n_boreal / n_endemic_ebird in
#      the metrics table. is_endemic_ebird was set equal to `endemic` and
#      involved NO eBird data; shipping it invited exactly that misreading.
#   2. Empty trait columns are dropped when no trait file is configured.
#   3. Asserts that the fetcher source line points at iucn_fetch_v5.R. v8
#      shipped with a stale v4 line because an edit hit a comment instead of
#      the code, and the Possibly Extinct fix silently did not apply.
#
# WHAT CHANGED FROM v7  (after finally reading the shared helper source)
#   1. NO BIRD PATHS ANYWHERE. compute_intersections() has ALWAYS accepted
#      `out_dir` and `resume`; v5-v7 never used them and stashed the bird
#      directory instead. 40 lines of scaffolding deleted, replaced by two
#      arguments. Nothing in this script now references the bird folder.
#   2. Shared helpers moved to base/shared/ and two real bugs fixed there —
#      both of which also affected the BIRD pipeline:
#        enrich_richness_summary_v4.R : family_eng_list tested
#          "Family_English_name" while SPP_COLS declares "family_english_name",
#          so the column was ALWAYS list(NA).
#        compute_intersections_v4.R   : STEP 4 globbed intersections_*.csv,
#          which matches intersections_all_layers.csv, so a re-run duplicated
#          every record and inflated WEGE.
#   3. spp_slim gains `endemic_countries` for parity with the bird contract.
#
# WHAT CHANGED FROM v6  (both found by reading the v6 output, not by a crash)
#   1. PRESENCE FILTER (in iucn_fetch_v5.R). "Possibly Extinct" locations were
#      being stripped, so CR species flagged Possibly Extinct came back with
#      n_countries = 0 and no endemism — Melanomys zunigae, Peromyscus
#      mekisturus, Tylomys bullaris. The most threatened species in the dataset
#      were the ones being dropped. Now retained; Extinct Post-1500 still is not.
#   2. MARINE DROP SIDE EFFECTS. Removing 113 marine species from IUCN but not
#      from MDD broke two things:
#        a) mdd_stub_full looked up categories in the POST-drop spp_slim, so
#           marine species returned category = NA and were counted as "never
#           assessed" — the assessment gap jumped 258 -> 299 spuriously.
#           Now joined against spp_slim_all (pre-drop).
#        b) richness_delta compared IUCN-without-marine to MDD-with-marine, so
#           the "taxonomic inflation" figure was part whales. The same species
#           are now stripped from the MDD summary.
#
# WHAT CHANGED FROM v5  (both found by diagnostics on the v5 run)
#   1. MIGRATION STRINGS. compute_metrics_v3.R (line 298) matches Title Case:
#      c("Full Migrant","Altitudinal Migrant","Nomadic"). v5 emitted lowercase,
#      so all 22 migratory species failed and n_migratory was 0 in EVERY layer
#      despite 21 of 22 being present. IUCN already returns Title Case; v5 was
#      lowercasing for no reason. A hard check now stops the run if this recurs.
#   2. MARINE FILTER. The v5 filter was a silent no-op: this shapefile has a
#      `marine` field but NO `terrestial` field, so F_ter was NA and the
#      fallback made the test always FALSE. It printed "Dropping strictly
#      marine: 0 polygons" and looked fine while leaving 120 marine species
#      (17 families) in, up to 57 per layer. Now in section 8b, using IUCN
#      `systems` rather than the flag — because a flag or family test would
#      drop Trichechus inunguis, the freshwater Amazonian Manatee.
#   3. Sources iucn_fetch_v5.R (sub-national country-code fix, ~103 endemics).
#
# WHAT CHANGED FROM v4  (all five found by the first full run)
#   1. CRITICAL — WEGE was computed from BIRD intersections. compute_intersections
#      skips layers whose per-layer output already exists, so the mammal run
#      reused bird files. v5 stashes the whole bird directory, computes into a
#      clean one, and then VERIFIES that >=95% of species in the intersections
#      file are mammal threatened taxa before computing WEGE. Hard stop if not.
#   2. movement_patterns IS populated (9.2%, 116 spp) and uses the bird
#      vocabulary. It is now the PRIMARY migration source; seasonal codes are
#      the fallback. Seasonal alone found 2 migrants in 5,881; this finds 21
#      and distinguishes altitudinal and nomadic.
#   3. The MDD "19.5% coverage" warning was a false alarm — MDD_ALL_spatial.gpkg
#      is already clipped to MCEPB. Replaced with a real regional-subset check.
#   4. Endemism disagreements (106 species, 91.5% agreement) are now written to
#      mammal_endemism_disagreements.csv instead of only warned about.
#   5. The MDD RANGES_MULTI pass (29 min) is cached.
#
# WHAT CHANGED FROM v3
#   - Section 6 (SPATIAL ENDEMISM) DELETED. Endemism now comes from the IUCN
#     assessment's own country list, filtered to Native + Extant. This removes
#     the dependency on national boundary quality that was the single biggest
#     caveat in every previous version, matches how the bird pipeline works,
#     and cuts ~20 min of terra::intersect.
#   - Section 8 replaced by two calls into iucn_fetch_v3.R. Per-species fields
#     go from 5 to ~40 at the SAME API cost, and the class-level index means
#     category/criteria/year arrive for every mammal at no per-species cost.
#   - EDGE2 defaulted OFF (set edge2_file to re-enable; all blocks are inert).
#   - New area-level metrics: threat profile, conservation actions needed,
#     hunting pressure, forest dependence, assessment currency.
#
# MIGRATION — READ THIS
#   IUCN's movement_patterns IS populated for mammals (9.2% of region species)
#   and uses the same Title Case vocabulary as the bird pipeline, so
#   n_migratory / n_full_migrant / n_altitudinal_migrant / n_nomadic all work.
#   Range-polygon `seasonal` codes are the fallback. n_boreal stays 0 — that
#   concept has no mammal equivalent, so hide only that one in mod_endemic.R.
#   NOTE: species with no movement data default to "Not a Migrant", so
#   n_migratory is a FLOOR, not a census.
#
# RUNTIME
#   First run  : ~45 min (index ~5 min, detail fetch ~20 min, ranges ~15 min)
#   Later runs : ~15 min (index and detail both cached)
# =============================================================================

setwd("Z:/NCI_2026")

require(stringr); require(stringi); require(dplyr); require(tidyr)
require(purrr);  require(tibble);  require(data.table)
library(arrow);  library(terra);   library(tictoc)

# --- Shared helpers, reused UNCHANGED from the bird pipeline -----------------
source("Scripts/Git/NCI_biodiversity_tool/base/shared/multi_ranges_fun6.R")
source("Scripts/Git/NCI_biodiversity_tool/base/shared/compute_metrics_v4.R")
source("Scripts/Git/NCI_biodiversity_tool/base/shared/enrich_richness_summary_v4.R")
source("Scripts/Git/NCI_biodiversity_tool/base/shared/compute_intersections_v5.R")

# --- IUCN API module (validated against rredlist 1.1.1 / API 2026-1) --------
source("Scripts/Git/NCI_biodiversity_tool/base/mammals/iucn_fetch_v5.R")


# =============================================================================
# 0. CONFIGURATION — the only block you should need to edit
# =============================================================================
CFG <- list(
  iucn_part1   = "Data/Ranges/MAMMALS_IUCN/MAMMALS_PART1.shp",
  iucn_part2   = "Data/Ranges/MAMMALS_IUCN/MAMMALS_PART2.shp",
  mdd_ranges   = "Data/Ranges/MAMMALS_MDD/MDD_ALL_spatial.gpkg",
  mdd_list     = "Data/Lists/List of Mammals/MDD/MDD_v2.3_6836species.csv",

  out_list_dir  = "Data/Lists/List of Mammals",
  out_range_dir = "Data/Ranges/MAMMALS_IUCN/output_ranges",
  cache_dir     = "Data/Lists/List of Mammals/cache",

  # Manual MDD -> IUCN synonyms, applied BEFORE all automatic passes.
  # Two columns: sci_name_mdd, sci_name_iucn. For renames the automatic rules
  # cannot verify (no family available on the MDD side). Seeded on first run.
  synonym_file = "Data/Lists/List of Mammals/mammal_manual_synonyms.csv",

  traits_file  = NA_character_,   # COMBINE / EltonTraits — optional
  edge2_file   = NA_character_,   # EDGE2 OFF. Set a path to re-enable.
  edge2_sheet  = 1,
  edge2_topn   = 100,

  nci_countries        = c("CO", "EC", "PE", "BO", "MX"),
  # MARINE HANDLING (v11). Marine species are no longer deleted.
  #   classify_marine = TRUE  -> every species gets a `marine_class`
  #   exclude_marine_only     -> marine-only taxa are kept OUT of the primary
  #                              metrics (richness, WEGE, n_threatened...) so
  #                              those stay comparable between coastal and
  #                              inland areas, but are counted separately in
  #                              n_marine_only / marine_spp_list.
  # Set exclude_marine_only = FALSE to fold them into richness itself.
  classify_marine      = TRUE,
  exclude_marine_only  = TRUE,
  api_sleep            = 0.6,     # seconds between rl_assessment() calls
  assessment_stale_yrs = 10,      # older than this = "outdated"
  force_recompute      = FALSE
)

for (d in c(CFG$out_list_dir, CFG$out_range_dir, CFG$cache_dir,
            file.path(CFG$out_range_dir, "intersections")))
  dir.create(d, recursive = TRUE, showWarnings = FALSE)

say <- function(...) cat(sprintf(...), "\n", sep = "")
`%||%` <- function(a, b) if (is.null(a)) b else a

say("\n============================================================")
say(" NCI MAMMAL PIPELINE v15 (ranges) — %s", format(Sys.time(), "%Y-%m-%d %H:%M"))
say("============================================================")


# =============================================================================
# 1. AOI LAYERS
# =============================================================================
AOI1 <- vect("Data/CountryBoundaries/MCEPB_clean.gpkg")
AOI2 <- vect("Data/Protected_Areas/NCI_CA/202510_NCI_UdC_clean.gpkg")
AOI3 <- vect("Data/Protected_Areas/Programas/Programas_clean.gpkg")
AOI4 <- vect("Data/Protected_Areas/Potenciales/Potenciales_2026_2030_clean.gpkg")
AOI5 <- vect("Data/Protected_Areas/WDPA/WDPA_MCEPB_clean.gpkg")
AOI6 <- vect("Data/Protected_Areas/KBAsGlobal_2025_September_02/KBAsMCEPB_2025_clean.gpkg")

layers <- list(country = AOI1, pa = AOI2, programs = AOI3,
               potenciales = AOI4, wdpa = AOI5, kba = AOI6)
say("\n1. AOI layers loaded (%d)", length(layers))


# =============================================================================
# 2. IUCN RANGE POLYGONS
# =============================================================================
pick_field <- function(v, candidates, required = TRUE, label = NULL) {
  nm <- names(v); hit <- candidates[tolower(candidates) %in% tolower(nm)]
  if (length(hit) == 0) {
    if (required) stop(sprintf("Field not found for '%s'. Tried: %s.\nAvailable: %s",
                               label %||% candidates[1], paste(candidates, collapse = ", "),
                               paste(nm, collapse = ", ")))
    return(NA_character_)
  }
  nm[tolower(nm) == tolower(hit[1])][1]
}

say("\n2. Loading IUCN mammal ranges (several minutes)...")
tic("IUCN load")
r1 <- vect(CFG$iucn_part1); r2 <- vect(CFG$iucn_part2)
iucn_ranges <- rbind(r1, r2); rm(r1, r2); gc()
toc()
say("   Polygons: %s", format(nrow(iucn_ranges), big.mark = ","))

F_sci  <- pick_field(iucn_ranges, c("sci_name","binomial"),      TRUE,  "scientific name")
F_cat  <- pick_field(iucn_ranges, c("category"),                 TRUE,  "category")
F_fam  <- pick_field(iucn_ranges, c("family"),                   TRUE,  "family")
F_ord  <- pick_field(iucn_ranges, c("order_","order","orderr"),  TRUE,  "order")
F_pres <- pick_field(iucn_ranges, c("presence"),                 TRUE,  "presence")
F_orig <- pick_field(iucn_ranges, c("origin"),                   TRUE,  "origin")
F_seas <- pick_field(iucn_ranges, c("seasonal"),                 TRUE,  "seasonal")
F_mar  <- pick_field(iucn_ranges, c("marine"),                   FALSE, "marine")
F_ter  <- pick_field(iucn_ranges, c("terrestial","terrestrial"), FALSE, "terrestrial")

ok <- iucn_ranges[[F_orig]][,1] == 1 & iucn_ranges[[F_pres]][,1] == 1 &
      iucn_ranges[[F_seas]][,1] <= 3
ok[is.na(ok)] <- FALSE
iucn_n <- iucn_ranges[ok, ]
say("   After extant/native/seasonal filter: %s polygons, %s species",
    format(nrow(iucn_n), big.mark = ","),
    format(length(unique(iucn_n[[F_sci]][,1])), big.mark = ","))

# v6: THE MARINE DROP HAS MOVED TO SECTION 8b.
# The v5 version here was a silent no-op. This shapefile has a `marine` field
# but NO `terrestial` field, so F_ter was NA and the fallback
# `ter <- rep(TRUE, ...)` made `mar & !ter` always FALSE. It reported
# "Dropping strictly marine: 0 polygons" and looked like a clean pass while
# leaving 120 marine species across 17 families in the dataset.
# The filter now runs after the API fetch so it can use `systems`, which is the
# only field that can tell a Humpback Whale from the Amazonian Manatee.

# --- Species backbone from the shapefile attribute table --------------------
# MIGRATION: seasonal 1 = resident, 2 = breeding, 3 = non-breeding. Any
# non-resident polygon => migratory. This is the ONLY migration signal
# available for mammals (IUCN's movement_patterns field is empty for them).
# v6: the shapefile `marine` flag is carried through as a FALLBACK only, for
# species with no API systems data. See section 8b for why it is not the
# primary test.
marine_cols <- c(F_sci, F_cat, F_fam, F_ord, F_seas)
if (!is.na(F_mar)) marine_cols <- c(marine_cols, F_mar)

iucn_backbone <- as.data.frame(iucn_n[, marine_cols]) |>
  setNames(c("sci_name","category_shp","family","order","seasonal",
             if (!is.na(F_mar)) "marine_shp_raw" else NULL)) |>
  { \(d) if (!"marine_shp_raw" %in% names(d)) dplyr::mutate(d, marine_shp_raw = "false") else d }() |>
  mutate(sci_name     = stri_trans_general(trimws(sci_name), "Latin-ASCII"),
         family       = str_to_title(trimws(family)),
         order        = str_to_title(trimws(order)),
         category_shp = toupper(trimws(category_shp))) |>
  group_by(sci_name) |>
  summarise(category_shp = first(na.omit(category_shp)),
            family       = first(na.omit(family)),
            order        = first(na.omit(order)),
            is_migratory = any(seasonal %in% c(2, 3), na.rm = TRUE),
            marine_shp   = any(tolower(trimws(marine_shp_raw)) %in%
                               c("true","t","yes","1"), na.rm = TRUE),
            .groups = "drop")

say("   Backbone: %s species | %d migratory (from seasonal codes) | %d families",
    format(nrow(iucn_backbone), big.mark = ","),
    sum(iucn_backbone$is_migratory), n_distinct(iucn_backbone$family))


# =============================================================================
# 3. MDD  (richness reporting + common names only)
# =============================================================================
say("\n3. Loading MDD...")
mdd_ranges <- vect(CFG$mdd_ranges)
M_sci <- pick_field(mdd_ranges, c("sciname","sci_name","binomial"), TRUE, "MDD name")
mdd_ranges$sci_name <- stri_trans_general(
  gsub("_", " ", trimws(as.character(mdd_ranges[[M_sci]][,1]))), "Latin-ASCII")

mdd_list <- read.csv(CFG$mdd_list, encoding = "UTF-8", stringsAsFactors = FALSE)
names(mdd_list) <- tolower(names(mdd_list))
col_or_na <- function(df, nm)
  if (nm %in% names(df)) as.character(df[[nm]]) else rep(NA_character_, nrow(df))

mdd_checklist <- tibble(
    sci_name  = stri_trans_general(gsub("_"," ",trimws(col_or_na(mdd_list,"sciname"))), "Latin-ASCII"),
    family    = str_to_title(col_or_na(mdd_list, "family")),
    order     = str_to_title(col_or_na(mdd_list, "order")),
    comm_name = col_or_na(mdd_list, "maincommonname")) |>
  filter(!is.na(sci_name), sci_name != "") |>
  distinct(sci_name, .keep_all = TRUE)

mdd_spatial_names <- unique(mdd_ranges$sci_name)
in_checklist <- length(intersect(mdd_spatial_names, mdd_checklist$sci_name))
say("   MDD global checklist : %s species", format(nrow(mdd_checklist), big.mark = ","))
say("   MDD polygon file     : %s species (%s matched to the checklist)",
    format(length(mdd_spatial_names), big.mark = ","),
    format(in_checklist, big.mark = ","))

# v5: the v4 warning compared a REGIONAL polygon file against a GLOBAL
# checklist and cried undercount. MDD_ALL_spatial.gpkg is already clipped to
# MCEPB (1,430 spp, and RANGES_MULTI finds all 1,430 in the country layer).
# That is fine — both sources get intersected with the same layers anyway —
# but the ratio is not a coverage statistic. The real check happens after the
# MDD RANGES_MULTI pass in section 10.
if (length(mdd_spatial_names) < 0.5 * nrow(mdd_checklist))
  say("   NOTE: the polygon file holds far fewer species than the global\n         checklist — it is almost certainly a REGIONAL SUBSET, not the\n         global Marsh et al. dataset. Confirmed in section 10.")


# =============================================================================
# 4. MDD <-> IUCN CROSSWALK  (five passes)
# =============================================================================
# v10 REWRITE. The v9 two-pass crosswalk left 258 taxa as "mdd_only", and a
# diagnostic showed only ~two thirds were real. The failure modes, in the order
# they were found:
#   - genus renames WITH a family     Bos bison -> Bison bison
#   - genus renames WITHOUT a family  Artibeus anderseni -> Dermanura anderseni
#     (94 MDD polygon names have no MDD checklist entry, so no family to
#      match on; 45 of them matched IUCN exactly, 49 did not)
#   - marine taxa                     Mesoplodon spp., Arctophoca fur seals
#   - taxa IUCN assesses but our own range filter excluded
#     Mustela nigripes is EN but origin = 2 (reintroduced), so it never
#     entered iucn_backbone and looked unassessed
#
# PASSES
#   1 exact scientific name            -> assessed
#   2 normalised common name           -> assessed
#   3 epithet + family, epithet unique within that family   -> assessed (rename)
#   4 epithet globally unique in the backbone               -> assessed (rename)
#     Uniqueness is the safety mechanism: a non-unique epithet never matches.
#     Pass-4 hits are printed so they can be eyeballed.
#   5 exact name in the UNFILTERED IUCN range file          -> assessed, but
#     excluded by our extant/native/seasonal filter
#   else                               -> genuinely no IUCN assessment
# -----------------------------------------------------------------------------
normalize_common <- function(x)
  x |> stri_trans_general("Latin-ASCII") |> str_to_lower() |>
    str_replace_all("[^a-z ]", " ") |> str_squish()

epithet_of <- function(x) sub("^\\S+\\s+", "", x)

iucn_names     <- iucn_backbone$sci_name
iucn_all_names <- unique(stri_trans_general(trimws(as.character(
                    iucn_ranges[[F_sci]][,1])), "Latin-ASCII"))

say("\n4. MDD -> IUCN crosswalk (5 passes)")
say("   Reference sets: %s names passed the range filter | %s in the raw file",
    format(length(iucn_names), big.mark = ","),
    format(length(iucn_all_names), big.mark = ","))

# --- pass 0: manual synonyms ----------------------------------------------
# Automated matching has a hard limit: a rename cannot be verified when the MDD
# name has no family (no checklist entry, and no other species in that genus to
# infer one from). Arctophoca -> Arctocephalus and Sagmatias -> Lagenorhynchus
# are real, but unverifiable. Rather than loosen the guard and readmit false
# matches, those go in a file you control.
if (!file.exists(CFG$synonym_file)) {
  seed <- tibble::tibble(
    sci_name_mdd  = c("Arctophoca australis", "Arctophoca galapagoensis",
                      "Arctophoca townsendi", "Sagmatias obliquidens"),
    sci_name_iucn = c("Arctocephalus australis", "Arctocephalus galapagoensis",
                      "Arctocephalus townsendi", "Lagenorhynchus obliquidens"),
    note = "Seeded v13: genus renames the family guard cannot verify")
  write.csv(seed, CFG$synonym_file, row.names = FALSE, fileEncoding = "UTF-8")
  say("   Seeded manual synonym file: %s", basename(CFG$synonym_file))
}

manual_syn <- tryCatch(
  read.csv(CFG$synonym_file, stringsAsFactors = FALSE) |>
    transmute(sci_name_mdd = trimws(sci_name_mdd),
              hit0         = trimws(sci_name_iucn)) |>
    filter(!is.na(hit0), hit0 != "") |>
    distinct(sci_name_mdd, .keep_all = TRUE),
  error = function(e) tibble(sci_name_mdd = character(), hit0 = character()))

bad_syn <- manual_syn |> filter(!hit0 %in% iucn_names)
if (nrow(bad_syn)) {
  say("   [warn] %d manual synonyms point at names not in the IUCN backbone:",
      nrow(bad_syn))
  print(as.data.frame(bad_syn), row.names = FALSE)
}
say("   Manual synonyms loaded: %d", nrow(manual_syn))


# --- pass 2 dictionary: common name -> IUCN name --------------------------
comm_dict <- iucn_backbone |> select(sci_name) |>
  inner_join(mdd_checklist |> select(sci_name, comm_name), by = "sci_name") |>
  mutate(comm_norm = normalize_common(comm_name)) |>
  filter(!is.na(comm_norm), comm_norm != "") |>
  distinct(comm_norm, .keep_all = TRUE) |>
  select(comm_norm, hit2 = sci_name)

# --- pass 3 and 4 dictionaries: epithet -> IUCN name ----------------------
ep_base <- iucn_backbone |> mutate(epithet = epithet_of(sci_name))

ep_fam <- ep_base |> add_count(family, epithet, name = "k") |>
  filter(k == 1) |> select(family, epithet, hit3 = sci_name)

# v12: pass 4 now carries the FAMILY of the IUCN match, because uniqueness
# alone is not evidence of identity (see the guard below).
ep_glob <- ep_base |> add_count(epithet, name = "k") |>
  filter(k == 1) |> select(epithet, hit4_raw = sci_name, hit4_fam = family)

# --- MDD genus -> family, for the pass-4 family guard ----------------------
# Two sources, in order of preference:
#   (a) the MDD checklist family
#   (b) the IUCN family of OTHER species in the same MDD genus that matched
#       exactly. This gives a family even for genera with no checklist entry:
#       Artibeus -> Phyllostomidae, from Artibeus lituratus.
mdd_genus_fam <- bind_rows(
    mdd_checklist |> filter(!is.na(family), family != "Unknown") |>
      transmute(genus = sub(" .*", "", sci_name), fam = family),
    tibble(sci_name = mdd_spatial_names) |>
      filter(sci_name %in% iucn_names) |>
      left_join(iucn_backbone |> select(sci_name, family), by = "sci_name") |>
      transmute(genus = sub(" .*", "", sci_name), fam = family)
  ) |>
  filter(!is.na(fam), fam != "Unknown") |>
  count(genus, fam, name = "k") |>
  group_by(genus) |> slice_max(k, n = 1, with_ties = FALSE) |> ungroup() |>
  select(genus, genus_fam = fam)

say("   Genus -> family map for the pass-4 guard: %s genera",
    format(nrow(mdd_genus_fam), big.mark = ","))

# --- build ----------------------------------------------------------------
xwalk_raw <- tibble(sci_name_mdd = mdd_spatial_names) |>
  left_join(mdd_checklist |> select(sci_name_mdd = sci_name, comm_name, family, order),
            by = "sci_name_mdd") |>
  mutate(comm_norm = normalize_common(comm_name),
         epithet   = epithet_of(sci_name_mdd),
         genus     = sub(" .*", "", sci_name_mdd),
         hit1      = if_else(sci_name_mdd %in% iucn_names, sci_name_mdd, NA_character_)) |>
  left_join(manual_syn,    by = "sci_name_mdd") |>
  left_join(comm_dict,     by = "comm_norm") |>
  left_join(ep_fam,        by = c("family", "epithet")) |>
  left_join(ep_glob,       by = "epithet") |>
  left_join(mdd_genus_fam, by = "genus") |>
  mutate(
    # Best available family for the MDD name
    fam_eff = coalesce(na_if(family, "Unknown"), genus_fam),

    # ---- v12 PASS-4 FAMILY GUARD --------------------------------------------
    # v11 accepted any globally unique epithet. That produced matches like
    #   Leopardus garleppi     -> Galenomys garleppi   (a cat  -> a rodent)
    #   Lasiurus villosissimus -> Rattus villosissimus (a bat  -> a rat)
    #   Natalus lanatus        -> Caluromys lanatus    (a bat  -> an opossum)
    # because Latin epithets are reused across unrelated genera. Uniqueness is
    # not evidence of identity. A pass-4 match is now accepted ONLY if the IUCN
    # match sits in the same family as the MDD name. Where no family can be
    # established, pass 4 does not apply - missing a true rename is far cheaper
    # than inheriting another species' Red List category.
    hit4_fam_ok = !is.na(hit4_raw) & !is.na(fam_eff) & hit4_fam == fam_eff,

    # ---- v13 "ALREADY CLAIMED" GUARD ----------------------------------------
    # A target that exists as its own MDD species CANNOT be a synonym of a
    # different MDD name. This is sharper than any taxonomic test and needs no
    # judgement: v12 accepted Peromyscus oaxacensis -> Microtus oaxacensis
    # because both are Cricetidae, but Microtus oaxacensis is a valid MDD
    # species in its own right (a vole; Peromyscus is a deermouse).
    hit3_claimed = !is.na(hit3)     & hit3     %in% mdd_spatial_names,
    hit4_claimed = !is.na(hit4_raw) & hit4_raw %in% mdd_spatial_names,

    # v15: KEEP THE VALUE BEFORE NULLING IT. v14 set the rejection flag and
    # then overwrote hit3, so every pass-3 rejection reported
    # would_have_matched = NA - the exact column the report exists to show.
    hit3_raw = hit3,
    hit3_rejected_raw = hit3_claimed,
    hit3 = if_else(hit3_claimed, NA_character_, hit3),
    hit4 = if_else(hit4_fam_ok & !hit4_claimed, hit4_raw, NA_character_),

    # v14: a rejection only MATTERS if no earlier pass already matched. A
    # species whose epithet is globally unique produces hit4_raw == its own
    # name, which is trivially "already claimed" by itself - v13 reported 638
    # of those, all of which had already matched at pass 1. Report only the
    # cases where the pass was actually needed.
    resolved_earlier = !is.na(hit0) | !is.na(hit1) | !is.na(hit2),
    self_match       = !is.na(hit4_raw) & hit4_raw == sci_name_mdd,

    hit3_rejected = hit3_rejected_raw & !resolved_earlier,
    hit4_rejected = !is.na(hit4_raw) & is.na(hit4) & !resolved_earlier & !self_match,

    hit4_reject_reason = case_when(
      !hit4_rejected ~ NA_character_,
      hit4_claimed   ~ "target is itself a valid MDD species",
      is.na(fam_eff) ~ "no family available to verify",
      TRUE           ~ "family mismatch"),

    hit5 = if_else(sci_name_mdd %in% iucn_all_names, sci_name_mdd, NA_character_),
    sci_name_iucn = coalesce(hit0, hit1, hit2, hit3, hit4),
    match_type = case_when(
      !is.na(hit0) ~ "manual_synonym",
      !is.na(hit1) ~ "exact_name",
      !is.na(hit2) ~ "common_name",
      !is.na(hit3) ~ "rename_family_epithet",
      !is.na(hit4) ~ "rename_global_epithet",
      !is.na(hit5) ~ "assessed_but_range_filtered",
      TRUE         ~ "mdd_only"))

# --- show what the guards rejected, so nothing is dropped silently --------
# v14: BOTH passes are reported. v13 added an "already claimed" guard to pass 3
# but printed nothing, so 8 pass-3 matches vanished unseen. A guard that drops
# matches without saying so is the exact pattern that caused the earlier bugs.
rej <- bind_rows(
    xwalk_raw |> filter(hit3_rejected) |>
      transmute(pass = "3 (epithet within family)",
                sci_name_mdd, would_have_matched = hit3_raw,
                reason = "target is itself a valid MDD species",
                mdd_family = fam_eff, iucn_family = fam_eff, comm_name),
    xwalk_raw |> filter(hit4_rejected) |>
      transmute(pass = "4 (globally unique epithet)",
                sci_name_mdd, would_have_matched = hit4_raw,
                reason = hit4_reject_reason,
                mdd_family = fam_eff, iucn_family = hit4_fam, comm_name)
  ) |> arrange(pass, sci_name_mdd)

n_self <- sum(xwalk_raw$self_match & xwalk_raw$resolved_earlier, na.rm = TRUE)
say("\n   (%d trivial self-matches suppressed - species already matched at pass 1)",
    n_self)

if (nrow(rej)) {
  say("   Rename candidates REJECTED (%d), by pass and reason:", nrow(rej))
  print(as.data.frame(count(rej, pass, reason, name = "n")), row.names = FALSE)
  say("   'no family available to verify' rows may be REAL renames -")
  say("   add any you confirm to %s.", basename(CFG$synonym_file))
  print(as.data.frame(head(rej, 20)), row.names = FALSE)
  write.csv(rej, file.path(CFG$out_list_dir, "mammal_rename_rejected.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
} else say("   No rename candidates rejected.")

xwalk <- xwalk_raw |>
  select(sci_name_mdd, sci_name_iucn, comm_name, family, order, match_type)

print(as.data.frame(count(xwalk, match_type, name = "n_species") |>
                      arrange(desc(n_species))), row.names = FALSE)

# Pass 4 is the riskiest; show every hit so it can be checked.
p4 <- xwalk |> filter(match_type == "rename_global_epithet")
if (nrow(p4)) {
  say("\n   Pass 4 matches (globally unique epithet) — verify these:")
  print(as.data.frame(head(p4 |> select(sci_name_mdd, sci_name_iucn, comm_name), 15)),
        row.names = FALSE)
}

say("\n   IUCN species with no MDD polygon: %s",
    format(length(setdiff(iucn_names, na.omit(xwalk$sci_name_iucn))), big.mark = ","))
write.csv(xwalk, file.path(CFG$out_list_dir, "mammal_taxonomy_reconciliation.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

comm_lookup <- bind_rows(
    mdd_checklist |> select(sci_name, comm_name),
    xwalk |> filter(!is.na(sci_name_iucn)) |> select(sci_name = sci_name_iucn, comm_name)) |>
  filter(!is.na(comm_name), comm_name != "") |>
  distinct(sci_name, .keep_all = TRUE)


# =============================================================================
# 5. GLOBAL RANGE AREA  (cached) — feeds WEGE and range-restriction
# =============================================================================
area_cache <- file.path(CFG$cache_dir, "mammal_global_range_area.parquet")
if (!file.exists(area_cache) || CFG$force_recompute) {
  say("\n5. Computing global range areas (SLOW — first run only)...")
  tic("global areas")
  a  <- terra::expanse(iucn_n, unit = "km", transform = TRUE)
  nm <- stri_trans_general(trimws(as.character(iucn_n[[F_sci]][,1])), "Latin-ASCII")
  area_iucn <- data.frame(sci_name = nm, area_km2 = a) |>
    group_by(sci_name) |>
    summarise(range_area_km2 = sum(area_km2, na.rm = TRUE), .groups = "drop")
  arrow::write_parquet(area_iucn, area_cache); toc()
} else {
  say("\n5. Global range areas from cache")
  area_iucn <- arrow::read_parquet(area_cache)
}
say("   Median global range %s km2 | %d species < 50,000 km2",
    format(round(median(area_iucn$range_area_km2, na.rm = TRUE)), big.mark = ","),
    sum(area_iucn$range_area_km2 < 50000, na.rm = TRUE))


# =============================================================================
# 6. IUCN ASSESSMENT DATA  (replaces BOTH the old API loop AND spatial endemism)
# =============================================================================
# STAGE 1 — one paginated pass gives category / criteria / year / assessment_id
#           for EVERY mammal, at no per-species cost.
# STAGE 2 — one rl_assessment() call per species that occurs in the study
#           region, giving countries, threats, habitats, actions, use & trade.
# -----------------------------------------------------------------------------
say("\n6. IUCN assessment data")

iucn_index <- iucn_build_index(
  class_name = "Mammalia",
  cache_file = file.path(CFG$cache_dir, "iucn_mammal_index.parquet"),
  force      = CFG$force_recompute)

region_species <- unique(stri_trans_general(trimws(as.character(
  terra::intersect(iucn_n, AOI1)[[F_sci]][,1])), "Latin-ASCII"))
say("   Species intersecting the study region: %s",
    format(length(region_species), big.mark = ","))

iucn_detail <- iucn_fetch_species(
  sci_names  = region_species,
  index      = iucn_index,
  cache_file = file.path(CFG$cache_dir, "iucn_detail_cache.rds"),
  sleep      = CFG$api_sleep,
  force      = CFG$force_recompute)

# Which fields are actually usable? Read this before trusting any new metric.
iucn_coverage_report(iucn_detail)


# =============================================================================
# 7. ENGLISH FAMILY NAMES, TRAITS, EDGE2 (optional)
# =============================================================================
FAM_EN <- c(
  Didelphidae="Opossums", Caenolestidae="Shrew opossums",
  Myrmecophagidae="Anteaters", Cyclopedidae="Silky anteaters",
  Bradypodidae="Three-toed sloths", Choloepodidae="Two-toed sloths",
  Megalonychidae="Two-toed sloths", Dasypodidae="Long-nosed armadillos",
  Chlamyphoridae="Armadillos", Cebidae="Capuchin and squirrel monkeys",
  Aotidae="Night monkeys", Pitheciidae="Titis, sakis and uakaris",
  Atelidae="Howler and spider monkeys", Callitrichidae="Marmosets and tamarins",
  Sciuridae="Squirrels", Cricetidae="New World rats and mice",
  Muridae="Old World rats and mice", Heteromyidae="Pocket mice",
  Geomyidae="Pocket gophers", Castoridae="Beavers",
  Erethizontidae="New World porcupines", Caviidae="Cavies and capybaras",
  Dasyproctidae="Agoutis and acouchis", Cuniculidae="Pacas",
  Chinchillidae="Chinchillas and viscachas", Abrocomidae="Chinchilla rats",
  Echimyidae="Spiny rats", Octodontidae="Degus", Ctenomyidae="Tuco-tucos",
  Dinomyidae="Pacarana", Capromyidae="Hutias", Leporidae="Rabbits and hares",
  Soricidae="Shrews", Talpidae="Moles", Emballonuridae="Sac-winged bats",
  Noctilionidae="Bulldog bats", Mormoopidae="Ghost-faced bats",
  Phyllostomidae="Leaf-nosed bats", Furipteridae="Smoky bats",
  Thyropteridae="Disk-winged bats", Natalidae="Funnel-eared bats",
  Molossidae="Free-tailed bats", Vespertilionidae="Vesper bats",
  Felidae="Cats", Canidae="Dogs and foxes", Ursidae="Bears",
  Procyonidae="Raccoons and coatis", Mustelidae="Weasels and otters",
  Mephitidae="Skunks", Otariidae="Eared seals", Phocidae="True seals",
  Tapiridae="Tapirs", Tayassuidae="Peccaries", Cervidae="Deer",
  Camelidae="Camels and llamas", Bovidae="Cattle and antelope",
  Suidae="Pigs", Equidae="Horses", Antilocapridae="Pronghorn",
  Trichechidae="Manatees", Delphinidae="Dolphins", Iniidae="River dolphins",
  Physeteridae="Sperm whales", Balaenopteridae="Rorquals", Ziphiidae="Beaked whales")

add_family_en <- function(df)
  df |> mutate(family_english_name = unname(FAM_EN[family]),
               family_english_name = if_else(is.na(family_english_name), family,
                                             family_english_name))

traits <- NULL
if (!is.na(CFG$traits_file) && file.exists(CFG$traits_file)) {
  traits <- read.csv(CFG$traits_file, stringsAsFactors = FALSE) |>
    mutate(sci_name = stri_trans_general(gsub("_"," ",trimws(sci_name)), "Latin-ASCII")) |>
    select(sci_name, body_mass_g, trophic_level) |> distinct(sci_name, .keep_all = TRUE)
  say("\n7. Traits loaded: %s species", format(nrow(traits), big.mark = ","))
} else say("\n7. No trait table — body mass / trophic metrics skipped.")

add_traits <- function(df) {
  if (is.null(traits))
    df |> mutate(body_mass_g = NA_real_, trophic_level = NA_character_,
                 is_large_mammal = FALSE, is_frugivore = FALSE)
  else df |> left_join(traits, by = "sci_name") |>
    mutate(is_large_mammal = !is.na(body_mass_g) & body_mass_g >= 10000,
           is_frugivore    = !is.na(trophic_level) &
                             grepl("herb|frug|plant", trophic_level, ignore.case = TRUE))
}

# EDGE2 is OFF by default (CFG$edge2_file = NA). To re-enable, download S1 Data
# from https://doi.org/10.1371/journal.pbio.3001991 and set the path.
edge2 <- NULL
if (!is.na(CFG$edge2_file) && file.exists(CFG$edge2_file)) {
  if (!requireNamespace("readxl", quietly = TRUE)) stop("install.packages('readxl')")
  er <- as.data.frame(readxl::read_excel(CFG$edge2_file, sheet = CFG$edge2_sheet))
  say("   EDGE2 file loaded, columns: %s", paste(names(er), collapse = " | "))
  say("   >>> EDGE2 re-enabled: check the column detection before trusting it.")
} else say("   EDGE2: off (CFG$edge2_file is NA)")


# =============================================================================
# 8. BUILD spp_slim  (bird-compatible column contract)
# =============================================================================
# Bird contract: sci_name, comm_name, family, family_english_name, order,
#   category, countries, range_area_km2, migration, population_trend, endemic,
#   iucn_group, is_boreal, is_endemic_ebird
#
# CATEGORY PRECEDENCE: detail fetch > class index > shapefile.
#   The shapefile is frozen at its release date; the API is live.
# ENDEMISM: n_countries == 1 after filtering locations to Native + Extant,
#   cross-checked against IUCN's own per-location is_endemic flag.
# `countries` holds the SINGLE country code when endemic (bird semantics);
#   `countries_all` holds the full list.
# -----------------------------------------------------------------------------
this_year <- as.integer(format(Sys.Date(), "%Y"))

spp_slim <- iucn_backbone |>
  left_join(comm_lookup, by = "sci_name") |>
  left_join(area_iucn,   by = "sci_name") |>
  left_join(iucn_index |> select(sci_name, cat_index = category,
                                 criteria, year_idx = year_published,
                                 possibly_extinct),
            by = "sci_name") |>
  left_join(iucn_detail |> select(-any_of(c("criteria","possibly_extinct"))),
            by = "sci_name") |>
  add_family_en() |>
  add_traits() |>
  mutate(
    category = coalesce(na_if(category, ""), na_if(cat_index, ""), na_if(category_shp, "")),
    category = case_when(category == "LR/LC" ~ "LC",
                         category %in% c("LR/NT","LR/CD") ~ "NT",
                         TRUE ~ category),
    category = if_else(is.na(category), "NE", category),
    iucn_group = case_when(
      category %in% c("CR","EN","VU") ~ "Threatened",
      category == "NT"                ~ "Near Threatened",
      category == "LC"                ~ "Least Concern",
      category == "DD"                ~ "Data Deficient",
      TRUE                            ~ "Unknown"),

    # ---- endemism (from the assessment, not from geometry) -----------------
    countries_all = countries,
    countries     = if_else(n_countries %in% 1L, countries_all, NA_character_),
    endemic       = !is.na(countries) & countries %in% CFG$nci_countries,

    # ---- migration -----------------------------------------------------------
    # v5: IUCN's movement_patterns is PRIMARY. It is populated for only ~9% of
    # species, but where present it is authoritative AND uses the same
    # vocabulary as the bird pipeline, so n_full_migrant / n_altitudinal_migrant
    # / n_nomadic all work. The range-polygon `seasonal` codes are the fallback
    # (they found only 2 migrants in 5,881 species; movement_patterns finds 21
    # and distinguishes altitudinal and nomadic, which seasonal cannot).
    # NOTE: "no data" defaults to "not a migrant". Absence of evidence is not
    # evidence of residency — treat n_migratory as a FLOOR.
    # !!! v6: TITLE CASE IS REQUIRED !!!
    # compute_metrics_v3.R line 298 matches:
    #   x %in% c("Full Migrant", "Altitudinal Migrant", "Nomadic")
    # v5 emitted lowercase, so ALL 22 migratory species failed the match and
    # n_migratory / n_full_migrant / n_altitudinal_migrant / n_nomadic were 0
    # in every layer. IUCN's movement_patterns already returns Title Case —
    # v5 was lowercasing it for no reason. Pass it straight through.
    migration = case_when(
      movement_patterns %in% c("Full Migrant", "Altitudinal Migrant",
                               "Nomadic", "Not a Migrant") ~ movement_patterns,
      is_migratory %in% TRUE                                ~ "Full Migrant",
      TRUE                                                  ~ "Not a Migrant"),
    migration_source = case_when(
      movement_patterns %in% c("Full Migrant","Altitudinal Migrant",
                               "Nomadic","Not a Migrant") ~ "IUCN movement_patterns",
      movement_patterns %in% "Unknown"                     ~ "IUCN: unknown",
      is_migratory %in% TRUE                               ~ "range seasonal codes",
      TRUE                                                 ~ "no data (assumed resident)"),
    is_boreal = FALSE,
    is_endemic_ebird  = endemic,    # deliberate no-op: keeps global.R unchanged
    endemic_countries = countries,  # parity with the bird spp_slim contract

    range_area_km2   = as.numeric(range_area_km2),
    population_trend = if_else(is.na(population_trend) | population_trend == "",
                               "Unknown", population_trend),
    comm_name = if_else(is.na(comm_name) | comm_name == "", sci_name, comm_name),

    # ---- assessment currency ------------------------------------------------
    year_published = coalesce(year_published, year_idx),
    assessment_age = this_year - year_published,
    is_outdated    = !is.na(assessment_age) & assessment_age > CFG$assessment_stale_yrs,

    # ---- normalise the logical flags so sums never hit NA -------------------
    across(c(starts_with("thr_"), starts_with("needs_"), starts_with("used_"),
             starts_with("use_"), is_forest_dependent, possibly_extinct),
           ~ replace_na(as.logical(.x), FALSE))
  )

# --- endemism cross-check ---------------------------------------------------
xchk <- spp_slim |> filter(!is.na(endemic_iucn_flag), !is.na(endemic_iucn)) |>
  summarise(n = n(), agree = sum(endemic_iucn == endemic_iucn_flag))
say("\n8. Endemism cross-check: %d of %d species agree (%.1f%%)",
    xchk$agree, xchk$n, 100 * xchk$agree / max(xchk$n, 1))

# v5: write the disagreements out instead of only warning. The usual cause is
# a species whose populations elsewhere are Extinct Post-1500 — our Native +
# Extant filter reads that as single-country, IUCN does not call it endemic.
# Inspect before deciding which definition to publish.
endem_disagree <- spp_slim |>
  filter(!is.na(endemic_iucn_flag), !is.na(endemic_iucn),
         endemic_iucn != endemic_iucn_flag) |>
  transmute(sci_name, comm_name, family, category,
            n_countries, countries_all,
            our_endemic = endemic_iucn, iucn_flag = endemic_iucn_flag) |>
  arrange(desc(our_endemic), family, sci_name)

write.csv(endem_disagree,
          file.path(CFG$out_list_dir, "mammal_endemism_disagreements.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
say("   Disagreements written: %d species -> mammal_endemism_disagreements.csv",
    nrow(endem_disagree))
if (nrow(endem_disagree) > 0) {
  say("   Direction: %d we call endemic / IUCN does not | %d the reverse",
      sum(endem_disagree$our_endemic), sum(!endem_disagree$our_endemic))
  print(as.data.frame(head(endem_disagree, 8)))
}

# --- migration source breakdown ---------------------------------------------
say("\n   Migration assignment:")
print(as.data.frame(count(spp_slim, migration, migration_source, name = "n") |>
                      arrange(desc(n))))

spp_slim <- spp_slim |>
  select(sci_name, comm_name, family, family_english_name, order, category,
         countries, range_area_km2, migration, population_trend,
         endemic, iucn_group, is_boreal, is_endemic_ebird,
         endemic_countries, countries_all, n_countries,
         movement_patterns, migration_source,
         criteria, year_published, assessment_age,
         is_outdated, possibly_extinct,
         min_elev, max_elev, systems, eoo_km2, aoo_km2, generation_length,
         n_habitats, is_forest_dependent,
         n_threats, threat_max_impact,
         thr_development, thr_agriculture, thr_energy_mining, thr_transport,
         thr_hunting, thr_logging, thr_disturbance, thr_natsys_mod,
         thr_invasive, thr_pollution, thr_climate,
         needs_site_protection, needs_habitat_protect, needs_any_protection,
         needs_harvest_mgmt, needs_species_mgmt, needs_law_policy,
         used_food, used_medicine, used_pets, used_any, use_international,
         body_mass_g, trophic_level, is_large_mammal, is_frugivore,
         marine_shp)


# =============================================================================
# 8b. MARINE CLASSIFICATION  (v11: classify and separate, do NOT delete)
# =============================================================================
# WHY NOT JUST DROP THEM
#   Deleting at pipeline stage is irreversible and un-auditable. Some of these
#   species genuinely occur in NCI areas - Estuario de Virrila is a coastal
#   estuary, and Trichechus manatus, Sotalia fluviatilis, Otaria byronia and
#   the Arctocephalus fur seals are Marine AND Terrestrial/Freshwater in IUCN's
#   own `systems` field.
#
# WHY MARINE-ONLY TAXA STILL LEAVE THE PRIMARY METRICS
#   IUCN cetacean ranges are coarse ocean-basin polygons. Where Balaenoptera
#   musculus overlaps a terrestrial protected area that is a POLYGON-EDGE
#   ARTEFACT, not an occurrence. Folding it into `richness` would make richness
#   partly a function of coastline length. It is counted separately instead, so
#   the report can state it explicitly rather than hide or inflate it.
#
# FOUR CLASSES, from IUCN `systems`
#   terrestrial     no Marine
#   freshwater      Freshwater, no Marine
#   marine_coastal  Marine AND (Terrestrial or Freshwater) -> plausibly present
#   marine_only     Marine alone                           -> overlap is artefact
# -----------------------------------------------------------------------------
spp_slim_all <- spp_slim
drop_spp     <- character(0)

MARINE_FAM <- c("Delphinidae","Phocoenidae","Monodontidae","Physeteridae",
                "Kogiidae","Ziphiidae","Balaenidae","Balaenopteridae",
                "Eschrichtiidae","Neobalaenidae","Cetotheriidae",
                "Phocidae","Otariidae","Odobenidae","Dugongidae")

# Exceptions to any family rule. Found by reading a real species list.
#   Sotalia fluviatilis  Tucuxi - Delphinidae, but Amazon/Orinoco freshwater
#   Inia spp.            Amazon river dolphins
#   Trichechus spp.      Manatees - freshwater and estuarine
FRESHWATER_KEEP <- c("Sotalia fluviatilis",
                     "Inia geoffrensis", "Inia boliviensis", "Inia araguaiaensis",
                     "Trichechus inunguis", "Trichechus manatus")

if (CFG$classify_marine) {
  say("\n8b. Marine classification...")

  sys_txt <- spp_slim$systems
  has_mar  <- !is.na(sys_txt) & grepl("marine", sys_txt, ignore.case = TRUE)
  has_land <- !is.na(sys_txt) & grepl("terrestrial", sys_txt, ignore.case = TRUE)
  has_fw   <- !is.na(sys_txt) & grepl("freshwater|inland", sys_txt, ignore.case = TRUE)

  spp_slim <- spp_slim |>
    mutate(
      marine_class = case_when(
        sci_name %in% FRESHWATER_KEEP              ~ "freshwater",
        has_mar &  (has_land | has_fw)             ~ "marine_coastal",
        has_mar & !(has_land | has_fw)             ~ "marine_only",
        !has_mar & has_fw & !has_land              ~ "freshwater",
        !is.na(sys_txt)                            ~ "terrestrial",
        # No API systems data: fall back to the shapefile flag, then family
        marine_shp %in% TRUE | family %in% MARINE_FAM ~ "marine_only",
        TRUE                                       ~ "terrestrial"),
      is_marine_only = marine_class == "marine_only")

  print(as.data.frame(count(spp_slim, marine_class, name = "n_species") |>
                        arrange(desc(n_species))), row.names = FALSE)

  say("\n    Marine-coastal species KEPT in the primary metrics (plausible in")
  say("    coastal and riverine reserves):")
  print(as.data.frame(spp_slim |> filter(marine_class == "marine_coastal") |>
          select(sci_name, comm_name, family, systems) |> head(12)), row.names = FALSE)

  fw_rescued <- spp_slim |> filter(sci_name %in% FRESHWATER_KEEP)
  if (nrow(fw_rescued)) {
    say("\n    Freshwater exceptions to the family rule:")
    print(as.data.frame(fw_rescued |> select(sci_name, comm_name, family, systems)),
          row.names = FALSE)
  }

  drop_spp <- spp_slim$sci_name[spp_slim$is_marine_only]
  say("\n    marine_only taxa: %d", length(drop_spp))
} else {
  spp_slim <- spp_slim |> mutate(marine_class = "unclassified", is_marine_only = FALSE)
  say("\n8b. Marine classification OFF")
}

# --- split the range polygons: primary set vs marine-only set ----------------
rng_names  <- stri_trans_general(trimws(as.character(iucn_n[[F_sci]][,1])), "Latin-ASCII")
is_mar_poly <- rng_names %in% drop_spp

iucn_marine <- if (CFG$exclude_marine_only && any(is_mar_poly)) iucn_n[is_mar_poly, ] else NULL
if (CFG$exclude_marine_only) {
  p_before <- nrow(iucn_n)
  iucn_n   <- iucn_n[!is_mar_poly, ]
  say("    Primary set: %s -> %s polygons | marine-only set: %s polygons",
      format(p_before, big.mark = ","), format(nrow(iucn_n), big.mark = ","),
      format(if (is.null(iucn_marine)) 0 else nrow(iucn_marine), big.mark = ","))
  say("    NOTE: marine-only species stay in spp_slim, flagged. They are")
  say("    counted per area in section 9c, not deleted.")
}

spp_slim <- spp_slim |> select(-marine_shp)

# =============================================================================
# 8c. STRIP BIRD-LEGACY AND EMPTY COLUMNS FROM THE SAVED FILE
# =============================================================================
# `is_boreal` and `is_endemic_ebird` exist ONLY to satisfy the shared bird
# helpers. They carry no mammal information:
#   is_boreal        - Nearctic-Neotropical boreal migrants; no mammal analogue.
#   is_endemic_ebird - named for eBird but set equal to `endemic`, purely so
#                      global.R's override (`if ("is_endemic_ebird" %in% ...)`)
#                      is a no-op. NO eBird DATA IS INVOLVED.
# They stay in the in-memory table (enrich_richness_summary reads them) but are
# REMOVED from the parquet, so the dashboard never sees a column whose name
# implies a data source that was not used.
#
# Trait columns are also dropped when no trait file was supplied - four
# all-empty columns are noise, not information.
# For enrich_richness_summary in section 9. Marine-only species never appear in
# the primary spp_list, so leaving them here is harmless, but excluding them
# makes the intent explicit.
spp_slim_full <- spp_slim

bird_legacy <- c("is_boreal", "is_endemic_ebird")
drop_cols   <- intersect(bird_legacy, names(spp_slim))
if (is.null(traits))
  drop_cols <- c(drop_cols,
                 intersect(c("body_mass_g","trophic_level",
                             "is_large_mammal","is_frugivore"), names(spp_slim)))

spp_save <- spp_slim |> select(-any_of(drop_cols))
say("\n8c. Dropped from the saved species table: %s", paste(drop_cols, collapse = ", "))
say("    (kept in memory for the shared helpers; see comment above)")

arrow::write_parquet(spp_save, file.path(CFG$out_list_dir, "mam_spp_slim.parquet"))

say("   spp_slim: %s species | %d threatened | %d endemic",
    format(nrow(spp_slim), big.mark = ","),
    sum(spp_slim$iucn_group == "Threatened"), sum(spp_slim$endemic))
say("   Migration: %d Full | %d Altitudinal | %d Nomadic",
    sum(spp_slim$migration == "Full Migrant"),
    sum(spp_slim$migration == "Altitudinal Migrant"),
    sum(spp_slim$migration == "Nomadic"))
say("   %d need site protection | %d hunted for food | %d outdated assessments",
    sum(spp_slim$needs_site_protection), sum(spp_slim$used_food),
    sum(spp_slim$is_outdated, na.rm = TRUE))


# =============================================================================
# 9. RANGES — INTERSECTION, ENRICH, WEGE, METRICS
# =============================================================================
# v8: the 40-line bird-directory stash is GONE. compute_intersections() has
# always taken `out_dir` and `resume`; earlier versions of this script did not
# use them and worked around the defaults instead. Nothing in this section
# touches the bird folder now.
#   out_dir = mammal intersections folder
#   resume  = FALSE  -> always recompute, never reuse another taxon's files
# The post-hoc verification is kept: cheap, and it is what caught the v4
# contamination in the first place.
# -----------------------------------------------------------------------------
MAM_INT_DIR   <- file.path(CFG$out_range_dir, "intersections")
MAM_INTERSECT <- file.path(MAM_INT_DIR, "intersections_all_layers.csv")

say("\n9. Spatial intersection...")
tic("RANGES_MULTI")
out_iucn <- RANGES_MULTI(
  ranges   = iucn_n,
  spp_name = stri_trans_general(trimws(as.character(iucn_n[[F_sci]][,1])), "Latin-ASCII"),
  layers   = layers)
rsum <- out_iucn$richness_summary
toc()

rsum_enriched <- enrich_richness_summary(rsum = rsum, spp_db = spp_slim_full)

say("   Computing mammal intersections -> %s", MAM_INT_DIR)
compute_intersections(
  rsum_enriched = rsum_enriched,
  ranges        = iucn_n,
  layers        = list(pa = AOI2, programs = AOI3, potenciales = AOI4,
                       wdpa = AOI5, kba = AOI6),
  out_dir       = MAM_INT_DIR,
  resume        = FALSE)

# ---- verify the intersections really are mammals ---------------------------
if (!file.exists(MAM_INTERSECT))
  stop("No combined intersections file found in ", MAM_INT_DIR)

isec_chk <- data.table::fread(MAM_INTERSECT)
names(isec_chk) <- tolower(names(isec_chk))
spp_col  <- intersect(c("sci_name","species","binomial"), names(isec_chk))[1]
mam_thr  <- spp_slim$sci_name[spp_slim$iucn_group == "Threatened"]
if (!is.na(spp_col)) {
  isec_spp <- unique(as.character(isec_chk[[spp_col]]))
  pct_mam  <- 100 * sum(isec_spp %in% mam_thr) / max(length(isec_spp), 1)
  say("   WEGE input check: %d species in file, %.1f%% are mammal threatened taxa",
      length(isec_spp), pct_mam)
  if (pct_mam < 95)
    stop(sprintf("INTERSECTIONS ARE NOT MAMMALS (%.1f%% match). Do not trust WEGE.", pct_mam))
} else say("   [warn] Could not find a species column to verify intersections.")

metrics <- compute_metrics(rsum_enriched, intersections_file = MAM_INTERSECT)

# ---- migration sanity check (v5 shipped silent zeros here) ------------------
n_mig_spp <- sum(spp_slim$migration %in% c("Full Migrant","Altitudinal Migrant","Nomadic"))
n_mig_met <- sum(metrics$n_migratory, na.rm = TRUE)
say("   Migration check: %d migratory species in spp_slim, n_migratory sums to %d",
    n_mig_spp, n_mig_met)
if (n_mig_spp > 0 && n_mig_met == 0)
  stop(paste0("n_migratory is 0 despite ", n_mig_spp, " migratory species.\n",
              "compute_metrics_v3.R matches Title Case: 'Full Migrant',\n",
              "'Altitudinal Migrant', 'Nomadic'. Check spp_slim$migration."))


# =============================================================================
# 9c. MARINE-ONLY RICHNESS  (counted separately, never folded into `richness`)
# =============================================================================
# A second cheap RANGES_MULTI pass over the marine-only polygons alone. Adds
# per-area counts and species lists so the report can say exactly which marine
# taxa overlap which areas, and be explicit that the overlap is a property of
# coarse ocean-basin range maps rather than an occurrence record.
# -----------------------------------------------------------------------------
marine_area <- NULL
if (!is.null(iucn_marine) && nrow(iucn_marine) > 0) {
  say("\n9c. Marine-only richness pass (%s polygons)...",
      format(nrow(iucn_marine), big.mark = ","))
  tic("RANGES_MULTI marine")
  out_mar <- RANGES_MULTI(
    ranges   = iucn_marine,
    spp_name = stri_trans_general(trimws(as.character(iucn_marine[[F_sci]][,1])),
                                  "Latin-ASCII"),
    layers   = layers)
  toc()

  marine_area <- out_mar$richness_summary |>
    select(area_code, layer,
           n_marine_only   = richness,
           marine_spp_list = spp_list)

  say("    Areas with at least one marine-only species, by layer:")
  print(as.data.frame(
    marine_area |> filter(n_marine_only > 0) |>
      count(layer, name = "n_areas") |> arrange(desc(n_areas))), row.names = FALSE)
  say("    Max marine-only species in a single area: %d",
      max(marine_area$n_marine_only, na.rm = TRUE))
} else {
  say("\n9c. No marine-only polygons to summarise.")
}


# =============================================================================
# 9b. AREA-LEVEL ECOLOGY  (threats, actions, use, currency)
# =============================================================================
# Generic aggregator: every column except sci_name is summed over the species
# present in each area. Logicals become counts.
# -----------------------------------------------------------------------------
summarise_over_spp_list <- function(metrics_dt, lookup) {
  val_cols <- setdiff(names(lookup), "sci_name")
  pmap_dfr(list(metrics_dt$area_code, metrics_dt$layer, metrics_dt$spp_list),
    function(ac, lyr, sl) {
      spp <- trimws(unlist(strsplit(as.character(sl), ";\\s*")))
      spp <- spp[nchar(spp) > 0]
      sub <- lookup[lookup$sci_name %in% spp, val_cols, drop = FALSE]
      sums <- if (nrow(sub) == 0) setNames(as.list(rep(0, length(val_cols))), val_cols)
              else lapply(sub, function(v) sum(as.numeric(v), na.rm = TRUE))
      as_tibble(c(list(area_code = ac, layer = lyr), sums))
    })
}

eco_lookup <- spp_slim |>
  transmute(sci_name,
    n_threat_development  = thr_development,
    n_threat_agriculture  = thr_agriculture,
    n_threat_mining       = thr_energy_mining,
    n_threat_transport    = thr_transport,
    n_threat_hunting      = thr_hunting,
    n_threat_logging      = thr_logging,
    n_threat_disturbance  = thr_disturbance,
    n_threat_invasive     = thr_invasive,
    n_threat_pollution    = thr_pollution,
    n_threat_climate      = thr_climate,
    n_needs_protection    = needs_any_protection,
    n_needs_site_protect  = needs_site_protection,
    n_needs_harvest_mgmt  = needs_harvest_mgmt,
    n_hunted              = used_food,
    n_traded_intl         = use_international,
    n_forest_dependent    = is_forest_dependent,
    n_outdated_assessment = replace_na(is_outdated, FALSE),
    n_data_deficient      = category == "DD",
    n_possibly_extinct    = possibly_extinct)

say("\n9b. Aggregating ecology to areas...")
eco_area <- if ("spp_list" %in% names(metrics))
  summarise_over_spp_list(metrics, eco_lookup) else NULL
if (!is.null(eco_area))
  say("    %s area x layer rows", format(nrow(eco_area), big.mark = ","))


# =============================================================================
# 10. MDD RICHNESS PASS + ASSESSMENT GAP
# =============================================================================
say("\n10. MDD richness pass (reporting only)...")

# NOTE the join uses spp_slim_all (PRE marine drop). Using the post-drop table
# made every marine species look unassessed — see the comment in section 8b.
mdd_stub_full <- tibble(sci_name = mdd_spatial_names) |>
  left_join(mdd_checklist |> select(sci_name, comm_name, family, order), by = "sci_name") |>
  left_join(xwalk |> select(sci_name = sci_name_mdd, sci_name_iucn, match_type),
            by = "sci_name") |>
  left_join(spp_slim_all |> select(sci_name_iucn = sci_name, category),
            by = "sci_name_iucn") |>
  mutate(
    family    = str_to_title(replace_na(family, "Unknown")),
    order     = str_to_title(replace_na(order,  "Unknown")),
    comm_name = if_else(is.na(comm_name) | comm_name == "", sci_name, comm_name),
    # v10: ONLY match_type == "mdd_only" counts as unassessed. Renames,
    # common-name matches and range-filtered taxa are all assessed by IUCN.
    # `is.na(category)` was the v9 test and swept all of those in.
    is_mdd_only = match_type %in% "mdd_only",
    is_dd       = !is.na(category) & category == "DD",
    category    = replace_na(category, "NE"),
    iucn_group = case_when(
      category %in% c("CR","EN","VU") ~ "Threatened",
      category == "NT" ~ "Near Threatened", category == "LC" ~ "Least Concern",
      category == "DD" ~ "Data Deficient",  TRUE ~ "Unknown"),
    endemic = FALSE, is_endemic_ebird = FALSE, is_boreal = FALSE,
    migration = "Not a Migrant", population_trend = "Unknown") |>
  add_family_en()

mdd_stub <- mdd_stub_full |>
  select(sci_name, comm_name, family, family_english_name, order, category,
         endemic, migration, population_trend, iucn_group, is_boreal, is_endemic_ebird)

gap_lookup <- mdd_stub_full |>
  transmute(sci_name, n_mdd_only = is_mdd_only, n_mdd_dd = is_dd,
            n_assessment_gap = is_mdd_only | is_dd)

# v5: cached. The MDD pass took 1,724 s (29 min) in v4 while the IUCN pass
# took 99 s — MDD has fewer species but far more complex polygons. Since MDD
# is reporting-only and its inputs rarely change, cache the result.
mdd_rsum_cache <- file.path(CFG$cache_dir, "mdd_richness_summary.parquet")
if (!file.exists(mdd_rsum_cache) || CFG$force_recompute) {
  tic("RANGES_MULTI MDD")
  out_mdd  <- RANGES_MULTI(ranges = mdd_ranges, spp_name = mdd_ranges$sci_name,
                           layers = layers)
  rsum_mdd <- out_mdd$richness_summary
  arrow::write_parquet(rsum_mdd, mdd_rsum_cache)
  toc()

  # Regional-subset confirmation: if every MDD species turns up in the country
  # layer, the polygon file is clipped to MCEPB, not global.
  n_country <- length(unique(trimws(unlist(strsplit(
    paste(rsum_mdd$spp_list[rsum_mdd$layer == "country"], collapse = "; "), ";\\s*")))))
  say("    MDD species in the country layer: %s of %s in the file",
      format(n_country, big.mark = ","), format(length(mdd_spatial_names), big.mark = ","))
  if (n_country >= 0.98 * length(mdd_spatial_names))
    say("    CONFIRMED: MDD polygon file is a REGIONAL subset (already clipped).")
} else {
  say("    MDD richness summary from cache")
  rsum_mdd <- arrow::read_parquet(mdd_rsum_cache)
}

# ---- keep the MDD side comparable with the IUCN side ------------------------
# v6 dropped 113 marine species from IUCN but left them in MDD, so
# richness_delta ("taxonomic inflation") was partly just whales. Strip the same
# species from the MDD summary. Done by editing spp_list rather than re-running
# RANGES_MULTI, which would cost 21 minutes for an identical result.
# Only the crosswalk route is used: MDD-only taxa are recent rodent/bat splits,
# not cetaceans, and a family-based rule would wrongly remove the freshwater
# Amazonian Manatee.
strip_species <- function(rsum, drop_vec) {
  if (length(drop_vec) == 0) return(rsum)
  spl  <- strsplit(as.character(rsum$spp_list), ";\\s*")
  kept <- lapply(spl, function(x) {
    x <- trimws(x); x[nchar(x) > 0 & !(x %in% drop_vec)]
  })
  rsum$spp_list <- vapply(kept, paste, character(1), collapse = "; ")
  if ("richness" %in% names(rsum)) rsum$richness <- lengths(kept)
  rsum
}

# v10: TWO routes, not one. The v9 version used only the crosswalk, so
# MDD-only marine taxa (Mesoplodon spp., Arctophoca fur seals) survived and
# inflated richness_mdd in coastal areas.
mdd_marine_xwalk <- xwalk$sci_name_mdd[xwalk$sci_name_iucn %in% drop_spp]
mdd_marine_fam   <- mdd_stub_full$sci_name[mdd_stub_full$family %in% MARINE_FAM]

# Resolved family for taxa with no MDD checklist entry: take the family of the
# IUCN name the crosswalk found. Catches Arctophoca -> Arctocephalus (Otariidae).
resolved_fam <- xwalk |>
  filter(!is.na(sci_name_iucn)) |>
  left_join(spp_slim_all |> select(sci_name_iucn = sci_name, fam_iucn = family),
            by = "sci_name_iucn")
mdd_marine_res <- resolved_fam$sci_name_mdd[resolved_fam$fam_iucn %in% MARINE_FAM]

mdd_marine <- unique(na.omit(c(mdd_marine_xwalk, mdd_marine_fam, mdd_marine_res)))

# Apply the exceptions, and say so out loud if any fired.
rescued <- intersect(mdd_marine, FRESHWATER_KEEP)
if (length(rescued)) {
  say("    KEPT despite a marine family: %s", paste(rescued, collapse = ", "))
  mdd_marine <- setdiff(mdd_marine, FRESHWATER_KEEP)
}
say("    Marine removed from the MDD side: %d (crosswalk %d | family %d | resolved %d)",
    length(mdd_marine), length(unique(na.omit(mdd_marine_xwalk))),
    length(unique(na.omit(mdd_marine_fam))), length(unique(na.omit(mdd_marine_res))))

rsum_mdd  <- strip_species(rsum_mdd, mdd_marine)
mdd_stub_full <- mdd_stub_full |> filter(!sci_name %in% mdd_marine)
mdd_stub      <- mdd_stub      |> filter(!sci_name %in% mdd_marine)
gap_lookup    <- gap_lookup    |> filter(!sci_name %in% mdd_marine)

mdd_metrics <- compute_metrics(enrich_richness_summary(rsum = rsum_mdd, spp_db = mdd_stub))
mdd_richness <- mdd_metrics |>
  select(area_code, layer, richness_mdd = richness, n_threatened_mdd = n_threatened)

gap_area <- if ("spp_list" %in% names(mdd_metrics))
  summarise_over_spp_list(mdd_metrics, gap_lookup) else NULL

region_mdd_spp <- unique(trimws(unlist(strsplit(
  paste(mdd_metrics$spp_list, collapse = "; "), ";\\s*"))))
region_mdd_spp <- region_mdd_spp[nchar(region_mdd_spp) > 0]

gap_species <- mdd_stub_full |>
  filter(sci_name %in% region_mdd_spp, is_mdd_only | is_dd) |>
  transmute(sci_name, comm_name, family, family_english_name, order,
            gap_type = if_else(is_mdd_only, "Never assessed (MDD-only taxon)", "Data Deficient")) |>
  arrange(order, family, sci_name)

write.csv(gap_species, file.path(CFG$out_list_dir, "mammal_assessment_gap_species.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
say("    Assessment gap in NCI layers: %d never assessed, %d Data Deficient",
    sum(gap_species$gap_type != "Data Deficient"),
    sum(gap_species$gap_type == "Data Deficient"))


# =============================================================================
# 11. MERGE AND SAVE
# =============================================================================
list_cols <- c("sci_names_list","comm_name_list","category_list","family_list",
               "family_eng_list","order_list","migration_list","trend_list",
               "range_km2_list","endemic_list","boreal_list","endemic_ebird_list")

metrics_save <- metrics |>
  left_join(mdd_richness, by = c("area_code","layer")) |>
  { \(x) if (!is.null(gap_area)) left_join(x, gap_area, by = c("area_code","layer")) else x }() |>
  { \(x) if (!is.null(eco_area)) left_join(x, eco_area, by = c("area_code","layer")) else x }() |>
  { \(x) if (!is.null(marine_area)) left_join(x, marine_area, by = c("area_code","layer")) else x }() |>
  mutate(across(any_of(c("richness_mdd","n_threatened_mdd","n_mdd_only","n_mdd_dd",
                         "n_assessment_gap", grep("^n_threat_|^n_needs_|^n_hunted|^n_traded|^n_forest|^n_outdated|^n_data_def|^n_possibly",
                                                  names(eco_lookup), value = TRUE))),
                ~ replace_na(.x, 0)),
         n_marine_only  = replace_na(n_marine_only, 0L),
         marine_spp_list = replace_na(marine_spp_list, ""),
         # richness stays TERRESTRIAL + FRESHWATER + MARINE-COASTAL. This column
         # is the alternative total for anyone who wants marine folded in.
         richness_incl_marine = richness + n_marine_only,
         richness_delta = richness_mdd - richness,
         pct_delta      = round(100 * richness_delta / pmax(richness, 1), 1),
         richness_band  = paste0(pmin(richness, richness_mdd), "-",
                                 pmax(richness, richness_mdd))) |>
  select(-any_of(list_cols))

# --- dominant threat label ---------------------------------------------------
tcols <- grep("^n_threat_", names(metrics_save), value = TRUE)
if (length(tcols)) {
  m <- as.matrix(metrics_save[, tcols])
  best <- max.col(m, ties.method = "first")
  metrics_save$dominant_threat <- ifelse(rowSums(m) == 0, NA_character_,
    sub("^n_threat_", "", tcols[best]))
  metrics_save$dominant_threat_n <- ifelse(rowSums(m) == 0, 0L, m[cbind(seq_len(nrow(m)), best)])
}

# v9: n_endemic_ebird is identical to n_endemic by construction, and n_boreal
# is always 0. Both are artefacts of the shared bird helpers, so they are
# removed rather than shipped as columns the dashboard might plot.
bird_metric_cols <- intersect(c("n_endemic_ebird", "n_boreal"), names(metrics_save))
if (length(bird_metric_cols)) {
  if ("n_endemic_ebird" %in% bird_metric_cols &&
      !identical(metrics_save$n_endemic, metrics_save$n_endemic_ebird))
    warning("n_endemic_ebird differs from n_endemic - investigate before dropping.")
  metrics_save <- metrics_save |> select(-any_of(bird_metric_cols))
  say("    Dropped bird-legacy metric columns: %s", paste(bird_metric_cols, collapse = ", "))
}

# marine_spp_list is long free text; keep it out of the metrics table and
# write it as its own file so the report can quote specific species per area.
if ("marine_spp_list" %in% names(metrics_save)) {
  write.csv(metrics_save |> filter(n_marine_only > 0) |>
              select(layer, area_code, norm_name, pais, n_marine_only, marine_spp_list),
            file.path(CFG$out_list_dir, "mammal_marine_by_area.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  metrics_save <- metrics_save |> select(-marine_spp_list)
  say("    Marine species per area -> mammal_marine_by_area.csv")
}

out_parquet <- file.path(CFG$out_range_dir, "master_mammal_ranges_iucn.parquet")
arrow::write_parquet(metrics_save, out_parquet)
say("\n11. Metrics saved: %s (%d rows, %d cols)", out_parquet,
    nrow(metrics_save), ncol(metrics_save))
say("    Columns: %s", paste(names(metrics_save), collapse = ", "))


# =============================================================================
# 12. REPORTS
# =============================================================================
band <- metrics_save |> filter(layer == "pa") |>
  select(area_code, norm_name, richness, richness_mdd, richness_band,
         richness_delta, pct_delta, n_threatened, n_endemic,
         any_of(c("n_assessment_gap","n_mdd_only","n_mdd_dd",
                  "n_needs_protection","n_needs_site_protect","n_hunted",
                  "n_forest_dependent","n_outdated_assessment",
                  "dominant_threat","dominant_threat_n","wege"))) |>
  arrange(desc(richness))

write.csv(band, file.path(CFG$out_list_dir, "mammal_area_report.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

say("\n12. Area report: %d NCI protected areas", nrow(band))
say("    Median taxonomic inflation (MDD - IUCN): %+.0f spp (%+.1f%%)",
    median(band$richness_delta, na.rm = TRUE), median(band$pct_delta, na.rm = TRUE))

if ("n_needs_protection" %in% names(band)) {
  say("\n--- CONSERVATION SIGNAL ---")
  say("  Median species per area with site/habitat protection listed as a")
  say("  conservation NEED: %.0f", median(band$n_needs_protection, na.rm = TRUE))
  say("  Highest: %d (%s)", max(band$n_needs_protection, na.rm = TRUE),
      band$norm_name[which.max(band$n_needs_protection)])
  say("  NOTE: assessments with an empty actions list count as FALSE, so this")
  say("  is a FLOOR. Phrase as 'listed as a need for at least N species here'.")
}
if ("dominant_threat" %in% names(band)) {
  say("\n  Dominant threat across NCI protected areas:")
  print(as.data.frame(count(filter(band, !is.na(dominant_threat)),
                           dominant_threat, name = "n_areas") |> arrange(desc(n_areas))))
}
if ("n_assessment_gap" %in% names(band)) {
  say("\n--- ASSESSMENT GAP ---")
  say("  Median per area: %.0f species of unknown status",
      median(band$n_assessment_gap, na.rm = TRUE))
  say("  Network total  : %d never assessed + %d Data Deficient",
      sum(gap_species$gap_type != "Data Deficient"),
      sum(gap_species$gap_type == "Data Deficient"))
}

if ("n_marine_only" %in% names(metrics_save)) {
  say("\n--- MARINE-ONLY SPECIES (reported, not counted in richness) ---")
  mar_pa <- metrics_save |> filter(layer == "pa", n_marine_only > 0)
  say("  NCI protected areas overlapping a marine-only range: %d of %d",
      nrow(mar_pa), sum(metrics_save$layer == "pa"))
  if (nrow(mar_pa)) {
    print(as.data.frame(mar_pa |> arrange(desc(n_marine_only)) |>
      select(norm_name, pais, richness, n_marine_only, richness_incl_marine) |>
      head(10)), row.names = FALSE)
  }
  say("  PHRASING: these overlaps come from coarse ocean-basin range polygons.")
  say("  Say 'the range polygon of N marine species overlaps this area',")
  say("  NOT 'this area protects N marine species'. Full list in")
  say("  mammal_marine_by_area.csv.")
}

say("\n=== MAMMAL RANGE PIPELINE COMPLETE ===")
say("Backbone   : IUCN (%s species)", format(nrow(spp_slim), big.mark = ","))
say("Overlay    : MDD  (%s species with polygons)",
    format(length(mdd_spatial_names), big.mark = ","))
say("Next step  : GBIF occurrence pipeline (separate script)")
say("Finished %s", format(Sys.time(), "%Y-%m-%d %H:%M"))
