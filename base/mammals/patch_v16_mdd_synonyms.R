# =============================================================================
# patch_v16_mdd_synonyms.R
#   1. Harvest MDD's own IUCN synonyms and feed them to v15's pass 0.
#   2. Settle whether MDD can replace IUCN entirely.
# =============================================================================
# NO CHANGE TO v15 IS NEEDED FOR PART 1.
#   v15 already has a manual-synonym mechanism: pass 0 reads
#   CFG$synonym_file = mammal_manual_synonyms.csv with columns
#   sci_name_mdd / sci_name_iucn, and applies it BEFORE every automatic pass.
#   This script simply writes that file from MDD's iucnStatus column, which
#   states the IUCN name explicitly:
#       "LC (as Lophostoma silvicolum)"
#   That is not inference. MDD is telling us the synonym.
#
#   The gap it closes is systematic: LATIN GENDER AGREEMENT. When a species
#   moves genus the epithet ending changes - montivagus/montivaga,
#   colombianus/colombiana, silvicola/silvicolum, nancymai/nancymaae - and
#   epithet_of() does exact string matching, so it never matches.
#
# AFTER RUNNING THIS
#   Re-run v15 (15-45 min; the caches make it the short end) and then the
#   figure scripts. spp_slim, the crosswalk and every downstream metric will
#   pick up the new synonyms automatically.
# =============================================================================

library(tidyverse); library(arrow); library(stringi); library(sf)

setwd("Z:/NCI_2026")
LST <- "Data/Lists/List of Mammals"
say <- function(...) cat(sprintf(...), "\n", sep = "")

MDD_CSV  <- file.path(LST, "MDD/MDD_v2.3_6836species.csv")
MDD_GPKG <- "Data/Ranges/MAMMALS_MDD/MDD_ALL_spatial.gpkg"
SYN_FILE <- file.path(LST, "mammal_manual_synonyms.csv")

mdd <- read.csv(MDD_CSV, encoding = "UTF-8", stringsAsFactors = FALSE)
names(mdd) <- tolower(names(mdd))
spp <- as_tibble(read_parquet(file.path(LST, "mam_spp_slim.parquet")))

# =============================================================================
# 1. HARVEST THE SYNONYMS
# =============================================================================
say("\n=================================================================")
say(" HARVESTING IUCN SYNONYMS FROM MDD's iucnStatus COLUMN")
say("=================================================================")

norm <- function(x) stri_trans_general(gsub("_", " ", trimws(x)), "Latin-ASCII")

# "LC (as Lophostoma silvicolum)"  ->  category LC, iucn name Lophostoma silvicolum
m <- str_match(mdd$iucnstatus, "^\\s*([A-Za-z/]+)\\s*\\(as\\s+([^)]+)\\)\\s*$")

syn_all <- tibble(
    sci_name_mdd  = norm(mdd$sciname),
    cat_mdd       = m[, 2],
    sci_name_iucn = norm(m[, 3])) %>%
  filter(!is.na(sci_name_iucn), sci_name_iucn != "",
         !is.na(sci_name_mdd),  sci_name_mdd  != "",
         sci_name_mdd != sci_name_iucn)

say("Synonym annotations found in the full MDD checklist: %d", nrow(syn_all))

# --- only keep those whose target actually exists in the IUCN backbone ------
# A synonym pointing at a name IUCN does not use is worse than no synonym: it
# would silently produce NA and look like a failed match.
syn_all <- syn_all %>% mutate(target_in_iucn = sci_name_iucn %in% spp$sci_name)
say("  target present in the IUCN backbone : %d", sum(syn_all$target_in_iucn))
say("  target NOT present (discarded)      : %d", sum(!syn_all$target_in_iucn))
if (any(!syn_all$target_in_iucn)) {
  say("  Discarded examples:")
  print(as.data.frame(syn_all %>% filter(!target_in_iucn) %>%
    select(sci_name_mdd, sci_name_iucn, cat_mdd) %>% head(8)), row.names = FALSE)
}

# --- and only those that are NOT already matched by the current crosswalk ---
xw <- read.csv(file.path(LST, "mammal_taxonomy_reconciliation.csv"),
               stringsAsFactors = FALSE) %>% as_tibble()
already <- xw %>% filter(!is.na(sci_name_iucn), sci_name_iucn != "") %>% pull(sci_name_mdd)

syn_new <- syn_all %>% filter(target_in_iucn, !sci_name_mdd %in% already)
say("\n  Of those, NOT already resolved by the current crosswalk: %d", nrow(syn_new))

if (nrow(syn_new)) {
  say("\n  These are the species the patch will newly resolve:")
  print(as.data.frame(syn_new %>%
    transmute(sci_name_mdd, sci_name_iucn, will_get = cat_mdd) %>%
    arrange(sci_name_mdd)), row.names = FALSE)
}

# --- how many of them are in the 185 protected areas? ----------------------
mdd815 <- as_tibble(read_parquet(file.path(LST, "cache/mdd_richness_summary.parquet"))) %>%
  filter(layer == "pa") %>%
  mutate(s = strsplit(as.character(spp_list), ";\\s*")) %>% unnest(s) %>%
  transmute(sci_name = trimws(s)) %>% filter(nchar(sci_name) > 0) %>% distinct()

in_net <- syn_new %>% filter(sci_name_mdd %in% mdd815$sci_name)
say("\n  Present in the 185 NCI protected areas: %d", nrow(in_net))
if (nrow(in_net)) {
  say("  Their categories, i.e. what moves OUT of the NE slice:")
  print(as.data.frame(count(in_net, cat_mdd, name = "n") %>% arrange(desc(n))),
        row.names = FALSE)
  say("\n  IMPACT ON THE DONUT")
  say("    NE now      : 111 of 815 = 13.6%%")
  say("    NE after    : %d of 815 = %.1f%%", 111 - nrow(in_net),
      100 * (111 - nrow(in_net)) / 815)
  say("    Report No.01: 11%%")
}

# =============================================================================
# 2. WRITE THE SYNONYM FILE  (merging, never overwriting)
# =============================================================================
existing <- if (file.exists(SYN_FILE)) {
  read.csv(SYN_FILE, stringsAsFactors = FALSE) %>% as_tibble()
} else tibble(sci_name_mdd = character(), sci_name_iucn = character(), note = character())
say("\nExisting manual synonyms (kept): %d", nrow(existing))

out <- bind_rows(
    existing,
    syn_new %>% transmute(sci_name_mdd, sci_name_iucn,
                          note = "v16: from MDD iucnStatus '(as ...)' annotation")) %>%
  distinct(sci_name_mdd, .keep_all = TRUE) %>%
  arrange(sci_name_mdd)

backup <- sub("\\.csv$", sprintf("_backup_%s.csv", format(Sys.Date(), "%Y%m%d")), SYN_FILE)
if (file.exists(SYN_FILE)) file.copy(SYN_FILE, backup, overwrite = TRUE)
write.csv(out, SYN_FILE, row.names = FALSE, fileEncoding = "UTF-8")
say("Synonym file written: %d rows (backup at %s)", nrow(out), basename(backup))

# =============================================================================
# 3. CAN MDD REPLACE IUCN? THE CAPABILITY AUDIT
# =============================================================================
say("\n=================================================================")
say(" WHAT EACH SOURCE ACTUALLY PROVIDES")
say("=================================================================")

cap <- tribble(
  ~field,                          ~mdd,   ~iucn,  ~used_in_report,
  "scientific name / taxonomy",    "YES",  "yes",  "everywhere",
  "family, order",                 "YES",  "yes",  "family panels",
  "common name",                   "YES",  "yes",  "species tables",
  "Red List category",             "YES*", "yes",  "donut, threatened maps",
  "country distribution",          "YES",  "yes",  "endemism",
  "biogeographic realm",           "YES",  "no",   "-",
  "extinct / domestic flags",      "YES",  "part", "filters",
  "range polygons",                "YES",  "yes",  "all richness metrics",
  "population trend",              "NO",   "yes",  "trends panel",
  "threats (11 categories)",       "NO",   "yes",  "agriculture in 155 areas",
  "conservation actions needed",   "NO",   "yes",  "site protection figure",
  "use and trade / hunting",       "NO",   "yes",  "hunted in all 185 areas",
  "elevation limits",              "NO",   "yes",  "occurrence elevation QC",
  "EOO / AOO",                     "NO",   "yes",  "-",
  "generation length",             "NO",   "yes",  "-",
  "habitat / forest dependence",   "NO",   "yes",  "-",
  "assessment year, criteria",     "NO",   "yes",  "assessment currency",
  "global range area",             "calc", "yes",  "range restriction, WEGE")
print(as.data.frame(cap), row.names = FALSE)
say("  * MDD's category is a v2.3 SNAPSHOT. Our API fetch is live: 40 species")
say("    already have a status MDD still calls NE.")

say("\n  VERDICT: MDD cannot replace IUCN.")
say("  It covers taxonomy, category, countries and ranges - but NOT population")
say("  trend, threats, actions, use and trade, elevation or assessment")
say("  currency. Those are roughly 40 of the ~65 metric columns and they carry")
say("  three of the report's findings: agriculture dominant in 155 areas,")
say("  median 20 species per area needing protection, and at least one hunted")
say("  species in all 185. Drop IUCN and all three disappear.")
say("\n  The right architecture is the one v15 already has, with MDD promoted:")
say("    MDD  -> taxonomy, species list, ranges, and the synonym bridge")
say("    IUCN -> the ecological and threat attributes, keyed by that bridge")

# =============================================================================
# 4. WHERE DO MDD's RANGE POLYGONS COME FROM?
# =============================================================================
# This settles the "the two datasets disagree spatially" finding. If MDD's
# polygons are IUCN polygons under different names, the disagreement is a
# TAXONOMY artefact, not two independent range datasets.
say("\n=================================================================")
say(" PROVENANCE OF THE MDD RANGE POLYGONS")
say("=================================================================")
if (file.exists(MDD_GPKG)) {
  g <- st_read(MDD_GPKG, quiet = TRUE) %>% st_drop_geometry() %>% as_tibble()
  say("  features: %d | fields: %s", nrow(g), paste(names(g), collapse = ", "))
  for (f in intersect(c("rec_source","citation"), names(g))) {
    say("\n--- %s ---", f)
    print(head(sort(table(g[[f]]), decreasing = TRUE), 10))
  }
  say("\n  READ THIS CAREFULLY. If rec_source or citation names IUCN, then MDD's")
  say("  ranges ARE IUCN ranges re-labelled to MDD taxonomy. In that case the")
  say("  per-area threatened differences we found are NOT two range datasets")
  say("  disagreeing - they are the SAME polygons attached to different species")
  say("  names, which is a much simpler story and belongs in the methods as a")
  say("  taxonomy effect rather than a data-source effect.")
} else say("  [!] gpkg not found")

say("\n=================================================================")
say(" NEXT STEPS")
say("=================================================================")
say("  1. Re-run build_master_data_mammals_v15.R in a FRESH session.")
say("     Pass 0 will pick up the new synonyms. No code change needed.")
say("  2. Re-run patch_v15_save_mdd_lists.R (section 10 block).")
say("  3. Re-run fig_ranges_canva.R, fig_mdd_donut_815.R,")
say("     fig_occurrences_canva.R and check_occurrences_complete.R.")
say("  4. Paste me the new donut percentages so the report text can be updated.")
