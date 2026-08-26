# =============================================================================
# check_mdd_iucn_column.R
# Does the MDD dataset already carry a harmonised IUCN field?
# =============================================================================
# WHY THIS MATTERS
#   v15 reads MDD_v2.3_6836species.csv but keeps only sciname, family, order and
#   mainCommonName. If the checklist also ships an iucnStatus column, then MDD
#   has ALREADY done a taxonomy-to-Red-List harmonisation, and we have an
#   independent check on every category our five-pass crosswalk assigned.
#
#   It would not make the crosswalk redundant - we still need an IUCN sci_name
#   to pull threats, actions, elevation and range area from the API, and to do
#   the spatial join. But it answers a question we could not otherwise settle:
#   are our 111 "never evaluated" species genuinely unassessed, or did our
#   crosswalk simply fail to find them?
#
#   Three outcomes, all useful:
#     agreement high  -> the crosswalk is validated by an independent source
#     MDD has status where we say NE -> we are UNDER-matching; investigate
#     we have status where MDD says none -> MDD's column is stale, or we are
#                                           over-matching; investigate
# =============================================================================

library(tidyverse); library(arrow); library(stringi); library(sf)

setwd("Z:/NCI_2026")
LST <- "Data/Lists/List of Mammals"
say <- function(...) cat(sprintf(...), "\n", sep = "")

MDD_CSV  <- file.path(LST, "MDD/MDD_v2.3_6836species.csv")
MDD_GPKG <- "Data/Ranges/MAMMALS_MDD/MDD_ALL_spatial.gpkg"

# =============================================================================
# 1. WHAT COLUMNS DOES THE MDD CHECKLIST ACTUALLY HAVE?
# =============================================================================
mdd <- read.csv(MDD_CSV, encoding = "UTF-8", stringsAsFactors = FALSE)
names(mdd) <- tolower(names(mdd))

say("\n=================================================================")
say(" MDD CHECKLIST: %d rows, %d columns", nrow(mdd), ncol(mdd))
say("=================================================================")
print(names(mdd))

hits <- grep("iucn|redlist|red_list|status|threat|assess", names(mdd),
             value = TRUE, ignore.case = TRUE)
say("\nColumns that look IUCN-related: %s",
    if (length(hits)) paste(hits, collapse = ", ") else "NONE")

if (!length(hits)) {
  say("\n  MDD ships no IUCN field. The five-pass crosswalk is the only route,")
  say("  and nothing further can be checked here.")
} else {
  for (h in hits) {
    say("\n--- %s ---", h)
    v <- mdd[[h]]
    say("  non-empty: %d of %d (%.1f%%)",
        sum(!is.na(v) & v != ""), length(v),
        100 * mean(!is.na(v) & v != ""))
    print(head(sort(table(v[!is.na(v) & v != ""]), decreasing = TRUE), 12))
  }
}

# =============================================================================
# 2. THE SPATIAL FILE
# =============================================================================
say("\n=================================================================")
say(" MDD SPATIAL FILE FIELDS")
say("=================================================================")
if (file.exists(MDD_GPKG)) {
  lyrs <- sf::st_layers(MDD_GPKG)
  print(lyrs)
  fields <- tryCatch({
    ln <- lyrs$name[1]
    names(sf::st_read(MDD_GPKG, layer = ln, quiet = TRUE,
                      query = sprintf('SELECT * FROM "%s" LIMIT 5', ln)))
  }, error = function(e) {
    # sf choked; terra is already a v15 dependency and does not mind
    tryCatch(names(terra::vect(MDD_GPKG)), error = function(e2) character(0))
  })
  if (length(fields)) {
    print(fields)
    gh <- grep("iucn|redlist|status|category", fields, value = TRUE, ignore.case = TRUE)
    say("IUCN-related fields in the gpkg: %s",
        if (length(gh)) paste(gh, collapse = ", ") else "NONE")
  } else say("  [!] could not read fields from either sf or terra")
} else say("  [!] gpkg not found at %s", MDD_GPKG)

# =============================================================================
# 3. COMPARE MDD'S OWN STATUS WITH WHAT OUR CROSSWALK ASSIGNED
# =============================================================================
icol <- hits[grepl("iucn", hits, ignore.case = TRUE)][1]
if (!is.na(icol)) {

  mdd_key <- tibble(
    sci_name = stri_trans_general(gsub("_", " ", trimws(mdd$sciname)), "Latin-ASCII"),
    mdd_status = toupper(trimws(as.character(mdd[[icol]])))) %>%
    filter(!is.na(sci_name), sci_name != "") %>%
    distinct(sci_name, .keep_all = TRUE) %>%
    mutate(mdd_status = case_when(
      mdd_status %in% c("", "NA", "NULL", "NOT EVALUATED") ~ "NE",
      mdd_status == "LR/LC" ~ "LC",
      mdd_status %in% c("LR/NT", "LR/CD") ~ "NT",
      TRUE ~ mdd_status))

  # the 815 in the protected-area network, with OUR assigned category
  mdd815 <- as_tibble(read_parquet(file.path(LST, "cache/mdd_richness_summary.parquet"))) %>%
    filter(layer == "pa") %>%
    mutate(s = strsplit(as.character(spp_list), ";\\s*")) %>% unnest(s) %>%
    transmute(sci_name = trimws(s)) %>% filter(nchar(sci_name) > 0) %>% distinct()

  xw  <- read.csv(file.path(LST, "mammal_taxonomy_reconciliation.csv"),
                  stringsAsFactors = FALSE) %>% as_tibble()
  spp <- as_tibble(read_parquet(file.path(LST, "mam_spp_slim.parquet")))

  cmp <- mdd815 %>%
    left_join(xw %>% select(sci_name = sci_name_mdd, sci_name_iucn, match_type),
              by = "sci_name") %>%
    left_join(spp %>% select(sci_name_iucn = sci_name, ours = category),
              by = "sci_name_iucn") %>%
    left_join(mdd_key, by = "sci_name") %>%
    mutate(ours = replace_na(ours, "NE"),
           mdd_status = replace_na(mdd_status, "NE"),
           agree = ours == mdd_status)

  say("\n=================================================================")
  say(" OUR CATEGORY vs MDD'S OWN iucnStatus, for the 815")
  say("=================================================================")
  say("  Agreement: %d of %d (%.1f%%)",
      sum(cmp$agree), nrow(cmp), 100 * mean(cmp$agree))

  say("\n  Cross-tabulation (rows = ours, columns = MDD):")
  print(table(ours = cmp$ours, mdd = cmp$mdd_status))

  # --- the question that matters -------------------------------------------
  say("\n=================================================================")
  say(" DOES MDD HAVE A STATUS WHERE WE SAY 'NEVER EVALUATED'?")
  say("=================================================================")
  ne_ours <- cmp %>% filter(ours == "NE")
  say("  Species we call NE            : %d", nrow(ne_ours))
  say("  ...of which MDD also calls NE : %d", sum(ne_ours$mdd_status == "NE"))
  say("  ...of which MDD HAS a status  : %d", sum(ne_ours$mdd_status != "NE"))
  if (any(ne_ours$mdd_status != "NE")) {
    say("\n  >> THESE ARE THE ONES TO INVESTIGATE. If MDD has a Red List status")
    say("     for a species our crosswalk could not match, either the species")
    say("     name changed on the IUCN side, or we are under-matching.")
    print(as.data.frame(ne_ours %>% filter(mdd_status != "NE") %>%
      count(mdd_status, name = "n") %>% arrange(desc(n))), row.names = FALSE)
    say("\n  Examples:")
    print(as.data.frame(ne_ours %>% filter(mdd_status != "NE") %>%
      select(sci_name, mdd_status, match_type) %>% head(15)), row.names = FALSE)
  }

  say("\n--- and the reverse: we have a status, MDD says NE ---")
  rev <- cmp %>% filter(ours != "NE", mdd_status == "NE")
  say("  %d species. These are either MDD-column staleness, or us over-matching.",
      nrow(rev))
  if (nrow(rev)) print(as.data.frame(rev %>% select(sci_name, ours, match_type) %>%
                                     head(10)), row.names = FALSE)

  # --- disagreements on the actual category --------------------------------
  say("\n--- both have a status but they differ ---")
  dis <- cmp %>% filter(ours != "NE", mdd_status != "NE", !agree)
  say("  %d species (%.1f%% of those with a status on both sides)",
      nrow(dis), 100 * nrow(dis) / sum(cmp$ours != "NE" & cmp$mdd_status != "NE"))
  if (nrow(dis)) {
    print(as.data.frame(dis %>% count(ours, mdd_status, name = "n") %>%
      arrange(desc(n)) %>% head(12)), row.names = FALSE)
    say("  Most of these should be Red List reassessments since the MDD v2.3")
    say("  release - MDD's column is a snapshot, our API fetch is live.")
    say("  Any that are NOT adjacent categories are worth a look.")
  }

  # --- what would the donut look like on MDD's own column? ------------------
  say("\n=================================================================")
  say(" THE DONUT, IF WE USED MDD'S OWN COLUMN INSTEAD")
  say("=================================================================")
  side <- bind_rows(
    cmp %>% count(category = ours)       %>% mutate(src = "ours"),
    cmp %>% count(category = mdd_status) %>% mutate(src = "MDD column")) %>%
    pivot_wider(names_from = src, values_from = n, values_fill = 0) %>%
    mutate(across(c(ours, `MDD column`), ~round(100 * .x / nrow(cmp), 1),
                  .names = "pct_{.col}"))
  print(as.data.frame(side), row.names = FALSE)
  say("  Report No. 01: LC 63 | DD 12 | NE 11 | NT 4 | VU 6 | EN 3 | CR 1")
  say("  If MDD's own column sits closer to Report No. 01 than ours does, that")
  say("  is strong evidence Report No. 01 used this column rather than a")
  say("  crosswalk - which would explain the whole donut difference at a stroke.")
}
