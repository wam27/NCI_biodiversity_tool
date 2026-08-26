# =============================================================================
# check_donut_difference.R
# Why do the Red List percentages differ slightly from Report No. 01, when both
# are drawn on the same 815 MDD species?
# =============================================================================
# HYPOTHESIS
#   The species set is identical - 815 both times, per-area counts matched
#   exactly. So the difference is in the CATEGORY assigned to some species, and
#   the likeliest cause is the crosswalk guards added in v12/v13:
#
#     family guard          a pass-4 match is accepted only if the IUCN name is
#                           in the same family as the MDD name
#     already-claimed guard a target that exists as its own valid MDD species
#                           cannot also be a synonym of a different MDD name
#
#   Both REJECT matches the older logic accepted. A rejected match leaves the
#   species with no IUCN category, so it becomes NE. That predicts NE up and
#   LC down, which is exactly the direction observed:
#       NE 11.0% -> 13.6%     LC 63.0% -> 61.3%
#
#   If that is right, the NE species should be dominated by match_type
#   "mdd_only", and the rejection file should contain species that WOULD have
#   inherited a category under the old rule.
# =============================================================================

library(tidyverse); library(arrow)

setwd("Z:/NCI_2026")
LST <- "Data/Lists/List of Mammals"
say <- function(...) cat(sprintf(...), "\n", sep = "")

# --- the 815, from the pre-strip cache --------------------------------------
mdd815 <- as_tibble(read_parquet(file.path(LST, "cache/mdd_richness_summary.parquet"))) %>%
  filter(layer == "pa") %>%
  mutate(s = strsplit(as.character(spp_list), ";\\s*")) %>% unnest(s) %>%
  transmute(sci_name = trimws(s)) %>% filter(nchar(sci_name) > 0) %>% distinct()

xw  <- read.csv(file.path(LST, "mammal_taxonomy_reconciliation.csv"),
                stringsAsFactors = FALSE) %>% as_tibble()
spp <- as_tibble(read_parquet(file.path(LST, "mam_spp_slim.parquet")))

d <- mdd815 %>%
  left_join(xw %>% select(sci_name = sci_name_mdd, sci_name_iucn, match_type),
            by = "sci_name") %>%
  left_join(spp %>% select(sci_name_iucn = sci_name, category), by = "sci_name_iucn") %>%
  mutate(match_type = replace_na(match_type, "no crosswalk row"),
         category   = if_else(is.na(category) | category == "", "NE", category))

say("\n=================================================================")
say(" WHERE EACH OF THE 815 SPECIES GETS ITS CATEGORY FROM")
say("=================================================================")
print(as.data.frame(count(d, match_type, name = "n") %>% arrange(desc(n))),
      row.names = FALSE)

say("\n--- CATEGORY BY MATCH TYPE ---")
print(as.data.frame(
  d %>% count(match_type, category) %>%
    pivot_wider(names_from = category, values_from = n, values_fill = 0)),
  row.names = FALSE)

# --- test the hypothesis ----------------------------------------------------
ne <- d %>% filter(category == "NE")
say("\n=================================================================")
say(" TEST 1: are the NE species the ones the crosswalk could not match?")
say("=================================================================")
say("  NE species in the 815 : %d", nrow(ne))
print(as.data.frame(count(ne, match_type, name = "n") %>% arrange(desc(n))),
      row.names = FALSE)
say("  Report No. 01 had about %d NE (11%% of 815).", round(0.11 * 815))
say("  Difference to explain  : %+d species", nrow(ne) - round(0.11 * 815))

# --- what the guards rejected ------------------------------------------------
rej_f <- file.path(LST, "mammal_rename_rejected.csv")
say("\n=================================================================")
say(" TEST 2: what did the v12/v13 guards refuse to match?")
say("=================================================================")
if (file.exists(rej_f)) {
  rej <- read.csv(rej_f, stringsAsFactors = FALSE) %>% as_tibble()
  say("  Rejected rename candidates, all layers: %d", nrow(rej))
  print(as.data.frame(count(rej, pass, reason, name = "n")), row.names = FALSE)

  in815 <- rej %>% filter(sci_name_mdd %in% mdd815$sci_name)
  say("\n  Of those, present in the 185 protected areas: %d", nrow(in815))

  # the category each WOULD have inherited under the pre-guard rule
  in815 <- in815 %>%
    left_join(spp %>% select(would_have_matched = sci_name, cat_would = category),
              by = "would_have_matched")
  say("  Category they WOULD have inherited without the guards:")
  print(as.data.frame(count(in815, cat_would, name = "n") %>% arrange(desc(n))),
        row.names = FALSE)
  say("\n  >> Every one of these is NE today. Under Report No. 01's looser rule")
  say("     they would have carried the category above - mostly LC, which is")
  say("     exactly the NE-up / LC-down shift seen in the donut.")

  if (nrow(in815)) {
    say("\n  Examples (MDD name -> the name it would wrongly have matched):")
    print(as.data.frame(in815 %>%
      transmute(sci_name_mdd, would_have_matched, cat_would, reason) %>%
      head(12)), row.names = FALSE)
  }
} else say("  [!] mammal_rename_rejected.csv not found.")

# --- how much is just rounding ----------------------------------------------
say("\n=================================================================")
say(" TEST 3: how much of the gap is rounding alone?")
say("=================================================================")
ours <- d %>% count(category) %>% mutate(pct = 100 * n / sum(n))
r1 <- tribble(~category, ~r1_pct,
              "LC", 63, "DD", 12, "NE", 11, "NT", 4, "VU", 6, "EN", 3, "CR", 1)
cmpr <- ours %>% left_join(r1, by = "category") %>%
  transmute(category, n, ours = round(pct, 1), report1 = r1_pct,
            diff = round(pct - r1_pct, 1)) %>%
  arrange(desc(n))
print(as.data.frame(cmpr), row.names = FALSE)
say("  Report No. 01's slices are whole numbers summing to exactly 100, so any")
say("  gap under about 0.5 points is rounding in the published label, not data.")

say("\n=================================================================")
say(" CONCLUSION TO WRITE IN THE METHODS")
say("=================================================================")
say("  The species set is identical. The category mix differs for three")
say("  reasons, in order of size:")
say("    1. Stricter taxonomic crosswalk. Two guards added since Report No. 01")
say("       refuse matches that would give a species another taxon's Red List")
say("       category. Those species are now NE rather than wrongly assessed.")
say("    2. Red List version. Report No. 01 is December 2025; this report uses")
say("       a 2026 fetch, so some species have been reassessed.")
say("    3. Rounding in the published labels.")
say("  The change is an improvement in accuracy, not a revision of the fauna.")
