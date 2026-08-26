# =============================================================================
# check_threatened_by_area.R
# Why do the per-area threatened counts differ from Report No. 01?
# =============================================================================
# Report No. 01, page 5, "Top protected areas by threatened species richness":
#   Acmus El Chaco 19 | Acmus Cascales 19 | Flor del Valle 17 |
#   Cuchillas del Tigre 17 | Acus Pastaza 17 | Pujutai Nunka 16 |
#   Paramo Maitama 16 | Tamshiyacu 15
#
# Ours (rng_IUCN_PA_top10): 18, 15, 15, 14, 13, 13, 13, 12, 12, 12 - lower, and
# with different areas in the list. The richness top-20 matched Report No. 01
# EXACTLY, so the per-area join is sound; the difference has to be in WHICH
# SPECIES COUNT AS THREATENED.
#
# THREE CANDIDATE CAUSES, ALL TESTED HERE
#   A. MARINE. The parquet's n_threatened excludes marine-only taxa. Report
#      No. 01's 815 included them. Coastal reserves should drop the most.
#   B. THE TWO FALSE ENDANGERED BATS. Artibeus ravus and Chiroderma gorgasi
#      would have inherited EN from Tomopeas ravus and Oryzomys gorgasi. Both
#      are widespread lowland bats, so they would add a spurious +1 or +2 to
#      many areas at once.
#   C. RED LIST REASSESSMENTS between December 2025 and the 2026 fetch.
#
# The script computes threatened per area under four definitions and then names
# the species responsible for the biggest movers.
# =============================================================================

library(tidyverse); library(arrow)

setwd("Z:/NCI_2026")
LST <- "Data/Lists/List of Mammals"
say <- function(...) cat(sprintf(...), "\n", sep = "")
THR <- c("CR","EN","VU")

met <- as_tibble(read_parquet(
  "Data/Ranges/MAMMALS_IUCN/output_ranges/master_mammal_ranges_iucn.parquet"))
pa  <- met %>% filter(layer == "pa")
spp <- as_tibble(read_parquet(file.path(LST, "mam_spp_slim.parquet")))
xw  <- read.csv(file.path(LST, "mammal_taxonomy_reconciliation.csv"),
                stringsAsFactors = FALSE) %>% as_tibble()

expl <- function(df, col) df %>%
  mutate(s = strsplit(as.character(.data[[col]]), ";\\s*")) %>% unnest(s) %>%
  mutate(sci_name = trimws(s)) %>% filter(nchar(sci_name) > 0)

cat_of <- spp %>% select(sci_name, category)

# --- A. IUCN terrestrial (what the parquet's n_threatened uses) --------------
iucn_terr <- expl(pa %>% select(area_code, norm_name, spp_list), "spp_list") %>%
  select(area_code, norm_name, sci_name) %>% left_join(cat_of, by = "sci_name")

thr_terr <- iucn_terr %>% filter(category %in% THR) %>%
  count(area_code, name = "thr_terr")

# sanity: does that reproduce the stored column?
chkA <- pa %>% select(area_code, n_threatened) %>%
  left_join(thr_terr, by = "area_code") %>%
  mutate(thr_terr = replace_na(thr_terr, 0L), ok = n_threatened == thr_terr)
say("Sanity check - recomputed matches the stored n_threatened: %s (%d of %d)",
    all(chkA$ok), sum(chkA$ok), nrow(chkA))

# --- B. plus marine ----------------------------------------------------------
mar_f <- file.path(LST, "mammal_marine_by_area.csv")
thr_marine <- if (file.exists(mar_f)) {
  read.csv(mar_f, fileEncoding = "UTF-8") %>% filter(layer == "pa") %>%
    mutate(area_code = as.character(area_code)) %>%
    select(area_code, marine_spp_list) %>% expl("marine_spp_list") %>%
    select(area_code, sci_name) %>% left_join(cat_of, by = "sci_name") %>%
    filter(category %in% THR) %>% count(area_code, name = "thr_marine")
} else tibble(area_code = character(), thr_marine = integer())
say("Areas gaining a threatened MARINE species: %d", nrow(thr_marine))

# --- C. the full 815 MDD set, categories as assigned NOW --------------------
mdd_long <- as_tibble(read_parquet(file.path(LST, "cache/mdd_richness_summary.parquet"))) %>%
  filter(layer == "pa") %>% select(area_code, spp_list) %>%
  mutate(area_code = as.character(area_code)) %>% expl("spp_list") %>%
  select(area_code, sci_name) %>%
  left_join(xw %>% select(sci_name = sci_name_mdd, sci_name_iucn), by = "sci_name") %>%
  left_join(spp %>% select(sci_name_iucn = sci_name, category), by = "sci_name_iucn") %>%
  mutate(category = replace_na(category, "NE"))
thr_mdd <- mdd_long %>% filter(category %in% THR) %>% count(area_code, name = "thr_mdd815")

# --- D. what Report No. 01 would have counted: 815 with the OLD, unguarded
#        crosswalk, i.e. the two false EN bats restored -----------------------
FALSE_EN <- c("Artibeus ravus", "Chiroderma gorgasi")
thr_old <- mdd_long %>%
  mutate(category_old = if_else(sci_name %in% FALSE_EN, "EN", category)) %>%
  filter(category_old %in% THR) %>% count(area_code, name = "thr_old")

# =============================================================================
# ASSEMBLE
# =============================================================================
all4 <- pa %>% select(area_code, norm_name, pais) %>%
  left_join(thr_terr,   by = "area_code") %>%
  left_join(thr_marine, by = "area_code") %>%
  left_join(thr_mdd,    by = "area_code") %>%
  left_join(thr_old,    by = "area_code") %>%
  mutate(across(c(thr_terr, thr_marine, thr_mdd815, thr_old), ~replace_na(.x, 0L)),
         thr_incl_marine = thr_terr + thr_marine)

say("\n=================================================================")
say(" THREATENED SPECIES PER AREA, FOUR DEFINITIONS - TOP 15")
say("=================================================================")
say("  thr_terr        IUCN 674, marine excluded  (the parquet column, our bar)")
say("  thr_incl_marine IUCN 700, marine included")
say("  thr_mdd815      all 815 MDD taxa, current categories")
say("  thr_old         815 with the two false EN bats restored (Report No.01)")
print(as.data.frame(all4 %>% arrange(desc(thr_old)) %>%
  transmute(norm_name = str_trunc(norm_name, 38), pais,
            thr_terr, thr_incl_marine, thr_mdd815, thr_old) %>% head(15)),
  row.names = FALSE)

# --- head to head against the published eight -------------------------------
r1 <- tribble(~key, ~r1,
  "ACMUS EL CHACO", 19, "ACMUS CASCALES", 19, "FLOR DEL VALLE", 17,
  "CUCHILLAS DE EL TIGRE, EL CALON Y LA OSA", 17,
  "ACUS PROVINCIAL DE PASTAZA", 17, "TARIMIAT PUJUTAI NUNKA", 16,
  "PARAMO DE VIDA MAITAMA - SONSON", 16, "COMUNAL TAMSHIYACU TAHUAYO", 15)

say("\n=================================================================")
say(" HEAD TO HEAD WITH REPORT No.01's PUBLISHED EIGHT")
say("=================================================================")
hh <- all4 %>% mutate(key = toupper(str_squish(norm_name))) %>%
  inner_join(r1, by = "key") %>%
  transmute(norm_name = str_trunc(norm_name, 38), report1 = r1,
            thr_old, thr_mdd815, thr_incl_marine, thr_terr,
            gap_old = thr_old - r1) %>%
  arrange(desc(report1))
print(as.data.frame(hh), row.names = FALSE)
say("\n  If thr_old lands close to report1, the difference is fully explained by")
say("  (i) the marine exclusion, (ii) the two false EN bats, (iii) the 815 vs 674")
say("  denominator. Any residual is Red List reassessment.")

# =============================================================================
# SPECIES-LEVEL EXPLANATION FOR THE BIGGEST MOVERS
# =============================================================================
say("\n=================================================================")
say(" WHICH SPECIES ACCOUNT FOR THE DROP?")
say("=================================================================")
movers <- hh %>% filter(gap_old != 0 | thr_terr < report1 - 2) %>%
  slice_head(n = 5) %>% pull(norm_name)

for (nm in movers) {
  ac <- all4$area_code[str_trunc(all4$norm_name, 38) == nm][1]
  if (is.na(ac)) next
  say("\n--- %s ---", nm)
  in_mdd  <- mdd_long %>% filter(area_code == ac, category %in% THR) %>% pull(sci_name)
  in_terr <- iucn_terr %>% filter(area_code == ac, category %in% THR) %>% pull(sci_name)
  mar_here <- if (nrow(thr_marine)) {
    read.csv(mar_f, fileEncoding = "UTF-8") %>% filter(layer == "pa",
      as.character(area_code) == ac) %>% expl("marine_spp_list") %>%
      left_join(cat_of, by = "sci_name") %>% filter(category %in% THR) %>% pull(sci_name)
  } else character(0)

  say("  threatened on the MDD 815 set : %d", length(in_mdd))
  say("  threatened on the IUCN 674 set: %d", length(in_terr))
  if (length(mar_here)) say("  marine threatened excluded    : %s",
                            paste(mar_here, collapse = ", "))
  lost <- setdiff(in_mdd, in_terr)
  if (length(lost)) say("  in MDD set but not IUCN set   : %s",
                        paste(str_trunc(lost, 30), collapse = ", "))
  fe <- intersect(FALSE_EN, c(in_mdd, in_terr))
  if (length(fe)) say("  FALSE-EN bat present here     : %s", paste(fe, collapse = ", "))
}

say("\n=================================================================")
say(" WHICH DEFINITION SHOULD THE REPORT USE?")
say("=================================================================")
say("  The Canva threatened bar and map currently use thr_terr (IUCN 674,")
say("  marine excluded). That is defensible and consistent with the threatened")
say("  map, but it is NOT the definition Report No. 01 used, so the two reports")
say("  will disagree on this panel unless the caption says which is which.")
say("  Options:")
say("    (a) keep thr_terr and caption it 'terrestrial and freshwater species,")
say("        IUCN Red List assessed' - cleanest, matches the map; or")
say("    (b) switch to thr_incl_marine for continuity with Report No. 01's")
say("        all-ranges framing, and accept that a coastal reserve's count")
say("        includes whales whose ocean-basin polygon clips the boundary.")
say("  I would take (a) and state the difference in one line.")
