# =============================================================================
# check_threatened_final.R
# Definitive per-area threatened counts, with every correction applied.
# =============================================================================
# WHAT HAS CHANGED SINCE check_threatened_by_area.R
#   1. The MDD synonym patch gave 9 previously-NE species a category. One of
#      them - Aotus nancymai / Aotus nancymaae - is VU, so every area holding
#      it gains a threatened species on the MDD side. The old thr_mdd815
#      numbers are stale.
#   2. MDD's ranges are confirmed as Lynx/HMW (Sica et al. 2021), independent
#      of IUCN. So the IUCN-vs-MDD per-area disagreement is two cartographies
#      differing, not a naming artefact. Neither is "the correction" of the
#      other and the report has to pick one and say so.
#
# THE CONSISTENCY PROBLEM THIS ALSO SETTLES
#   Page 1 currently mixes denominators: the donut and trends are drawn on the
#   815 MDD species, while the threatened map and top-10 bar are drawn on the
#   674 IUCN terrestrial species. A reader who reads "76 threatened" off the
#   donut and then sees a map topping out at 18 cannot reconcile them.
#   This script computes both and writes BOTH sets of panels so the choice is
#   made on the page, not by accident.
# =============================================================================

library(tidyverse); library(sf); library(rnaturalearth); library(viridis); library(arrow)

setwd("Z:/NCI_2026")
OUT <- "Docs/Report_supp/Mammals"
LST <- "Data/Lists/List of Mammals"
say <- function(...) cat(sprintf(...), "\n", sep = "")
THR <- c("CR","EN","VU")

met <- as_tibble(read_parquet(
  "Data/Ranges/MAMMALS_IUCN/output_ranges/master_mammal_ranges_iucn.parquet"))
pa  <- met %>% filter(layer == "pa")
spp <- as_tibble(read_parquet(file.path(LST, "mam_spp_slim.parquet")))
xw  <- read.csv(file.path(LST, "mammal_taxonomy_reconciliation.csv"),
                stringsAsFactors = FALSE) %>% as_tibble()
res <- read.csv(file.path(LST, "mammal_mdd_species_resolved.csv"),
                stringsAsFactors = FALSE) %>% as_tibble() %>%
  select(sci_name, cat_res = category)
syn <- read.csv(file.path(LST, "mammal_manual_synonyms.csv"),
                stringsAsFactors = FALSE) %>% as_tibble() %>%
  transmute(sci_name = trimws(sci_name_mdd), syn_iucn = trimws(sci_name_iucn))

pa_sf <- st_read("Data/Protected_Areas/NCI_CA/202510_NCI_UdC_clean.gpkg", quiet = TRUE)
pa_sf$area_code <- as.character(pa_sf$area_code)
pa_meta <- pa_sf %>% st_drop_geometry() %>%
  transmute(area_code, pais, norm_name,
            categoria = if ("categoria" %in% names(.)) categoria else NA_character_)
dupes <- pa_meta %>% count(norm_name) %>% filter(n > 1) %>% pull(norm_name)
pa_meta <- pa_meta %>%
  mutate(label = if_else(norm_name %in% dupes,
                         paste0(str_to_title(norm_name), " (",
                                str_trunc(coalesce(categoria, area_code), 20), ")"),
                         str_to_title(norm_name)))

expl <- function(df, col) df %>%
  mutate(s = strsplit(as.character(.data[[col]]), ";\\s*")) %>% unnest(s) %>%
  mutate(sci_name = trimws(s)) %>% filter(nchar(sci_name) > 0)

# =============================================================================
# 1. THE THREE SPECIES-BY-AREA TABLES
# =============================================================================
cat_of <- spp %>% select(sci_name, category)

# --- A. IUCN 674 terrestrial ------------------------------------------------
A <- expl(pa %>% select(area_code, spp_list), "spp_list") %>%
  select(area_code, sci_name) %>% left_join(cat_of, by = "sci_name")

# --- B. IUCN 700, marine added ----------------------------------------------
mar_f <- file.path(LST, "mammal_marine_by_area.csv")
B <- if (file.exists(mar_f)) {
  bind_rows(A, read.csv(mar_f, fileEncoding = "UTF-8") %>% filter(layer == "pa") %>%
    mutate(area_code = as.character(area_code)) %>%
    select(area_code, marine_spp_list) %>% expl("marine_spp_list") %>%
    select(area_code, sci_name) %>% left_join(cat_of, by = "sci_name")) %>% distinct()
} else A

# --- C. MDD 815, WITH the synonym corrections -------------------------------
C <- as_tibble(read_parquet(file.path(LST, "cache/mdd_richness_summary.parquet"))) %>%
  filter(layer == "pa") %>% select(area_code, spp_list) %>%
  mutate(area_code = as.character(area_code)) %>% expl("spp_list") %>%
  select(area_code, sci_name) %>%
  left_join(res, by = "sci_name") %>%
  left_join(xw %>% select(sci_name = sci_name_mdd, sci_name_iucn), by = "sci_name") %>%
  left_join(syn, by = "sci_name") %>%
  mutate(iucn_key = coalesce(na_if(sci_name_iucn, ""), syn_iucn)) %>%
  left_join(spp %>% select(iucn_key = sci_name, cat_iucn = category), by = "iucn_key") %>%
  # "NE" is a sentinel in the resolved file, not a missing value - see v16 note
  mutate(cat_res_clean = na_if(na_if(cat_res, ""), "NE"),
         category = coalesce(cat_res_clean, na_if(cat_iucn, ""), "NE")) %>%
  select(area_code, sci_name, category)

thr <- function(d, nm) d %>% filter(category %in% THR) %>% count(area_code, name = nm)

all3 <- pa_meta %>%
  left_join(thr(A, "iucn674"), by = "area_code") %>%
  left_join(thr(B, "iucn700"), by = "area_code") %>%
  left_join(thr(C, "mdd815"),  by = "area_code") %>%
  mutate(across(c(iucn674, iucn700, mdd815), ~replace_na(.x, 0L)))

say("\n=================================================================")
say(" NETWORK TOTALS - threatened species across the whole network")
say("=================================================================")
say("  IUCN 674 terrestrial : %d", n_distinct(A$sci_name[A$category %in% THR]))
say("  IUCN 700 with marine : %d", n_distinct(B$sci_name[B$category %in% THR]))
say("  MDD 815 with synonyms: %d", n_distinct(C$sci_name[C$category %in% THR]))
say("  (the donut on page 1 says 76 of 815 = 9.3%%)")

# --- did the synonym patch move any area? -----------------------------------
say("\n--- EFFECT OF THE SYNONYM PATCH ON THE MDD SIDE ---")
C_old <- C %>% mutate(category = if_else(sci_name == "Aotus nancymai", "NE", category))
moved <- all3 %>%
  left_join(thr(C_old, "mdd815_old"), by = "area_code") %>%
  mutate(mdd815_old = replace_na(mdd815_old, 0L)) %>%
  filter(mdd815 != mdd815_old)
say("  Areas whose MDD threatened count changed: %d", nrow(moved))
if (nrow(moved)) print(as.data.frame(moved %>%
  transmute(norm_name, pais, was = mdd815_old, now = mdd815)), row.names = FALSE)

# =============================================================================
# 2. TOP 10 UNDER EACH DEFINITION
# =============================================================================
top10 <- function(col) all3 %>% arrange(desc(.data[[col]]), norm_name) %>%
  transmute(rank = row_number(), area = str_trunc(norm_name, 40), pais,
            n = .data[[col]]) %>% head(10)

say("\n=================================================================")
say(" TOP 10 BY THREATENED SPECIES - IUCN 674 (current Canva panel)")
say("=================================================================")
print(as.data.frame(top10("iucn674")), row.names = FALSE)

say("\n=================================================================")
say(" TOP 10 BY THREATENED SPECIES - MDD 815 (matches the donut)")
say("=================================================================")
print(as.data.frame(top10("mdd815")), row.names = FALSE)

# --- how much does the ranking actually change? ----------------------------
t1 <- all3 %>% slice_max(iucn674, n = 10, with_ties = FALSE) %>% pull(area_code)
t2 <- all3 %>% slice_max(mdd815,  n = 10, with_ties = FALSE) %>% pull(area_code)
say("\n  Areas in BOTH top tens : %d of 10", length(intersect(t1, t2)))
say("  Only in the IUCN top 10: %s",
    paste(str_trunc(all3$norm_name[match(setdiff(t1, t2), all3$area_code)], 30),
          collapse = " | "))
say("  Only in the MDD top 10 : %s",
    paste(str_trunc(all3$norm_name[match(setdiff(t2, t1), all3$area_code)], 30),
          collapse = " | "))

say("\n  Biggest movers (MDD minus IUCN):")
print(as.data.frame(all3 %>% mutate(gap = mdd815 - iucn674) %>%
  arrange(desc(gap)) %>%
  transmute(norm_name = str_trunc(norm_name, 40), pais, iucn674, mdd815, gap) %>%
  head(10)), row.names = FALSE)

write.csv(all3 %>% select(area_code, norm_name, pais, iucn674, iucn700, mdd815),
          file.path(OUT, "threatened_by_area_three_definitions.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
say("\n  -> threatened_by_area_three_definitions.csv")

# =============================================================================
# 3. PANELS ON THE MDD 815 DEFINITION  (so page 1 is internally consistent)
# =============================================================================
# Written with an _mdd815 suffix so the existing IUCN panels are not destroyed.
# Choose one pair on the page; do not mix.
say("\n=================================================================")
say(" WRITING PANELS ON THE 815 DEFINITION")
say("=================================================================")

bars <- all3 %>% slice_max(mdd815, n = 10, with_ties = FALSE) %>%
  mutate(label = fct_reorder(label, mdd815)) %>%
  ggplot(aes(mdd815, label, fill = mdd815)) +
  geom_col(width = 0.72) +
  geom_text(aes(label = mdd815), hjust = -0.3, size = 5.5, colour = "grey15") +
  scale_fill_viridis_c(option = "rocket", direction = -1, guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.2))) +
  labs(x = "Threatened species", y = "") +
  theme_minimal(base_size = 10) +
  theme(axis.text.y = element_text(size = 15), axis.text.x = element_text(size = 13),
        panel.grid = element_blank())
ggsave(file.path(OUT, "rng_IUCN_PA_top10_mdd815.png"), bars,
       width = 10, height = 5, dpi = 300, bg = "white")
say("  rng_IUCN_PA_top10_mdd815.png")

AND <- c("Colombia","Ecuador","Perú","Peru","Bolivia")
bm <- ne_countries(scale = "medium", returnclass = "sf") %>%
  filter(admin %in% c("Colombia","Ecuador","Peru","Bolivia"))
map_dat <- pa_sf %>% left_join(all3 %>% select(area_code, mdd815), by = "area_code")

p <- ggplot() +
  geom_sf(data = bm, fill = "gray90", color = "white") +
  geom_sf(data = map_dat %>% filter(pais %in% AND, mdd815 > 0),
          aes(fill = mdd815), color = NA) +
  scale_fill_viridis_c(option = "rocket", direction = -1) +
  theme_minimal() +
  theme(panel.grid = element_blank(), axis.title = element_blank(),
        axis.text = element_blank(),
        legend.title = element_text(size = 14), legend.text = element_text(size = 12)) +
  labs(fill = "Threatened\nspecies")
ggsave(file.path(OUT, "rng_IUCN_NAndes_mdd815.png"), p,
       width = 8, height = 6, dpi = 300, bg = "white")
say("  rng_IUCN_NAndes_mdd815.png")

# =============================================================================
# 4. WHICH TO USE
# =============================================================================
say("\n=================================================================")
say(" RECOMMENDATION")
say("=================================================================")
say("  Page 1's headline is 815 / 700 and its donut and trends are drawn on")
say("  the 815. If the threatened map and bar stay on the 674, the page")
say("  carries two denominators and the donut's threatened count cannot be")
say("  reconciled with the map.")
say("")
say("  USE THE _mdd815 PANELS ON PAGE 1, and caption them:")
say("    'Threatened species (CR, EN, VU) among the 815 species whose MDD")
say("     range overlaps each area. Red List categories from IUCN.'")
say("")
say("  KEEP the 674 panels for the OCCURRENCE page comparison and for any")
say("  table that quotes the IUCN backbone, clearly labelled.")
say("")
say("  DO NOT average or blend the two. They are different range datasets:")
say("  IUCN's own polygons vs Lynx/HMW polygons harmonised to MDD v1.2.")
