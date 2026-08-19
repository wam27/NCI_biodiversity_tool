# =============================================================================
# check_report1_vs_current.R
# Reconcile the mammal figures published in Report No. 01 (Dec 2025, page 5)
# against the current v15 range pipeline and v7.1 occurrence pipeline.
# =============================================================================
# RUN THIS BEFORE WRITING ANYTHING. Report No. 01 is already published; if the
# new report contradicts it without explanation, both lose credibility. Either
# we confirm the old figures, or we state plainly what changed and why.
#
# THE ONE THAT MATTERS MOST
#   Report No. 01 : 815 species, 10% threatened  -> about 82 threatened species
#   Current v15   : 674 species, 202 threatened  -> 30%
#   A factor of 2.5 is far too large to be taxonomy or filters. Resolve it here.
# =============================================================================

setwd("Z:/NCI_2026")   # or D:/Projects2026/NCI_2026/
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(stringr); library(arrow); library(data.table)
})
say <- function(...) cat(sprintf(...), "\n", sep = "")

RNG <- "Data/Ranges/MAMMALS_IUCN/output_ranges/master_mammal_ranges_iucn.parquet"
SPP <- "Data/Lists/List of Mammals/mam_spp_slim.parquet"
OCC <- "Data/Occurrences/MAMMALS_GBIF/output"

met <- as_tibble(read_parquet(RNG))
spp <- as_tibble(read_parquet(SPP))
pa  <- met |> filter(layer == "pa")

# Species actually predicted inside the 185 protected areas
pa_names <- unique(trimws(unlist(strsplit(paste(pa$spp_list, collapse = "; "), ";\\s*"))))
pa_names <- pa_names[nchar(pa_names) > 0]
net <- spp |> filter(sci_name %in% pa_names)

say("\n============================================================")
say(" REPORT No.01 (Dec 2025)  vs  CURRENT PIPELINE")
say("============================================================")

# ---------------------------------------------------------------------------
# 1. HEADLINE COUNTS
# ---------------------------------------------------------------------------
say("\n--- 1. SPECIES AND FAMILIES ---")
say("Report No.01 : 815 species | 54 families | Cricetidae 201 | Phyllostomidae 145")
say("Current IUCN : %d species | %d families", nrow(net), n_distinct(net$family))
fam <- net |> count(family, sort = TRUE) |> head(4)
for (i in seq_len(nrow(fam))) say("   %-18s %d spp", fam$family[i], fam$n[i])
if ("richness_mdd" %in% names(pa)) {
  mdd_tot <- max(met$richness_mdd[met$layer == "country"], na.rm = TRUE)
  say("Current MDD  : ~%d species in the country layer (the 815-comparable figure)", mdd_tot)
}
say("EXPECTED: the 815 reconciles against the MDD side, not the IUCN backbone.")

# ---------------------------------------------------------------------------
# 2. THE THREATENED DISCREPANCY  — the important block
# ---------------------------------------------------------------------------
say("\n--- 2. THREAT STATUS (the 10%% vs 30%% problem) ---")
cat_tab <- net |> mutate(category = factor(category,
             levels = c("CR","EN","VU","NT","LC","DD","NE"))) |>
  count(category, .drop = FALSE) |> mutate(pct = round(100 * n / sum(n), 1))
print(as.data.frame(cat_tab), row.names = FALSE)

n_thr <- sum(net$category %in% c("CR","EN","VU"))
say("\nCurrent: %d threatened of %d = %.1f%%", n_thr, nrow(net), 100 * n_thr / nrow(net))
say("Report No.01 donut: LC 63 | DD 12 | NE 11 | VU 6 | NT 4 | EN 3 | CR 1")
say("  -> Report No.01 threatened = 6+3+1 = 10%% of 815 = about 82 species")

# Recompute the current share on the REPORT No.01 DENOMINATOR: all MDD taxa,
# including DD and never-assessed. If the current pipeline's threatened count is
# right, this is where the two should converge.
say("\nSame calculation on an 815-style denominator:")
gapf <- "Data/Lists/List of Mammals/mammal_assessment_gap_species.csv"
if (file.exists(gapf)) {
  gs <- read.csv(gapf, stringsAsFactors = FALSE)
  n_never <- sum(gs$gap_type != "Data Deficient")
  n_dd_g  <- sum(gs$gap_type == "Data Deficient")
  denom   <- nrow(net) + n_never
  say("  IUCN-assessed species in PAs      : %d", nrow(net))
  say("  + never assessed (MDD-only)       : %d", n_never)
  say("  = MDD-style denominator           : %d   (Report No.01 said 815)", denom)
  say("  threatened / MDD denominator      : %.1f%%", 100 * n_thr / denom)
  say("  Data Deficient                    : %d", n_dd_g)
}
say("\nIF THE GAP SURVIVES THIS, the difference is real and one of two things:")
say("  (a) Report No.01 counted only CR+EN, or used an older Red List version, or")
say("  (b) Report No.01's species list carried categories from the MDD 1.2-era")
say("      crosswalk, which we now know mis-assigned categories across families")
say("      (the v11/v12 pass-4 bug: a bat inheriting a rat's category).")
say("  (b) is the likelier explanation and is TESTABLE: check whether the old")
say("  list assigned LC to species the current pipeline calls EN or VU.")

# ---------------------------------------------------------------------------
# 3. TOP AREAS
# ---------------------------------------------------------------------------
say("\n--- 3. TOP AREAS BY RICHNESS ---")
r1_top <- tribble(
  ~norm_name,                    ~r1,
  "ACUS PROVINCIAL DE PASTAZA",   274,
  "TARIMIAT PUJUTAI NUNKA",       253,
  "Pisaca",                       245,
  "ACUS PROVINCIAL DE ZAMORA CHINCHIPE", 233,
  "ACMUS EL CHACO",               233,
  "Comunal Tamshiyacu Tahuayo",   223,
  "ACUS PABLO SEXTO",             223,
  "ACMUS PALORA",                 222,
  "ACMUS QUIJOS",                 221,
  "ACMUS HUAMBOYA",               220)

cur <- pa |> select(norm_name, richness) |> mutate(key = toupper(str_squish(norm_name)))
cmp <- r1_top |> mutate(key = toupper(str_squish(norm_name))) |>
  left_join(cur |> select(key, richness), by = "key") |>
  mutate(diff = richness - r1, pct = round(100 * diff / r1, 1)) |>
  select(area = norm_name, report1 = r1, current = richness, diff, pct)
print(as.data.frame(cmp), row.names = FALSE)
say("Unmatched names above mean the norm_name changed between versions - check by hand.")

# ---------------------------------------------------------------------------
# 4. SPECIES PER COUNTRY  (species inside NCI areas, per country)
# ---------------------------------------------------------------------------
say("\n--- 4. SPECIES PER COUNTRY (inside NCI areas) ---")
say("Report No.01: Peru 432 | Ecuador 431 | Colombia 377 | Bolivia 275 | Mexico 95")
ctry <- pa |> filter(!is.na(pais)) |> select(pais, spp_list) |>
  mutate(s = strsplit(as.character(spp_list), ";\\s*")) |>
  unnest(s) |> mutate(s = trimws(s)) |> filter(nchar(s) > 0) |>
  group_by(pais) |> summarise(current = n_distinct(s), .groups = "drop") |>
  arrange(desc(current))
print(as.data.frame(ctry), row.names = FALSE)

# ---------------------------------------------------------------------------
# 5. POPULATION TRENDS
# ---------------------------------------------------------------------------
say("\n--- 5. POPULATION TRENDS ---")
say("Report No.01: Unknown 50%% | Stable 27%% | Decreasing 21%% | Increasing 2%%")
tr <- net |> mutate(t = if_else(population_trend %in% c("Decreasing","Increasing","Stable"),
                                population_trend, "Unknown")) |>
  count(t) |> mutate(pct = round(100 * n / sum(n), 1)) |> arrange(desc(n))
print(as.data.frame(tr), row.names = FALSE)

# ---------------------------------------------------------------------------
# 6. OCCURRENCE SIDE  (new - Report No.01 had no occurrence analysis)
# ---------------------------------------------------------------------------
say("\n--- 6. OCCURRENCE SIDE (new in this report) ---")
of <- file.path(OCC, "occ_records_in_areas.csv.gz")
if (file.exists(of)) {
  recs <- fread(of)[layer == "pa" & !is.na(iucn_name)]
  say("Species documented by a record inside a protected area : %d", uniqueN(recs$iucn_name))
  say("Records inside protected areas                         : %s",
      format(nrow(recs), big.mark = ","))
  say("Protected areas with at least one record               : %d of %d",
      uniqueN(recs$area_code), nrow(pa))
  obs <- spp |> filter(sci_name %in% unique(recs$iucn_name))
  say("Threatened among documented species                    : %d (%.1f%%)",
      sum(obs$category %in% c("CR","EN","VU")),
      100 * mean(obs$category %in% c("CR","EN","VU")))
  say("Families documented                                    : %d", n_distinct(obs$family))
} else say("[skip] occurrence records file not found.")

say("\n============================================================")
say("PASTE THIS WHOLE OUTPUT BACK. Any row where Report No.01 and the current")
say("pipeline disagree by more than a few percent needs a sentence in the")
say("report explaining the change - silence would look like an error.")
say("============================================================")
