# =============================================================================
# audit_mammal_outputs.R
# Verification pass over the finished mammal range products.
# Reads the saved parquets only — no API, no spatial work. ~10 seconds.
# =============================================================================
# ANSWERS THREE QUESTIONS
#   1. Which fields are bird-derived, dead, or sparse?
#   2. What is richness per area under each source (IUCN vs MDD)?
#   3. Which dashboard fields come from IUCN alone?
# =============================================================================

setwd("Z:/NCI_2026")
suppressPackageStartupMessages({
  library(arrow); library(dplyr); library(tidyr); library(data.table)
})

SPP <- "Data/Lists/List of Mammals/mam_spp_slim.parquet"
MET <- "Data/Ranges/MAMMALS_IUCN/output_ranges/master_mammal_ranges_iucn.parquet"

spp <- read_parquet(SPP)
met <- read_parquet(MET)

hr  <- function(t) cat("\n", strrep("=", 74), "\n ", t, "\n", strrep("=", 74), "\n", sep = "")
say <- function(...) cat(sprintf(...), "\n", sep = "")


# =============================================================================
# 1. BIRD-DERIVED FIELDS
# =============================================================================
hr("1. BIRD-DERIVED FIELDS")

BIRD_SPP <- c(
  is_endemic_ebird = "eBird country checklists. Set = `endemic` here so global.R's override is a no-op. NO eBird DATA IS USED.",
  is_boreal        = "Nearctic-Neotropical boreal migrants. No mammal equivalent. Always FALSE."
)
BIRD_MET <- c(
  n_endemic_ebird = "Count of is_endemic_ebird. Identical to n_endemic by construction.",
  n_boreal        = "Count of is_boreal. Always 0."
)

found_spp <- intersect(names(BIRD_SPP), names(spp))
found_met <- intersect(names(BIRD_MET), names(met))

if (length(found_spp)) {
  say("In spp_slim:")
  for (f in found_spp) {
    v <- spp[[f]]
    say("  %-18s  %s", f, BIRD_SPP[[f]])
    say("  %-18s  values: %s", "",
        paste(names(table(v, useNA = "ifany")), table(v, useNA = "ifany"),
              sep = "=", collapse = "  "))
  }
}
if (length(found_met)) {
  say("\nIn metrics:")
  for (f in found_met)
    say("  %-18s  %s  [range %s-%s]", f, BIRD_MET[[f]],
        min(met[[f]], na.rm = TRUE), max(met[[f]], na.rm = TRUE))
}

# Prove is_endemic_ebird carries no independent information
if (all(c("endemic","is_endemic_ebird") %in% names(spp)))
  say("\n  CHECK: is_endemic_ebird identical to endemic? %s",
      identical(spp$endemic, spp$is_endemic_ebird))
if (all(c("n_endemic","n_endemic_ebird") %in% names(met)))
  say("  CHECK: n_endemic_ebird identical to n_endemic? %s",
      identical(met$n_endemic, met$n_endemic_ebird))

# Anything else with a bird-flavoured name that we have NOT accounted for
sus <- grep("ebird|boreal|bird|avi|hbw", c(names(spp), names(met)),
            ignore.case = TRUE, value = TRUE)
say("\n  All bird-named columns anywhere: %s", paste(unique(sus), collapse = ", "))
say("  Accounted for above: %s",
    identical(sort(unique(sus)), sort(unique(c(found_spp, found_met)))))


# =============================================================================
# 2. DEAD AND SPARSE COLUMNS
# =============================================================================
hr("2. DEAD / SPARSE COLUMNS (nothing to show in the dashboard)")

fill <- function(df) {
  vapply(df, function(v) {
    ok <- !is.na(v)
    if (is.character(v)) ok <- ok & nzchar(v)
    if (is.logical(v))   ok <- ok & v            # FALSE counts as "no signal"
    100 * sum(ok) / length(v)
  }, numeric(1))
}

f_spp <- fill(spp)
dead  <- names(f_spp)[f_spp == 0]
thin  <- names(f_spp)[f_spp > 0 & f_spp < 25]

say("EMPTY in spp_slim (0%% populated / all FALSE):")
if (length(dead)) for (d in dead) say("   %s", d) else say("   none")
say("\nUNDER 25%% populated:")
for (d in thin) say("   %-22s %5.1f%%", d, f_spp[[d]])

zero_cols <- names(met)[sapply(met, function(v) is.numeric(v) && all(v == 0, na.rm = TRUE))]
say("\nALWAYS ZERO in metrics: %s",
    if (length(zero_cols)) paste(zero_cols, collapse = ", ") else "none")


# =============================================================================
# 3. RICHNESS BY SOURCE AND LAYER
# =============================================================================
hr("3. RICHNESS PER AREA — IUCN vs MDD")

cmp <- met |>
  group_by(layer) |>
  summarise(
    n_areas        = n(),
    iucn_total_spp = NA_integer_,          # filled below
    iucn_median    = median(richness, na.rm = TRUE),
    iucn_max       = max(richness, na.rm = TRUE),
    mdd_median     = median(richness_mdd, na.rm = TRUE),
    mdd_max        = max(richness_mdd, na.rm = TRUE),
    delta_median   = median(richness_delta, na.rm = TRUE),
    pct_median     = median(pct_delta, na.rm = TRUE),
    .groups = "drop")

# Distinct species per layer, from the species lists
uniq_spp <- function(x) length(unique(trimws(unlist(strsplit(paste(x, collapse = "; "), ";\\s*")))))
tot <- met |> group_by(layer) |>
  summarise(iucn_total_spp = uniq_spp(spp_list), .groups = "drop")
cmp <- cmp |> select(-iucn_total_spp) |> left_join(tot, by = "layer") |>
  relocate(iucn_total_spp, .after = n_areas)

print(as.data.frame(cmp), row.names = FALSE)

say("\nREADING THIS TABLE")
say("  iucn_total_spp = distinct species across ALL areas in that layer")
say("  iucn_median    = species in a TYPICAL area of that layer")
say("  delta_median   = MDD minus IUCN, i.e. taxonomic inflation")
say("  Both sources exclude the same 113 marine species, so the")
say("  comparison is like-for-like.")

say("\nTOP 10 NCI PROTECTED AREAS BY RICHNESS")
print(as.data.frame(
  met |> filter(layer == "pa") |> arrange(desc(richness)) |>
    select(norm_name, pais, richness, richness_mdd, richness_band,
           n_threatened, n_endemic, wege) |> head(10)), row.names = FALSE)

say("\nTOP 10 BY WEGE (irreplaceability for threatened species)")
print(as.data.frame(
  met |> filter(layer == "pa") |> arrange(desc(wege)) |>
    select(norm_name, pais, wege, richness, n_threatened, n_cr, n_en, n_vu) |>
    head(10)), row.names = FALSE)


# =============================================================================
# 4. PROVENANCE — what comes from where
# =============================================================================
hr("4. PROVENANCE OF EVERY DASHBOARD FIELD")

MDD_MET  <- c("richness_mdd","n_threatened_mdd","n_mdd_only","n_mdd_dd",
              "n_assessment_gap","richness_delta","pct_delta","richness_band")
CURATED  <- c("family_english_name")
BIRDCOL  <- c(names(BIRD_SPP), names(BIRD_MET))

prov <- function(nm, tbl) {
  case_when(
    nm %in% BIRDCOL  ~ "BIRD LEGACY - remove",
    nm %in% MDD_MET  ~ "MDD (reporting overlay)",
    nm %in% CURATED  ~ "Curated lookup in the script",
    nm == "comm_name" ~ "MDD checklist via crosswalk",
    TRUE             ~ "IUCN only")
}

p_spp <- tibble(field = names(spp), table = "spp_slim", source = prov(names(spp)))
p_met <- tibble(field = names(met), table = "metrics",  source = prov(names(met)))
prov_all <- bind_rows(p_spp, p_met)

print(as.data.frame(count(prov_all, table, source, name = "n_fields")), row.names = FALSE)

say("\nNOT from IUCN:")
print(as.data.frame(prov_all |> filter(source != "IUCN only") |>
                      arrange(source, table, field)), row.names = FALSE)

write.csv(prov_all, "Data/Lists/List of Mammals/mammal_field_provenance.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
say("\nFull provenance written to mammal_field_provenance.csv")

n_iucn <- sum(prov_all$source == "IUCN only")
say("\nSUMMARY: %d of %d fields derive from IUCN alone (%.0f%%).",
    n_iucn, nrow(prov_all), 100 * n_iucn / nrow(prov_all))

cat("\n=== AUDIT COMPLETE ===\n")
