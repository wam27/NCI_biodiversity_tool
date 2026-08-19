# =============================================================================
# v7_1_adequacy_guard_patch.R
# Run in the SAME session, straight after build_master_data_mammals_occ_v7.R.
# Nothing is reloaded; it reuses occ_nci, cov_guild, effort, pa_ac, ghost, spp.
# =============================================================================
# WHY THIS EXISTS
#
# The v7 run produced this row:
#
#   guild             areas_with_records  med_species  med_coverage  med_completeness
#   arboreal_cryptic                  40            1         0.917             0.909
#
# Arboreal, nocturnal mammals cannot be better inventoried than everything else.
# Sample coverage is 0.917 there BECAUSE the median area holds ONE observed
# species. This is the v6 bug in a milder form and v7's guards did not fully
# close it.
#
# The arithmetic: coverage is
#     C = 1 - (Q1/U) * ((T-1)Q1 / ((T-1)Q1 + 2*Q2))
# When Q1 = 0 - no species seen in exactly one cell - the whole correction term
# is zero and C = 1 EXACTLY, whatever U is. Chao2 simultaneously collapses to
# S_obs, so completeness = S_obs/S_Chao2 = 1 as well. Both of v7's measures are
# degenerate on the same condition, so pairing them does not help: they agree
# because they are the same quantity in disguise, not because the inventory is
# good.
#
# Concretely, from the v7 output: Mata de Palma holds 21 records in total and
# was classified "adequate" for arboreal_cryptic. Entre Rios holds 138. Neither
# can support a claim about which nocturnal arboreal mammals are present.
#
# THE FIX. Three additions, all conventional:
#   1. A minimum number of DETECTIONS (species x cell incidences, U). Coverage
#      is an estimate of sample completeness and is unstable at small U; Chao &
#      Jost (2012 Ecology 93:2533) derive it under the assumption of a
#      reasonably sized reference sample. 20 is a floor, not an optimum.
#   2. A minimum of 5 sampled cells, not 3. Incidence-based estimators need
#      replicate sampling units; Colwell & Coddington (1994 Phil Trans R Soc B
#      345:101) and Chao et al. (2014 Ecol Monogr 84:45) both treat very small
#      T as uninformative.
#   3. An explicit "degenerate" class for Q1 = 0 with a small sample, so those
#      areas are visible rather than silently promoted to "adequate".
#
# It also fixes three guild assignments that fell through v7's rules, and
# prints EVERY family that reached the catch-all so you can audit the rest.
# =============================================================================

say("\n\n")
hr("v7.1 PATCH - closing the small-sample adequacy artefact")

# -----------------------------------------------------------------------------
# 1. NEW THRESHOLDS
# -----------------------------------------------------------------------------
CFG$min_detections_adequate <- 20   # species x cell incidences, U
CFG$min_cells_adequate      <- 5    # was 3

say("New guards: minimum detections %d | minimum cells %d",
    CFG$min_detections_adequate, CFG$min_cells_adequate)
say("Unchanged:  coverage >= %.2f | completeness >= %.2f | species >= %d",
    CFG$cov_adequate, CFG$comp_adequate, CFG$min_spp_adequate)


# -----------------------------------------------------------------------------
# 2. GUILD FIXES - three families/genera fell through v7's rules
# -----------------------------------------------------------------------------
# v7 ended with a catch-all: anything matching no rule became
# "conspicuous_terrestrial". That is the wrong default, because it is the ONLY
# guild in which an absence is treated as informative. These three are the
# Neotropical taxa it wrongly caught:
#
#   Choloepodidae  two-toed sloths. IUCN now separates them from
#                  Megalonychidae, which v7 listed; the new family name matched
#                  nothing. Arboreal and nocturnal.
#   Myocastoridae  coypu. Semi-aquatic. Listed as its own family by some
#                  authorities and folded into Echimyidae by others.
#   Lutreolina     lutrine opossums. Nocturnal, semi-aquatic, grassland and
#                  marsh. v7 caught it via Didelphidae -> conspicuous, and it
#                  then reached the field-verification shortlist on that basis.
FAM_ARBOREAL_CRYPTIC <- unique(c(FAM_ARBOREAL_CRYPTIC, "Choloepodidae"))
FAM_AQUATIC          <- unique(c(FAM_AQUATIC, "Myocastoridae"))
GEN_ARBOREAL_CRYPTIC <- unique(c(GEN_ARBOREAL_CRYPTIC, "Lutreolina"))

# Same function, but the catch-all is now VISIBLE instead of silent.
guild_of <- function(sci, mark_unassigned = FALSE) {
  fam <- spp$family[match(sci, spp$sci_name)]
  gen <- .gen(sci)
  out <- rep(NA_character_, length(sci))
  out[is.na(out) & (fam %in% FAM_AQUATIC           | gen %in% GEN_AQUATIC)]           <- "aquatic"
  out[is.na(out) &  fam %in% FAM_VOLANT]                                              <- "volant"
  out[is.na(out) &  fam %in% FAM_FOSSORIAL]                                           <- "fossorial"
  out[is.na(out) & (gen %in% GEN_ARBOREAL_CRYPTIC  | fam %in% FAM_ARBOREAL_CRYPTIC)]  <- "arboreal_cryptic"
  out[is.na(out) & (gen %in% GEN_SMALL_TERRESTRIAL | fam %in% FAM_SMALL_TERRESTRIAL)] <- "small_terrestrial"
  out[is.na(out) &  fam %in% FAM_CONSPICUOUS]                                         <- "conspicuous_terrestrial"
  out[is.na(out)] <- if (mark_unassigned) "UNASSIGNED" else "conspicuous_terrestrial"
  out
}

# AUDIT: which families actually recorded in NCI areas hit the catch-all?
ua <- unique(occ_nci[, .(iucn_name)])[, guild_raw := guild_of(iucn_name, TRUE)]
ua <- ua[guild_raw == "UNASSIGNED"]
if (nrow(ua)) {
  ua[, family := spp$family[match(iucn_name, spp$sci_name)]]
  say("\nFAMILIES REACHING THE CATCH-ALL (recorded in NCI areas). Every one of")
  say("these is being treated as 'conspicuous_terrestrial' by default - CHECK:")
  print(as.data.frame(ua[, .(n_species = .N), by = family][order(-n_species)]),
        row.names = FALSE)
} else {
  say("\nNo recorded species reaches the catch-all. Every guild is assigned by rule.")
}

occ_nci[, guild := guild_of(iucn_name)]
guild_lookup <- data.frame(sci_name = spp$sci_name, family = spp$family,
                           guild = guild_of(spp$sci_name),
                           assigned_by_rule = guild_of(spp$sci_name, TRUE) != "UNASSIGNED",
                           stringsAsFactors = FALSE)
write.csv(guild_lookup[order(guild_lookup$guild, guild_lookup$family,
                             guild_lookup$sci_name), ],
          file.path(CFG$out_dir, "detection_guild_lookup.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
say("\nGuild counts after the fixes (all %d species in spp):", nrow(guild_lookup))
print(as.data.frame(table(guild = guild_lookup$guild,
                          by_rule = guild_lookup$assigned_by_rule)),
      row.names = FALSE)


# -----------------------------------------------------------------------------
# 3. RECOMPUTE COVERAGE WITH DETECTIONS EXPOSED
# -----------------------------------------------------------------------------
cov_guild <- rbindlist(lapply(GUILDS, function(gp) {
  d <- occ_nci[guild == gp]
  if (!nrow(d)) return(NULL)
  r <- rare_one(d, CELL)
  if (is.null(r)) return(NULL)
  r[, guild := gp][]
}), fill = TRUE)

# U = total incidences = number of distinct species-by-cell pairs.
det <- occ_nci[, .(n_detections = as.integer(uniqueN(paste0(iucn_name, "|",
                                                            get(CELL))))),
               by = .(layer, area_code, guild)]
cov_guild <- merge(cov_guild, det, by = c("layer","area_code","guild"), all.x = TRUE)
cov_guild[is.na(n_detections), n_detections := 0L]

cov_guild[, completeness := round(pmin(as.numeric(n_species_obs) /
                                       pmax(as.numeric(n_species_est), 1), 1), 3)]

# Degenerate = the estimator has no singletons to work with AND the sample is
# small, so coverage and completeness are both 1 by construction, not by
# evidence.
cov_guild[, degenerate := (Q1 == 0L) & (n_detections < CFG$min_detections_adequate)]

cov_guild[, adequacy := fifelse(
  is.na(coverage) | n_cells < CFG$min_cells_adequate |
    n_detections < CFG$min_detections_adequate,          "insufficient",
  fifelse(degenerate,                                    "degenerate estimate",
  fifelse(coverage      >= CFG$cov_adequate &
          n_species_obs >= CFG$min_spp_adequate &
          completeness  >= CFG$comp_adequate,            "adequate",
  fifelse(coverage >= CFG$cov_partial,                   "partial",
                                                         "insufficient"))))]

say("\n--- COMPLETENESS BY GUILD, v7.1 (protected areas, %s) ---", CELL)
print(as.data.frame(cov_guild[layer == "pa", .(
    areas_with_records = as.integer(.N),
    med_species        = as.numeric(median(n_species_obs)),
    med_detections     = as.numeric(median(n_detections)),
    med_coverage       = as.numeric(round(median(coverage, na.rm = TRUE), 3)),
    med_completeness   = as.numeric(round(median(completeness, na.rm = TRUE), 3)),
    n_zero_singletons  = as.integer(sum(Q1 == 0L)),
    n_adequate         = as.integer(sum(adequacy == "adequate"))),
  by = guild][order(-n_adequate)]), row.names = FALSE)
say("  n_zero_singletons is the count of areas where Q1 = 0, i.e. where BOTH")
say("  coverage and completeness are 1 by construction. Compare it with")
say("  areas_with_records to see how much of the old signal was arithmetic.")


# -----------------------------------------------------------------------------
# 4. THE SURVEY GAP, RECOMPUTED
# -----------------------------------------------------------------------------
ADQ <- c("adequate","partial","degenerate estimate","insufficient","no_records")

adeq <- merge(CJ(area_code = pa_ac, guild = GUILDS, unique = TRUE),
              cov_guild[layer == "pa", .(area_code = as.character(area_code),
                        guild, n_species_obs, n_species_est, n_cells,
                        n_detections, Q1, Q2, coverage, completeness,
                        degenerate, adequacy)],
              by = c("area_code","guild"), all.x = TRUE)
adeq[is.na(adequacy), adequacy := "no_records"]
adeq <- merge(adeq, effort[, .(area_code, norm_name)], by = "area_code", all.x = TRUE)
setcolorder(adeq, c("area_code","norm_name","guild"))

n_area_tot <- length(pa_ac)
gap <- dcast(adeq, guild ~ adequacy, value.var = "area_code", fun.aggregate = length)
for (cc in ADQ) if (!cc %in% names(gap)) gap[[cc]] <- 0L
gap <- gap[, c("guild", ADQ), with = FALSE]
gap[, pct_adequate := round(100 * adequate / n_area_tot, 1)]
setorder(gap, -adequate)

say("\n=============================================================")
say("THE SURVEY GAP v7.1: guild x all %d protected areas", n_area_tot)
say("=============================================================")
print(as.data.frame(gap), row.names = FALSE)

well_by_guild <- split(as.character(adeq[adequacy == "adequate"]$area_code),
                       adeq[adequacy == "adequate"]$guild)

ad_any <- adeq[adequacy == "adequate",
               .(guilds_adequate = paste(sort(guild), collapse = "; "),
                 n_guilds = as.integer(.N)), by = area_code]
if (nrow(ad_any)) {
  ad_any <- merge(ad_any, effort[, .(area_code, norm_name, n_records)],
                  by = "area_code", all.x = TRUE)
  setorder(ad_any, -n_guilds, -n_records)
  say("\nAreas adequate for at least one guild: %d of %d (%.1f%%)",
      nrow(ad_any), n_area_tot, 100 * nrow(ad_any) / n_area_tot)
  print(as.data.frame(ad_any[, .(norm_name, n_records, n_guilds, guilds_adequate)]),
        row.names = FALSE)
} else {
  say("\nNO protected area is adequately surveyed for any guild.")
}

say("\nAreas demoted from 'adequate' by the new guards:")
demoted <- adeq[adequacy %in% c("insufficient","degenerate estimate") &
                n_species_obs >= CFG$min_spp_adequate &
                coverage >= CFG$cov_adequate]
if (nrow(demoted)) {
  print(as.data.frame(demoted[order(guild, -n_detections),
    .(norm_name, guild, n_species_obs, n_cells, n_detections, Q1,
      coverage, completeness, adequacy)]), row.names = FALSE)
  say("  Each of these looked adequate under v7 on coverage alone.")
} else {
  say("  None - the v7 classification survived the stricter guards.")
}


# -----------------------------------------------------------------------------
# 5. RESCORE THE TRIAGE LIST AGAINST THE CORRECTED ADEQUACY
# -----------------------------------------------------------------------------
ghost_scored <- ghost |>
  mutate(
    guild  = guild_of(sci_name),
    hunted = is_hunted(sci_name, category),
    n_areas_guild_adequate = mapply(function(sn, gp) {
      idx <- vapply(pa_cmp$predicted, function(p) sn %in% p, logical(1))
      sum(pa_ac[idx] %in% (well_by_guild[[gp]] %||% character(0)))
    }, sci_name, guild),
    genus_ambiguous  = gen_of(sci_name) %in% genera_ambiguous,
    congener_present = vapply(sci_name, has_local_congener, logical(1)),
    verdict = case_when(
      genus_ambiguous ~ "taxonomic - genus limits differ between GBIF and IUCN",
      congener_present ~ "taxonomic - a congener IS recorded where this is predicted",
      guild == "aquatic" ~ "not sampled by this method - aquatic",
      category %in% "DD" ~ "Data Deficient - the absence of records is the reason it is DD",
      guild != "conspicuous_terrestrial" ~ "low-detectability guild - general collecting cannot detect it",
      n_areas_guild_adequate == 0 ~ "no adequately surveyed area overlaps its range - untestable",
      hunted ~ "absent from a surveyed area - local extirpation OR map error (not separable)",
      TRUE ~ "absent from a surveyed area - unexplained, needs field verification"),
    evidence_class = case_when(
      grepl("^taxonomic", verdict)     ~ "nomenclature, not biology",
      grepl("Data Deficient", verdict) ~ "circular - no evidence either way",
      grepl("aquatic|low-detectability|untestable", verdict) ~ "no evidence - method or effort gap",
      TRUE                             ~ "evidence exists - follow up in the field")) |>
  arrange(desc(n_areas_guild_adequate), family, sci_name)

say("\nTriage list rescored - evidence class:")
print(as.data.frame(count(ghost_scored, evidence_class, name = "n") |>
      arrange(desc(n))), row.names = FALSE)

fu <- ghost_scored |> filter(evidence_class == "evidence exists - follow up in the field")
if (nrow(fu)) {
  say("\nFIELD-VERIFICATION SHORTLIST v7.1 (%d species), resting on %d adequately",
      nrow(fu), length(well_by_guild[["conspicuous_terrestrial"]] %||% character(0)))
  say("surveyed area(s):")
  print(as.data.frame(fu |> select(sci_name, comm_name, family, category, hunted,
        n_areas = n_areas_guild_adequate)), row.names = FALSE)
} else {
  say("\nNo species reaches the field-verification shortlist.")
}


# -----------------------------------------------------------------------------
# 6. DATA-QUALITY FLAG: records piled on a single point
# -----------------------------------------------------------------------------
# From the v7 output: CERRO PLATEADO ext holds 2,681 records - the largest count
# in the network - in ONE 1 km cell, on 3 species, from 1 dataset. That is a
# bulk upload sharing one coordinate, not survey effort, and any per-area record
# count that includes it is misleading.
say("\n--- AREAS WHERE RECORDS ARE PILED ONTO VERY FEW CELLS ---")
pile <- effort[n_records >= 100][, rec_per_cell := round(n_records / pmax(n_cells, 1), 1)]
setorder(pile, -rec_per_cell)
print(as.data.frame(head(pile[, .(norm_name, n_records, n_cells, n_species,
      n_datasets, rec_per_cell)], 10)), row.names = FALSE)
say("  A high records-per-cell with few species and few datasets means one")
say("  bulk upload, not sampling effort. Report cells and datasets alongside")
say("  record counts, never record counts alone.")


# -----------------------------------------------------------------------------
# 7. WRITE
# -----------------------------------------------------------------------------
fwrite(adeq,      file.path(CFG$out_dir, "occ_adequacy_area_by_guild.csv"))
fwrite(gap,       file.path(CFG$out_dir, "occ_survey_gap_by_guild.csv"))
fwrite(cov_guild, file.path(CFG$out_dir, "occ_completeness_by_guild_all_layers.csv"))
write.csv(ghost_scored, file.path(CFG$out_dir, "occ_range_predicted_no_records.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

say("\nOverwritten with v7.1 values:")
say("  occ_survey_gap_by_guild.csv")
say("  occ_adequacy_area_by_guild.csv")
say("  occ_completeness_by_guild_all_layers.csv")
say("  occ_range_predicted_no_records.csv")
say("  detection_guild_lookup.csv")
say("\nNOTE: master_mammal_occurrences.parquet still holds the v7 adequacy")
say("columns. Re-run section 9 of v7 to refresh it, or fold this patch into")
say("the script as v7.1 and run the whole thing once.")
say("\n=== v7.1 PATCH COMPLETE ===")
