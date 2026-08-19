# =============================================================================
# finish_patch_v7.R
# Run this AFTER patch_v7_section8b.R, in the same session.
# =============================================================================
# The patch replaced three blocks but not `well_by_grp`, which v6 computes
# BETWEEN replacements 2 and 3. Left stale, it still holds the old two-group
# split (bats / non_volant), so well_by_grp[["small_mammal"]] is NULL and every
# species scores zero well-sampled areas. This recomputes it and finishes the
# section.
#
# If instead you edited the three blocks INTO the script and re-ran the whole
# file, this is unnecessary - the line sits between the blocks and updates
# itself. Running it anyway is harmless.
# =============================================================================

say("\n--- recomputing well_by_grp from the THREE-group coverage table ---")

well_rows <- cov_grp[!is.na(coverage) &
                     coverage      >= CFG$well_sampled &
                     n_species_obs >= CFG$min_species_well]
well_by_grp <- split(as.character(well_rows$area_code), well_rows$grp)

say("Areas passing BOTH tests (coverage >= %.2f AND >= %d species observed):",
    CFG$well_sampled, CFG$min_species_well)
print(as.data.frame(cov_grp[!is.na(coverage), .(
    n_areas       = as.integer(.N),
    pass_coverage = as.integer(sum(coverage >= CFG$well_sampled)),
    pass_both     = as.integer(sum(coverage >= CFG$well_sampled &
                                   n_species_obs >= CFG$min_species_well))),
  by = grp]), row.names = FALSE)

if (nrow(well_rows)) {
  say("\nThe areas an absence can actually be tested against:")
  print(as.data.frame(well_rows[order(grp, -n_species_obs),
    .(grp, norm_name, n_species_obs, coverage, n_cells)]), row.names = FALSE)
} else {
  say("\nNO area passes both tests for any group.")
}

# --- rebuild ghost_scored against the corrected well_by_grp -----------------
ghost_scored <- ghost |>
  mutate(
    group   = group_of(sci_name),
    aquatic = is_aquatic(sci_name),
    n_areas_own_group_well_sampled = mapply(function(sn, gp) {
      idx <- vapply(pa_cmp$predicted, function(p) sn %in% p, logical(1))
      sum(pa_ac[idx] %in% (well_by_grp[[gp]] %||% character(0)))
    }, sci_name, group),
    genus_ambiguous  = gen_of(sci_name) %in% genera_ambiguous,
    congener_present = vapply(sci_name, has_local_congener, logical(1)),
    verdict = case_when(
      genus_ambiguous    ~ "taxonomic - genus limits differ between GBIF and IUCN",
      congener_present   ~ "taxonomic - a congener IS recorded where this is predicted",
      aquatic            ~ "aquatic - not detectable by terrestrial sampling",
      category %in% "DD" ~ "Data Deficient - absence of records is why it is DD",
      n_areas_own_group_well_sampled > 0 ~ "CANDIDATE range-map commission error",
      TRUE ~ "under-sampled - its detection group has not been surveyed there")) |>
  arrange(desc(n_areas_own_group_well_sampled), family, sci_name)

write.csv(ghost_scored, file.path(CFG$out_dir, "occ_predicted_never_recorded.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

say("\nPREDICTED BUT NEVER RECORDED: %d species, by verdict:", nrow(ghost_scored))
print(as.data.frame(count(ghost_scored, verdict, name = "n") |> arrange(desc(n))),
      row.names = FALSE)

say("\nBy detection group:")
print(as.data.frame(count(ghost_scored, group, name = "n") |> arrange(desc(n))),
      row.names = FALSE)

n_susp <- sum(ghost_scored$verdict == "CANDIDATE range-map commission error")
if (n_susp) {
  say("\nSurviving candidates (%d):", n_susp)
  print(as.data.frame(ghost_scored |>
    filter(verdict == "CANDIDATE range-map commission error") |>
    select(sci_name, comm_name, family, category, group,
           n_areas = n_areas_own_group_well_sampled)), row.names = FALSE)
} else {
  say("\nNO species survives all five filters.")
}

# --- what the test rests on --------------------------------------------------
say("\n--- HOW MUCH EVIDENCE IS UNDER THIS? ---")
say("Protected areas in the network                : %d", nrow(pa_cmp))
say("With any mammal record                        : %d", sum(pa_cmp$n_recorded > 0))
for (gp in names(well_by_grp))
  say("Adequately surveyed for %-13s: %d", gp, length(well_by_grp[[gp]]))
say("")
say("A commission-error claim rests only on the areas listed above. If that")
say("is a handful of sites in one or two countries, the honest conclusion is")
say("that these data cannot test range-map accuracy across this network -")
say("not that the error rate is low.")
