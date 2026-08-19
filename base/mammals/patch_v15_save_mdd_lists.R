# =============================================================================
# patch_v15_save_mdd_lists.R
# ONE INSERTION into build_master_data_mammals_v15.R. Nothing else changes.
# =============================================================================
# WHY
#   v15 joins only two MDD columns into the metrics table:
#       mdd_richness <- mdd_metrics |> select(area_code, layer,
#                         richness_mdd = richness, n_threatened_mdd = n_threatened)
#   so the MDD species COMPOSITION is computed, used, and then thrown away. The
#   Canva page needs it: families, Red List mix and species-per-country on the
#   MDD side all require the names, not the counts.
#
# WHERE
#   Section 10, immediately AFTER this existing line (~line 1313):
#       mdd_metrics <- compute_metrics(enrich_richness_summary(rsum = rsum_mdd, spp_db = mdd_stub))
#   and BEFORE:
#       mdd_richness <- mdd_metrics |> select(...)
#
# COST
#   One CSV write. No recomputation, no change to the parquet schema, no risk to
#   any existing column.
# =============================================================================

# ---------------------------- PASTE FROM HERE --------------------------------

# v15.1: persist the MDD per-area species lists. The counts alone cannot support
# a figure that shows both taxonomies, and re-running RANGES_MULTI to recover
# them would cost 29 minutes for data we already have in memory.
mdd_by_area <- mdd_metrics |>
  select(layer, area_code, norm_name, any_of("pais"),
         richness_mdd = richness, spp_list)

write.csv(mdd_by_area,
          file.path(CFG$out_list_dir, "mammal_mdd_by_area.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
say("    MDD species lists per area -> mammal_mdd_by_area.csv (%d rows)",
    nrow(mdd_by_area))

# Also persist the resolved MDD species table, so the report can report on the
# MDD side without re-running the crosswalk. mdd_stub_full already carries the
# IUCN category for every MDD name that matched, and "NE" for those that did not.
write.csv(mdd_stub_full |>
            select(sci_name, comm_name, family, family_english_name, order,
                   category, iucn_group, match_type, is_mdd_only, is_dd),
          file.path(CFG$out_list_dir, "mammal_mdd_species_resolved.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
say("    Resolved MDD species table -> mammal_mdd_species_resolved.csv (%d species)",
    nrow(mdd_stub_full))

# ----------------------------- TO HERE ---------------------------------------

# =============================================================================
# IF YOU DO NOT WANT TO RE-RUN THE WHOLE 15-45 MINUTE PIPELINE
# =============================================================================
# The MDD richness summary is cached, so a targeted re-run is cheap. In a fresh
# session, run v15 from the top down to the end of section 10 only - the MDD
# RANGES_MULTI pass will load from
#   Data/Lists/List of Mammals/cache/mdd_richness_summary.parquet
# and section 10 will finish in seconds. Then run the block above.
#
# Objects the block needs, all built by section 10:
#   mdd_metrics, mdd_stub_full, CFG, say
# =============================================================================
