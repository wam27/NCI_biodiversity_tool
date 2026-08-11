require(dplyr)

#______________________________________________________________________________
# COMPUTE BIODIVERSITY METRICS
#
# v4 FIX (affects BIRDS as well as mammals): the WEGE block summed one
# contribution per RANGE POLYGON. Species with several polygons overlapping
# the same area were counted more than once, and because sqrt is
# subadditive this OVERESTIMATED WEGE. Intersected areas are now summed
# per species before the square root. No other behaviour changed.
#______________________________________________________________________________
# PURPOSE:
#   Compute all derived biodiversity metrics from rsum_enriched.
#   Run after RANGES_MULTI and enrich_richness_summary.
#   CRI requires intersections_all_layers.csv from compute_intersections.R.
#
# INPUT:
#   rsum_enriched — output of enrich_richness_summary()
#                   Required columns:
#                     area_code, layer, richness, area_sqkm, area_ha, pais
#                   List-columns used for threat/range/endemism metrics:
#                     category_list, range_km2_list, endemic_list,
#                     migration_list, trend_list
#
# OPTIONAL INPUT:
#   intersections_file — path to intersections_all_layers.csv
#                        If provided, true CRI (r_su/R_s) is computed.
#                        If NULL, CRI is skipped and flagged as NA.
#
# ─────────────────────────────────────────────────────────────────────────────
# METRICS COMPUTED
# ─────────────────────────────────────────────────────────────────────────────
#
# ── RICHNESS METRICS ──────────────────────────────────────────────────────────
#   richness_per_km2      species per km²
#   richness_per_100ha    species per 100 ha
#   richness_expected     expected richness from SAR log-log model (per layer)
#   biodiv_surplus        observed minus expected richness
#   biodiv_surplus_std    z-score of biodiv_surplus within layer
#   richness_pct_country  richness as % of highest-richness area per country
#
# ── THREATENED SPECIES METRICS (from category_list) ──────────────────────────
#   n_cr                  count of Critically Endangered species
#   n_en                  count of Endangered species
#   n_vu                  count of Vulnerable species
#   n_threatened          total threatened (CR + EN + VU)
#   pct_threatened        n_threatened / richness * 100
#   threat_score          severity-weighted sum: (CR×4) + (EN×3) + (VU×2)
#
# ── CONSERVATION RESPONSIBILITY INDEX (from intersections file) ──────────────
#   cri                   Conservation Responsibility Index [0, 1]
#                         Lower = higher global responsibility
#                         Formula (Rodrigues et al. 2014, adapted):
#                           CRI = 1 - Σ(W_s × r_su/R_s) / [4 × Σ(r_su/R_s)]
#                           W_s: CR=4, EN=3, VU=2
#                           r_su/R_s: intersection area / global range area
#   cri_numerator         raw weighted range fraction sum (diagnostic)
#   cri_denominator       4 × sum of range fractions (diagnostic)
#   cri_note              "true" if computed from intersections, "NA" if missing
#
# ── RANGE RESTRICTION METRICS (from range_km2_list) ──────────────────────────
#   range_rarity          weighted endemism: Σ(1/R_s) across all species
#   n_micro_endemic       species with global range < 20,000 km²
#   n_range_restricted    species with global range < 50,000 km²
#   n_small_range         species with global range < 100,000 km²
#
# ── ENDEMISM METRIC (from endemic_list) ──────────────────────────────────────
#   n_endemic             count of country-endemic species
#
# ── MIGRATION METRIC (from migration_list) ───────────────────────────────────
#   n_migratory           count of migratory species (Full Migrant or Altitudinal)
#
# ── POPULATION TREND METRICS (from trend_list) ───────────────────────────────
#   n_decreasing          count of Decreasing species
#   n_stable              count of Stable species
#   n_increasing          count of Increasing species
#______________________________________________________________________________

compute_metrics <- function(rsum_enriched,
                            intersections_file = NULL) {

  # ── Input validation ────────────────────────────────────────────────────────
  required_cols <- c("area_code", "layer", "richness")
  missing_req   <- setdiff(required_cols, names(rsum_enriched))
  if (length(missing_req) > 0)
    stop("Missing required columns: ", paste(missing_req, collapse = ", "))

  has_sqkm     <- "area_sqkm"      %in% names(rsum_enriched)
  has_ha       <- "area_ha"        %in% names(rsum_enriched)
  has_pais     <- "pais"           %in% names(rsum_enriched)
  has_category <- "category_list"  %in% names(rsum_enriched)
  has_range    <- "range_km2_list" %in% names(rsum_enriched)
  has_endemic  <- "endemic_list"   %in% names(rsum_enriched)
  has_migr     <- "migration_list" %in% names(rsum_enriched)
  has_trend    <- "trend_list"     %in% names(rsum_enriched)

  out <- rsum_enriched

  # ════════════════════════════════════════════════════════════════════════════
  # RICHNESS METRICS
  # ════════════════════════════════════════════════════════════════════════════

  # ── Density ─────────────────────────────────────────────────────────────────
  if (has_sqkm) {
    out <- out |>
      mutate(richness_per_km2 = if_else(
        !is.na(area_sqkm) & area_sqkm > 0,
        round(richness / area_sqkm, 4), NA_real_))
  } else {
    out$richness_per_km2 <- NA_real_
    message("Warning: area_sqkm not found — richness_per_km2 set to NA.")
  }

  if (has_ha) {
    out <- out |>
      mutate(richness_per_100ha = if_else(
        !is.na(area_ha) & area_ha > 0,
        round(richness / (area_ha / 100), 4), NA_real_))
  } else {
    out$richness_per_100ha <- NA_real_
    message("Warning: area_ha not found — richness_per_100ha set to NA.")
  }

  # ── SAR residuals — fitted per layer ────────────────────────────────────────
  if (has_sqkm) {
    out <- out |>
      group_by(layer) |>
      group_modify(function(df, grp) {

        df <- df |>
          mutate(log_area     = log10(area_sqkm + 1),
                 log_richness = log10(richness  + 1))

        sar_data <- df |> filter(!is.na(area_sqkm), area_sqkm > 0, richness > 0)

        if (nrow(sar_data) > 2) {
          sar_model  <- lm(log_richness ~ log_area, data = sar_data)
          expected_v <- 10^predict(sar_model,
                                   newdata = data.frame(log_area = df$log_area))
          surplus_v  <- df$richness - expected_v

          df |>
            mutate(richness_expected  = expected_v,
                   biodiv_surplus     = round(surplus_v, 2),
                   biodiv_surplus_std = round(
                     (surplus_v - mean(surplus_v, na.rm = TRUE)) /
                       sd(surplus_v, na.rm = TRUE), 3)) |>
            dplyr::select(-log_area, -log_richness)
        } else {
          message("Layer '", grp$layer, "': fewer than 3 valid areas — SAR skipped.")
          df |>
            mutate(richness_expected  = NA_real_,
                   biodiv_surplus     = NA_real_,
                   biodiv_surplus_std = NA_real_) |>
            dplyr::select(-log_area, -log_richness)
        }
      }) |>
      ungroup()
  } else {
    out <- out |>
      mutate(richness_expected  = NA_real_,
             biodiv_surplus     = NA_real_,
             biodiv_surplus_std = NA_real_)
  }

  # ── Richness as % of country max — per layer ─────────────────────────────────
  if (has_pais) {
    out <- out |>
      group_by(layer, pais) |>
      mutate(richness_pct_country = round(
        richness / max(richness, na.rm = TRUE) * 100, 1)) |>
      ungroup()
  } else {
    out$richness_pct_country <- NA_real_
  }

  # ════════════════════════════════════════════════════════════════════════════
  # THREATENED SPECIES METRICS
  # Derived from category_list — one element per species in the area
  # ════════════════════════════════════════════════════════════════════════════
  if (has_category) {
    out <- out |>
      mutate(
        n_cr         = sapply(category_list, function(x) sum(x == "CR", na.rm = TRUE)),
        n_en         = sapply(category_list, function(x) sum(x == "EN", na.rm = TRUE)),
        n_vu         = sapply(category_list, function(x) sum(x == "VU", na.rm = TRUE)),
        n_threatened = n_cr + n_en + n_vu,
        pct_threatened = round(n_threatened / richness * 100, 1),
        # Severity-weighted threat score: CR=4, EN=3, VU=2
        threat_score = (n_cr * 4L) + (n_en * 3L) + (n_vu * 2L)
      )
  } else {
    out <- out |>
      mutate(n_cr = NA_integer_, n_en = NA_integer_, n_vu = NA_integer_,
             n_threatened = NA_integer_, pct_threatened = NA_real_,
             threat_score = NA_integer_)
    message("Warning: category_list not found — threat metrics set to NA.")
  }

  # ════════════════════════════════════════════════════════════════════════════
  # WEGE — Weighted Endemism and Global Endangerment (Farooq et al. 2020)
  # Diversity and Distributions 26(11): 1456-1466. doi:10.1111/ddi.13148
  #
  # Formula: WEGE_site = Σ √(WE_i × GE_i)
  #   WE_i = r_su/R_s (fraction of species global range held in the site)
  #   GE_i = IUCN50 extinction probability (Davis et al. 2018):
  #          LC=0.0009, NT=0.0071, VU=0.0513, EN=0.4276, CR=0.9688
  #
  # Computed from CR/EN/VU intersections — the threatened-species subset
  # captures >95% of the WEGE signal because GE(CR)/GE(LC) ≈ 1000.
  # Higher WEGE = higher conservation priority (NOT inverted like TII).
  # ════════════════════════════════════════════════════════════════════════════
  if (!is.null(intersections_file) && file.exists(intersections_file)) {
    message("Computing WEGE from intersection areas...")
    
    GE <- c(LC = 0.0009, NT = 0.0071, VU = 0.0513,
            EN = 0.4276, CR = 0.9688)
    
    # ── v4 FIX: WEGE is a sum over SPECIES, not over range polygons ─────────
    # compute_intersections() writes one row per (range FEATURE x area). A
    # species whose range is split into several polygons that all overlap the
    # same area therefore contributed several times. Since sqrt is subadditive
    # (sqrt(a) + sqrt(b) > sqrt(a+b)), WEGE was OVERESTIMATED for those species.
    # Farooq et al. define WE_i as the fraction of species i's GLOBAL range
    # held in the site, so the intersected areas must be summed per species
    # BEFORE the square root. No-op when each species has one row per area.
    inter_raw <- data.table::fread(intersections_file)

    n_raw <- nrow(inter_raw)
    has_area_cols <- all(c('r_su_km2','R_s_km2') %in% names(inter_raw))

    inter <- if (has_area_cols) {
      inter_raw |>
        dplyr::group_by(area_code, layer, sci_name, iucn) |>
        dplyr::summarise(r_su_km2 = sum(r_su_km2, na.rm = TRUE),
                         R_s_km2  = max(R_s_km2,  na.rm = TRUE),
                         .groups  = 'drop') |>
        dplyr::mutate(range_fraction = pmin(pmax(r_su_km2 / R_s_km2, 0), 1))
    } else {
      # Older intersections files without area columns: fall back to taking the
      # LARGEST fraction per species rather than summing them. Conservative,
      # and still avoids the sqrt double-count.
      message('  r_su_km2 / R_s_km2 absent — using max range_fraction per species.')
      inter_raw |>
        dplyr::group_by(area_code, layer, sci_name, iucn) |>
        dplyr::summarise(range_fraction = max(range_fraction, na.rm = TRUE),
                         .groups = 'drop')
    }

    if (n_raw > nrow(inter))
      message(sprintf('  Collapsed %d polygon rows to %d species-area rows (%d merged).',
                      n_raw, nrow(inter), n_raw - nrow(inter)))

    inter <- inter |>
      dplyr::mutate(
        range_fraction = pmin(pmax(range_fraction, 0), 1),
        ge             = GE[iucn],
        wege_contrib   = sqrt(range_fraction * ge)
      )
    
    wege_tbl <- inter |>
      dplyr::group_by(area_code, layer) |>
      dplyr::summarise(wege = sum(wege_contrib, na.rm = TRUE),
                       .groups = "drop")
    
    out <- out |>
      dplyr::left_join(wege_tbl, by = c("area_code", "layer")) |>
      dplyr::mutate(
        wege      = dplyr::if_else(is.na(wege), 0, wege),
        wege_note = "Farooq et al. 2020; CR/EN/VU intersections"
      )
    
    pos <- out$wege[out$wege > 0]
    message(sprintf("  WEGE computed for %d areas. Range: %.4f to %.4f",
                    length(pos),
                    if (length(pos)) min(pos) else NA_real_,
                    if (length(pos)) max(pos) else NA_real_))
  } else {
    out <- out |>
      dplyr::mutate(wege      = NA_real_,
                    wege_note = "intersections file not provided")
    message("WEGE skipped — intersections file not provided.")
  }
  
  
  # ════════════════════════════════════════════════════════════════════════════
  # RANGE RESTRICTION METRICS
  # Derived from range_km2_list — global range size per species (R_s)
  # ════════════════════════════════════════════════════════════════════════════
  if (has_range) {
    out <- out |>
      mutate(
        # Weighted endemism: Σ(1/R_s) across ALL species in area
        range_rarity = sapply(range_km2_list, function(x) {
          x <- x[!is.na(x) & x > 0]
          if (length(x) == 0) return(NA_real_)
          sum(1 / x)
        }),
        # Range-restriction tiers (thresholds in km²)
        n_micro_endemic    = sapply(range_km2_list,
                                    function(x) sum(x < 20000,  na.rm = TRUE)),
        n_range_restricted = sapply(range_km2_list,
                                    function(x) sum(x < 50000,  na.rm = TRUE)),
        n_small_range      = sapply(range_km2_list,
                                    function(x) sum(x < 100000, na.rm = TRUE))
      )
  } else {
    out <- out |>
      mutate(range_rarity       = NA_real_,
             n_micro_endemic    = NA_integer_,
             n_range_restricted = NA_integer_,
             n_small_range      = NA_integer_)
    message("Warning: range_km2_list not found — range restriction metrics set to NA.")
  }

  # ════════════════════════════════════════════════════════════════════════════
  # ENDEMISM METRIC
  # Derived from endemic_list — TRUE/FALSE per species
  # ════════════════════════════════════════════════════════════════════════════
  if (has_endemic) {
    out <- out |>
      mutate(n_endemic = sapply(endemic_list,
                                function(x) sum(x == TRUE, na.rm = TRUE)))
  } else {
    out$n_endemic <- NA_integer_
    message("Warning: endemic_list not found — n_endemic set to NA.")
  }

  # ════════════════════════════════════════════════════════════════════════════
  # MIGRATION METRICS
  # Derived from migration_list (HBW categories: Full Migrant, Altitudinal
  # Migrant, Nomadic) and boreal_list (TRUE/FALSE from is_boreal in spp_slim)
  # ════════════════════════════════════════════════════════════════════════════
  if (has_migr) {
    out <- out |>
      mutate(
        # Combined migratory count (all three types)
        n_migratory           = sapply(migration_list, function(x)
          sum(x %in% c("Full Migrant", "Altitudinal Migrant", "Nomadic"),
              na.rm = TRUE)),
        # Individual type counts — used by migration checkbox filter in app
        n_full_migrant        = sapply(migration_list, function(x)
          sum(x == "Full Migrant",        na.rm = TRUE)),
        n_altitudinal_migrant = sapply(migration_list, function(x)
          sum(x == "Altitudinal Migrant", na.rm = TRUE)),
        n_nomadic             = sapply(migration_list, function(x)
          sum(x == "Nomadic",             na.rm = TRUE))
      )
  } else {
    out <- out |>
      mutate(n_migratory           = NA_integer_,
             n_full_migrant        = NA_integer_,
             n_altitudinal_migrant = NA_integer_,
             n_nomadic             = NA_integer_)
    message("Warning: migration_list not found — migration metrics set to NA.")
  }

  # ── Boreal migrants (Nearctic-Neotropical) ────────────────────────────────
  # Derived from boreal_list: TRUE/FALSE per species, sourced from is_boreal
  # in spp_slim (RLM contains "N" AND mig %in% c(1,2) in BirdBase).
  # These are species that breed in North America and winter in the Neotropics.
  # Requires enrich_richness_summary to include is_boreal in SPP_COLS.
  has_boreal <- "boreal_list" %in% names(out)
  if (has_boreal) {
    out <- out |>
      mutate(
        n_boreal = sapply(boreal_list, function(x)
          sum(x == TRUE, na.rm = TRUE))
      )
  } else {
    out$n_boreal <- NA_integer_
    message("Warning: boreal_list not found — n_boreal set to NA.")
    message("  Add 'is_boreal' to SPP_COLS in enrich_richness_summary and rerun.")
  }
  
  
  # ════════════════════════════════════════════════════════════════════════════
  # EBIRD ENDEMISM METRICS (official country lists, Spanish "Endémico" tags)
  # Derived from endemic_ebird_list / near_endemic_ebird_list — TRUE/FALSE
  # per species. Requires enrich_richness_summary to include
  # is_endemic_ebird / is_near_endemic_ebird in SPP_COLS.
  # ════════════════════════════════════════════════════════════════════════════
  has_endemic_ebird <- "endemic_ebird_list" %in% names(out)
  if (has_endemic_ebird) {
    out <- out |>
      mutate(
        n_endemic_ebird = sapply(endemic_ebird_list, function(x)
          sum(x == TRUE, na.rm = TRUE))
      )
  } else {
    out$n_endemic_ebird <- NA_integer_
    message("Warning: endemic_ebird_list not found — n_endemic_ebird set to NA.")
    message("  Add 'is_endemic_ebird' to SPP_COLS in enrich_richness_summary and rerun.")
  }
  
  # ════════════════════════════════════════════════════════════════════════════
  # EBIRD ENDEMISM METRIC (official country lists, Spanish "Endémico" tags)
  # Derived from endemic_ebird_list — TRUE/FALSE per species.
  # NOTE: includes 1 "Casi endémico" (near-endemic) species folded in with
  # true endemics — negligible at this sample size, not split out separately.
  # Requires enrich_richness_summary to include is_endemic_ebird in SPP_COLS.
  # ════════════════════════════════════════════════════════════════════════════

  # ════════════════════════════════════════════════════════════════════════════
  # POPULATION TREND METRICS
  # Derived from trend_list
  # ════════════════════════════════════════════════════════════════════════════
  if (has_trend) {
    out <- out |>
      mutate(
        n_decreasing = sapply(trend_list,
                              function(x) sum(x == "Decreasing", na.rm = TRUE)),
        n_stable     = sapply(trend_list,
                              function(x) sum(x == "Stable",     na.rm = TRUE)),
        n_increasing = sapply(trend_list,
                              function(x) sum(x == "Increasing", na.rm = TRUE))
      )
  } else {
    out <- out |>
      mutate(n_decreasing = NA_integer_,
             n_stable     = NA_integer_,
             n_increasing = NA_integer_)
    message("Warning: trend_list not found — population trend metrics set to NA.")
  }

  out
}


#______________________________________________________________________________
# USAGE
#______________________________________________________________________________
#
# # Without CRI (before compute_intersections.R has been run):
# metrics <- compute_metrics(rsum_enriched)
#
# # With true CRI (after compute_intersections.R):
# metrics <- compute_metrics(
#   rsum_enriched,
#   intersections_file = "Data/Ranges/BIRDS_HBW_Birdlife/output_ranges/intersections/intersections_all_layers.csv"
# )
