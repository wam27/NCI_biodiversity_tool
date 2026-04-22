require(dplyr)

#______________________________________________________________________________
# BIODIVERSITY METRICS
#______________________________________________________________________________
# PURPOSE:
#   Compute all derived biodiversity metrics from species richness output.
#   Run this after RANGES_MULTI.
#
# INPUT:
#   richness_summary — the $richness_summary element from RANGES_MULTI output.
#                      One row per polygon x layer with columns:
#                      poly_id, layer, pais, richness, area_sqkm, area_ha
#
# OUTPUT:
#   Data frame with all metrics added. Same row structure as input.
#   One row per polygon x layer.
#
# METRICS COMPUTED:
#   richness_per_km2      — species per km²
#   richness_per_100ha    — species per 100 ha
#   richness_expected     — expected richness from SAR (log-log) model
#   biodiv_surplus        — observed minus expected richness
#   biodiv_surplus_std    — biodiv_surplus standardised as z-score within layer
#   richness_pct_country  — richness as % of highest-richness area in same country
#______________________________________________________________________________

compute_metrics <- function(richness_summary) {

  stopifnot(
    "richness_summary must be a data frame" = is.data.frame(richness_summary),
    "required column 'area_code' missing"    = "area_code"   %in% names(richness_summary),
    "required column 'layer' missing"      = "layer"     %in% names(richness_summary),
    "required column 'richness' missing"   = "richness"  %in% names(richness_summary)
  )

  out <- richness_summary

  # ── Richness density ──────────────────────────────────────────────────────
  out <- out |>
    mutate(
      richness_per_km2   = if_else(!is.na(area_sqkm) & area_sqkm > 0,
                                   round(richness / area_sqkm, 4), NA_real_),
      richness_per_100ha = if_else(!is.na(area_ha) & area_ha > 0,
                                   round(richness / (area_ha / 100), 4), NA_real_)
    )

  # ── SAR residuals: per layer ──────────────────────────────────────────────
  # Species-area relationship fitted separately per layer so that each PA
  # network is compared against its own SAR expectation, not a global one.
  # Requires at least 3 polygons with valid area and non-zero richness.
  out <- out |>
    group_by(layer) |>
    group_modify(function(df, grp) {

      sar_data <- df |>
        filter(!is.na(area_sqkm), area_sqkm > 0, richness > 0)

      if (nrow(sar_data) > 2) {
        sar_model <- lm(
          log10(richness + 1) ~ log10(area_sqkm + 1),
          data = sar_data
        )
        log_area_v <- log10(df$area_sqkm + 1)
        expected_v <- 10^predict(sar_model,
                                 newdata = data.frame(`log10(area_sqkm + 1)` = log_area_v,
                                                       check.names = FALSE))
        surplus_v  <- df$richness - expected_v

        df |> mutate(
          richness_expected  = expected_v,
          biodiv_surplus     = round(surplus_v, 2),
          biodiv_surplus_std = round(
            (surplus_v - mean(surplus_v, na.rm = TRUE)) /
              sd(surplus_v, na.rm = TRUE),
            3)
        )
      } else {
        message("  Layer '", grp$layer, "': fewer than 3 valid areas — SAR skipped.")
        df |> mutate(
          richness_expected  = NA_real_,
          biodiv_surplus     = NA_real_,
          biodiv_surplus_std = NA_real_
        )
      }
    }) |>
    ungroup()

  # ── Richness as % of country maximum — per layer ─────────────────────────
  if ("pais" %in% names(out)) {
    out <- out |>
      group_by(layer, pais) |>
      mutate(
        richness_pct_country = round(
          richness / max(richness, na.rm = TRUE) * 100, 1)
      ) |>
      ungroup()
  } else {
    out <- out |> mutate(richness_pct_country = NA_real_)
  }

  out
}


#______________________________________________________________________________
# USAGE
#______________________________________________________________________________
#
# # After running RANGES_MULTI:
# results <- RANGES_MULTI(ranges, spp_name, layers, id_fields)
#
# # Compute all metrics from richness output:
# metrics <- compute_metrics(results$richness_summary)
#
# # metrics now contains one row per polygon x layer with all columns:
# # poly_id, layer, pais, richness, area_sqkm, area_ha,
# # richness_per_km2, richness_per_100ha,
# # richness_expected, biodiv_surplus, biodiv_surplus_std,
# # richness_pct_country
