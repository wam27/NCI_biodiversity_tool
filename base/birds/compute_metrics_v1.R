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
#                      Required columns: area_code, layer, richness
#                      Optional columns: area_sqkm, area_ha, pais
#
# OUTPUT:
#   Data frame with all metrics added. Same row structure as input.
#
# METRICS COMPUTED:
#   richness_per_km2      — species per km²
#   richness_per_100ha    — species per 100 ha
#   richness_expected     — expected richness from SAR log-log model per layer
#   biodiv_surplus        — observed minus expected richness
#   biodiv_surplus_std    — z-score of biodiv_surplus within layer
#   richness_pct_country  — richness as % of highest-richness area per country
#______________________________________________________________________________

compute_metrics <- function(richness_summary) {

  stopifnot(
    "richness_summary must be a data frame"  = is.data.frame(richness_summary),
    "required column 'area_code' missing"    = "area_code" %in% names(richness_summary),
    "required column 'layer' missing"        = "layer"     %in% names(richness_summary),
    "required column 'richness' missing"     = "richness"  %in% names(richness_summary)
  )

  has_sqkm <- "area_sqkm" %in% names(richness_summary)
  has_ha   <- "area_ha"   %in% names(richness_summary)
  has_pais <- "pais"      %in% names(richness_summary)

  out <- richness_summary

  # ── Richness density ──────────────────────────────────────────────────────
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

  # ── SAR residuals per layer ───────────────────────────────────────────────
  # Pre-compute log columns before lm() so predict() can find them by name.
  if (has_sqkm) {
    out <- out |>
      group_by(layer) |>
      group_modify(function(df, grp) {

        df <- df |>
          mutate(
            log_area     = log10(area_sqkm + 1),
            log_richness = log10(richness + 1)
          )

        sar_data <- df |> filter(!is.na(area_sqkm), area_sqkm > 0, richness > 0)

        if (nrow(sar_data) > 2) {
          sar_model  <- lm(log_richness ~ log_area, data = sar_data)
          expected_v <- 10^predict(sar_model,
                                   newdata = data.frame(log_area = df$log_area))
          surplus_v  <- df$richness - expected_v

          df |>
            mutate(
              richness_expected  = expected_v,
              biodiv_surplus     = round(surplus_v, 2),
              biodiv_surplus_std = round(
                (surplus_v - mean(surplus_v, na.rm = TRUE)) /
                  sd(surplus_v, na.rm = TRUE), 3)
            ) |>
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
    message("Warning: area_sqkm not found — SAR metrics set to NA.")
  }

  # ── Richness as % of country maximum per layer ────────────────────────────
  if (has_pais) {
    out <- out |>
      group_by(layer, pais) |>
      mutate(richness_pct_country = round(
        richness / max(richness, na.rm = TRUE) * 100, 1)) |>
      ungroup()
  } else {
    out <- out |> mutate(richness_pct_country = NA_real_)
  }

  out
}
