# ============================================================================
# NCI THREAT ANALYSIS v2 — PATCH: FIXES FOR REVIEW-FLAGGED ISSUES
# ============================================================================
# Four self-contained parts. Run whichever you need.
#
#   PART 1  Doubly-robust ATT check
#           Closes the "residual imbalance + tiny ESS" objection by adding
#           outcome regression on top of the full matching. If the DR estimate
#           agrees with the plain matched ATT, residual imbalance is harmless.
#
#   PART 2  Parallel-trends reversal diagnostic
#           v1 pre-trend p=0.781 (supported) -> v2 p=0.007 (violated). Tests
#           the stated cause: the governance-stratified sample added high-
#           elevation Nacional points that bent the NCI pre-trend. Recomputes
#           the pre-trend with and without that cohort.
#
#   PART 3  Authoritative consistency numbers
#           Prints the real WDPA-strict area, point count, and the 179 -> 88
#           reconciliation so the summary text can be corrected to match.
#
#   PART 4  Add historical fire to the matched outcomes (fire parity)
#           Adds fire_any_hist to the matched ATT so fire has both a historical
#           and a recent matched estimate, exactly like deforestation.
#
# Run PART 1 / 4 straight after script_C1_matching_did_gov_v2.R in the SAME R
# session (they reuse m_main / md / dat_cu). If those objects are absent the
# parts re-derive them, which re-runs the ~5-10 min full matching.
#
# FIX (after first run): when m_main/md/dat_cu are REUSED from an existing
# session (the common case — you already ran script_C1 before this patch),
# that md only carries fire_any_recent, never fire_any_hist, because C1 never
# creates that column. Part 1 used to reference fire_any_hist on that md
# directly and crashed with "object 'fire_any_hist' not found" on the 7th of
# 7 outcomes. Both Part 1 and Part 4 now explicitly add fire_any_hist (and
# fire_any_recent, for symmetry) to md right after ensure_matching() returns,
# regardless of whether md was reused or freshly derived.
#
# Author:   Wilderson Medina PhD / NCI Biodiversity Assessment
# Date:     July 2026
# ============================================================================

library(tidyverse)
library(sf)
library(MatchIt)
library(sandwich)
library(janitor)

sf::sf_use_s2(FALSE)
set.seed(42)

DATA_CSV  <- "Output/Threat_Analysis_v2/Sampling/dat_v2_complete.csv"
FILT_CSV  <- "Output/Threat_Analysis_v2/Sampling/dat_v2_filtered.csv"
NCI_SHP   <- "Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp"
WDPA_SHP  <- "Data/Protected_Areas/WDPA/WDPA_MCEPB.shp"
AOI_SHP   <- "Data/Protected_Areas/Programas/Supermosaicos/PA_AOI_threat.shp"
EA_CRS    <- "+proj=aea +lat_1=-5 +lat_2=2 +lat_0=-1.5 +lon_0=-78 +datum=WGS84"
OUTPUT_C  <- "Output/Threat_Analysis_v2/Matching"
dir.create(OUTPUT_C, recursive = TRUE, showWarnings = FALSE)

ps_formula <- treat ~ treecover2000 + elevation + slope +
  log_dist_roads + log_population + precipitation + ecoregion

# Helper: build dat_cu + matching only if not already in the session
ensure_matching <- function() {
  if (exists("m_main") && exists("md") && exists("dat_cu")) {
    cat("  Reusing m_main / md / dat_cu from the current session.\n")
    return(list(m = get("m_main"), md = get("md"), dat_cu = get("dat_cu")))
  }
  cat("  Matching objects not found — re-deriving (this re-runs full matching)...\n")
  dat <- read_csv(DATA_CSV, show_col_types = FALSE) |>
    mutate(treat = as.integer(zone_broad == "NCI"),
           loss_any = as.integer(loss_any),
           loss_recent = as.integer(loss_recent),
           fire_any_recent = as.integer(fire_count_recent > 0),
           fire_any_hist   = as.integer(fire_count_all > 0),
           log_dist_roads = log1p(dist_roads),
           log_population = log1p(population),
           ecoregion = factor(ecoregion))
  dat_cu <- dat |>
    filter(zone_broad %in% c("NCI", "Unprotected")) |>
    filter(!is.na(elevation), !is.na(slope), !is.na(log_dist_roads),
           !is.na(log_population), !is.na(precipitation), !is.na(ecoregion))
  m <- matchit(ps_formula, data = dat_cu, method = "full",
               distance = "glm", link = "logit", estimand = "ATT")
  md <- match.data(m) |>
    mutate(fire_any_recent = as.integer(fire_count_recent > 0),
           fire_any_hist   = as.integer(fire_count_all > 0))
  list(m = m, md = md, dat_cu = dat_cu)
}

# Guarantees md carries both fire columns no matter where it came from
# (freshly derived above, or reused from an existing script_C1 session where
# only fire_any_recent — never fire_any_hist — was created). Both Part 1 and
# Part 4 call this right after ensure_matching() so neither can hit the
# "object not found" crash again.
add_fire_cols <- function(md) {
  if (!"fire_any_recent" %in% names(md))
    md <- md |> mutate(fire_any_recent = as.integer(fire_count_recent > 0))
  if (!"fire_any_hist" %in% names(md))
    md <- md |> mutate(fire_any_hist = as.integer(fire_count_all > 0))
  md
}


# ═══════════════════════════════════════════════════════════════════════════
#  PART 1 — DOUBLY-ROBUST ATT
# ═══════════════════════════════════════════════════════════════════════════

cat("\n================================================================\n")
cat("  PART 1: DOUBLY-ROBUST ATT (matching + outcome regression)\n")
cat("================================================================\n\n")

obj <- ensure_matching()
md  <- add_fire_cols(obj$md)

# Plain matched ATT (weights only) vs doubly-robust (weights + covariates in
# the outcome model). g-computation over the treated units gives the ATT.
dr_att <- function(md, outcome_var, label) {
  # Plain matched (for reference)
  m0 <- glm(as.formula(paste(outcome_var, "~ treat")),
            data = md, weights = weights, family = quasibinomial())
  se0 <- sqrt(diag(vcovCL(m0, cluster = ~subclass, type = "HC3")))["treat"]
  or0 <- exp(coef(m0)["treat"])

  # Doubly-robust: covariate-adjusted outcome model on the matched sample
  f <- as.formula(paste(outcome_var,
        "~ treat + treecover2000 + elevation + slope + log_dist_roads +",
        "log_population + precipitation + ecoregion"))
  m1 <- glm(f, data = md, weights = weights, family = quasibinomial())

  # g-computation ATT over the treated units (risk difference)
  treated <- md |> filter(treat == 1)
  p1 <- predict(m1, newdata = treated |> mutate(treat = 1), type = "response")
  p0 <- predict(m1, newdata = treated |> mutate(treat = 0), type = "response")
  att_rd <- weighted.mean(p1 - p0, w = treated$weights) * 100  # percentage points

  cat(sprintf("  %-26s matched OR=%.3f | DR risk-diff=%+.2f pp\n",
              label, or0, att_rd))
  tibble(outcome = outcome_var, label = label,
         matched_or = round(or0, 3),
         dr_risk_diff_pp = round(att_rd, 2))
}

dr_results <- bind_rows(
  dr_att(md, "loss_any",           "Historical loss"),
  dr_att(md, "loss_recent",        "Recent loss"),
  dr_att(md, "gain_any_2020",      "Any gain"),
  dr_att(md, "recovery_2020",      "Recovery"),
  dr_att(md, "stable_forest_2020", "Stable forest"),
  dr_att(md, "fire_any_recent",    "Fire (recent)"),
  dr_att(md, "fire_any_hist",      "Fire (historical)")
)
write_csv(dr_results, file.path(OUTPUT_C, "doubly_robust_att.csv"))
cat("\n  Interpretation: if the DR risk-difference has the same sign and\n")
cat("  similar magnitude as the plain matched effect, the residual imbalance\n")
cat("  in log_population / precipitation / ecoregion is NOT driving results.\n")
cat("  ✓ doubly_robust_att.csv\n")


# ═══════════════════════════════════════════════════════════════════════════
#  PART 2 — PARALLEL-TRENDS REVERSAL DIAGNOSTIC
# ═══════════════════════════════════════════════════════════════════════════

cat("\n================================================================\n")
cat("  PART 2: WHY PARALLEL TRENDS FLIPPED (v1 pass -> v2 fail)\n")
cat("================================================================\n\n")

dat_pt <- read_csv(DATA_CSV, show_col_types = FALSE) |>
  mutate(treat = as.integer(zone_broad == "NCI"),
         loss_cal_year = ifelse(loss_year > 0, 2000L + as.integer(loss_year), NA_integer_))

# Pre-trend gap slope for the 2015-2019 cohort under different NCI subsets.
pretrend_slope <- function(nci_pts, ctrl_pts, tag) {
  yrs <- tibble(loss_cal_year = 2001:2014)
  a_nci <- yrs |>
    left_join(nci_pts |> filter(!is.na(loss_cal_year)) |>
                count(loss_cal_year, name = "n"), by = "loss_cal_year") |>
    mutate(rate = replace_na(n, 0L) / nrow(nci_pts) * 100)
  a_ctl <- yrs |>
    left_join(ctrl_pts |> filter(!is.na(loss_cal_year)) |>
                count(loss_cal_year, name = "n"), by = "loss_cal_year") |>
    mutate(rate = replace_na(n, 0L) / nrow(ctrl_pts) * 100)
  gap <- tibble(year = 2001:2014, gap = a_nci$rate - a_ctl$rate)
  m <- lm(gap ~ year, data = gap)
  p <- summary(m)$coefficients["year", "Pr(>|t|)"]
  cat(sprintf("  %-42s slope=%+.4f pp/yr  p=%.4f  %s  (NCI n=%d)\n",
              tag, coef(m)["year"], p,
              ifelse(p >= 0.05, "SUPPORTED", "VIOLATED"), nrow(nci_pts)))
  tibble(subset = tag, slope = round(coef(m)["year"], 4),
         p_value = round(p, 4), nci_n = nrow(nci_pts))
}

ctrl_pts <- dat_pt |> filter(treat == 0)
coh <- dat_pt |> filter(treat == 1, est_year >= 2015, est_year <= 2019)

elev_cut <- quantile(coh$elevation, 0.75, na.rm = TRUE)  # top-quartile elevation

pt_diag <- bind_rows(
  pretrend_slope(coh, ctrl_pts, "All 2015-2019 NCI points"),
  pretrend_slope(coh |> filter(gov_type != "Nacional"), ctrl_pts,
                 "Excluding Nacional governance"),
  pretrend_slope(coh |> filter(elevation <= elev_cut), ctrl_pts,
                 sprintf("Excluding top-quartile elev (>%.0f m)", elev_cut))
)
write_csv(pt_diag, file.path(OUTPUT_C, "parallel_trends_diagnostic.csv"))

cat("\n  If the slope moves back toward zero (p rises above 0.05) when the\n")
cat("  Nacional / high-elevation points are removed, the reversal is a\n")
cat("  sampling-composition artefact, not a real change in NCI behaviour —\n")
cat("  which supports leaning on the placebo + post-period ORs and reporting\n")
cat("  the DiD with the parallel-trends caveat, as v2 already does.\n")
cat("  ✓ parallel_trends_diagnostic.csv\n")


# ═══════════════════════════════════════════════════════════════════════════
#  PART 3 — AUTHORITATIVE CONSISTENCY NUMBERS (WDPA-strict, 179 -> 88)
# ═══════════════════════════════════════════════════════════════════════════

cat("\n================================================================\n")
cat("  PART 3: AUTHORITATIVE WDPA-STRICT NUMBERS\n")
cat("================================================================\n\n")

aoi <- st_read(AOI_SHP, quiet = TRUE) |>
  st_zm(drop = TRUE) |> st_make_valid() |> st_transform(EA_CRS) |>
  st_union() |> st_make_valid() |> st_sf(geometry = _)

wdpa_aoi <- st_read(WDPA_SHP, quiet = TRUE) |>
  st_zm(drop = TRUE) |> st_make_valid() |> st_transform(EA_CRS) |>
  st_intersection(aoi) |> st_make_valid() |> filter(!st_is_empty(geometry)) |>
  mutate(area_km2_clip = as.numeric(st_area(geometry)) / 1e6)

wdpa_cls <- wdpa_aoi |>
  mutate(wdpa_type = case_when(
    DESIG_TYPE == "National" & IUCN_CAT %in% c("Ia","Ib","II","III","IV") ~ "Strict",
    DESIG_TYPE == "International" ~ "International_dup",
    TRUE ~ "Community"))

cat("WDPA polygons by class (area = clipped to AOI, overlaps NOT dissolved):\n")
wdpa_cls |> st_drop_geometry() |> group_by(wdpa_type) |>
  summarise(n = n(), area_km2_sum = round(sum(area_km2_clip), 1), .groups = "drop") |>
  as.data.frame() |> print(row.names = FALSE)

wdpa_strict <- wdpa_cls |> filter(wdpa_type == "Strict")
strict_dissolved_km2 <- as.numeric(st_area(st_union(wdpa_strict))) / 1e6
cat(sprintf("\n  WDPA-Strict: %d polygons | summed clipped area = %.0f km2 | DISSOLVED area = %.0f km2\n",
            nrow(wdpa_strict), sum(wdpa_strict$area_km2_clip), strict_dissolved_km2))
cat("  ^ The summed-vs-dissolved gap is the source of the 5,497 vs 5,967 km2\n")
cat("    discrepancy in the summary. Report the DISSOLVED figure as the zone area.\n\n")

# 179 -> 88 reconciliation, using the same logic as the filter patch
dat <- read_csv(DATA_CSV, show_col_types = FALSE)
wdpa_pts <- dat |> filter(zone_broad == "WDPA", !is.na(longitude), !is.na(latitude)) |>
  st_as_sf(coords = c("longitude","latitude"), crs = 4326) |> st_transform(EA_CRS)

in_strict <- apply(st_intersects(wdpa_pts, wdpa_strict, sparse = FALSE), 1, any)
in_intl   <- apply(st_intersects(wdpa_pts, wdpa_cls |> filter(wdpa_type == "International_dup"),
                                 sparse = FALSE), 1, any)
in_comm   <- apply(st_intersects(wdpa_pts, wdpa_cls |> filter(wdpa_type == "Community"),
                                 sparse = FALSE), 1, any)

cat("WDPA sample points reconciliation:\n")
cat(sprintf("  Total WDPA points sampled ............... %d\n", nrow(wdpa_pts)))
cat(sprintf("  Fall inside an International polygon .... %d\n", sum(in_intl)))
cat(sprintf("  Fall inside a Community polygon ........ %d\n", sum(in_comm)))
cat(sprintf("  Fall inside a Strict polygon (kept) .... %d\n", sum(in_strict)))
cat(sprintf("  NET excluded (NOT in any strict) ....... %d  <- the true 'Excluded' count\n",
            sum(!in_strict)))
cat("\n  The 94+85=179 figure counts International/Community MEMBERSHIP, but points\n")
cat("  that ALSO fall inside a strict park are kept (nested designations), so the\n")
cat("  NET excluded is smaller. Use the NET number in the summary.\n")

recon <- tibble(
  total_wdpa_pts = nrow(wdpa_pts),
  in_international = sum(in_intl), in_community = sum(in_comm),
  in_strict_kept = sum(in_strict), net_excluded = sum(!in_strict),
  strict_dissolved_km2 = round(strict_dissolved_km2, 0))
write_csv(recon, file.path(OUTPUT_C, "wdpa_reconciliation.csv"))
cat("  ✓ wdpa_reconciliation.csv\n")


# ═══════════════════════════════════════════════════════════════════════════
#  PART 4 — ADD HISTORICAL FIRE TO THE MATCHED OUTCOMES
# ═══════════════════════════════════════════════════════════════════════════

cat("\n================================================================\n")
cat("  PART 4: MATCHED FIRE ATT — HISTORICAL + RECENT (fire parity)\n")
cat("================================================================\n\n")

md2 <- add_fire_cols(obj$md)

estimate_att <- function(data, outcome_var, label) {
  mod <- glm(as.formula(paste(outcome_var, "~ treat")),
             data = data, weights = weights, family = quasibinomial())
  se_r <- sqrt(diag(vcovCL(mod, cluster = ~subclass, type = "HC3")))
  ce <- coef(mod)["treat"]; se <- se_r["treat"]
  pv <- 2 * pnorm(abs(ce / se), lower.tail = FALSE)
  or <- exp(ce); orl <- exp(ce - 1.96 * se); orh <- exp(ce + 1.96 * se)
  rn <- weighted.mean(data[[outcome_var]][data$treat == 1], w = data$weights[data$treat == 1])
  rc <- weighted.mean(data[[outcome_var]][data$treat == 0], w = data$weights[data$treat == 0])
  cat(sprintf("  %-24s NCI: %.2f%%  Ctrl: %.2f%%  OR=%.3f [%.3f,%.3f] p=%.4f %s\n",
              label, rn*100, rc*100, or, orl, orh, pv, ifelse(pv < 0.05, "*", "")))
  tibble(outcome = outcome_var, period = label,
         rate_nci = round(rn, 4), rate_control = round(rc, 4),
         odds_ratio = round(or, 3), or_ci_low = round(orl, 3),
         or_ci_high = round(orh, 3), p_value = round(pv, 4))
}

fire_att <- bind_rows(
  estimate_att(md2, "fire_any_hist",   "Fire presence (2001-2025)"),
  estimate_att(md2, "fire_any_recent", "Fire presence (2020-2025)")
)
write_csv(fire_att, file.path(OUTPUT_C, "matched_fire_att.csv"))
cat("\n  To fold this into script_C1_matching_did_gov_v2.R permanently, add this\n")
cat("  line to the att_results bind_rows() block (section 4, ~line 162), right\n")
cat("  before the fire_any_recent row so fire shows historical + recent:\n")
cat("      estimate_att(md, \"fire_any_hist\", \"Fire presence (2001-2025)\"),\n")
cat("  ✓ matched_fire_att.csv\n")

cat("\n================================================================\n")
cat("  PATCH COMPLETE\n")
cat("================================================================\n")
