# ============================================================================
# NCI THREAT ANALYSIS — SCRIPT 4: LANDSCAPE DIAGNOSIS
# ============================================================================
# Produces a simple descriptive picture of the threat landscape inside
# and outside NCI areas. No statistical modeling. For non-expert audiences
# and donors. Establishes the context for all subsequent analyses.
#
# Outputs:
#   Console: headline numbers, zone summaries, pre/post breakdown
#   CSV:     landscape_summary.csv, annual_loss_rates.csv,
#            pre_post_loss.csv
#   PNG:     ld_fig1_cumulative_loss.png
#            ld_fig2_annual_trend.png
#            ld_fig3_prepost_loss.png
#            ld_fig4_fire_rates.png
#            ld_fig5_baseline_treecover.png
#
# KEY HONEST FRAMING:
#   Loss recorded inside NCI areas includes loss that occurred BEFORE
#   those areas were established. Separating pre- and post-establishment
#   loss is essential for an honest landscape description.
#
# Author:   Wilderson Medina PhD / NCI Biodiversity Assessment
# Date:     May 2026
# ============================================================================

library(tidyverse)

# ─────────────────────────────────────────────────────────────────────────────
# 1. CONFIGURATION
# ─────────────────────────────────────────────────────────────────────────────

GEE_CSV    <- "Output/Threat_Analysis/Sampling/GEE_NCI_threat/aoi_threat_extraction_v2.csv"
OUTPUT_DIR <- "Output/Threat_Analysis/Diagnosis"
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

# Colors — consistent with Script 1
COL_NCI         <- "#2d8a4e"
COL_UNPROTECTED <- "#c8a96e"
COL_PRE         <- "#e07b54"   # pre-establishment loss
COL_POST        <- "#2d8a4e"   # post-establishment loss
COL_NO_LOSS     <- "#d4e6da"   # no loss

# ─────────────────────────────────────────────────────────────────────────────
# 2. LOAD AND PREPARE DATA
# ─────────────────────────────────────────────────────────────────────────────

cat("Loading GEE extraction data...\n")

dat <- read_csv(GEE_CSV, show_col_types = FALSE)

cat(sprintf("  Rows loaded: %d\n", nrow(dat)))
cat("  Zone distribution:\n")
print(table(dat$zone, useNA = "always"))

# Verify key columns exist
required_cols <- c("pt_id", "zone", "loss_year", "loss_any", "loss_recent",
                   "fire_count_all", "fire_count_recent", "treecover2000",
                   "est_year", "age_years")
missing <- setdiff(required_cols, names(dat))
if (length(missing) > 0) {
  stop("Missing columns: ", paste(missing, collapse = ", "))
}

# Ensure correct types
dat <- dat |>
  mutate(
    loss_year     = as.integer(loss_year),
    loss_any      = as.integer(loss_any),
    loss_recent   = as.integer(loss_recent),
    est_year      = as.integer(est_year),
    treecover2000 = as.numeric(treecover2000)
  )

# Compute pre/post NCI establishment loss flags
# Hansen loss_year encoding: 1 = 2001, 2 = 2002, ..., 24 = 2024
# NCI establishment in Hansen scale = est_year - 2000
# For areas established before 2001 (est_year <= 2000), ALL Hansen loss is post-NCI

dat <- dat |>
  mutate(
    # Hansen year of NCI establishment (0 or negative means pre-Hansen)
    nci_hansen_year = ifelse(!is.na(est_year), est_year - 2000L, NA_integer_),
    # Loss occurred before NCI was established
    loss_pre_nci  = case_when(
      zone != "NCI"                  ~ NA,   # not applicable for control
      is.na(est_year)                ~ NA,   # no establishment date
      loss_year == 0                 ~ FALSE, # no loss at all
      nci_hansen_year <= 0           ~ FALSE, # NCI before Hansen — all loss is post
      loss_year < nci_hansen_year    ~ TRUE,
      TRUE                           ~ FALSE
    ),
    # Loss occurred after NCI was established
    loss_post_nci = case_when(
      zone != "NCI"                  ~ NA,
      is.na(est_year)                ~ NA,
      loss_year == 0                 ~ FALSE,
      nci_hansen_year <= 0           ~ TRUE,   # NCI before Hansen — all loss is post
      loss_year >= nci_hansen_year   ~ TRUE,
      TRUE                           ~ FALSE
    ),
    # Calendar year of loss (for trend plots)
    loss_cal_year = ifelse(loss_year > 0, 2000L + loss_year, NA_integer_)
  )

# Keep only two zones for all analysis
dat <- dat |> filter(zone %in% c("NCI", "Unprotected"))

cat(sprintf("  NCI points:          %d\n", sum(dat$zone == "NCI")))
cat(sprintf("  Unprotected points:  %d\n", sum(dat$zone == "Unprotected")))

# ─────────────────────────────────────────────────────────────────────────────
# 3. BASELINE TREE COVER
# ─────────────────────────────────────────────────────────────────────────────

cat("\nBaseline tree cover (year 2000):\n")
dat |>
  group_by(zone) |>
  summarise(
    n = n(),
    mean_treecover = round(mean(treecover2000, na.rm = TRUE), 1),
    pct_forested   = round(mean(treecover2000 >= 30, na.rm = TRUE) * 100, 1)
  ) |>
  as.data.frame() |>
  print(row.names = FALSE)

# ─────────────────────────────────────────────────────────────────────────────
# 4. CUMULATIVE LOSS SUMMARY
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  LANDSCAPE DIAGNOSIS — CUMULATIVE LOSS RATES\n")
cat("================================================================\n\n")

loss_summary <- dat |>
  group_by(zone) |>
  summarise(
    n_points       = n(),
    n_loss_any     = sum(loss_any == 1, na.rm = TRUE),
    n_loss_recent  = sum(loss_recent == 1, na.rm = TRUE),
    pct_loss_any   = round(n_loss_any    / n_points * 100, 2),
    pct_loss_recent= round(n_loss_recent / n_points * 100, 2),
    .groups = "drop"
  )

cat("Cumulative forest loss rates:\n")
cat("─────────────────────────────\n")
loss_summary |>
  select(zone, n_points, pct_loss_any, pct_loss_recent) |>
  rename(
    Zone                    = zone,
    `Sample points`         = n_points,
    `% loss 2001–2024`      = pct_loss_any,
    `% loss 2020–2024`      = pct_loss_recent
  ) |>
  as.data.frame() |>
  print(row.names = FALSE)

# ─────────────────────────────────────────────────────────────────────────────
# 5. PRE / POST NCI ESTABLISHMENT LOSS (NCI ZONE ONLY)
# ─────────────────────────────────────────────────────────────────────────────

cat("\n\nPre / post NCI establishment loss (NCI zone only):\n")
cat("──────────────────────────────────────────────────\n")

nci_only <- dat |> filter(zone == "NCI")

prepost_summary <- nci_only |>
  summarise(
    n_points          = n(),
    n_with_est_year   = sum(!is.na(est_year)),
    n_loss_any        = sum(loss_any == 1, na.rm = TRUE),
    n_loss_pre_nci    = sum(loss_pre_nci  == TRUE, na.rm = TRUE),
    n_loss_post_nci   = sum(loss_post_nci == TRUE, na.rm = TRUE),
    n_no_loss         = sum(loss_any == 0, na.rm = TRUE),
    pct_loss_pre_nci  = round(n_loss_pre_nci  / n_points * 100, 2),
    pct_loss_post_nci = round(n_loss_post_nci / n_points * 100, 2),
    pct_no_loss       = round(n_no_loss        / n_points * 100, 2)
  )

cat(sprintf("  Total NCI points:            %d\n",
            prepost_summary$n_points))
cat(sprintf("  Points with establishment year: %d\n",
            prepost_summary$n_with_est_year))
cat(sprintf("  Loss BEFORE NCI established: %d points (%.2f%% of NCI zone)\n",
            prepost_summary$n_loss_pre_nci,
            prepost_summary$pct_loss_pre_nci))
cat(sprintf("  Loss AFTER NCI established:  %d points (%.2f%% of NCI zone)\n",
            prepost_summary$n_loss_post_nci,
            prepost_summary$pct_loss_post_nci))
cat(sprintf("  No loss recorded:            %d points (%.2f%% of NCI zone)\n",
            prepost_summary$n_no_loss,
            prepost_summary$pct_no_loss))

# Per cohort breakdown
cat("\nPre/post breakdown by establishment cohort:\n")
nci_only |>
  mutate(cohort = case_when(
    is.na(est_year)    ~ "Unknown",
    est_year < 2015    ~ "Pre-2015",
    est_year <= 2019   ~ "2015–2019",
    TRUE               ~ "2020+"
  )) |>
  group_by(cohort) |>
  summarise(
    n_points          = n(),
    pct_pre_nci_loss  = round(mean(loss_pre_nci  == TRUE, na.rm = TRUE) * 100, 2),
    pct_post_nci_loss = round(mean(loss_post_nci == TRUE, na.rm = TRUE) * 100, 2),
    pct_no_loss       = round(mean(loss_any == 0, na.rm = TRUE) * 100, 2),
    .groups = "drop"
  ) |>
  as.data.frame() |>
  print(row.names = FALSE)

# ─────────────────────────────────────────────────────────────────────────────
# 6. FIRE RATES
# ─────────────────────────────────────────────────────────────────────────────

cat("\n\nFire activity (FIRMS detections):\n")
cat("──────────────────────────────────\n")

fire_summary <- dat |>
  group_by(zone) |>
  summarise(
    n_points         = n(),
    mean_fire_all    = round(mean(fire_count_all, na.rm = TRUE), 3),
    mean_fire_recent = round(mean(fire_count_recent, na.rm = TRUE), 3),
    pct_any_fire     = round(mean(fire_count_recent > 0, na.rm = TRUE) * 100, 2),
    .groups = "drop"
  )

cat("Mean FIRMS detections per point:\n")
fire_summary |>
  select(zone, mean_fire_all, mean_fire_recent, pct_any_fire) |>
  rename(
    Zone                        = zone,
    `Mean detections 2001–2024` = mean_fire_all,
    `Mean detections 2020–2024` = mean_fire_recent,
    `% points with fire 2020–2024` = pct_any_fire
  ) |>
  as.data.frame() |>
  print(row.names = FALSE)

# ─────────────────────────────────────────────────────────────────────────────
# 7. ANNUAL LOSS TREND (for time series plot)
# ─────────────────────────────────────────────────────────────────────────────

# Count points with loss in each calendar year, per zone
n_per_zone <- dat |> count(zone, name = "n_total")

annual_loss <- dat |>
  filter(!is.na(loss_cal_year)) |>
  count(zone, loss_cal_year, name = "n_loss") |>
  left_join(n_per_zone, by = "zone") |>
  mutate(
    pct_loss  = n_loss / n_total * 100,
    cal_year  = loss_cal_year
  ) |>
  arrange(zone, cal_year)

# ─────────────────────────────────────────────────────────────────────────────
# 8. SAVE CSV OUTPUTS
# ─────────────────────────────────────────────────────────────────────────────

cat("\nSaving CSV outputs...\n")

write_csv(loss_summary |>
            left_join(fire_summary, by = "zone"),
          file.path(OUTPUT_DIR, "landscape_summary.csv"))
cat(sprintf("  ✓ landscape_summary.csv\n"))

write_csv(annual_loss,
          file.path(OUTPUT_DIR, "annual_loss_rates.csv"))
cat(sprintf("  ✓ annual_loss_rates.csv\n"))

prepost_by_cohort <- nci_only |>
  mutate(cohort = case_when(
    is.na(est_year)  ~ "Unknown",
    est_year < 2015  ~ "Pre-2015",
    est_year <= 2019 ~ "2015–2019",
    TRUE             ~ "2020+"
  )) |>
  group_by(cohort, nci_name, est_year) |>
  summarise(
    n_points          = n(),
    pct_pre_nci_loss  = round(mean(loss_pre_nci  == TRUE, na.rm = TRUE) * 100, 2),
    pct_post_nci_loss = round(mean(loss_post_nci == TRUE, na.rm = TRUE) * 100, 2),
    pct_no_loss       = round(mean(loss_any == 0, na.rm = TRUE) * 100, 2),
    .groups = "drop"
  )

write_csv(prepost_by_cohort,
          file.path(OUTPUT_DIR, "pre_post_loss.csv"))
cat(sprintf("  ✓ pre_post_loss.csv\n"))

# ─────────────────────────────────────────────────────────────────────────────
# 9. FIGURES
# ─────────────────────────────────────────────────────────────────────────────

cat("\nGenerating figures...\n")

# ── Figure 1: Cumulative loss rates — NCI vs Unprotected ─────────────────────

fig1_dat <- loss_summary |>
  select(zone, pct_loss_any, pct_loss_recent) |>
  pivot_longer(cols = starts_with("pct"),
               names_to = "period", values_to = "pct_loss") |>
  mutate(
    period = recode(period,
                    pct_loss_any    = "2001–2024\n(historical)",
                    pct_loss_recent = "2020–2024\n(recent)"),
    zone   = factor(zone, levels = c("NCI", "Unprotected"))
  )

fig1 <- ggplot(fig1_dat,
               aes(x = period, y = pct_loss, fill = zone)) +
  geom_col(position = position_dodge(width = 0.6),
           width = 0.5, alpha = 0.9) +
  geom_text(aes(label = sprintf("%.2f%%", pct_loss)),
            position = position_dodge(width = 0.6),
            vjust = -0.4, size = 3.8, fontface = "bold") +
  scale_fill_manual(values = c("NCI" = COL_NCI,
                               "Unprotected" = COL_UNPROTECTED),
                    name = NULL) +
  scale_y_continuous(
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0.2))
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title    = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 10, color = "grey40"),
    plot.caption  = element_text(size = 8, color = "grey50",
                                 hjust = 0, margin = margin(t = 8)),
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank(),
    legend.position = "top",
    axis.title.x = element_blank()
  ) +
  labs(
    title    = "Forest Cover Loss — NCI vs Unprotected Areas",
    subtitle = "Percentage of zone area that experienced tree cover loss",
    y        = "% area with loss",
    caption  = paste0(
      "Source: Hansen Global Forest Change v1.12 (UMD/Google).\n",
      "Loss rates estimated from ", sum(dat$zone == "NCI"),
      " NCI points and ", sum(dat$zone == "Unprotected"),
      " unprotected points. No statistical test applied."
    )
  )

ggsave(file.path(OUTPUT_DIR, "ld_fig1_cumulative_loss.png"),
       fig1, width = 7, height = 5, dpi = 150, bg = "white")
cat(sprintf("  ✓ ld_fig1_cumulative_loss.png\n"))

# ── Figure 2: Annual loss trend 2001–2024 ────────────────────────────────────

fig2 <- ggplot(annual_loss,
               aes(x = cal_year, y = pct_loss,
                   color = zone, group = zone)) +
  geom_line(linewidth = 1.1, alpha = 0.9) +
  geom_point(size = 1.8, alpha = 0.85) +
  scale_color_manual(values = c("NCI" = COL_NCI,
                                "Unprotected" = COL_UNPROTECTED),
                     name = NULL) +
  scale_x_continuous(breaks = seq(2002, 2024, by = 2)) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title    = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 10, color = "grey40"),
    plot.caption  = element_text(size = 8, color = "grey50",
                                 hjust = 0, margin = margin(t = 8)),
    panel.grid.minor = element_blank(),
    legend.position  = "top",
    axis.title.x     = element_blank()
  ) +
  labs(
    title    = "Annual Forest Loss Rate — NCI vs Unprotected (2001–2024)",
    subtitle = "% of zone area losing tree cover each year",
    y        = "% area lost per year",
    caption  = paste0(
      "Source: Hansen Global Forest Change v1.12.\n",
      "Each year's rate is independent (not cumulative)."
    )
  )

ggsave(file.path(OUTPUT_DIR, "ld_fig2_annual_trend.png"),
       fig2, width = 9, height = 5, dpi = 150, bg = "white")
cat(sprintf("  ✓ ld_fig2_annual_trend.png\n"))

# ── Figure 3: Pre / post NCI establishment loss ───────────────────────────────

# Stacked bar per cohort showing: pre-NCI loss | post-NCI loss | no loss
fig3_dat <- nci_only |>
  mutate(cohort = case_when(
    is.na(est_year)  ~ "Unknown\nest. year",
    est_year < 2015  ~ "Established\nbefore 2015",
    est_year <= 2019 ~ "Established\n2015–2019",
    TRUE             ~ "Established\n2020+"
  ),
  cohort = factor(cohort,
                  levels = c("Established\nbefore 2015",
                             "Established\n2015–2019",
                             "Established\n2020+",
                             "Unknown\nest. year")),
  loss_status = case_when(
    loss_pre_nci  == TRUE ~ "Loss before NCI",
    loss_post_nci == TRUE ~ "Loss after NCI",
    loss_any      == 0    ~ "No loss",
    TRUE                  ~ "Loss – timing unknown"
  )) |>
  count(cohort, loss_status) |>
  group_by(cohort) |>
  mutate(pct = n / sum(n) * 100) |>
  ungroup() |>
  mutate(loss_status = factor(loss_status,
                              levels = c("Loss before NCI",
                                         "Loss after NCI",
                                         "Loss – timing unknown",
                                         "No loss")))

fig3 <- ggplot(fig3_dat,
               aes(x = cohort, y = pct, fill = loss_status)) +
  geom_col(width = 0.6, alpha = 0.9) +
  geom_text(aes(label = ifelse(pct >= 1.5,
                               sprintf("%.1f%%", pct), "")),
            position = position_stack(vjust = 0.5),
            size = 3.2, color = "white", fontface = "bold") +
  scale_fill_manual(
    values = c("Loss before NCI"       = COL_PRE,
               "Loss after NCI"        = COL_POST,
               "Loss – timing unknown" = "grey60",
               "No loss"               = COL_NO_LOSS),
    name = NULL
  ) +
  scale_y_continuous(labels = function(x) paste0(x, "%"),
                     expand = expansion(mult = c(0, 0.03))) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title    = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 10, color = "grey40"),
    plot.caption  = element_text(size = 8, color = "grey50",
                                 hjust = 0, margin = margin(t = 8)),
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank(),
    legend.position    = "top",
    axis.title.x       = element_blank()
  ) +
  labs(
    title    = "Forest Loss Inside NCI Areas — Before and After Establishment",
    subtitle = "NCI zone only — by establishment cohort",
    y        = "% of NCI points",
    caption  = paste0(
      "Loss before NCI: Hansen-detected loss in years prior to area establishment.\n",
      "Loss after NCI: detected after area was established.\n",
      "This figure does not imply causation — see Steps 3 and 4 for causal analysis."
    )
  )

ggsave(file.path(OUTPUT_DIR, "ld_fig3_prepost_loss.png"),
       fig3, width = 8, height = 5, dpi = 150, bg = "white")
cat(sprintf("  ✓ ld_fig3_prepost_loss.png\n"))

# ── Figure 4: Fire rates — NCI vs Unprotected ────────────────────────────────

fig4_dat <- dat |>
  group_by(zone) |>
  summarise(
    `2001–2024` = mean(fire_count_all,    na.rm = TRUE),
    `2020–2024` = mean(fire_count_recent, na.rm = TRUE),
    .groups     = "drop"
  ) |>
  pivot_longer(cols = -zone, names_to = "period", values_to = "mean_fires") |>
  mutate(zone = factor(zone, levels = c("NCI", "Unprotected")))

fig4 <- ggplot(fig4_dat,
               aes(x = period, y = mean_fires, fill = zone)) +
  geom_col(position = position_dodge(width = 0.6),
           width = 0.5, alpha = 0.9) +
  geom_text(aes(label = sprintf("%.3f", mean_fires)),
            position = position_dodge(width = 0.6),
            vjust = -0.4, size = 3.8, fontface = "bold") +
  scale_fill_manual(values = c("NCI" = COL_NCI,
                               "Unprotected" = COL_UNPROTECTED),
                    name = NULL) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.2))) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title    = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 10, color = "grey40"),
    plot.caption  = element_text(size = 8, color = "grey50",
                                 hjust = 0, margin = margin(t = 8)),
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank(),
    legend.position    = "top",
    axis.title.x       = element_blank()
  ) +
  labs(
    title    = "Fire Activity — NCI vs Unprotected Areas",
    subtitle = "Mean FIRMS active fire detections per sample point",
    y        = "Mean fire detections per point",
    caption  = paste0(
      "Source: FIRMS (VIIRS + MODIS active fire detections).\n",
      "Higher values indicate more frequent fire activity."
    )
  )

ggsave(file.path(OUTPUT_DIR, "ld_fig4_fire_rates.png"),
       fig4, width = 7, height = 5, dpi = 150, bg = "white")
cat(sprintf("  ✓ ld_fig4_fire_rates.png\n"))

# ── Figure 5: Baseline tree cover distribution ───────────────────────────────

fig5 <- dat |>
  filter(!is.na(treecover2000)) |>
  mutate(zone = factor(zone, levels = c("NCI", "Unprotected"))) |>
  ggplot(aes(x = treecover2000, fill = zone, color = zone)) +
  geom_density(alpha = 0.4, linewidth = 1) +
  geom_vline(
    data = dat |>
      filter(!is.na(treecover2000)) |>
      group_by(zone) |>
      summarise(med = median(treecover2000), .groups = "drop") |>
      mutate(zone = factor(zone, levels = c("NCI", "Unprotected"))),
    aes(xintercept = med, color = zone),
    linetype = "dashed", linewidth = 0.8
  ) +
  scale_fill_manual(values  = c("NCI" = COL_NCI,
                                "Unprotected" = COL_UNPROTECTED),
                    name = NULL) +
  scale_color_manual(values = c("NCI" = COL_NCI,
                                "Unprotected" = COL_UNPROTECTED),
                     name = NULL) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title    = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 10, color = "grey40"),
    plot.caption  = element_text(size = 8, color = "grey50",
                                 hjust = 0, margin = margin(t = 8)),
    panel.grid.minor = element_blank(),
    legend.position  = "top"
  ) +
  labs(
    title    = "Baseline Tree Cover in 2000 — NCI vs Unprotected",
    subtitle = "Distribution of % tree canopy cover at sample points | dashed lines = median",
    x        = "Tree cover % in year 2000",
    y        = "Density",
    caption  = paste0(
      "Source: Hansen Global Forest Change v1.12.\n",
      "Differences in baseline cover are a key reason matched comparisons\n",
      "are needed in later analysis steps."
    )
  )

ggsave(file.path(OUTPUT_DIR, "ld_fig5_baseline_treecover.png"),
       fig5, width = 7, height = 5, dpi = 150, bg = "white")
cat(sprintf("  ✓ ld_fig5_baseline_treecover.png\n"))

# ─────────────────────────────────────────────────────────────────────────────
# 10. FINAL CONSOLE SUMMARY
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  SCRIPT 4 COMPLETE — LANDSCAPE DIAGNOSIS\n")
cat("================================================================\n\n")

nci_vals   <- loss_summary |> filter(zone == "NCI")
unprot_vals <- loss_summary |> filter(zone == "Unprotected")

cat("HEADLINE NUMBERS (for non-expert communication):\n\n")
cat(sprintf(
  "  Since 2001, %.2f%% of NCI-protected land and %.2f%% of unprotected\n",
  nci_vals$pct_loss_any, unprot_vals$pct_loss_any
))
cat(sprintf(
  "  land experienced forest cover loss.\n\n"
))
cat(sprintf(
  "  In the most recent period (2020–2024), %.2f%% of NCI land\n",
  nci_vals$pct_loss_recent
))
cat(sprintf(
  "  and %.2f%% of unprotected land lost cover.\n\n",
  unprot_vals$pct_loss_recent
))
cat(sprintf(
  "  Of the loss recorded inside NCI areas, %.2f%% occurred\n",
  prepost_summary$pct_loss_pre_nci /
    (prepost_summary$pct_loss_pre_nci + prepost_summary$pct_loss_post_nci) * 100
))
cat(sprintf(
  "  BEFORE those areas were established under NCI.\n\n"
))
cat("NOTE: These are descriptive comparisons only. NCI areas and\n")
cat("unprotected areas differ in terrain, accessibility, and baseline\n")
cat("forest cover. Controlled comparisons are in the next steps.\n\n")

cat("Files saved to:", OUTPUT_DIR, "\n")
cat("  3 CSV files and 5 PNG figures\n")
cat("\nNEXT: Review figures. Then confirm to proceed with Step 2 (spillover).\n")





#OPTIONAL####



# ============================================================================
# FIG 3 REDESIGN — Pre/Post NCI Loss (two-panel version)
# Run this after Script 4 has loaded and prepared the data
# (all objects from Script 4 must still be in your R session)
# ============================================================================

library(tidyverse)
library(patchwork)   # for combining two panels into one figure

# Install patchwork if needed
if (!requireNamespace("patchwork", quietly = TRUE)) {
  install.packages("patchwork")
  library(patchwork)
}

OUTPUT_DIR <- "Output/Threat_Analysis/Diagnosis"

# ─────────────────────────────────────────────────────────────────────────────
# BUILD THE DATA
# ─────────────────────────────────────────────────────────────────────────────

fig3_base <- nci_only |>
  mutate(
    cohort = case_when(
      est_year < 2015  ~ "Pre-2015",
      est_year <= 2019 ~ "2015–2019",
      TRUE             ~ "2020+"
    ),
    cohort = factor(cohort,
                    levels = c("Pre-2015", "2015–2019", "2020+"))
  ) |>
  group_by(cohort) |>
  summarise(
    n_points     = n(),
    pct_no_loss  = mean(loss_any == 0,          na.rm = TRUE) * 100,
    pct_any_loss = mean(loss_any == 1,          na.rm = TRUE) * 100,
    pct_pre      = mean(loss_pre_nci  == TRUE,  na.rm = TRUE) * 100,
    pct_post     = mean(loss_post_nci == TRUE,  na.rm = TRUE) * 100,
    .groups = "drop"
  ) |>
  # Among points with loss: share that was pre vs post
  mutate(
    share_pre  = pct_pre  / (pct_pre + pct_post) * 100,
    share_post = pct_post / (pct_pre + pct_post) * 100,
    cohort_label = sprintf("%s\n(n = %s)",
                           cohort,
                           format(n_points, big.mark = ","))
  )

# Consistent colors
COL_NCI   <- "#2d8a4e"
COL_PRE   <- "#e07b54"
COL_POST  <- "#2d8a4e"
COL_LIGHT <- "#d4e6da"

# ─────────────────────────────────────────────────────────────────────────────
# PANEL A — How much loss? (% of cohort with any loss)
# ─────────────────────────────────────────────────────────────────────────────

panelA_dat <- fig3_base |>
  select(cohort, cohort_label, pct_any_loss) |>
  mutate(cohort_label = factor(cohort_label,
                               levels = fig3_base$cohort_label))

panelA <- ggplot(panelA_dat,
                 aes(x = cohort_label, y = pct_any_loss)) +
  geom_col(fill = COL_LIGHT, color = COL_NCI,
           linewidth = 0.6, width = 0.55) +
  geom_text(aes(label = sprintf("%.1f%%", pct_any_loss)),
            vjust = -0.5, size = 4, fontface = "bold",
            color = "#2d5a3e") +
  scale_y_continuous(
    labels = function(x) paste0(x, "%"),
    limits = c(0, 5),
    expand = expansion(mult = c(0, 0.1))
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title       = element_text(face = "bold", size = 11),
    plot.subtitle    = element_text(size = 9, color = "grey40",
                                    lineheight = 1.2),
    axis.title.x     = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank()
  ) +
  labs(
    title    = "A. How much loss occurred?",
    subtitle = "% of NCI sample points\nwith any forest loss 2001–2024",
    y        = "% points with loss"
  )

# ─────────────────────────────────────────────────────────────────────────────
# PANEL B — When did the loss happen? (pre vs post NCI, among lost points)
# ─────────────────────────────────────────────────────────────────────────────

panelB_dat <- fig3_base |>
  select(cohort, cohort_label, share_pre, share_post) |>
  pivot_longer(cols = c(share_pre, share_post),
               names_to  = "timing",
               values_to = "share") |>
  mutate(
    timing = recode(timing,
                    share_pre  = "Before NCI established",
                    share_post = "After NCI established"),
    timing = factor(timing,
                    levels = c("Before NCI established",
                               "After NCI established")),
    cohort_label = factor(cohort_label,
                          levels = fig3_base$cohort_label)
  )

panelB <- ggplot(panelB_dat,
                 aes(x = cohort_label, y = share, fill = timing)) +
  geom_col(width = 0.55, alpha = 0.9) +
  geom_text(aes(label = ifelse(share >= 8,
                               sprintf("%.0f%%", share), "")),
            position = position_stack(vjust = 0.5),
            size = 3.8, color = "white", fontface = "bold") +
  scale_fill_manual(
    values = c("Before NCI established" = COL_PRE,
               "After NCI established"  = COL_POST),
    name   = NULL
  ) +
  scale_y_continuous(
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0.03))
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title       = element_text(face = "bold", size = 11),
    plot.subtitle    = element_text(size = 9, color = "grey40",
                                    lineheight = 1.2),
    axis.title.x     = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank(),
    legend.position  = "bottom",
    legend.text      = element_text(size = 9)
  ) +
  labs(
    title    = "B. When did the loss happen?",
    subtitle = "Among points WITH loss:\n% before vs after NCI establishment",
    y        = "% of lost points"
  )

# ─────────────────────────────────────────────────────────────────────────────
# COMBINE INTO ONE FIGURE
# ─────────────────────────────────────────────────────────────────────────────

fig3_v2 <- panelA + panelB +
  plot_annotation(
    title    = "Forest Loss Inside NCI Areas — Before and After Establishment",
    subtitle = sprintf(
      "97%%+ of NCI-protected land had no loss in any period.  Panel A shows how much loss occurred. Panel B shows when it occurred."
    ),
    caption  = paste0(
      "Source: Hansen Global Forest Change v1.12 (UMD/Google).\n",
      "Pre-2015 cohort: areas established 1996–2014 (n = 139 sample points).\n",
      "Loss before NCI: Hansen loss years prior to area establishment.  ",
      "Loss after NCI: detected after area was formally established.\n",
      "This figure is descriptive only — no statistical test applied."
    ),
    theme = theme(
      plot.title    = element_text(face = "bold", size = 13),
      plot.subtitle = element_text(size = 10, color = "grey30",
                                   lineheight = 1.3),
      plot.caption  = element_text(size = 8, color = "grey50",
                                   hjust = 0, margin = margin(t = 8))
    )
  )

ggsave(file.path(OUTPUT_DIR, "ld_fig3_prepost_loss.png"),
       fig3_v2, width = 10, height = 6, dpi = 150, bg = "white")

cat(sprintf("✓ Updated figure saved to %s\n",
            file.path(OUTPUT_DIR, "ld_fig3_prepost_loss.png")))

# ─────────────────────────────────────────────────────────────────────────────
# PRINT KEY NUMBERS FOR REFERENCE
# ─────────────────────────────────────────────────────────────────────────────

cat("\nKey numbers behind the figure:\n")
fig3_base |>
  select(cohort, n_points, pct_any_loss,
         pct_pre, pct_post, share_pre, share_post) |>
  mutate(across(where(is.numeric), ~round(.x, 1))) |>
  as.data.frame() |>
  print(row.names = FALSE)

