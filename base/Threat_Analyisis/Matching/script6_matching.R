# ============================================================================
# NCI THREAT ANALYSIS — SCRIPT 6: PROPENSITY SCORE MATCHING
# ============================================================================
# Estimates how much less forest loss NCI areas experience compared to
# environmentally comparable unprotected areas — controlling for terrain,
# road access, population pressure, baseline forest cover, and ecoregion.
#
# Design:
#   Method:    Full matching (Stuart & Green 2008)
#   Estimand:  ATT — Average Treatment Effect on the Treated
#              "What would have happened to NCI-protected land without NCI?"
#   Covariates (7): elevation, slope, log_dist_roads, log_population,
#                   treecover2000, precipitation, ecoregion (soft, not exact)
#
# Primary outcomes:
#   loss_recent  — tree cover loss 2020-2024 (headline)
#   loss_any     — tree cover loss 2001-2024 (supporting)
#
# Secondary outcome:
#   fire_count_recent — FIRMS fire detections 2020-2024
#
# Outputs:
#   Console: matching summary, balance check, ATT estimates
#   CSV:     balance_table.csv, att_estimates.csv
#   PNG:     ps_fig1_overlap.png, ps_fig2_loveplot.png,
#            ps_fig3_matched_rates.png, ps_fig4_fire.png
#
# References:
#   Stuart & Green (2008) Dev Psychology 44(2): 395-406
#   Andam et al. (2008) PNAS 105(42): 16089-16094
#   Schleicher et al. (2020) Conservation Biology 34(3): 538-549
#
# Author:   Wilderson Medina PhD / NCI Biodiversity Assessment
# Date:     May 2026
# ============================================================================

# ─────────────────────────────────────────────────────────────────────────────
# 1. SETUP
# ─────────────────────────────────────────────────────────────────────────────

pkgs <- c("tidyverse", "MatchIt", "cobalt", "sandwich", "lmtest")
miss <- pkgs[!pkgs %in% installed.packages()[, "Package"]]
if (length(miss) > 0) install.packages(miss)

library(tidyverse)
library(MatchIt)
library(cobalt)
library(sandwich)
library(lmtest)

GEE_CSV    <- "Output/Threat_Analysis/Sampling/GEE_NCI_threat/aoi_threat_extraction_v2.csv"
OUTPUT_DIR <- "Output/Threat_Analysis/Matching"
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

COL_NCI    <- "#2d8a4e"
COL_UNPROT <- "#c8a96e"
COL_MATCH  <- "#4a7dc4"

set.seed(42)

# ─────────────────────────────────────────────────────────────────────────────
# 2. LOAD AND PREPARE DATA
# ─────────────────────────────────────────────────────────────────────────────

cat("Loading and preparing data...\n")

dat_raw <- read_csv(GEE_CSV, show_col_types = FALSE) |>
  filter(zone %in% c("NCI", "Unprotected")) |>
  mutate(
    treat          = as.integer(zone == "NCI"),
    loss_recent    = as.integer(loss_recent),
    loss_any       = as.integer(loss_any),
    fire_count_recent = as.numeric(fire_count_recent),
    log_dist_roads    = log1p(dist_roads),
    log_population    = log1p(population),
    ecoregion         = factor(ecoregion),
    treecover2000     = as.numeric(treecover2000),
    elevation         = as.numeric(elevation),
    slope             = as.numeric(slope),
    precipitation     = as.numeric(precipitation)
  ) |>
  filter(
    !is.na(treecover2000), !is.na(elevation), !is.na(slope),
    !is.na(log_dist_roads), !is.na(log_population),
    !is.na(precipitation),  !is.na(ecoregion)
  )

cat(sprintf("  NCI points:          %d\n", sum(dat_raw$treat == 1)))
cat(sprintf("  Unprotected points:  %d\n", sum(dat_raw$treat == 0)))
cat(sprintf("  Ecoregion levels:    %s\n",
            paste(levels(dat_raw$ecoregion), collapse = ", ")))

# Warn about ecoregions with no unprotected points (cannot be matched)
eco_balance <- dat_raw |>
  group_by(ecoregion) |>
  summarise(n_nci = sum(treat == 1), n_unprot = sum(treat == 0))

cat("\nEcoregion representation:\n")
print(as.data.frame(eco_balance))

# ─────────────────────────────────────────────────────────────────────────────
# 3. PROPENSITY SCORE MODEL DIAGNOSTICS (before matching)
# ─────────────────────────────────────────────────────────────────────────────

cat("\nFitting preliminary propensity score model...\n")

ps_formula <- treat ~ treecover2000 + elevation + slope +
  log_dist_roads + log_population + precipitation + ecoregion

ps_mod <- glm(ps_formula, data = dat_raw, family = binomial())

dat_raw$ps <- predict(ps_mod, type = "response")

# Common support check
ps_nci    <- dat_raw$ps[dat_raw$treat == 1]
ps_unprot <- dat_raw$ps[dat_raw$treat == 0]

cat(sprintf("\nPropensity score summary:\n"))
cat(sprintf("  NCI:          mean = %.3f, range = [%.3f, %.3f]\n",
            mean(ps_nci), min(ps_nci), max(ps_nci)))
cat(sprintf("  Unprotected:  mean = %.3f, range = [%.3f, %.3f]\n",
            mean(ps_unprot), min(ps_unprot), max(ps_unprot)))

overlap_low  <- max(min(ps_nci), min(ps_unprot))
overlap_high <- min(max(ps_nci), max(ps_unprot))
n_nci_supported <- sum(ps_nci >= overlap_low & ps_nci <= overlap_high)

cat(sprintf("  Common support region:   [%.3f, %.3f]\n",
            overlap_low, overlap_high))
cat(sprintf("  NCI points in support:   %d / %d (%.1f%%)\n",
            n_nci_supported, length(ps_nci),
            n_nci_supported / length(ps_nci) * 100))

# ── Figure 1: Propensity score overlap ───────────────────────────────────────
ps_plot_dat <- dat_raw |>
  select(treat, ps, zone) |>
  mutate(zone = factor(zone, levels = c("NCI", "Unprotected")))

fig1 <- ggplot(ps_plot_dat, aes(x = ps, fill = zone, color = zone)) +
  geom_density(alpha = 0.35, linewidth = 0.9) +
  geom_vline(xintercept = c(overlap_low, overlap_high),
             linetype = "dashed", color = "grey40", linewidth = 0.6) +
  scale_fill_manual(values  = c("NCI" = COL_NCI, "Unprotected" = COL_UNPROT),
                    name = NULL) +
  scale_color_manual(values = c("NCI" = COL_NCI, "Unprotected" = COL_UNPROT),
                     name = NULL) +
  annotate("text", x = overlap_low - 0.005, y = Inf,
           label = "Common support", vjust = 1.5, hjust = 1,
           size = 3, color = "grey40", fontface = "italic") +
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
    title    = "Propensity Score Distribution — Before Matching",
    subtitle = "Estimated probability that a point falls inside NCI, given its covariates",
    x        = "Propensity score (P[NCI | covariates])",
    y        = "Density",
    caption  = paste0(
      "Dashed lines indicate common support region [",
      round(overlap_low, 3), ", ", round(overlap_high, 3), "]. ",
      n_nci_supported, " of ", length(ps_nci),
      " NCI points (", round(n_nci_supported/length(ps_nci)*100, 1),
      "%) fall within common support.\n",
      "Covariates: elevation, slope, log(dist roads), log(population), ",
      "tree cover 2000, precipitation, ecoregion."
    )
  )

ggsave(file.path(OUTPUT_DIR, "ps_fig1_overlap.png"),
       fig1, width = 8, height = 5, dpi = 150, bg = "white")
cat("  ✓ ps_fig1_overlap.png\n")

# ─────────────────────────────────────────────────────────────────────────────
# 4. PROPENSITY SCORE MATCHING — FULL MATCHING
# ─────────────────────────────────────────────────────────────────────────────

cat("\nRunning full propensity score matching...\n")
cat("  Method: full matching | Estimand: ATT | Distance: logit PS\n")
cat("  (This may take 5-10 minutes...)\n")

m_out <- matchit(
  ps_formula,
  data      = dat_raw,
  method    = "full",
  distance  = "glm",
  link      = "logit",
  estimand  = "ATT"
)

cat("\nMatching complete.\n")
print(summary(m_out, un = FALSE))

# Matched dataset with ATT weights
md <- match.data(m_out)

cat(sprintf("\nMatched dataset: %d rows (%d NCI, %d control)\n",
            nrow(md), sum(md$treat == 1), sum(md$treat == 0)))
cat(sprintf("Effective sample size: %.1f (treatment), %.1f (control)\n",
            sum(md$weights[md$treat == 1]),
            sum(md$weights[md$treat == 0])))

# ─────────────────────────────────────────────────────────────────────────────
# 5. BALANCE DIAGNOSTICS
# ─────────────────────────────────────────────────────────────────────────────

cat("\nAssessing covariate balance...\n")

bal <- bal.tab(m_out,
               un        = TRUE,
               m.threshold = 0.1,
               binary     = "std")

cat("\nStandardised mean differences (SMD):\n")
print(bal)

# Extract balance table for export
bal_df <- bal$Balance |>
  tibble::rownames_to_column("covariate") |>
  select(covariate,
         smd_before = Diff.Un,
         smd_after  = Diff.Adj) |>
  mutate(
    smd_before = round(abs(smd_before), 3),
    smd_after  = round(abs(smd_after),  3),
    balanced   = smd_after < 0.1
  )

write_csv(bal_df, file.path(OUTPUT_DIR, "balance_table.csv"))
cat("  ✓ balance_table.csv\n")

# ── Figure 2: Love plot ───────────────────────────────────────────────────────
png(file.path(OUTPUT_DIR, "ps_fig2_loveplot.png"),
    width = 2400, height = 1500, res = 200)
love.plot(m_out,
          thresholds   = c(m = 0.1),
          abs          = TRUE,
          var.order    = "unadjusted",
          colors       = c("Before matching" = COL_UNPROT,
                           "After matching"  = COL_NCI),
          shapes       = c("Before matching" = "circle",
                           "After matching"  = "square"),
          title        = "Covariate Balance — Before and After Full Matching",
          subtitle     = "NCI vs Unprotected | ATT estimand | threshold = 0.1",
          sample.names = c("Before matching", "After matching"))
dev.off()
cat("  ✓ ps_fig2_loveplot.png\n")

# Check if balance was achieved
n_balanced   <- sum(bal_df$balanced, na.rm = TRUE)
n_unbalanced <- sum(!bal_df$balanced, na.rm = TRUE)

cat(sprintf("\n  Covariates with SMD < 0.1 after matching: %d\n", n_balanced))
cat(sprintf("  Covariates with SMD >= 0.1 after matching: %d\n", n_unbalanced))
if (n_unbalanced > 0) {
  cat("  Still imbalanced:\n")
  bal_df |> filter(!balanced) |>
    select(covariate, smd_before, smd_after) |>
    as.data.frame() |> print(row.names = FALSE)
}

# ─────────────────────────────────────────────────────────────────────────────
# 6. ATT ESTIMATION — TREE COVER LOSS
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  ATT ESTIMATION — TREE COVER LOSS\n")
cat("================================================================\n\n")

# Function: estimate ATT with cluster-robust SEs (clustered on matched subclass)
estimate_att <- function(data, outcome_var, period_label) {

  formula_att <- as.formula(paste(outcome_var, "~ treat"))

  # Weighted GLM (quasibinomial handles non-integer weights)
  mod <- glm(formula_att,
             data    = data,
             weights = weights,
             family  = quasibinomial())

  # Cluster-robust SEs (subclass = matched set)
  se_robust <- sqrt(diag(
    vcovCL(mod, cluster = ~subclass, type = "HC3")
  ))

  coef_est  <- coef(mod)["treat"]
  se_est    <- se_robust["treat"]
  z_val     <- coef_est / se_est
  p_val     <- 2 * pnorm(abs(z_val), lower.tail = FALSE)

  or      <- exp(coef_est)
  or_low  <- exp(coef_est - 1.96 * se_est)
  or_high <- exp(coef_est + 1.96 * se_est)

  # Weighted means
  rate_nci <- weighted.mean(data[[outcome_var]][data$treat == 1],
                            w = data$weights[data$treat == 1])
  rate_ctrl <- weighted.mean(data[[outcome_var]][data$treat == 0],
                             w = data$weights[data$treat == 0])

  rd <- rate_nci - rate_ctrl   # Risk difference (percentage points)

  cat(sprintf("Period: %s\n", period_label))
  cat(sprintf("  Weighted loss rate — NCI:     %.4f (%.2f%%)\n",
              rate_nci, rate_nci * 100))
  cat(sprintf("  Weighted loss rate — Control: %.4f (%.2f%%)\n",
              rate_ctrl, rate_ctrl * 100))
  cat(sprintf("  Risk difference (ATT):        %.4f (%.2f pp)\n",
              rd, rd * 100))
  cat(sprintf("  Odds ratio:                   %.3f [%.3f, %.3f]\n",
              or, or_low, or_high))
  cat(sprintf("  p-value (cluster-robust):     %.4f\n\n", p_val))

  if (p_val < 0.05) {
    direction <- if (or < 1) "SIGNIFICANTLY REDUCED" else "SIGNIFICANTLY INCREASED"
    cat(sprintf("  ★ NCI %s forest loss (p<0.05)\n\n", direction))
  } else {
    cat(sprintf("  No statistically significant difference (p=%.3f)\n\n", p_val))
  }

  tibble(
    outcome        = outcome_var,
    period         = period_label,
    rate_nci       = round(rate_nci,  4),
    rate_control   = round(rate_ctrl, 4),
    risk_diff      = round(rd,        4),
    odds_ratio     = round(or,        3),
    or_ci_low      = round(or_low,    3),
    or_ci_high     = round(or_high,   3),
    p_value        = round(p_val,     4),
    n_nci          = sum(data$treat == 1),
    n_control      = sum(data$treat == 0)
  )
}

att_recent <- estimate_att(md, "loss_recent", "2020-2024 (recent)")
att_histor <- estimate_att(md, "loss_any",    "2001-2024 (historical)")

# ─────────────────────────────────────────────────────────────────────────────
# 7. ATT ESTIMATION — FIRE (secondary)
# ─────────────────────────────────────────────────────────────────────────────

cat("================================================================\n")
cat("  ATT ESTIMATION — FIRE (SECONDARY)\n")
cat("================================================================\n\n")

# Fire as binary: any fire detected in period
md <- md |>
  mutate(fire_any_recent = as.integer(fire_count_recent > 0))

att_fire <- estimate_att(md, "fire_any_recent", "2020-2024 (fire presence)")

# ─────────────────────────────────────────────────────────────────────────────
# 8. COMBINED RESULTS TABLE
# ─────────────────────────────────────────────────────────────────────────────

att_results <- bind_rows(att_recent, att_histor, att_fire)

cat("================================================================\n")
cat("  COMPLETE ATT RESULTS SUMMARY\n")
cat("================================================================\n\n")
print(as.data.frame(att_results), row.names = FALSE)

write_csv(att_results, file.path(OUTPUT_DIR, "att_estimates.csv"))
cat("\n  ✓ att_estimates.csv\n")

# ─────────────────────────────────────────────────────────────────────────────
# 9. FIGURES
# ─────────────────────────────────────────────────────────────────────────────

cat("\nGenerating figures...\n")

# ── Figure 3: Matched loss rates (primary outcome) ────────────────────────────

fig3_dat <- bind_rows(att_recent, att_histor) |>
  select(period, rate_nci, rate_control, odds_ratio,
         or_ci_low, or_ci_high, p_value) |>
  pivot_longer(cols = c(rate_nci, rate_control),
               names_to = "group", values_to = "rate") |>
  mutate(
    rate_pct = rate * 100,
    group = recode(group,
                   rate_nci     = "NCI (matched)",
                   rate_control = "Unprotected (matched control)"),
    group = factor(group, levels = c("NCI (matched)",
                                     "Unprotected (matched control)")),
    period = factor(period, levels = c("2020-2024 (recent)",
                                       "2001-2024 (historical)"))
  )

# Add significance labels
sig_labels <- bind_rows(att_recent, att_histor) |>
  mutate(
    label = case_when(
      p_value < 0.001 ~ "***",
      p_value < 0.01  ~ "**",
      p_value < 0.05  ~ "*",
      TRUE            ~ sprintf("p = %.2f", p_value)
    ),
    rate_max = pmax(rate_nci, rate_control) * 100 + 0.15
  )

fig3 <- ggplot(fig3_dat,
               aes(x = period, y = rate_pct, fill = group)) +
  geom_col(position = position_dodge(width = 0.65),
           width = 0.55, alpha = 0.9) +
  geom_text(aes(label = sprintf("%.2f%%", rate_pct)),
            position = position_dodge(width = 0.65),
            vjust = -0.4, size = 3.5, fontface = "bold") +
  geom_text(data = sig_labels,
            aes(x = period, y = rate_max, label = label),
            inherit.aes = FALSE,
            size = 4.5, fontface = "bold", color = DARK <- "#1a1a2e",
            hjust = 0.5) +
  scale_fill_manual(
    values = c("NCI (matched)"                  = COL_NCI,
               "Unprotected (matched control)"  = COL_UNPROT),
    name = NULL
  ) +
  scale_y_continuous(
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0.22))
  ) +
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
    title    = "Forest Cover Loss — NCI vs Matched Unprotected Areas",
    subtitle = "Propensity score matching (full matching, ATT) | *** p<0.001, ** p<0.01, * p<0.05",
    y        = "% area with loss",
    caption  = paste0(
      "ATT = Average Treatment Effect on the Treated.\n",
      "Rates are weighted means from the matched sample.\n",
      "Cluster-robust standard errors (clustered on matched subclass).\n",
      "Covariates balanced: elevation, slope, log(dist roads), log(population), ",
      "tree cover 2000, precipitation, ecoregion."
    )
  )

ggsave(file.path(OUTPUT_DIR, "ps_fig3_matched_rates.png"),
       fig3, width = 8, height = 5, dpi = 150, bg = "white")
cat("  ✓ ps_fig3_matched_rates.png\n")

# ── Figure 4: Odds ratio forest plot (all outcomes) ──────────────────────────

fig4_dat <- att_results |>
  mutate(
    outcome_label = recode(outcome,
                           loss_recent       = "Tree cover loss\n2020–2024",
                           loss_any          = "Tree cover loss\n2001–2024",
                           fire_any_recent   = "Fire presence\n2020–2024"),
    outcome_label = factor(outcome_label,
                           levels = c("Fire presence\n2020–2024",
                                      "Tree cover loss\n2001–2024",
                                      "Tree cover loss\n2020–2024")),
    significant = p_value < 0.05,
    direction = case_when(
      odds_ratio < 1 ~ "NCI less loss",
      TRUE           ~ "NCI more loss"
    )
  )

fig4 <- ggplot(fig4_dat,
               aes(x = odds_ratio, y = outcome_label, color = direction)) +
  geom_vline(xintercept = 1, linetype = "dashed",
             color = "grey50", linewidth = 0.8) +
  geom_errorbar(aes(xmin = or_ci_low, xmax = or_ci_high),
                width = 0.18, linewidth = 1.1,
                orientation = "y") +
  geom_point(aes(shape = significant), size = 4.5) +
  geom_text(aes(label = sprintf("OR=%.2f\np=%.3f",
                                odds_ratio, p_value)),
            hjust = -0.15, size = 3.2, color = "grey30",
            fontface = "italic") +
  scale_color_manual(
    values = c("NCI less loss"  = COL_NCI,
               "NCI more loss"  = "#c0392b"),
    name = NULL, guide = "none"
  ) +
  scale_shape_manual(
    values = c("TRUE" = 16, "FALSE" = 1),
    labels = c("TRUE" = "p < 0.05", "FALSE" = "p \u2265 0.05"),
    name = "Significance"
  ) +
  scale_x_continuous(limits = c(
    min(fig4_dat$or_ci_low) * 0.85,
    max(fig4_dat$or_ci_high) * 1.4
  )) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title    = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 10, color = "grey40"),
    plot.caption  = element_text(size = 8, color = "grey50",
                                 hjust = 0, margin = margin(t = 8)),
    panel.grid.minor = element_blank(),
    axis.title.y     = element_blank(),
    legend.position  = "bottom"
  ) +
  labs(
    title    = "NCI Effect on Forest Loss and Fire — Matched ATT Estimates",
    subtitle = "Odds ratios with 95% CI | OR < 1 = NCI areas have less threat",
    x        = "Odds ratio (NCI vs matched controls)",
    caption  = paste0(
      "Full propensity score matching, ATT estimand.\n",
      "Filled circles = statistically significant (p < 0.05).\n",
      "Cluster-robust CIs (clustered on matched subclass)."
    )
  )

ggsave(file.path(OUTPUT_DIR, "ps_fig4_or_forest_plot.png"),
       fig4, width = 8, height = 5, dpi = 150, bg = "white")
cat("  ✓ ps_fig4_or_forest_plot.png\n")

# ─────────────────────────────────────────────────────────────────────────────
# 10. FINAL SUMMARY
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  SCRIPT 6 COMPLETE — MATCHING RESULTS\n")
cat("================================================================\n\n")

loss_r <- att_results |> filter(outcome == "loss_recent")
loss_h <- att_results |> filter(outcome == "loss_any")
fire   <- att_results |> filter(outcome == "fire_any_recent")

cat("PRIMARY FINDINGS:\n\n")
cat(sprintf(
  "  Forest loss 2020-2024:\n"
))
cat(sprintf(
  "    NCI: %.2f%%  |  Matched controls: %.2f%%\n",
  loss_r$rate_nci * 100, loss_r$rate_control * 100
))
cat(sprintf(
  "    Odds ratio: %.3f [%.3f, %.3f]  p = %.4f\n\n",
  loss_r$odds_ratio, loss_r$or_ci_low, loss_r$or_ci_high, loss_r$p_value
))

cat(sprintf("  Forest loss 2001-2024:\n"))
cat(sprintf(
  "    NCI: %.2f%%  |  Matched controls: %.2f%%\n",
  loss_h$rate_nci * 100, loss_h$rate_control * 100
))
cat(sprintf(
  "    Odds ratio: %.3f [%.3f, %.3f]  p = %.4f\n\n",
  loss_h$odds_ratio, loss_h$or_ci_low, loss_h$or_ci_high, loss_h$p_value
))

cat(sprintf("  Fire presence 2020-2024:\n"))
cat(sprintf(
  "    NCI: %.2f%%  |  Matched controls: %.2f%%\n",
  fire$rate_nci * 100, fire$rate_control * 100
))
cat(sprintf(
  "    Odds ratio: %.3f [%.3f, %.3f]  p = %.4f\n\n",
  fire$odds_ratio, fire$or_ci_low, fire$or_ci_high, fire$p_value
))

cat("Balance achieved (SMD < 0.1):", n_balanced, "of",
    n_balanced + n_unbalanced, "covariates\n")

cat("\nFiles created:\n")
for (f in c("balance_table.csv", "att_estimates.csv",
            "ps_fig1_overlap.png", "ps_fig2_loveplot.png",
            "ps_fig3_matched_rates.png", "ps_fig4_or_forest_plot.png")) {
  cat(sprintf("  %s\n", file.path(OUTPUT_DIR, f)))
}

cat("\nNEXT: Review balance (ps_fig2) and ATT results.\n")
cat("Then proceed to Step 4 (Difference-in-Differences).\n")
