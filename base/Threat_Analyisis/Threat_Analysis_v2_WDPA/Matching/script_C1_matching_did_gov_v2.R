# ============================================================================
# NCI THREAT ANALYSIS v2 — SCRIPT C1 v2: MATCHING + DiD + GOVERNANCE
# ============================================================================
# Phase C: NCI vs Unprotected — full propensity score matching
#   - 6 outcomes: loss, gain, recovery, fire, stable forest
#   - Sensitivity analysis (ecoregion 590)
#   - DiD (Andam two-period, primary cohort 2015-2019)
#
# Phase D: Governance within NCI
#   D1: Nacional vs Subnacional matching
#   D2: Comunidad/ONG local buffer comparison (10 km neighbours)
#   D3: Unified governance regression (Nacional + ONG only; Comunidad excluded)
#   D4: Descriptive Comunidad/ONG summary
#
# Author:   Wilderson Medina PhD / NCI Biodiversity Assessment
# Date:     June 2026
# ============================================================================

library(tidyverse)
library(sf)
library(MatchIt)
library(cobalt)
library(sandwich)
library(lmtest)
library(janitor)

sf::sf_use_s2(FALSE)

OUTPUT_C <- "Output/Threat_Analysis_v2/Matching"
OUTPUT_D <- "Output/Threat_Analysis_v2/Governance"
dir.create(OUTPUT_C, recursive = TRUE, showWarnings = FALSE)
dir.create(OUTPUT_D, recursive = TRUE, showWarnings = FALSE)

NCI_SHP  <- "Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp"
EA_CRS   <- "+proj=aea +lat_1=-5 +lat_2=2 +lat_0=-1.5 +lon_0=-78 +datum=WGS84"

COL_NCI    <- "#2d8a4e"
COL_WDPA   <- "#4a7dc4"
COL_UNPROT <- "#c8a96e"

set.seed(42)

# ─────────────────────────────────────────────────────────────────────────────
# 1. LOAD AND PREPARE DATA
# ─────────────────────────────────────────────────────────────────────────────

cat("Loading data...\n")

dat <- read_csv("Output/Threat_Analysis_v2/Sampling/dat_v2_complete.csv",
                show_col_types = FALSE) |>
  mutate(
    treat          = as.integer(zone_broad == "NCI"),
    loss_any       = as.integer(loss_any),
    loss_recent    = as.integer(loss_recent),
    fire_any_recent = as.integer(fire_count_recent > 0),
    log_dist_roads = log1p(dist_roads),
    log_population = log1p(population),
    ecoregion      = factor(ecoregion),
    loss_cal_year  = ifelse(loss_year > 0, 2000L + as.integer(loss_year),
                            NA_integer_)
  )

# ═══════════════════════════════════════════════════════════════════════════
#  PHASE C: NCI vs UNPROTECTED MATCHING
# ═══════════════════════════════════════════════════════════════════════════

cat("\n================================================================\n")
cat("  PHASE C: NCI vs UNPROTECTED — PROPENSITY SCORE MATCHING\n")
cat("================================================================\n\n")

dat_cu <- dat |>
  filter(zone_broad %in% c("NCI", "Unprotected")) |>
  filter(!is.na(elevation), !is.na(slope), !is.na(log_dist_roads),
         !is.na(log_population), !is.na(precipitation), !is.na(ecoregion))

cat(sprintf("  NCI points:         %d\n", sum(dat_cu$treat == 1)))
cat(sprintf("  Unprotected points: %d\n", sum(dat_cu$treat == 0)))

# ─────────────────────────────────────────────────────────────────────────────
# 2. FULL MATCHING
# ─────────────────────────────────────────────────────────────────────────────

ps_formula <- treat ~ treecover2000 + elevation + slope +
  log_dist_roads + log_population + precipitation + ecoregion

cat("\nRunning full matching (may take 5-10 minutes)...\n")
m_main <- matchit(ps_formula, data = dat_cu,
                  method = "full", distance = "glm",
                  link = "logit", estimand = "ATT")

cat("Matching complete.\n")
print(summary(m_main, un = FALSE))

md <- match.data(m_main) |>
  mutate(fire_any_recent = as.integer(fire_count_recent > 0))

# ─────────────────────────────────────────────────────────────────────────────
# 3. BALANCE
# ─────────────────────────────────────────────────────────────────────────────

bal <- bal.tab(m_main, un = TRUE, m.threshold = 0.1, binary = "std")
print(bal)

bal_df <- bal$Balance |>
  tibble::rownames_to_column("covariate") |>
  select(covariate, smd_before = Diff.Un, smd_after = Diff.Adj) |>
  mutate(smd_before = round(abs(smd_before), 3),
         smd_after  = round(abs(smd_after), 3),
         balanced   = smd_after < 0.1)

n_bal   <- sum(bal_df$balanced, na.rm = TRUE)
n_unbal <- sum(!bal_df$balanced, na.rm = TRUE)
cat(sprintf("\n  Balanced: %d | Not balanced: %d\n", n_bal, n_unbal))

write_csv(bal_df, file.path(OUTPUT_C, "balance_table.csv"))

png(file.path(OUTPUT_C, "fig1_loveplot.png"), width=2400, height=1500, res=200)
love.plot(m_main, thresholds = c(m = 0.1), abs = TRUE,
          var.order = "unadjusted",
          colors = c("Before matching" = COL_UNPROT, "After matching" = COL_NCI),
          shapes = c("Before matching" = "circle", "After matching" = "square"),
          title = "Covariate Balance — NCI vs Unprotected (Full Matching, ATT)",
          sample.names = c("Before matching", "After matching"))
dev.off()
cat("  ✓ fig1_loveplot.png\n")

# ─────────────────────────────────────────────────────────────────────────────
# 4. ATT ESTIMATION — ALL OUTCOMES
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  ATT ESTIMATES — ALL OUTCOMES\n")
cat("================================================================\n\n")

estimate_att <- function(data, outcome_var, label) {
  mod <- glm(as.formula(paste(outcome_var, "~ treat")),
             data = data, weights = weights, family = quasibinomial())
  se_r <- sqrt(diag(vcovCL(mod, cluster = ~subclass, type = "HC3")))
  ce <- coef(mod)["treat"]; se <- se_r["treat"]
  pv <- 2 * pnorm(abs(ce / se), lower.tail = FALSE)
  or <- exp(ce); orl <- exp(ce - 1.96 * se); orh <- exp(ce + 1.96 * se)
  rn <- weighted.mean(data[[outcome_var]][data$treat == 1],
                      w = data$weights[data$treat == 1])
  rc <- weighted.mean(data[[outcome_var]][data$treat == 0],
                      w = data$weights[data$treat == 0])
  cat(sprintf("  %-28s NCI: %.2f%%  Ctrl: %.2f%%  OR=%.3f [%.3f,%.3f] p=%.4f %s\n",
              label, rn*100, rc*100, or, orl, orh, pv,
              ifelse(pv < 0.05, "\u2605", "")))
  tibble(outcome = outcome_var, period = label,
         rate_nci = round(rn, 4), rate_control = round(rc, 4),
         risk_diff = round(rn - rc, 4), odds_ratio = round(or, 3),
         or_ci_low = round(orl, 3), or_ci_high = round(orh, 3),
         p_value = round(pv, 4))
}

att_results <- bind_rows(
  estimate_att(md, "loss_any",           "Historical loss (2001-2025)"),
  estimate_att(md, "loss_recent",        "Recent loss (2020-2025)"),
  estimate_att(md, "gain_any_2020",      "Any gain (2000-2020)"),
  estimate_att(md, "recovery_2020",      "Recovery after disturbance"),
  estimate_att(md, "stable_forest_2020", "Stable forest (2000-2020)"),
  estimate_att(md, "fire_any_recent",    "Fire presence (2020-2025)")
)

write_csv(att_results, file.path(OUTPUT_C, "att_estimates.csv"))
cat("\n  \u2713 att_estimates.csv\n")

# ─────────────────────────────────────────────────────────────────────────────
# 5. SENSITIVITY — ECOREGION 590
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  SENSITIVITY — ECOREGION 590 EXCLUDED\n")
cat("================================================================\n\n")

n_eco590 <- sum(dat_cu$treat == 1 & dat_cu$ecoregion == "590")
cat(sprintf("  Excluding %d NCI points from ecoregion 590\n\n", n_eco590))

dat_sens <- dat_cu |> filter(!(treat == 1 & ecoregion == "590"))
m_sens <- matchit(ps_formula, data = dat_sens,
                  method = "full", distance = "glm",
                  link = "logit", estimand = "ATT")
md_sens <- match.data(m_sens) |>
  mutate(fire_any_recent = as.integer(fire_count_recent > 0))

sens_loss   <- estimate_att(md_sens, "loss_any",    "Hist loss (sensitivity)")
sens_recent <- estimate_att(md_sens, "loss_recent", "Recent loss (sensitivity)")

comparison <- tibble(
  outcome = c("Historical loss", "Recent loss"),
  main_or = c(att_results$odds_ratio[1], att_results$odds_ratio[2]),
  sens_or = c(sens_loss$odds_ratio, sens_recent$odds_ratio),
  delta   = round(abs(c(att_results$odds_ratio[1] - sens_loss$odds_ratio,
                        att_results$odds_ratio[2] - sens_recent$odds_ratio)), 3)
)
cat("\n  Main vs Sensitivity:\n")
print(as.data.frame(comparison))
write_csv(comparison, file.path(OUTPUT_C, "sensitivity_comparison.csv"))

# ─────────────────────────────────────────────────────────────────────────────
# 6. DiD — PRIMARY COHORT 2015-2019
# ─────────────────────────────────────────────────────────────────────────────

cat("\n================================================================\n")
cat("  DiD — PRIMARY COHORT 2015-2019\n")
cat("================================================================\n\n")

CTRL_BREAK <- 2017L

nci_primary <- dat_cu |>
  filter(treat == 1, est_year >= 2015, est_year <= 2019, !is.na(est_year)) |>
  mutate(break_h   = est_year - 2000L,
         loss_pre  = as.integer(loss_year > 0 & loss_year < break_h),
         loss_post = as.integer(loss_year > 0 & loss_year >= break_h))

ctrl_did <- dat_cu |>
  filter(treat == 0) |>
  mutate(break_h   = CTRL_BREAK - 2000L,
         loss_pre  = as.integer(loss_year > 0 & loss_year < break_h),
         loss_post = as.integer(loss_year > 0 & loss_year >= break_h))

dat_did <- bind_rows(nci_primary, ctrl_did) |>
  mutate(elevation_s      = scale(elevation)[, 1],
         slope_s          = scale(slope)[, 1],
         log_dist_roads_s = scale(log_dist_roads)[, 1],
         log_population_s = scale(log_population)[, 1],
         treecover_s      = scale(treecover2000)[, 1],
         precip_s         = scale(precipitation)[, 1])

cat(sprintf("  NCI (2015-2019): %d | Controls: %d\n",
            nrow(nci_primary), nrow(ctrl_did)))

# Raw 2x2
raw_2x2 <- dat_did |>
  group_by(treat) |>
  summarise(n = n(), rate_pre = round(mean(loss_pre)*100, 3),
            rate_post = round(mean(loss_post)*100, 3),
            change = round((mean(loss_post) - mean(loss_pre))*100, 3),
            .groups = "drop")
cat("\nRaw 2x2:\n"); print(as.data.frame(raw_2x2))
did_raw <- raw_2x2$change[raw_2x2$treat == 1] -
  raw_2x2$change[raw_2x2$treat == 0]
cat(sprintf("Raw DiD: %.3f pp\n\n", did_raw))

# Parallel trends
all_years_t <- tibble(loss_cal_year = 2001:2025)
n_nci_d <- nrow(nci_primary); n_ctrl_d <- nrow(ctrl_did)

annual_nci <- all_years_t |>
  left_join(nci_primary |> filter(!is.na(loss_cal_year)) |>
              count(loss_cal_year, name = "n_loss"), by = "loss_cal_year") |>
  mutate(n_loss = replace_na(n_loss, 0L), rate = n_loss / n_nci_d * 100,
         zone = "NCI")
annual_ctrl <- all_years_t |>
  left_join(ctrl_did |> filter(!is.na(loss_cal_year)) |>
              count(loss_cal_year, name = "n_loss"), by = "loss_cal_year") |>
  mutate(n_loss = replace_na(n_loss, 0L), rate = n_loss / n_ctrl_d * 100,
         zone = "Unprotected")
annual_did <- bind_rows(annual_nci, annual_ctrl) |>
  rename(year = loss_cal_year)

pre_trends <- annual_did |>
  filter(year <= 2014) |>
  mutate(zone_s = if_else(str_detect(zone, "NCI"), "NCI", "CTRL")) |>
  select(year, zone_s, rate) |>
  pivot_wider(names_from = zone_s, values_from = rate) |>
  mutate(gap = NCI - CTRL) |> filter(!is.na(gap))

trend_mod <- lm(gap ~ year, data = pre_trends)
trend_p   <- summary(trend_mod)$coefficients["year", "Pr(>|t|)"]
cat(sprintf("Parallel trends: slope=%.4f pp/yr, p=%.4f (%s)\n\n",
            coef(trend_mod)["year"], trend_p,
            ifelse(trend_p >= 0.05, "SUPPORTED", "VIOLATED")))

# Stacked DiD
dat_stacked <- bind_rows(
  dat_did |> mutate(outcome = loss_pre, post = 0L),
  dat_did |> mutate(outcome = loss_post, post = 1L)
) |> mutate(post = factor(post))

did_mod <- glm(outcome ~ treat * post + elevation_s + slope_s +
                 log_dist_roads_s + log_population_s + treecover_s +
                 precip_s + ecoregion,
               data = dat_stacked, family = binomial())
se_did <- sqrt(diag(vcovCL(did_mod, cluster = ~pt_id, type = "HC3")))

est_treat <- coef(did_mod)["treat"]
est_did   <- coef(did_mod)["treat:post1"]
p_treat <- 2*pnorm(abs(est_treat/se_did["treat"]), lower.tail = FALSE)
p_did   <- 2*pnorm(abs(est_did/se_did["treat:post1"]), lower.tail = FALSE)
did_or  <- exp(est_did)
did_orl <- exp(est_did - 1.96*se_did["treat:post1"])
did_orh <- exp(est_did + 1.96*se_did["treat:post1"])

est_b <- est_treat + est_did
se_b  <- sqrt(se_did["treat"]^2 + se_did["treat:post1"]^2 +
                2*vcovCL(did_mod, cluster=~pt_id, type="HC3")["treat","treat:post1"])
p_b   <- 2*pnorm(abs(est_b/se_b), lower.tail = FALSE)

cat("DiD results:\n")
cat(sprintf("  Placebo:    OR=%.3f  p=%.4f  %s\n", exp(est_treat), p_treat,
            ifelse(p_treat >= 0.05, "\u2713 PASS", "\u26a0 FAIL")))
cat(sprintf("  DiD:        OR=%.3f [%.3f, %.3f]  p=%.4f\n", did_or, did_orl, did_orh, p_did))
cat(sprintf("  Post-period OR=%.3f  p=%.4f\n\n", exp(est_b), p_b))

did_results <- tibble(
  coefficient = c("Placebo (treat)", "DiD (treat:post)", "Post-period (B)"),
  or = round(c(exp(est_treat), did_or, exp(est_b)), 3),
  p_value = round(c(p_treat, p_did, p_b), 4))
write_csv(did_results, file.path(OUTPUT_C, "did_results.csv"))
write_csv(annual_did, file.path(OUTPUT_C, "parallel_trends.csv"))

# ─────────────────────────────────────────────────────────────────────────────
# 7. PHASE C FIGURES
# ─────────────────────────────────────────────────────────────────────────────

cat("Generating Phase C figures...\n")

# Fig 2: Matched rates
fig2_dat <- att_results |>
  pivot_longer(cols = c(rate_nci, rate_control),
               names_to = "group", values_to = "rate") |>
  mutate(rate_pct = rate*100,
         group = recode(group, rate_nci = "NCI", rate_control = "Matched controls"),
         group = factor(group, levels = c("NCI","Matched controls")),
         period = factor(period, levels = unique(att_results$period)))

fig2 <- ggplot(fig2_dat, aes(x = period, y = rate_pct, fill = group)) +
  geom_col(position = position_dodge(width=0.65), width=0.55, alpha=0.9) +
  geom_text(aes(label = sprintf("%.2f%%", rate_pct)),
            position = position_dodge(width=0.65), vjust=-0.3, size=3, fontface="bold") +
  scale_fill_manual(values = c("NCI"=COL_NCI,"Matched controls"=COL_UNPROT), name=NULL) +
  scale_y_continuous(labels=function(x) paste0(x,"%"), expand=expansion(mult=c(0,0.25))) +
  theme_minimal(base_size=11) +
  theme(plot.title=element_text(face="bold",size=13),
        plot.subtitle=element_text(size=9,color="grey40"),
        plot.caption=element_text(size=8,color="grey50",hjust=0,margin=margin(t=8)),
        panel.grid.major.x=element_blank(), panel.grid.minor=element_blank(),
        legend.position="top", axis.title.x=element_blank(),
        axis.text.x=element_text(angle=30, hjust=1)) +
  labs(title="Matched Comparison — NCI vs Environmentally Comparable Unprotected",
       subtitle="Full PSM (ATT) | All outcomes", y="Rate (%)",
       caption="Cluster-robust SEs. 7 covariates matched.")
ggsave(file.path(OUTPUT_C,"fig2_matched_rates.png"), fig2, width=10, height=6, dpi=150, bg="white")
cat("  \u2713 fig2_matched_rates.png\n")

# Fig 3: OR forest plot
fig3_dat <- att_results |>
  mutate(period = factor(period, levels = rev(unique(period))),
         significant = p_value < 0.05,
         direction = if_else(odds_ratio < 1, "NCI less", "NCI more"))
fig3 <- ggplot(fig3_dat, aes(x=odds_ratio, y=period, color=direction)) +
  geom_vline(xintercept=1, linetype="dashed", color="grey50", linewidth=0.7) +
  geom_errorbar(aes(xmin=or_ci_low, xmax=or_ci_high), width=0.2, linewidth=1.0, orientation="y") +
  geom_point(aes(shape=significant), size=4) +
  geom_text(aes(label=sprintf("OR=%.2f\np=%.3f", odds_ratio, p_value)),
            hjust=-0.15, size=3, color="grey30", fontface="italic") +
  scale_color_manual(values=c("NCI less"=COL_NCI,"NCI more"="#c0392b"), guide="none") +
  scale_shape_manual(values=c("TRUE"=16,"FALSE"=1),
                     labels=c("TRUE"="p < 0.05","FALSE"="p \u2265 0.05"), name="Significance") +
  scale_x_log10() +
  theme_minimal(base_size=11) +
  theme(plot.title=element_text(face="bold",size=13),
        plot.subtitle=element_text(size=9,color="grey40"),
        plot.caption=element_text(size=8,color="grey50",hjust=0,margin=margin(t=8)),
        panel.grid.minor=element_blank(), axis.title.y=element_blank(),
        legend.position="bottom") +
  labs(title="NCI Effect — Matched ATT Estimates (All Outcomes)",
       subtitle="OR < 1 = NCI has less | OR > 1 = NCI has more | log scale",
       x="Odds ratio (NCI vs matched controls)",
       caption="Full PSM, ATT, cluster-robust CIs. Filled = p < 0.05.")
ggsave(file.path(OUTPUT_C,"fig3_or_forest_plot.png"), fig3, width=9, height=6, dpi=150, bg="white")
cat("  \u2713 fig3_or_forest_plot.png\n")

# Fig 4: Parallel trends
fig4 <- ggplot(annual_did, aes(x=year, y=rate, color=zone)) +
  annotate("rect", xmin=2001, xmax=2015, ymin=-Inf, ymax=Inf, fill="grey95", alpha=0.8) +
  annotate("rect", xmin=2015, xmax=2019, ymin=-Inf, ymax=Inf, fill="#e8f5ec", alpha=0.6) +
  geom_line(linewidth=1.0, alpha=0.9) + geom_point(size=1.8, alpha=0.8) +
  geom_vline(xintercept=c(2015,2019), linetype="dashed", color=COL_NCI, linewidth=0.5) +
  scale_color_manual(values=c("NCI"=COL_NCI,"Unprotected"=COL_UNPROT), name=NULL) +
  scale_x_continuous(breaks=seq(2002,2024,by=2)) +
  scale_y_continuous(labels=function(x) paste0(x,"%")) +
  annotate("text", x=2022, y=max(annual_did$rate)*0.85,
           label=sprintf("Parallel trends\np = %.3f", trend_p),
           size=3, color="grey40", fontface="italic") +
  theme_minimal(base_size=12) +
  theme(plot.title=element_text(face="bold",size=13),
        plot.subtitle=element_text(size=10,color="grey40"),
        plot.caption=element_text(size=8,color="grey50",hjust=0,margin=margin(t=8)),
        panel.grid.minor=element_blank(), legend.position="top", axis.title.x=element_blank()) +
  labs(title="Parallel Trends — NCI 2015\u20132019 Cohort vs Unprotected",
       subtitle="Grey = pre-establishment | Green = establishment window",
       y="% area with loss per year")
ggsave(file.path(OUTPUT_C,"fig4_parallel_trends.png"), fig4, width=10, height=5, dpi=150, bg="white")
cat("  \u2713 fig4_parallel_trends.png\n")


# ═══════════════════════════════════════════════════════════════════════════
#  PHASE D: GOVERNANCE ANALYSIS
# ═══════════════════════════════════════════════════════════════════════════

cat("\n\n================================================================\n")
cat("  PHASE D: GOVERNANCE ANALYSIS (WITHIN NCI)\n")
cat("================================================================\n\n")

# ─────────────────────────────────────────────────────────────────────────────
# 8. D1: NACIONAL vs SUBNACIONAL MATCHING
# ─────────────────────────────────────────────────────────────────────────────

cat("D1: Nacional vs Subnacional matching\n")
cat(paste(rep("\u2500", 40), collapse=""), "\n\n")

dat_gov <- dat |>
  filter(zone_broad == "NCI", gov_type %in% c("Nacional","Subnacional")) |>
  mutate(treat_gov = as.integer(gov_type == "Nacional"),
         ecoregion = factor(ecoregion)) |>
  filter(!is.na(elevation), !is.na(slope), !is.na(log_dist_roads),
         !is.na(log_population), !is.na(precipitation))

cat(sprintf("  Nacional:     %d points\n", sum(dat_gov$treat_gov == 1)))
cat(sprintf("  Subnacional:  %d points\n\n", sum(dat_gov$treat_gov == 0)))

gov_formula <- treat_gov ~ treecover2000 + elevation + slope +
  log_dist_roads + log_population + precipitation + ecoregion

cat("Running Nacional vs Subnacional matching...\n")
m_gov <- matchit(gov_formula, data = dat_gov,
                 method = "full", distance = "glm",
                 link = "logit", estimand = "ATT")
cat("Matching complete.\n")
md_gov <- match.data(m_gov) |>
  mutate(fire_any_recent = as.integer(fire_count_recent > 0))

bal_gov <- bal.tab(m_gov, un = TRUE, m.threshold = 0.1, binary = "std")
print(bal_gov)

png(file.path(OUTPUT_D, "fig1_gov_loveplot.png"), width=2400, height=1500, res=200)
love.plot(m_gov, thresholds=c(m=0.1), abs=TRUE, var.order="unadjusted",
          colors=c("Before"=COL_UNPROT,"After"=COL_WDPA),
          shapes=c("Before"="circle","After"="square"),
          title="Covariate Balance — Nacional vs Subnacional (Within NCI)",
          sample.names=c("Before","After"))
dev.off()
cat("  \u2713 fig1_gov_loveplot.png\n")

# ATT
cat("\nATT: Nacional vs Subnacional (matched):\n")
estimate_gov <- function(data, outcome_var, label) {
  mod <- glm(as.formula(paste(outcome_var, "~ treat_gov")),
             data=data, weights=weights, family=quasibinomial())
  se_r <- sqrt(diag(vcovCL(mod, cluster=~subclass, type="HC3")))
  ce <- coef(mod)["treat_gov"]; se <- se_r["treat_gov"]
  pv <- 2*pnorm(abs(ce/se), lower.tail=FALSE)
  or <- exp(ce); orl <- exp(ce-1.96*se); orh <- exp(ce+1.96*se)
  rn <- weighted.mean(data[[outcome_var]][data$treat_gov==1], w=data$weights[data$treat_gov==1])
  rc <- weighted.mean(data[[outcome_var]][data$treat_gov==0], w=data$weights[data$treat_gov==0])
  cat(sprintf("  %-28s Nac: %.2f%%  Sub: %.2f%%  OR=%.3f [%.3f,%.3f] p=%.4f\n",
              label, rn*100, rc*100, or, orl, orh, pv))
  tibble(outcome=outcome_var, label=label,
         rate_nacional=round(rn,4), rate_subnacional=round(rc,4),
         odds_ratio=round(or,3), or_ci_low=round(orl,3),
         or_ci_high=round(orh,3), p_value=round(pv,4))
}

gov_att <- bind_rows(
  estimate_gov(md_gov, "loss_any",           "Historical loss"),
  estimate_gov(md_gov, "loss_recent",        "Recent loss"),
  estimate_gov(md_gov, "gain_any_2020",      "Any gain"),
  estimate_gov(md_gov, "recovery_2020",      "Recovery"),
  estimate_gov(md_gov, "stable_forest_2020", "Stable forest"),
  estimate_gov(md_gov, "fire_any_recent",    "Fire presence")
)
write_csv(gov_att, file.path(OUTPUT_D, "nacional_vs_subnacional_att.csv"))
cat("\n  \u2713 nacional_vs_subnacional_att.csv\n")

# ─────────────────────────────────────────────────────────────────────────────
# 9. D2: COMUNIDAD / ONG LOCAL BUFFER COMPARISON
# ─────────────────────────────────────────────────────────────────────────────

cat("\n\nD2: Comunidad & ONG — Local buffer comparison\n")
cat(paste(rep("\u2500", 50), collapse=""), "\n\n")

cat("Loading NCI shapefile for spatial buffer operations...\n")
nci_full <- st_read(NCI_SHP, quiet = TRUE) |>
  clean_names() |> st_zm(drop = TRUE) |> st_make_valid() |>
  st_transform(EA_CRS) |>
  mutate(gov_simple = case_when(
    str_detect(tipo_gover, regex("comunidad",   ignore_case=TRUE)) ~ "Comunidad",
    str_detect(tipo_gover, regex("organizaci",  ignore_case=TRUE)) ~ "ONG",
    str_detect(tipo_gover, regex("subnacional", ignore_case=TRUE)) ~ "Subnacional",
    str_detect(tipo_gover, regex("nacional",    ignore_case=TRUE)) ~ "Nacional",
    TRUE ~ NA_character_
  ))

# NCI points as sf
nci_pts_sf <- dat |>
  filter(zone_broad == "NCI", !is.na(longitude), !is.na(latitude)) |>
  st_as_sf(coords = c("longitude","latitude"), crs = 4326) |>
  st_transform(EA_CRS)

# Comparison pool: Nacional + Subnacional points
comparison_pts <- nci_pts_sf |>
  filter(gov_type %in% c("Nacional","Subnacional"))

# Small governance polygons
small_gov_polys <- nci_full |>
  filter(gov_simple %in% c("Comunidad","ONG"))

BUFFER_KM <- 10
cat(sprintf("  Buffer radius: %d km\n", BUFFER_KM))
cat(sprintf("  Comunidad polygons: %d | ONG polygons: %d\n",
            sum(small_gov_polys$gov_simple == "Comunidad"),
            sum(small_gov_polys$gov_simple == "ONG")))
cat(sprintf("  Comparison pool (Nacional + Subnacional): %d points\n\n",
            nrow(comparison_pts)))

buffer_results <- list()

for (i in seq_len(nrow(small_gov_polys))) {
  area_name <- small_gov_polys$nombre_1[i]
  area_gov  <- small_gov_polys$gov_simple[i]

  # Focal points
  focal_pts <- nci_pts_sf |>
    filter(gov_type == area_gov) |>
    st_filter(small_gov_polys[i, ], .predicate = st_intersects)

  if (nrow(focal_pts) < 5) {
    cat(sprintf("  %-35s (%s) — %d pts, skipping\n", area_name, area_gov, nrow(focal_pts)))
    next
  }

  # Buffer
  area_buffer <- st_buffer(st_geometry(small_gov_polys[i, ]), dist = BUFFER_KM * 1000)
  nearby_pts  <- comparison_pts[st_intersects(comparison_pts, area_buffer, sparse=FALSE)[,1], ]

  if (nrow(nearby_pts) < 10) {
    cat(sprintf("  %-35s (%s) — only %d neighbors, skipping\n",
                area_name, area_gov, nrow(nearby_pts)))
    next
  }

  # Rates
  focal_r <- focal_pts |> st_drop_geometry() |>
    summarise(n=n(),
              loss_hist=round(mean(loss_any)*100, 2),
              loss_rec=round(mean(loss_recent)*100, 2),
              gain=round(mean(gain_any_2020)*100, 2),
              stable=round(mean(stable_forest_2020)*100, 2),
              fire=round(mean(fire_any_recent)*100, 2),
              elev=round(mean(elevation)),
              slp=round(mean(slope), 1))

  comp_r <- nearby_pts |> st_drop_geometry() |>
    summarise(n=n(),
              loss_hist=round(mean(loss_any)*100, 2),
              loss_rec=round(mean(loss_recent)*100, 2),
              gain=round(mean(gain_any_2020)*100, 2),
              stable=round(mean(stable_forest_2020)*100, 2),
              fire=round(mean(fire_any_recent)*100, 2),
              elev=round(mean(elevation)),
              slp=round(mean(slope), 1))

  neigh_gov <- nearby_pts |> st_drop_geometry() |>
    count(gov_type, name = "n_neigh")

  buffer_results[[paste0(area_name, "_", i)]] <- tibble(
    area_name=area_name, governance=area_gov,
    focal_n=focal_r$n, neighbor_n=comp_r$n,
    neighbor_govs=paste(paste0(neigh_gov$gov_type,":",neigh_gov$n_neigh), collapse=" | "),
    focal_loss_hist=focal_r$loss_hist, neigh_loss_hist=comp_r$loss_hist,
    focal_loss_rec=focal_r$loss_rec,   neigh_loss_rec=comp_r$loss_rec,
    focal_gain=focal_r$gain,           neigh_gain=comp_r$gain,
    focal_stable=focal_r$stable,       neigh_stable=comp_r$stable,
    focal_fire=focal_r$fire,           neigh_fire=comp_r$fire,
    focal_elev=focal_r$elev,           neigh_elev=comp_r$elev,
    focal_slope=focal_r$slp,           neigh_slope=comp_r$slp
  )

  cat(sprintf("  %-35s (%s) | %d pts vs %d neighbors\n",
              area_name, area_gov, focal_r$n, comp_r$n))
  cat(sprintf("    Focal:  loss=%.1f%%, stable=%.1f%%, elev=%dm, slope=%.1f\u00b0\n",
              focal_r$loss_hist, focal_r$stable, focal_r$elev, focal_r$slp))
  cat(sprintf("    Neighb: loss=%.1f%%, stable=%.1f%%, elev=%dm, slope=%.1f\u00b0\n\n",
              comp_r$loss_hist, comp_r$stable, comp_r$elev, comp_r$slp))
}

buffer_df <- bind_rows(buffer_results)

cat("\nBuffer comparison summary:\n")
print(as.data.frame(buffer_df |>
  select(area_name, governance, focal_n, neighbor_n,
         focal_loss_hist, neigh_loss_hist,
         focal_stable, neigh_stable,
         focal_elev, neigh_elev,
         focal_slope, neigh_slope)))

write_csv(buffer_df, file.path(OUTPUT_D, "buffer_comparison.csv"))
cat("\n  \u2713 buffer_comparison.csv\n")

# Buffer figure
if (nrow(buffer_df) > 0) {
  fig_buf_dat <- buffer_df |>
    select(area_name, governance,
           focal_loss_hist, neigh_loss_hist,
           focal_stable, neigh_stable) |>
    pivot_longer(cols = c(focal_loss_hist, neigh_loss_hist,
                          focal_stable, neigh_stable),
                 names_to = "metric_group", values_to = "value") |>
    mutate(source = if_else(str_detect(metric_group, "focal"),
                            "Focal area", paste0("Neighbours (", BUFFER_KM, " km)")),
           metric = case_when(
             str_detect(metric_group, "loss")   ~ "Historical loss (%)",
             str_detect(metric_group, "stable") ~ "Stable forest (%)"),
           label = paste0(area_name, "\n(", governance, ")"))
  
  neigh_label <- paste0("Neighbours (", BUFFER_KM, " km)")
  buf_colors  <- setNames(c("#e67e22", "grey60"),
                          c("Focal area", neigh_label))

  fig_buf <- ggplot(fig_buf_dat, aes(x = label, y = value, fill = source)) +
    geom_col(position = position_dodge(width=0.65), width=0.55, alpha=0.9) +
    geom_text(aes(label = sprintf("%.1f%%", value)),
              position = position_dodge(width=0.65), vjust=-0.3, size=2.8, fontface="bold") +
    facet_wrap(~metric, scales = "free_y") +
    scale_fill_manual(values = buf_colors, name = NULL) +
    scale_y_continuous(labels=function(x) paste0(x,"%"), expand=expansion(mult=c(0,0.25))) +
    theme_minimal(base_size=11) +
    theme(plot.title=element_text(face="bold",size=13),
          plot.subtitle=element_text(size=9,color="grey40"),
          plot.caption=element_text(size=8,color="grey50",hjust=0,margin=margin(t=8)),
          panel.grid.major.x=element_blank(), panel.grid.minor=element_blank(),
          axis.title.x=element_blank(), axis.text.x=element_text(size=8),
          legend.position="top") +
    labs(title="Local Buffer Comparison — Comunidad & ONG vs Neighbours",
         subtitle=sprintf("Each area compared to Nacional/Subnacional NCI points within %d km", BUFFER_KM),
         y="Rate (%)",
         caption=paste0("Orange = Comunidad/ONG area. Grey = neighbours. ",
                        "Raw rates. Elevation/slope shown in summary table."))
  ggsave(file.path(OUTPUT_D, "fig3_buffer_comparison.png"),
         fig_buf, width=12, height=5, dpi=150, bg="white")
  cat("  \u2713 fig3_buffer_comparison.png\n")
}

# ─────────────────────────────────────────────────────────────────────────────
# 10. D3: GOVERNANCE REGRESSION (Nacional + ONG only, Comunidad excluded)
# ─────────────────────────────────────────────────────────────────────────────

cat("\n\nD3: Governance regression (Nacional + ONG vs Subnacional)\n")
cat(paste(rep("\u2500", 55), collapse=""), "\n\n")
cat("Comunidad EXCLUDED: 0% loss/fire/gain across 350 points causes\n")
cat("complete separation in logistic regression (OR = 0 or Inf).\n")
cat("Comunidad results are in the buffer comparison (D2) and\n")
cat("descriptive summary (D4) instead.\n\n")

# Filter out Comunidad for regression
dat_nci_reg <- dat |>
  filter(zone_broad == "NCI",
         gov_type %in% c("Subnacional", "Nacional", "ONG")) |>
  filter(!is.na(elevation), !is.na(slope), !is.na(log_dist_roads),
         !is.na(log_population), !is.na(precipitation)) |>
  mutate(
    gov_type = factor(gov_type, levels = c("Subnacional","Nacional","ONG")),
    elevation_s      = scale(elevation)[, 1],
    slope_s          = scale(slope)[, 1],
    log_dist_roads_s = scale(log_dist_roads)[, 1],
    log_population_s = scale(log_population)[, 1],
    treecover_s      = scale(treecover2000)[, 1],
    precip_s         = scale(precipitation)[, 1],
    fire_any_recent  = as.integer(fire_count_recent > 0)
  )

run_gov_reg <- function(data, outcome_var, label) {
  f <- as.formula(paste(outcome_var,
                        "~ gov_type + elevation_s + slope_s + log_dist_roads_s +",
                        "log_population_s + treecover_s + precip_s + ecoregion"))
  mod <- tryCatch(glm(f, data=data, family=binomial()), error=function(e) NULL)
  if (is.null(mod)) {
    cat(sprintf("  %-28s model failed\n", label))
    return(tibble())
  }
  coefs <- coef(summary(mod)); ci <- confint.default(mod)
  gov_rows <- grep("gov_type", rownames(coefs))
  if (length(gov_rows) == 0) return(tibble())

  results <- tibble(
    outcome  = label,
    gov_type = gsub("gov_type", "", rownames(coefs)[gov_rows]),
    or       = round(exp(coefs[gov_rows, "Estimate"]), 3),
    or_low   = round(exp(ci[gov_rows, 1]), 3),
    or_high  = round(exp(ci[gov_rows, 2]), 3),
    p_value  = round(coefs[gov_rows, "Pr(>|z|)"], 4)
  )
  for (i in seq_len(nrow(results)))
    cat(sprintf("  %-28s %-12s OR=%.3f [%.3f, %.3f] p=%.4f\n",
                label, results$gov_type[i], results$or[i],
                results$or_low[i], results$or_high[i], results$p_value[i]))
  return(results)
}

gov_reg <- bind_rows(
  run_gov_reg(dat_nci_reg, "loss_any",           "Historical loss"),
  run_gov_reg(dat_nci_reg, "loss_recent",        "Recent loss"),
  run_gov_reg(dat_nci_reg, "gain_any_2020",      "Any gain"),
  run_gov_reg(dat_nci_reg, "stable_forest_2020", "Stable forest"),
  run_gov_reg(dat_nci_reg, "fire_any_recent",    "Fire presence")
)

write_csv(gov_reg, file.path(OUTPUT_D, "governance_regression.csv"))
cat("\n  \u2713 governance_regression.csv\n")

# Fixed governance figure (no Comunidad)
if (nrow(gov_reg) > 0) {
  fig_gov <- gov_reg |>
    filter(is.finite(or), is.finite(or_low), is.finite(or_high),
           or > 0, or_low > 0, or_high > 0, or_high < 1e6) |>
    mutate(outcome = factor(outcome, levels = rev(unique(outcome))),
           significant = p_value < 0.05)

  fig_gov_plot <- ggplot(fig_gov, aes(x=or, y=outcome, color=gov_type, shape=significant)) +
    geom_vline(xintercept=1, linetype="dashed", color="grey50") +
    geom_errorbar(aes(xmin=or_low, xmax=or_high), width=0.2, linewidth=0.9,
                  position=position_dodge(width=0.5), orientation="y") +
    geom_point(size=3.5, position=position_dodge(width=0.5)) +
    scale_color_manual(values=c("Nacional"=COL_WDPA, "ONG"="#8e44ad"),
                       name="vs Subnacional") +
    scale_shape_manual(values=c("TRUE"=16,"FALSE"=1),
                       labels=c("TRUE"="p < 0.05","FALSE"="p \u2265 0.05"),
                       name="Significance") +
    scale_x_log10() +
    theme_minimal(base_size=11) +
    theme(plot.title=element_text(face="bold",size=13),
          plot.subtitle=element_text(size=9,color="grey40"),
          plot.caption=element_text(size=8,color="grey50",hjust=0,margin=margin(t=8)),
          panel.grid.minor=element_blank(), axis.title.y=element_blank(),
          legend.position="bottom", legend.box="vertical") +
    labs(title="Governance Effect — Nacional & ONG vs Subnacional (Terrain-Adjusted)",
         subtitle="Logistic regression | 7 covariates | log scale | Comunidad excluded (zero events)",
         x="Odds ratio vs Subnacional (log scale)",
         caption=paste0("Reference: Subnacional (n=3,000). Nacional n=2,000 | ONG n=550.\n",
                        "Comunidad excluded: complete separation. See buffer comparison."))
  ggsave(file.path(OUTPUT_D, "fig2_governance_regression.png"),
         fig_gov_plot, width=9, height=6, dpi=150, bg="white")
  cat("  \u2713 fig2_governance_regression.png\n")
}

# ─────────────────────────────────────────────────────────────────────────────
# 11. D4: DESCRIPTIVE COMUNIDAD/ONG SUMMARY
# ─────────────────────────────────────────────────────────────────────────────

cat("\n\nD4: Descriptive summary — Comunidad & ONG\n")
cat(paste(rep("\u2500", 45), collapse=""), "\n\n")

small_gov_desc <- dat |>
  filter(zone_broad == "NCI", gov_type %in% c("Comunidad","ONG")) |>
  group_by(gov_type) |>
  summarise(
    n=n(),
    loss_hist=round(mean(loss_any)*100, 2),
    loss_rec=round(mean(loss_recent)*100, 2),
    gain=round(mean(gain_any_2020)*100, 2),
    stable=round(mean(stable_forest_2020)*100, 2),
    fire=round(mean(fire_count_recent > 0)*100, 2),
    treecover=round(mean(treecover2000), 1),
    elev=round(mean(elevation)),
    slope=round(mean(slope), 1),
    .groups="drop")

cat("Cannot compare via regression (zero events = complete separation).\n")
cat("Reported descriptively:\n\n")
print(as.data.frame(small_gov_desc))
write_csv(small_gov_desc, file.path(OUTPUT_D, "comunidad_ong_descriptive.csv"))
cat("\n  \u2713 comunidad_ong_descriptive.csv\n")

# ─────────────────────────────────────────────────────────────────────────────
# 12. FINAL SUMMARY
# ─────────────────────────────────────────────────────────────────────────────

cat("\n\n================================================================\n")
cat("  SCRIPT C1 v2 COMPLETE\n")
cat("================================================================\n\n")

cat("PHASE C — NCI vs Unprotected:\n")
att_results |> select(period, odds_ratio, or_ci_low, or_ci_high, p_value) |>
  as.data.frame() |> print(row.names=FALSE)
cat(sprintf("\nDiD: Placebo OR=%.3f (p=%.4f) | DiD OR=%.3f (p=%.4f) | Parallel trends p=%.3f\n",
            exp(est_treat), p_treat, did_or, p_did, trend_p))

cat("\nPHASE D — Governance:\n")
cat("  D1 (Nacional vs Subnacional matched):\n")
gov_att |> select(label, odds_ratio, p_value) |> as.data.frame() |> print(row.names=FALSE)
cat(sprintf("\n  D2 (Buffer comparison): %d areas analysed\n", nrow(buffer_df)))
cat("  D3 (Regression): Comunidad excluded (separation)\n")
cat("  D4 (Descriptive): Comunidad/ONG terrain profiles documented\n")

cat("\nFiles:\n")
for (d in c(OUTPUT_C, OUTPUT_D))
  for (f in list.files(d)) cat(sprintf("  %s\n", file.path(d, f)))

cat("\nNEXT: Build v2 synthesis report.\n")
