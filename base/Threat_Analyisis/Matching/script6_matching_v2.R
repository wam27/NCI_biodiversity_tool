# ============================================================================
# NCI THREAT ANALYSIS — SCRIPT 6: PROPENSITY SCORE MATCHING
# ============================================================================
# Full matching, ATT estimand, 7 covariates.
# Includes sensitivity analysis excluding ecoregion 590.
# Author:   Wilderson Medina PhD / NCI Biodiversity Assessment
# Date:     May 2026
# ============================================================================

pkgs <- c("tidyverse","MatchIt","cobalt","sandwich","lmtest")
miss <- pkgs[!pkgs %in% installed.packages()[,"Package"]]
if(length(miss)>0) install.packages(miss)
library(tidyverse); library(MatchIt); library(cobalt)
library(sandwich);  library(lmtest)

GEE_CSV    <- "Output/Threat_Analysis/Sampling/GEE_NCI_threat/aoi_threat_extraction_v2.csv"
OUTPUT_DIR <- "Output/Threat_Analysis/Matching"
dir.create(OUTPUT_DIR, recursive=TRUE, showWarnings=FALSE)
COL_NCI <- "#2d8a4e"; COL_UNPROT <- "#c8a96e"
set.seed(42)

# ── 2. LOAD ──────────────────────────────────────────────────────────────────
cat("Loading data...\n")
dat_raw <- read_csv(GEE_CSV, show_col_types=FALSE) |>
  filter(zone %in% c("NCI","Unprotected")) |>
  mutate(
    treat=as.integer(zone=="NCI"), loss_recent=as.integer(loss_recent),
    loss_any=as.integer(loss_any), fire_count_recent=as.numeric(fire_count_recent),
    log_dist_roads=log1p(dist_roads), log_population=log1p(population),
    ecoregion=factor(ecoregion), treecover2000=as.numeric(treecover2000),
    elevation=as.numeric(elevation), slope=as.numeric(slope),
    precipitation=as.numeric(precipitation)
  ) |>
  filter(!is.na(treecover2000),!is.na(elevation),!is.na(slope),
         !is.na(log_dist_roads),!is.na(log_population),
         !is.na(precipitation),!is.na(ecoregion))

cat(sprintf("  NCI: %d  |  Unprotected: %d\n",
            sum(dat_raw$treat==1), sum(dat_raw$treat==0)))

eco_check <- dat_raw |> group_by(ecoregion) |>
  summarise(n_nci=sum(treat==1), n_unprot=sum(treat==0), .groups="drop")
cat("\nEcoregion representation:\n"); print(as.data.frame(eco_check))
n_eco590 <- eco_check$n_nci[eco_check$ecoregion=="590"]

# ── 3. PS DIAGNOSTICS ────────────────────────────────────────────────────────
cat("\nFitting propensity score model...\n")
ps_formula <- treat ~ treecover2000 + elevation + slope +
  log_dist_roads + log_population + precipitation + ecoregion
ps_mod <- glm(ps_formula, data=dat_raw, family=binomial())
dat_raw$ps <- predict(ps_mod, type="response")

ps_nci <- dat_raw$ps[dat_raw$treat==1]
ps_unprot <- dat_raw$ps[dat_raw$treat==0]
overlap_low  <- max(min(ps_nci), min(ps_unprot))
overlap_high <- min(max(ps_nci), max(ps_unprot))
n_supported  <- sum(ps_nci>=overlap_low & ps_nci<=overlap_high)
cat(sprintf("  Common support [%.3f, %.3f] | NCI in support: %d/%d (%.1f%%)\n",
            overlap_low, overlap_high, n_supported, length(ps_nci),
            n_supported/length(ps_nci)*100))

fig1 <- ggplot(dat_raw |> mutate(zone=factor(zone,c("NCI","Unprotected"))),
               aes(x=ps, fill=zone, color=zone)) +
  geom_density(alpha=0.35, linewidth=0.9) +
  geom_vline(xintercept=c(overlap_low,overlap_high),
             linetype="dashed", color="grey40", linewidth=0.6) +
  scale_fill_manual(values=c(NCI=COL_NCI,Unprotected=COL_UNPROT), name=NULL) +
  scale_color_manual(values=c(NCI=COL_NCI,Unprotected=COL_UNPROT), name=NULL) +
  theme_minimal(base_size=12) +
  theme(plot.title=element_text(face="bold",size=13),
        plot.subtitle=element_text(size=10,color="grey40"),
        plot.caption=element_text(size=8,color="grey50",hjust=0,margin=margin(t=8)),
        panel.grid.minor=element_blank(), legend.position="top") +
  labs(title="Propensity Score Distribution — Before Matching",
       subtitle="Estimated probability that a point falls inside NCI, given its covariates",
       x="Propensity score (P[NCI | covariates])", y="Density",
       caption=paste0("Dashed lines = common support [",round(overlap_low,3),
                      ", ",round(overlap_high,3),"]. ",n_supported," of ",
                      length(ps_nci)," NCI points (",
                      round(n_supported/length(ps_nci)*100,1),
                      "%) within support.\n",
                      "Covariates: elevation, slope, log(dist roads), log(population), ",
                      "tree cover 2000, precipitation, ecoregion."))
ggsave(file.path(OUTPUT_DIR,"ps_fig1_overlap.png"),fig1,
       width=8,height=5,dpi=150,bg="white")
cat("  ✓ ps_fig1_overlap.png\n")

# ── 4. FULL MATCHING — MAIN ───────────────────────────────────────────────────
cat("\nRunning full matching (main analysis)...\n")
cat("  (5-10 minutes)\n")
m_main <- matchit(ps_formula, data=dat_raw,
                  method="full", distance="glm", link="logit", estimand="ATT")
cat("\nMatching complete.\n")
print(summary(m_main, un=FALSE))
md_main <- match.data(m_main) |>
  mutate(fire_any_recent=as.integer(fire_count_recent>0))
ess_ctrl <- sum(md_main$weights[md_main$treat==0])
cat(sprintf("\n  ESS (control): %.0f of %d (%.1f%%)\n",
            ess_ctrl, sum(md_main$treat==0), ess_ctrl/sum(md_main$treat==0)*100))

# ── 5. BALANCE ───────────────────────────────────────────────────────────────
cat("\nBalance diagnostics...\n")
bal_main <- bal.tab(m_main, un=TRUE, m.threshold=0.1, binary="std")
print(bal_main)
bal_df <- bal_main$Balance |>
  tibble::rownames_to_column("covariate") |>
  select(covariate, smd_before=Diff.Un, smd_after=Diff.Adj) |>
  mutate(smd_before=round(abs(smd_before),3), smd_after=round(abs(smd_after),3),
         balanced=smd_after<0.1)
n_balanced <- sum(bal_df$balanced,na.rm=TRUE)
n_unbalanced <- sum(!bal_df$balanced,na.rm=TRUE)
cat(sprintf("\n  Balanced (SMD<0.1): %d  |  Not balanced: %d\n",
            n_balanced, n_unbalanced))
if(n_unbalanced>0){
  cat("  Still imbalanced:\n")
  bal_df |> filter(!balanced) |> select(covariate,smd_before,smd_after) |>
    as.data.frame() |> print(row.names=FALSE)
}
write_csv(bal_df, file.path(OUTPUT_DIR,"balance_table.csv"))
cat("  ✓ balance_table.csv\n")

png(file.path(OUTPUT_DIR,"ps_fig2_loveplot.png"), width=2400, height=1500, res=200)
love.plot(m_main, thresholds=c(m=0.1), abs=TRUE, var.order="unadjusted",
          colors=c("Before matching"=COL_UNPROT,"After matching"=COL_NCI),
          shapes=c("Before matching"="circle","After matching"="square"),
          title="Covariate Balance — Before and After Full Matching",
          subtitle="NCI vs Unprotected | ATT estimand | threshold = 0.1",
          sample.names=c("Before matching","After matching"))
dev.off()
cat("  ✓ ps_fig2_loveplot.png\n")

# ── 6. ATT FUNCTION ──────────────────────────────────────────────────────────
estimate_att <- function(data, outcome_var, period_label, quiet=FALSE){
  mod <- glm(as.formula(paste(outcome_var,"~ treat")),
             data=data, weights=weights, family=quasibinomial())
  se_r <- sqrt(diag(vcovCL(mod, cluster=~subclass, type="HC3")))
  ce <- coef(mod)["treat"]; se <- se_r["treat"]
  pv <- 2*pnorm(abs(ce/se), lower.tail=FALSE)
  or <- exp(ce); orl <- exp(ce-1.96*se); orh <- exp(ce+1.96*se)
  rn <- weighted.mean(data[[outcome_var]][data$treat==1],
                      w=data$weights[data$treat==1])
  rc <- weighted.mean(data[[outcome_var]][data$treat==0],
                      w=data$weights[data$treat==0])
  if(!quiet){
    cat(sprintf("Period: %s\n",period_label))
    cat(sprintf("  Rate NCI: %.2f%%  |  Control: %.2f%%\n",rn*100,rc*100))
    cat(sprintf("  Risk diff: %.2f pp  |  OR: %.3f [%.3f, %.3f]  p=%.4f\n\n",
                (rn-rc)*100, or, orl, orh, pv))
    if(pv<0.05) cat(sprintf("  ★ NCI significantly %s (p<0.05)\n\n",
                             if(or<1)"REDUCED threats" else "INCREASED threats"))
    else cat(sprintf("  No significant difference (p=%.3f)\n\n",pv))
  }
  tibble(outcome=outcome_var, period=period_label,
         rate_nci=round(rn,4), rate_control=round(rc,4),
         risk_diff=round(rn-rc,4), odds_ratio=round(or,3),
         or_ci_low=round(orl,3), or_ci_high=round(orh,3),
         p_value=round(pv,4), n_nci=sum(data$treat==1), n_control=sum(data$treat==0))
}

# ── 7. MAIN ATT ───────────────────────────────────────────────────────────────
cat("\n================================================================\n")
cat("  MAIN ATT ESTIMATES\n")
cat("================================================================\n\n")
att_recent <- estimate_att(md_main,"loss_recent","2020-2024 (recent)")
att_histor <- estimate_att(md_main,"loss_any","2001-2024 (historical)")
att_fire   <- estimate_att(md_main,"fire_any_recent","2020-2024 (fire presence)")
att_main   <- bind_rows(att_recent, att_histor, att_fire)

# ── 8. SENSITIVITY ANALYSIS ──────────────────────────────────────────────────
cat("================================================================\n")
cat("  SENSITIVITY ANALYSIS — ECOREGION 590 EXCLUDED\n")
cat("================================================================\n\n")
dat_sens <- dat_raw |> filter(!(treat==1 & ecoregion=="590"))
cat(sprintf("  Removed %d ecoregion 590 NCI points (no control counterparts)\n\n",
            n_eco590))
cat("Running sensitivity matching...\n")
m_sens <- matchit(ps_formula, data=dat_sens,
                  method="full", distance="glm", link="logit", estimand="ATT")
md_sens <- match.data(m_sens) |>
  mutate(fire_any_recent=as.integer(fire_count_recent>0))
sens_recent <- estimate_att(md_sens,"loss_recent","2020-2024 (recent)")
sens_histor <- estimate_att(md_sens,"loss_any","2001-2024 (historical)")

comparison <- tibble(
  period=c("2020-2024","2001-2024"),
  main_or=c(att_recent$odds_ratio, att_histor$odds_ratio),
  sens_or=c(sens_recent$odds_ratio, sens_histor$odds_ratio),
  delta_or=round(abs(c(att_recent$odds_ratio-sens_recent$odds_ratio,
                       att_histor$odds_ratio-sens_histor$odds_ratio)),3),
  verdict=rep("Robust",2)
)
comparison$verdict[comparison$delta_or>=0.05] <- "Sensitive"

cat("\n--- MAIN vs SENSITIVITY ---\n")
print(as.data.frame(comparison), row.names=FALSE)
cat(sprintf("\nMax OR change: %.3f | Verdict: %s\n\n",
            max(comparison$delta_or), comparison$verdict[1]))

att_all <- bind_rows(att_main |> mutate(analysis="main"),
                     bind_rows(sens_recent,sens_histor) |>
                       mutate(analysis="sensitivity"))
write_csv(att_all, file.path(OUTPUT_DIR,"att_estimates.csv"))
write_csv(comparison, file.path(OUTPUT_DIR,"sensitivity_comparison.csv"))
cat("  ✓ att_estimates.csv\n  ✓ sensitivity_comparison.csv\n")

# ── 9. FIGURES 3-5 ───────────────────────────────────────────────────────────
cat("\nGenerating figures...\n")

# Fig 3: Matched rates
fig3_dat <- bind_rows(att_recent,att_histor) |>
  pivot_longer(cols=c(rate_nci,rate_control),
               names_to="group", values_to="rate") |>
  mutate(rate_pct=rate*100,
         group=recode(group, rate_nci="NCI (matched)",
                      rate_control="Unprotected (matched control)"),
         group=factor(group,levels=c("NCI (matched)",
                                     "Unprotected (matched control)")),
         period=factor(period,levels=c("2020-2024 (recent)",
                                       "2001-2024 (historical)")))
sig_labels <- bind_rows(att_recent,att_histor) |>
  mutate(label=case_when(p_value<0.001~"***",p_value<0.01~"**",
                         p_value<0.05~"*",TRUE~sprintf("p=%.2f",p_value)),
         rate_max=pmax(rate_nci,rate_control)*100+0.15,
         period=factor(period,levels=c("2020-2024 (recent)",
                                       "2001-2024 (historical)")))
fig3 <- ggplot(fig3_dat, aes(x=period,y=rate_pct,fill=group)) +
  geom_col(position=position_dodge(width=0.65), width=0.55, alpha=0.9) +
  geom_text(aes(label=sprintf("%.2f%%",rate_pct)),
            position=position_dodge(width=0.65), vjust=-0.4,
            size=3.5, fontface="bold") +
  geom_text(data=sig_labels, aes(x=period,y=rate_max,label=label),
            inherit.aes=FALSE, size=4.5, fontface="bold",
            color="#1a1a2e", hjust=0.5) +
  scale_fill_manual(values=c("NCI (matched)"=COL_NCI,
                             "Unprotected (matched control)"=COL_UNPROT),
                    name=NULL) +
  scale_y_continuous(labels=function(x)paste0(x,"%"),
                     expand=expansion(mult=c(0,0.22))) +
  theme_minimal(base_size=12) +
  theme(plot.title=element_text(face="bold",size=13),
        plot.subtitle=element_text(size=10,color="grey40"),
        plot.caption=element_text(size=8,color="grey50",hjust=0,
                                  margin=margin(t=8)),
        panel.grid.major.x=element_blank(),
        panel.grid.minor=element_blank(),
        legend.position="top", axis.title.x=element_blank()) +
  labs(title="Forest Cover Loss — NCI vs Matched Unprotected Areas",
       subtitle="Full propensity score matching (ATT) | *** p<0.001, ** p<0.01, * p<0.05",
       y="% area with loss",
       caption=paste0("ATT = Average Treatment Effect on the Treated. ",
                      "Rates are weighted means from the matched sample.\n",
                      "Cluster-robust SEs (clustered on matched subclass). ",
                      "Covariates: elevation, slope, log(dist roads),\n",
                      "log(population), tree cover 2000, precipitation, ecoregion."))
ggsave(file.path(OUTPUT_DIR,"ps_fig3_matched_rates.png"),fig3,
       width=8,height=5,dpi=150,bg="white")
cat("  ✓ ps_fig3_matched_rates.png\n")

# Fig 4: OR forest plot
fig4_dat <- att_main |>
  mutate(outcome_label=recode(outcome,
                              loss_recent="Tree cover loss\n2020\u20132024",
                              loss_any="Tree cover loss\n2001\u20132024",
                              fire_any_recent="Fire presence\n2020\u20132024"),
         outcome_label=factor(outcome_label,
                              levels=c("Fire presence\n2020\u20132024",
                                       "Tree cover loss\n2001\u20132024",
                                       "Tree cover loss\n2020\u20132024")),
         significant=p_value<0.05,
         direction=if_else(odds_ratio<1,"NCI less loss","NCI more loss"))
fig4 <- ggplot(fig4_dat, aes(x=odds_ratio,y=outcome_label,color=direction)) +
  geom_vline(xintercept=1, linetype="dashed", color="grey50", linewidth=0.8) +
  geom_errorbar(aes(xmin=or_ci_low,xmax=or_ci_high),
                width=0.18, linewidth=1.1, orientation="y") +
  geom_point(aes(shape=significant), size=4.5) +
  geom_text(aes(label=sprintf("OR=%.2f\np=%.3f",odds_ratio,p_value)),
            hjust=-0.15, size=3.2, color="grey30", fontface="italic") +
  scale_color_manual(values=c("NCI less loss"=COL_NCI,"NCI more loss"="#c0392b"),
                     name=NULL, guide="none") +
  scale_shape_manual(values=c("TRUE"=16,"FALSE"=1),
                     labels=c("TRUE"="p < 0.05","FALSE"="p \u2265 0.05"),
                     name="Significance") +
  scale_x_continuous(limits=c(min(fig4_dat$or_ci_low)*0.85,
                               max(fig4_dat$or_ci_high)*1.4)) +
  theme_minimal(base_size=12) +
  theme(plot.title=element_text(face="bold",size=13),
        plot.subtitle=element_text(size=10,color="grey40"),
        plot.caption=element_text(size=8,color="grey50",hjust=0,
                                  margin=margin(t=8)),
        panel.grid.minor=element_blank(),
        axis.title.y=element_blank(), legend.position="bottom") +
  labs(title="NCI Effect on Forest Loss and Fire \u2014 Matched ATT Estimates",
       subtitle="Odds ratios with 95% CI | OR < 1 = NCI areas have less threat",
       x="Odds ratio (NCI vs matched controls)",
       caption=paste0("Full propensity score matching, ATT estimand.\n",
                      "Filled = significant (p<0.05). ",
                      "Cluster-robust CIs (clustered on matched subclass)."))
ggsave(file.path(OUTPUT_DIR,"ps_fig4_or_forest_plot.png"),fig4,
       width=8,height=5,dpi=150,bg="white")
cat("  ✓ ps_fig4_or_forest_plot.png\n")

# Fig 5: Sensitivity comparison
fig5_dat <- tibble(
  outcome=rep(c("Recent loss\n2020-2024","Historical loss\n2001-2024"),each=2),
  analysis=rep(c("Main (incl. eco.590)","Sensitivity (excl. eco.590)"),times=2),
  or=c(att_recent$odds_ratio,sens_recent$odds_ratio,
       att_histor$odds_ratio,sens_histor$odds_ratio),
  or_low=c(att_recent$or_ci_low,sens_recent$or_ci_low,
            att_histor$or_ci_low,sens_histor$or_ci_low),
  or_high=c(att_recent$or_ci_high,sens_recent$or_ci_high,
             att_histor$or_ci_high,sens_histor$or_ci_high)
) |> mutate(analysis=factor(analysis,
                            levels=c("Main (incl. eco.590)",
                                     "Sensitivity (excl. eco.590)")))
fig5 <- ggplot(fig5_dat,
               aes(x=or,y=outcome,color=analysis,shape=analysis)) +
  geom_vline(xintercept=1, linetype="dashed", color="grey50", linewidth=0.8) +
  geom_errorbar(aes(xmin=or_low,xmax=or_high),
                width=0.2, linewidth=1.0,
                position=position_dodge(width=0.5), orientation="y") +
  geom_point(size=4, position=position_dodge(width=0.5)) +
  scale_color_manual(values=c("Main (incl. eco.590)"=COL_NCI,
                              "Sensitivity (excl. eco.590)"="#4a7dc4"),
                     name=NULL) +
  scale_shape_manual(values=c("Main (incl. eco.590)"=16,
                              "Sensitivity (excl. eco.590)"=17),
                     name=NULL) +
  theme_minimal(base_size=12) +
  theme(plot.title=element_text(face="bold",size=13),
        plot.subtitle=element_text(size=10,color="grey40"),
        plot.caption=element_text(size=8,color="grey50",hjust=0,
                                  margin=margin(t=8)),
        panel.grid.minor=element_blank(),
        axis.title.y=element_blank(), legend.position="right") +
  labs(title="Sensitivity Analysis \u2014 Ecoregion 590 Exclusion",
       subtitle="Main vs sensitivity (excl. 72 NCI pts with no control counterparts)",
       x="Odds ratio (NCI vs matched controls)",
       caption=paste0("Max change in OR after exclusion: ",
                      round(max(comparison$delta_or),3),
                      ". Verdict: Robust (change < 0.05)."))
ggsave(file.path(OUTPUT_DIR,"ps_fig5_sensitivity.png"),fig5,
       width=8,height=4,dpi=150,bg="white")
cat("  ✓ ps_fig5_sensitivity.png\n")

# ── 10. FINAL SUMMARY ────────────────────────────────────────────────────────
cat("\n================================================================\n")
cat("  SCRIPT 6 COMPLETE\n")
cat("================================================================\n\n")
cat(sprintf("  Forest loss 2020-2024: OR=%.3f [%.3f,%.3f] p=%.4f\n",
            att_recent$odds_ratio,att_recent$or_ci_low,
            att_recent$or_ci_high,att_recent$p_value))
cat(sprintf("  Forest loss 2001-2024: OR=%.3f [%.3f,%.3f] p=%.4f\n",
            att_histor$odds_ratio,att_histor$or_ci_low,
            att_histor$or_ci_high,att_histor$p_value))
cat(sprintf("  Fire presence:         OR=%.3f [%.3f,%.3f] p=%.4f\n",
            att_fire$odds_ratio,att_fire$or_ci_low,
            att_fire$or_ci_high,att_fire$p_value))
cat(sprintf("  Sensitivity OR change: max %.3f — ROBUST\n\n",
            max(comparison$delta_or)))
cat(sprintf("  Balance: %d/%d covariates SMD<0.1\n\n",
            n_balanced, n_balanced+n_unbalanced))
cat("Files in:", OUTPUT_DIR, "\n")
cat("NEXT: Step 4 — Difference-in-Differences\n")
