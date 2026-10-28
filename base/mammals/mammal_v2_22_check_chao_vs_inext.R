# =============================================================================
# mammal_v2_22_check_chao_vs_inext.R     CHECK OF THE HAND-CODED CHAO CALCULATIONS AGAINST iNEXT
#
# WHAT IT DOES
#   Script 16 computes, for every area x detection guild, the sample coverage (Chao & Jost 2012; Chao et al. 2014)
#   and the Chao2 richness estimate with its own function (coverage_fn). This script rebuilds the same
#   species x 1-km-cell presence matrices, gives them to the published package iNEXT, and compares:
#       - the inputs   (cells T, detections U, species, singletons Q1, doubletons Q2)
#       - the coverage (iNEXT::DataInfo, column SC)
#       - the Chao2 richness estimate (iNEXT::ChaoRichness)
#       - the final verdict "adequate / partial / insufficient" (same rule as script 16)
#   It READS the files written by scripts 15 and 16 and writes only NEW files. About 2-10 minutes.
#
# BEFORE YOU RUN (once):   install.packages("iNEXT")
#   Run script 16 first if mammal_v12_occ_adequacy_area_guild.csv or mammal_v12_guild_assignment.csv is missing.
#
# HOW TO RUN: open this file in RStudio (restart R first: Session > Restart R), click Source.
#   To check more layers change LAYERS_CHECK below (e.g. c("pa", "programs", "potenciales")).
#
# WRITES (folder v2):  chao_vs_inext_all.csv      every area x guild compared
#                      chao_vs_inext_changes.csv  combinations whose verdict would change
#                      mammal_v2_22_chao_vs_inext_log.txt   <- send me this file
# =============================================================================
suppressPackageStartupMessages({ library(data.table); library(iNEXT) })

#### 0. SETTINGS ####
if (!exists("ROOT")) ROOT <- "Z:/NCI_2026/Data"
OUT <- file.path(ROOT, "Lists/List of Mammals/v2")
LAYERS_CHECK <- c("pa", "programs")          # layers to check ("pa" = the 185 NCI protected areas)
ADEQ_COVERAGE <- 0.80; ADEQ_MIN_DETECT <- 20; ADEQ_MIN_CELLS <- 5   # SAME rule as script 16
COV_TOL <- 0.001      # script 16 rounds coverage to 3 decimals, so differences up to 0.0005 are rounding only
EST_TOL <- 0.06       # script 16 rounds the estimate to 1 decimal (differences up to 0.05 are rounding only)
say <- function(...) cat(sprintf(...), "\n", sep = ""); hdr <- function(t) cat("\n=====", t, "=====\n")

#### 1. FUNCTIONS ####
# species x cell presence/absence matrix (what iNEXT calls datatype = "incidence_raw")
inc_matrix <- function(sp, cell) {
  inc <- unique(data.table(sp = as.character(sp), cell = as.character(cell)))
  tb <- table(inc$sp, inc$cell)
  matrix(as.integer(tb > 0), nrow = nrow(tb), dimnames = list(rownames(tb), colnames(tb)))
}
# what iNEXT says for one matrix
inext_one <- function(m) {
  if (ncol(m) < 2) return(NULL)
  di <- suppressWarnings(iNEXT::DataInfo(list(x = m), datatype = "incidence_raw"))
  ce <- suppressWarnings(iNEXT::ChaoRichness(list(x = m), datatype = "incidence_raw"))
  data.table(inx_T = di$T[1], inx_U = di$U[1], inx_S = di$S.obs[1], inx_Q1 = di$Q1[1], inx_Q2 = di$Q2[1],
             inx_cov = di$SC[1], inx_est = ce$Estimator[1])
}
# the coverage formula as published (with the three cases of the correction factor) - used only to EXPLAIN differences
cov_chao <- function(Q1, Q2, U, Tn) {
  A <- suppressWarnings(ifelse(Q2 > 0, (Tn - 1) * Q1 / ((Tn - 1) * Q1 + 2 * Q2),
                        ifelse(Q1 > 0, (Tn - 1) * (Q1 - 1) / ((Tn - 1) * (Q1 - 1) + 2), 1)))
  1 - Q1 / U * A
}
classify <- function(cov, U, Tn)
  ifelse(U == 0, "no_records",
  ifelse(!is.na(cov) & cov >= ADEQ_COVERAGE & U >= ADEQ_MIN_DETECT & Tn >= ADEQ_MIN_CELLS, "adequate",
  ifelse(U >= ADEQ_MIN_DETECT, "partial", "insufficient")))

# rp   : one row per record x area with columns layer, area_code, guild, id12, cell
# hand : the table written by script 16 (mammal_v12_occ_adequacy_area_guild.csv)
run_check <- function(rp, hand) {
  rp <- rp[layer %in% LAYERS_CHECK & !is.na(guild) & guild != "unassigned"]
  setkey(rp, layer, area_code, guild)
  keys <- unique(rp[, .(layer, area_code, guild)])
  say("area x guild combinations with records in %s: %d", paste(LAYERS_CHECK, collapse = " + "), nrow(keys))
  res <- vector("list", nrow(keys))
  for (i in seq_len(nrow(keys))) {
    sub <- rp[list(keys$layer[i], keys$area_code[i], keys$guild[i])]
    r <- tryCatch(inext_one(inc_matrix(sub$id12, sub$cell)), error = function(e) { cat("  iNEXT failed for", unlist(keys[i]), ":", conditionMessage(e), "\n"); NULL })
    if (!is.null(r)) res[[i]] <- cbind(keys[i], r)
    if (i %% 100 == 0) say("  ... %d / %d", i, nrow(keys))
  }
  res <- rbindlist(res)
  h <- hand[layer %in% LAYERS_CHECK, .(layer, area_code, guild, h_S = n_species_obs, h_est = n_species_est, h_T = n_cells,
                                       h_U = n_detections, h_Q1 = Q1, h_Q2 = Q2, h_cov = coverage, h_adeq = adequacy)]
  cmp <- merge(res, h, by = c("layer", "area_code", "guild"))
  cmp[, inputs_ok := h_T == inx_T & h_U == inx_U & h_S == inx_S & h_Q1 == inx_Q1 & h_Q2 == inx_Q2]
  cmp[, `:=`(cov_diff = inx_cov - h_cov, est_diff = inx_est - h_est,
             cov_formula_ok = abs(cov_chao(inx_Q1, inx_Q2, inx_U, inx_T) - inx_cov) < 1e-4,   # DataInfo rounds SC to 4 decimals
             inx_adeq = classify(round(inx_cov, 3), inx_U, inx_T))]
  cmp[, changed := h_adeq != inx_adeq]
  cmp
}

report <- function(cmp, names_tab = NULL) {
  if (!is.null(names_tab)) cmp[names_tab, area_name := i.norm_name, on = c("layer", "area_code")]
  if (!"area_name" %in% names(cmp)) cmp[, area_name := NA_character_]
  say("iNEXT version: %s | combinations compared: %d", as.character(packageVersion("iNEXT")), nrow(cmp))

  hdr("A. Are the inputs identical? (cells, detections, species, singletons, doubletons)")
  say("identical in %d of %d combinations", sum(cmp$inputs_ok), nrow(cmp))
  if (any(!cmp$inputs_ok)) { cat("Differences (first 15) - the matrices rebuilt here are NOT the ones script 16 used:\n")
    print(head(cmp[inputs_ok == FALSE, .(layer, area_code, guild, h_T, inx_T, h_U, inx_U, h_S, inx_S, h_Q1, inx_Q1, h_Q2, inx_Q2)], 15), row.names = FALSE) }

  gA <- cmp[inx_Q2 > 0]; gB <- cmp[inx_Q2 == 0 & inx_Q1 > 0]; gC <- cmp[inx_Q1 == 0]
  hdr("B. Coverage and Chao2 richness when there are doubletons (Q2 > 0): the standard case")
  say("combinations: %d | largest |coverage difference| = %.4f | largest |richness difference| = %.3f",
      nrow(gA), if (nrow(gA)) max(abs(gA$cov_diff)) else NA, if (nrow(gA)) max(abs(gA$est_diff)) else NA)
  okA <- nrow(gA) > 0 && all(abs(gA$cov_diff) <= COV_TOL) && all(abs(gA$est_diff) <= EST_TOL)
  say("VERDICT B: %s", if (okA) "MATCH - the hand-coded calculation reproduces iNEXT (differences are rounding only)" else "DIFFERENT - see the table below")
  if (nrow(gA) && !okA) print(head(gA[abs(cov_diff) > COV_TOL | abs(est_diff) > EST_TOL, .(layer, area_code, guild, h_cov, inx_cov, h_est, inx_est)], 15), row.names = FALSE)

  hdr("C. Coverage when there are singletons but NO doubletons (Q1 > 0, Q2 = 0)")
  say("combinations: %d", nrow(gB))
  if (nrow(gB)) {
    say("coverage difference (iNEXT minus hand-coded): min %.4f | median %.4f | max %.4f", min(gB$cov_diff), median(gB$cov_diff), max(gB$cov_diff))
    say("richness difference: largest |difference| = %.3f", max(abs(gB$est_diff)))
    say("iNEXT coverage equals the published formula (case Q2 = 0) in %d of %d", sum(gB$cov_formula_ok), nrow(gB))
    cat("Why: with Q2 = 0 the published formula uses (T-1)(Q1-1) / ((T-1)(Q1-1) + 2) as the correction factor; script 16 uses a factor of about 1,\n",
        "so its coverage is lower (more conservative) than iNEXT's. With Q1 = 1 and Q2 = 0 iNEXT gives coverage 1.\n", sep = "")
  }
  hdr("D. Coverage when there are no singletons (Q1 = 0)")
  say("combinations: %d | both give coverage 1 in %d", nrow(gC), sum(gC$h_cov == 1 & gC$inx_cov == 1))

  hdr("E. Would the verdict (adequate / partial / insufficient) change if iNEXT's coverage were used?")
  print(dcast(cmp, layer + h_adeq ~ inx_adeq, value.var = "area_code", fun.aggregate = length), row.names = FALSE)
  ch <- cmp[changed == TRUE, .(layer, area_code, area_name, guild, n_cells = h_T, n_detections = h_U, Q1 = h_Q1, Q2 = h_Q2,
                               hand_cov = h_cov, inext_cov = round(inx_cov, 3), hand_verdict = h_adeq, inext_verdict = inx_adeq)]
  say("verdicts that change: %d of %d", nrow(ch), nrow(cmp))
  if (nrow(ch)) print(ch, row.names = FALSE)

  hdr("F. Spot check: aquatic guild of ACUS Provincial de Pastaza")
  sp <- cmp[layer == "pa" & grepl("pastaza", area_name, ignore.case = TRUE) & guild == "aquatic"]
  if (nrow(sp)) print(sp[, .(area_name, guild, T = inx_T, U = inx_U, Q1 = inx_Q1, Q2 = inx_Q2, hand_cov = h_cov, inext_cov = round(inx_cov, 3),
                             hand_est = h_est, inext_est = round(inx_est, 2))], row.names = FALSE) else cat("not found (check LAYERS_CHECK includes 'pa')\n")
  ch
}

#### 2. MAIN ####
main <- function() {
  say("SCRIPT mammal_v2_22 | %s", format(Sys.time()))
  if (!requireNamespace("arrow", quietly = TRUE)) stop("package arrow is needed (you already use it in scripts 15-16)")
  f <- c(file.path(OUT, c("mammal_v12_occ_clean.parquet", "mammal_v12_occ_in_areas.parquet", "mammal_v12_guild_assignment.csv",
                          "mammal_v12_occ_adequacy_area_guild.csv")))
  for (x in f) if (!file.exists(x)) stop("Missing file (run script 16 first): ", x)
  hdr("1. Read")
  rec   <- as.data.table(arrow::read_parquet(f[1], col_select = c("rid", "id12", "cx", "cy")))
  pairs <- as.data.table(arrow::read_parquet(f[2])); pairs[, area_code := as.character(area_code)]
  gd    <- fread(f[3], encoding = "UTF-8")
  hand  <- fread(f[4], encoding = "UTF-8", colClasses = list(character = "area_code"))
  rp <- merge(pairs[layer %in% LAYERS_CHECK, .(rid, layer, area_code)], rec, by = "rid")
  rp[, guild := gd$guild[match(id12, gd$id12)]]; rp[, cell := paste(cx, cy)]
  say("records x areas: %s | areas with an adequacy row in script 16 output: %d", format(nrow(rp), big.mark = ","), uniqueN(hand[layer %in% LAYERS_CHECK, area_code]))
  nm <- NULL; fm <- file.path(OUT, "mammal_v12_metrics_by_area.csv")
  if (file.exists(fm)) { nm <- fread(fm, encoding = "UTF-8", colClasses = list(character = "area_code"))
                         if (!all(c("layer", "area_code", "norm_name") %in% names(nm))) nm <- NULL else nm <- nm[, .(layer, area_code, norm_name)] }
  hdr("2. Compare with iNEXT")
  cmp <- run_check(rp, hand)
  ch  <- report(cmp, nm)
  fwrite(cmp, file.path(OUT, "chao_vs_inext_all.csv")); fwrite(ch, file.path(OUT, "chao_vs_inext_changes.csv"))
  say("\nwritten: chao_vs_inext_all.csv (%d rows), chao_vs_inext_changes.csv (%d rows)", nrow(cmp), nrow(ch))
  cat("\nSend me mammal_v2_22_chao_vs_inext_log.txt\n")
}

if (!exists("NCI_TEST")) {
  sink(file.path(OUT, "mammal_v2_22_chao_vs_inext_log.txt"), split = TRUE)
  tryCatch(main(), error = function(e) cat("\nSTOPPED:", conditionMessage(e), "\n"), finally = sink())
}
