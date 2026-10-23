# =============================================================================
# verify_part3.R  --  settles the last open numbers in Report 03-1 (version 2)
# =============================================================================
# WHAT IT CHECKS
#   P3-A  The "one in five (20%)", the 336 / 250 / 74%, the 312 of 1,353 (23%)
#         and the 98 species, using the pipeline's own taxonomy crosswalk.
#   P3-B  Table 9 regenerated on the MDD layer (the table's footnote asks for it).
#   P3-C  Where the nine hand-corrected species occur (does any Table 6 unit change?).
#
# HOW TO RUN (3 steps)
#   1. Run verify_part2.R first, exactly as before (Source it). Do NOT close R.
#   2. In the SAME R session open this file and click Source (Ctrl+Shift+S).
#   3. Send me the file  verify_part3_output.txt  (it is saved in the folder that
#      verify_part2.R used, normally Z:/NCI_2026).
# =============================================================================

need <- c("to_iucn", "occ", "rich", "area_rep", "pm", "section", "spp_of", "OCC_DIR")
miss <- need[!vapply(need, exists, logical(1))]
if (length(miss)) {
  stop("Run verify_part2.R first (Source it), then Source this file in the same R session. Missing: ",
       paste(miss, collapse = ", "))
}

sink("verify_part3_output.txt", split = TRUE)

# -----------------------------------------------------------------------------
# P3-A. Recall / precision, with the crosswalk file the pipeline itself wrote
# -----------------------------------------------------------------------------
section("P3-A. Recall and precision using the pipeline's own crosswalk", {
  xw <- read.csv(file.path(OCC_DIR, "occ_taxonomy_crosswalk.csv"), stringsAsFactors = FALSE)
  xw <- xw[!duplicated(xw$sci_name), ]
  xw_map <- setNames(xw$matched_name, xw$sci_name)

  # Name translation: first the synonym tables (same as part 2), then the crosswalk.
  to_iucn3 <- function(x) {
    b <- to_iucn(x)
    a <- unname(xw_map[x])
    ifelse(b != x, b, ifelse(!is.na(a) & nzchar(a), a, x))
  }

  pa_rows <- rich[rich$layer == "pa", ]
  all_mdd <- unique(trimws(unlist(strsplit(paste(pa_rows$spp_list[!is.na(pa_rows$spp_list)], collapse = "; "), "; "))))
  all_mdd <- all_mdd[nzchar(all_mdd)]
  cat("PA species names (MDD):", length(all_mdd),
      "| found in the crosswalk file:", sum(all_mdd %in% xw$sci_name),
      "| translated differently by crosswalk than by part-2 method:",
      sum(to_iucn3(all_mdd) != to_iucn(all_mdd)), "\n")
  cat("match_type values in the crosswalk:\n"); print(table(xw$match_type))

  occ$sp <- ifelse(!is.na(occ$iucn_name) & nzchar(occ$iucn_name), occ$iucn_name, occ$sci_gbif)
  occ_pa <- occ[occ$layer == "pa" & !is.na(occ$sp), ]
  rec <- unique(data.frame(area_code = occ_pa$area_code, sp = occ_pa$sp, stringsAsFactors = FALSE))

  pred <- do.call(rbind, lapply(seq_len(nrow(pa_rows)), function(i) {
    s <- pa_rows$spp_list[i]
    if (is.na(s) || !nzchar(trimws(s))) return(NULL)
    v <- trimws(strsplit(s, "; ")[[1]]); v <- v[nzchar(v)]
    data.frame(area_code = pa_rows$area_code[i], sp = to_iucn3(v), stringsAsFactors = FALSE)
  }))
  pred <- unique(pred)

  rk <- paste(rec$area_code, rec$sp, sep = "|")
  pk <- paste(pred$area_code, pred$sp, sep = "|")
  rec$predicted <- rk %in% pk
  pred$hit <- pk %in% rk

  sp_rec  <- unique(rec$sp)
  sp_pred <- unique(pred$sp)
  any_pred <- tapply(rec$predicted, rec$sp, any)

  cat("\n--- Network level ---\n")
  cat("Distinct species recorded (PA layer):", length(sp_rec), "(report 392)\n")
  cat("Reserve-species records:", nrow(rec), "| recorded where the map does NOT predict them:",
      sum(!rec$predicted), "=", sprintf("%.1f%%", 100 * mean(!rec$predicted)),
      "(report: 312 of 1,353 = 23%)\n")
  cat("Species never predicted in ANY reserve where they were recorded:", sum(!any_pred), "(report: 98)\n")
  cat("Species recorded but never predicted in any reserve at all:", sum(!(sp_rec %in% sp_pred)), "(pipeline file: 45)\n")

  cat("\n--- Species level (the like-for-like comparison with birds) ---\n")
  cat("Predicted species:", length(sp_pred), "| of them recorded somewhere:", sum(sp_pred %in% sp_rec),
      "=", sprintf("%.1f%%", 100 * mean(sp_pred %in% sp_rec)), "\n")
  cat("Recorded species as a share of the 815 predicted:", sprintf("%.1f%%", 100 * length(sp_rec) / 815),
      "(birds: 2,283 / 2,466 = 92.6%)\n")

  cat("\n--- Reserve level, by how well sampled the reserve is ---\n")
  nsp <- table(rec$area_code)
  thr <- c(1, 10, 20, 40, 80, 128)
  out <- do.call(rbind, lapply(thr, function(k) {
    ar <- names(nsp)[nsp >= k]
    r  <- rec[rec$area_code %in% ar, ]
    p  <- pred[pred$area_code %in% ar, ]
    sp_r   <- unique(r$sp)
    sp_hit <- unique(r$sp[r$predicted])
    data.frame(min_species_recorded = k, reserves = length(ar),
               species_recorded = length(sp_r),
               predicted_in_at_least_one = length(sp_hit),
               pct_species = round(100 * length(sp_hit) / length(sp_r)),
               precision_pct_of_records = round(100 * mean(r$predicted), 1),
               recall_pct_of_predictions = round(100 * mean(p$hit), 1))
  }))
  print(out, row.names = FALSE)
  cat("Report: reserves with >= 20 recorded species -> 336 species recorded, 250 predicted (74%);\n",
      "       'one in five (20%)' is the recall column: look for the row that gives about 20.\n", sep = "")
})

# -----------------------------------------------------------------------------
# P3-B. Table 9 on the MDD layer
# -----------------------------------------------------------------------------
section("P3-B. Table 9 regenerated on the MDD layer (top 12 areas by endemic species)", {
  e <- area_rep[order(-area_rep$n_endemic), c("area_code", "norm_name", "n_endemic")]
  e$country <- rich$pais[match(e$area_code, rich$area_code)]
  cat("From mammal_area_report.csv (column n_endemic):\n")
  print(utils::head(e, 12), row.names = FALSE)

  endem_sp <- pm$sci_name[pm$endemic %in% TRUE]
  cat("\nEndemic species among the PA species (species flags):", length(endem_sp), "(report: 117)\n")
  pa_rows <- rich[rich$layer == "pa", ]
  cnt <- vapply(seq_len(nrow(pa_rows)), function(i) {
    s <- pa_rows$spp_list[i]
    if (is.na(s) || !nzchar(trimws(s))) return(0L)
    sum(trimws(strsplit(s, "; ")[[1]]) %in% endem_sp)
  }, integer(1))
  e2 <- data.frame(area_code = pa_rows$area_code, area = pa_rows$norm_name,
                   country = pa_rows$pais, endemics_from_species_flags = cnt, stringsAsFactors = FALSE)
  e2 <- e2[order(-e2$endemics_from_species_flags), ]
  cat("\nRecomputed from the species flags (should agree with the table above):\n")
  print(utils::head(e2, 12), row.names = FALSE)
  cat("\nFootnote in the report says the MDD layer gives: Paramo de Vida Maitama 20, Canones 18, Cuchillas de el Tigre 18.\n")
})

# -----------------------------------------------------------------------------
# P3-C. Do the nine hand-corrected species touch any Table 6 unit?
# -----------------------------------------------------------------------------
section("P3-C. Where the nine corrected species occur", {
  pa_rows <- rich[rich$layer == "pa", ]
  nine <- c("Aotus nancymai", "Lophostoma silvicola", "Lophostoma occidentale", "Marmosa macrotarsus",
            "Cryptotis montivagus", "Cryptotis colombianus", "Cryptotis medellinius",
            "Saguinus geoffroyi", "Hsunycteris cadenai")
  for (sp in nine) {
    hit <- unname(vapply(pa_rows$spp_list, function(s)
      !is.na(s) && sp %in% trimws(strsplit(s, "; ")[[1]]), logical(1)))
    cat("\n", sp, "- present in", sum(hit), "PA units", if (sp == "Aotus nancymai") "(the only one that is Vulnerable)" else "", "\n")
    if (any(hit)) print(utils::head(pa_rows$norm_name[hit], 12))
  }
  cat("\nTable 6 units: Zamora Chinchipe, Tarimiat Pujutai Nunka, Bosques de Shunte y Mishollo, ACUS Pastaza,\n",
      "ACMUS Pangui, Cuchillas de el Tigre, Paramo de Vida Maitama, Canones de los rios Melcocho y Santo Domingo,\n",
      "ACMUS San Lorenzo, Alto Nanay-Pintuyacu-Chambira.\n",
      "If Aotus nancymai is present in none of them, Table 6 threatened counts are unaffected by the correction.\n", sep = "")
})

cat("\n\n==== DONE. Output saved to ", file.path(getwd(), "verify_part3_output.txt"), " ====\n", sep = "")
sink()
