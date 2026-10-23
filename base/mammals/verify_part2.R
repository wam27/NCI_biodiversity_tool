# =============================================================================
# verify_part2.R   (follow-up to verify_mammal_report.R)
# READ-ONLY again. Settles the items the first run could not:
#   A. Table 7 / order figures on the four possible bases (with or without the
#      nine synonym corrections, with or without manatees as marine)
#   B. Table 12 terrestrial rows if manatees are marine
#   C. Where the "20%" and the 312 / 98 figures come from
#   D. Range-restricted species with proper name matching (104 vs 107)
#   E. Which report_tables file feeds Tables 6, 9, 10 (and what it says)
#   F. Table 11, Sections 2, 3 and 8 numbers, mean richness per unit
#
# HOW TO RUN: same as before. Change ROOT if needed, then Source the file.
# Output goes to verify_part2_output.txt in ROOT. Paste/attach it back to me.
# =============================================================================

ROOT <- "Z:/NCI_2026"      # <<< CHANGE THIS if your folder is somewhere else
setwd(ROOT)

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
  library(dplyr)
  library(sf)
})
sf::sf_use_s2(FALSE)

OUT <- "verify_part2_output.txt"
sink(OUT, split = TRUE)

MAM_DIR <- "Data/Lists/List of Mammals/"
REP_DIR <- "Docs/Report_supp/Mammals/"
OCC_DIR <- "Data/Occurrences/MAMMALS_GBIF/output/"

# ---- small helpers ----------------------------------------------------------
section <- function(title, expr) {
  cat("\n", strrep("=", 74), "\n", title, "\n", strrep("=", 74), "\n", sep = "")
  tryCatch(expr, error = function(e)
    cat("*** SECTION FAILED: ", conditionMessage(e), "\n", sep = ""))
  invisible(NULL)
}

find_col <- function(df, pattern) {
  hit <- grep(pattern, names(df), ignore.case = TRUE, value = TRUE)
  if (length(hit)) hit[1] else NA_character_
}

peek <- function(df, label, n = 3) {
  cat("\n--", label, ":", nrow(df), "rows,", ncol(df), "columns\n")
  cat("   columns:", paste(names(df), collapse = ", "), "\n")
  print(utils::head(as.data.frame(df), n))
}

pct <- function(a, b) sprintf("%d / %d = %.1f%%", a, b, 100 * a / b)

# =============================================================================
# 0. LOAD FILES + STRUCTURE DUMP
# =============================================================================
section("0. LOAD FILES AND SHOW THEIR STRUCTURE", {
  rich     <- as.data.frame(arrow::read_parquet(file.path(MAM_DIR, "cache/mdd_richness_summary.parquet")))
  resolved <- read.csv(file.path(MAM_DIR, "mammal_mdd_species_resolved.csv"), stringsAsFactors = FALSE)
  syn      <- read.csv(file.path(MAM_DIR, "mammal_manual_synonyms.csv"), stringsAsFactors = FALSE)
  taxrec   <- read.csv(file.path(MAM_DIR, "mammal_taxonomy_reconciliation.csv"), stringsAsFactors = FALSE)
  iucn_idx <- as.data.frame(arrow::read_parquet(file.path(MAM_DIR, "cache/iucn_mammal_index.parquet")))
  slim     <- as.data.frame(arrow::read_parquet(file.path(MAM_DIR, "mam_spp_slim.parquet")))
  aoh      <- read.csv(file.path(REP_DIR, "aoh_measured_areas.csv"), stringsAsFactors = FALSE)
  area_rep <- read.csv(file.path(MAM_DIR, "mammal_area_report.csv"), stringsAsFactors = FALSE)
  occ      <- as.data.frame(data.table::fread(file.path(OCC_DIR, "occ_records_in_areas.csv.gz")))

})

# =============================================================================
# Lookup tables and the SAME category-resolution logic used by the dashboard
# (copied from modules/global_mammals.R so numbers are comparable)
# =============================================================================
section("0b. BUILD LOOKUPS", {
  res_idx  <- resolved[!duplicated(resolved$sci_name), ]
  rownames(res_idx) <- res_idx$sci_name
  slim_idx <- slim[!duplicated(slim$sci_name), ]
  rownames(slim_idx) <- slim_idx$sci_name

  syn_map   <- setNames(syn$sci_name_iucn, syn$sci_name_mdd)
  rec_map   <- setNames(taxrec$sci_name_iucn, taxrec$sci_name_mdd)
  iucn_map  <- setNames(iucn_idx$category, iucn_idx$sci_name)

  to_iucn <- function(x) {
    a <- syn_map[x]
    b <- rec_map[x]
    unname(ifelse(!is.na(a), a, ifelse(!is.na(b), b, x)))
  }

  resolve_cat <- function(nm) {
    if (nm %in% res_idx$sci_name) {
      ct <- res_idx[nm, "category"]
      if (!identical(ct, "NE")) return(ct)
      iu <- syn_map[nm]
      if (!is.na(iu) && iu %in% names(iucn_map)) return(unname(iucn_map[iu]))
      return("NE")
    }
    if (nm %in% slim_idx$sci_name) {
      ct <- slim_idx[nm, "category"]
      return(if (is.na(ct)) "NE" else ct)
    }
    alt <- rec_map[nm]
    if (!is.na(alt) && alt %in% slim_idx$sci_name) {
      ct <- slim_idx[alt, "category"]
      return(if (is.na(ct)) "NE" else ct)
    }
    "NE"
  }

  slim_field <- function(nm, field) {
    if (nm %in% slim_idx$sci_name) return(slim_idx[nm, field])
    alt <- rec_map[nm]
    if (!is.na(alt) && alt %in% slim_idx$sci_name) return(slim_idx[alt, field])
    NA
  }

  tax_of <- function(nm, col) {          # family / order: resolved file first
    if (nm %in% res_idx$sci_name) return(res_idx[nm, col])
    slim_field(nm, col)
  }

  spp_of <- function(lid) {
    s <- rich$spp_list[rich$layer == lid]
    s <- unlist(strsplit(paste(s[!is.na(s)], collapse = "; "), "; "))
    s <- trimws(s)
    unique(s[nzchar(s)])
  }

  pa_spp <- spp_of("pa")

  pm <- data.frame(sci_name = pa_spp, stringsAsFactors = FALSE)
  pm$category    <- vapply(pm$sci_name, resolve_cat, character(1), USE.NAMES = FALSE)
  pm$marine_excl <- !(pm$sci_name %in% res_idx$sci_name)   # report's definition
  pm$order       <- as.character(unlist(lapply(pm$sci_name, tax_of, col = "order")))
  pm$family      <- as.character(unlist(lapply(pm$sci_name, tax_of, col = "family")))
  pm$marine_flag <- as.logical(unlist(lapply(pm$sci_name, slim_field, field = "is_marine_only")))
  pm$endemic     <- as.logical(unlist(lapply(pm$sci_name, slim_field, field = "endemic")))
  pm$trend       <- as.character(unlist(lapply(pm$sci_name, slim_field, field = "population_trend")))
  pm$aoh         <- aoh$aoh_meas_km2[match(pm$sci_name, aoh$BINOMIAL)]

  cat("pa-layer species:", nrow(pm), "(report: 815)\n")
})


# =============================================================================
# 0c. IMPROVED family/order lookup + extra fields
# =============================================================================
section("0c. IMPROVED FAMILY/ORDER LOOKUP AND EXTRA FIELDS", {
  bad <- function(x) is.na(x) | !nzchar(trimws(x)) | tolower(trimws(x)) %in% c("unknown", "na", "nan")

  tax_of2 <- function(nm, col) {
    v <- if (nm %in% res_idx$sci_name) res_idx[nm, col] else NA
    if (!bad(v)) return(as.character(v))
    v <- slim_field(nm, col)
    if (!bad(v)) return(as.character(v))
    i <- match(nm, taxrec$sci_name_mdd)
    if (!is.na(i)) {
      v <- taxrec[i, col]
      if (!bad(v)) return(as.character(v))
    }
    NA_character_
  }

  pm$order2  <- vapply(pm$sci_name, tax_of2, character(1), col = "order",  USE.NAMES = FALSE)
  pm$family2 <- vapply(pm$sci_name, tax_of2, character(1), col = "family", USE.NAMES = FALSE)
  pm$marine_class <- as.character(unlist(lapply(pm$sci_name, slim_field, field = "marine_class")))

  rescued9 <- c("Lophostoma silvicola", "Lophostoma occidentale", "Marmosa macrotarsus",
                "Cryptotis montivagus", "Aotus nancymai", "Cryptotis colombianus",
                "Cryptotis medellinius", "Saguinus geoffroyi", "Hsunycteris cadenai")
  pm$cat_unc <- ifelse(pm$sci_name %in% rescued9, "NE", pm$category)
  pm$manatee <- grepl("^Trichechus ", pm$sci_name)

  cat("Species whose order is STILL unresolved after the fallbacks:", sum(is.na(pm$order2)), "\n")
  cat("Species whose family is STILL unresolved:", sum(is.na(pm$family2)), "\n")
  if (any(is.na(pm$family2))) print(pm$sci_name[is.na(pm$family2)])

  cat("\nWhere do the nine rescued species sit?\n")
  print(pm[pm$sci_name %in% rescued9, c("sci_name", "order2", "family2", "category")], row.names = FALSE)

  cat("\nmarine_class values (slim) for all 815 pa species:\n")
  print(table(pm$marine_class, useNA = "ifany"))
  cat("\nmarine_class of the manatees:\n")
  print(pm[pm$manatee, c("sci_name", "marine_class", "marine_flag")], row.names = FALSE)
})

# =============================================================================
# A. Four bases for the "assessed terrestrial" denominator and Table 7
# =============================================================================
section("A1. Assessed terrestrial species on four bases", {
  grid <- expand.grid(corrected = c(FALSE, TRUE), manatee_marine = c(FALSE, TRUE))
  res <- do.call(rbind, lapply(seq_len(nrow(grid)), function(i) {
    cu  <- if (grid$corrected[i]) pm$category else pm$cat_unc
    mar <- pm$marine_excl | (grid$manatee_marine[i] & pm$manatee)
    ass <- !mar & cu != "NE"
    data.frame(synonym_corrections = grid$corrected[i], manatees_marine = grid$manatee_marine[i],
               n_marine = sum(mar), n_terrestrial = sum(!mar),
               assessed_terrestrial = sum(ass),
               threatened_terrestrial = sum(ass & cu %in% c("CR", "EN", "VU")))
  }))
  print(res, row.names = FALSE)
  cat("\nReport says 677 assessed terrestrial -> should equal the row with corrections FALSE, manatees FALSE.\n")
})

tab_by <- function(corrected, manatee_marine, key) {
  cu  <- if (corrected) pm$category else pm$cat_unc
  mar <- pm$marine_excl | (manatee_marine & pm$manatee)
  ass <- !mar & cu != "NE"
  d <- data.frame(g = tolower(key[ass]), thr = cu[ass] %in% c("CR", "EN", "VU"),
                  stringsAsFactors = FALSE)
  d <- d[!is.na(d$g), ]
  out <- do.call(rbind, lapply(split(d, d$g), function(x)
    data.frame(group = x$g[1], present = nrow(x), threatened = sum(x$thr),
               pct = round(100 * mean(x$thr)), stringsAsFactors = FALSE)))
  out
}

section("A2. ORDER figures: the report's basis vs the recommended basis", {
  want <- c("primates", "rodentia", "chiroptera", "artiodactyla", "perissodactyla",
            "sirenia", "paucituberculata", "didelphimorphia", "carnivora", "cingulata", "pilosa")
  a <- tab_by(FALSE, FALSE, pm$order2)   # report's basis (uncorrected, manatees terrestrial)
  b <- tab_by(TRUE,  TRUE,  pm$order2)   # corrected, manatees marine
  m <- merge(a, b, by = "group", all = TRUE, suffixes = c("_report_basis", "_recommended"))
  m <- m[order(-m$present_report_basis), ]
  cat("Report quotes: Primates 23/53, Rodentia 13/259, Chiroptera 10/224, Artiodactyla 7/16,\n",
      "Perissodactyla 3/3, Sirenia 2/2, Paucituberculata 3/5.\n\n", sep = "")
  print(m, row.names = FALSE)
})

section("A3. FAMILY figures (Table 7): report's basis vs recommended basis", {
  a <- tab_by(FALSE, FALSE, pm$family2)
  b <- tab_by(TRUE,  TRUE,  pm$family2)
  m <- merge(a, b, by = "group", all = TRUE, suffixes = c("_report_basis", "_recommended"))
  keep <- (m$threatened_report_basis %in% 2:999) | (m$threatened_recommended %in% 2:999)
  m <- m[keep, ]
  m <- m[order(-m$pct_recommended, -m$present_recommended), ]
  cat("Report Table 7: Tapiridae 3/3, Trichechidae 2/2, Atelidae 7/10, Cebidae 6/9, Tayassuidae 2/3,\n",
      "Caenolestidae 3/5, Aotidae 4/9, Cervidae 3/9, Felidae 3/10, Callitrichidae 3/12, Mustelidae 2/8,\n",
      "Pitheciidae 3/13, Emballonuridae 2/18, Cricetidae 12/175, Molossidae 2/34, Phyllostomidae 4/125.\n\n", sep = "")
  print(m, row.names = FALSE)
})

# =============================================================================
# B. Table 12 terrestrial rows if manatees are marine
# =============================================================================
section("B. Table 12: terrestrial rows with manatees counted as marine", {
  rows <- lapply(c("pa", "country", "wdpa"), function(l) {
    s <- spp_of(l)
    mar <- !(s %in% res_idx$sci_name) | grepl("^Trichechus ", s)
    mar_old <- !(s %in% res_idx$sci_name)
    data.frame(layer = l, all = length(s), marine_old = sum(mar_old), terrestrial_old = sum(!mar_old),
               marine_new = sum(mar), terrestrial_new = sum(!mar))
  })
  t12 <- do.call(rbind, rows)
  print(t12, row.names = FALSE)
  g <- function(col, l) t12[[col]][t12$layer == l]
  cat("\nAll species:        PA/country", sprintf("%.1f%%", 100 * g("all", "pa") / g("all", "country")),
      "| PA/WDPA", sprintf("%.1f%%", 100 * g("all", "pa") / g("all", "wdpa")), " (report 57.0 / 57.6)\n")
  cat("Terrestrial (old):  PA/country", sprintf("%.1f%%", 100 * g("terrestrial_old", "pa") / g("terrestrial_old", "country")),
      "| PA/WDPA", sprintf("%.1f%%", 100 * g("terrestrial_old", "pa") / g("terrestrial_old", "wdpa")), " (report 57.2 / 57.9)\n")
  cat("Terrestrial (new):  PA/country", sprintf("%.1f%%", 100 * g("terrestrial_new", "pa") / g("terrestrial_new", "country")),
      "| PA/WDPA", sprintf("%.1f%%", 100 * g("terrestrial_new", "pa") / g("terrestrial_new", "wdpa")), "\n")
})

# =============================================================================
# C. The 20%, the 312 and the 98
# =============================================================================
section("C1. Pipeline files behind the 312 and the 98", {
  for (f in c("occ_recorded_not_predicted_v2.csv", "occ_recorded_never_predicted.csv",
              "occ_predicted_never_recorded.csv", "occ_taxonomy_crosswalk.csv")) {
    d <- read.csv(file.path(OCC_DIR, f), stringsAsFactors = FALSE)
    peek(d, f, n = 3)
    lc <- find_col(d, "^layer$")
    if (!is.na(lc)) { cat("   rows per layer:\n"); print(table(d[[lc]])) }
  }
})

section("C2. Candidate definitions of the '20%' (recall of the maps)", {
  occ$sp <- ifelse(!is.na(occ$iucn_name) & nzchar(occ$iucn_name), occ$iucn_name, occ$sci_gbif)
  occ_pa <- occ[occ$layer == "pa" & !is.na(occ$sp), ]
  rec <- unique(data.frame(area_code = occ_pa$area_code, sp = occ_pa$sp, stringsAsFactors = FALSE))
  pa_rows <- rich[rich$layer == "pa", ]
  pred <- do.call(rbind, lapply(seq_len(nrow(pa_rows)), function(i) {
    s <- pa_rows$spp_list[i]
    if (is.na(s) || !nzchar(trimws(s))) return(NULL)
    v <- trimws(strsplit(s, "; ")[[1]]); v <- v[nzchar(v)]
    data.frame(area_code = pa_rows$area_code[i], sp = to_iucn(v), stringsAsFactors = FALSE)
  }))
  rk <- paste(rec$area_code, rec$sp); pk <- paste(pred$area_code, pred$sp)
  pred$hit <- pk %in% rk
  n_rec_sp <- table(rec$area_code)
  n_rec_rec <- table(occ_pa$area_code)

  pooled <- function(areas) sprintf("%d / %d = %.1f%%", sum(pred$hit[pred$area_code %in% areas]),
                                    sum(pred$area_code %in% areas),
                                    100 * mean(pred$hit[pred$area_code %in% areas]))
  cat("Pooled recall (recorded-and-predicted pairs / predicted pairs):\n")
  cat("  all 185 reserves ..................:", pooled(unique(pred$area_code)), "\n")
  cat("  reserves with >= 1 recorded species:", pooled(names(n_rec_sp)), "\n")
  cat("  reserves with >= 10 recorded species:", pooled(names(n_rec_sp)[n_rec_sp >= 10]), "\n")
  cat("  reserves with >= 20 recorded species:", pooled(names(n_rec_sp)[n_rec_sp >= 20]), "\n")
  cat("  reserves with >= 100 records ......:", pooled(names(n_rec_rec)[n_rec_rec >= 100]), "\n")
  cat("  reserves with >= 1,000 records ....:", pooled(names(n_rec_rec)[n_rec_rec >= 1000]), "\n")

  per <- do.call(rbind, lapply(split(pred, pred$area_code), function(x)
    data.frame(area_code = x$area_code[1], predicted = nrow(x), recorded_and_predicted = sum(x$hit))))
  per$recorded_species <- as.integer(n_rec_sp[per$area_code]); per$recorded_species[is.na(per$recorded_species)] <- 0L
  per$records <- as.integer(n_rec_rec[per$area_code]); per$records[is.na(per$records)] <- 0L
  per$recall_pct <- round(100 * per$recorded_and_predicted / per$predicted, 1)
  nm <- area_rep$norm_name[match(per$area_code, area_rep$area_code)]
  per$area <- nm
  cat("\nTen most-recorded reserves (recall should climb with effort):\n")
  print(utils::head(per[order(-per$records), c("area", "records", "recorded_species", "predicted", "recall_pct")], 10), row.names = FALSE)
  cat("\nSpearman correlation, records vs recall (reserves with >= 1 record):",
      round(cor(per$records[per$records > 0], per$recall_pct[per$records > 0], method = "spearman"), 2), "\n")
})

# =============================================================================
# D. Range-restricted species with proper name matching
# =============================================================================
section("D. Range-restricted species (<20,000 km2 AOH) with name translation", {
  aoh$key_space <- gsub("_", " ", aoh$AOH_name)
  get_aoh <- function(sp) {
    iu <- to_iucn(sp)
    v <- aoh$aoh_meas_km2[match(iu, aoh$BINOMIAL)]
    v2 <- aoh$aoh_meas_km2[match(sp, aoh$BINOMIAL)]
    v3 <- aoh$aoh_meas_km2[match(iu, aoh$key_space)]
    v4 <- aoh$aoh_meas_km2[match(sp, aoh$key_space)]
    ifelse(!is.na(v), v, ifelse(!is.na(v2), v2, ifelse(!is.na(v3), v3, v4)))
  }
  pm$aoh2 <- get_aoh(pm$sci_name)
  cat("pa species with AOH: direct name match", sum(!is.na(pm$aoh)), "-> with translation", sum(!is.na(pm$aoh2)),
      "(AOH file has", nrow(aoh), "rows)\n")

  ctry <- spp_of("country")
  a_c <- get_aoh(ctry)
  cat("\n25th percentile of AOH, five-country species:", round(quantile(a_c, 0.25, na.rm = TRUE)),
      "km2 (report: 20,000); n =", sum(!is.na(a_c)), "\n")
  cat("Median:", round(median(a_c, na.rm = TRUE)), " 25th/10th percentiles:",
      round(quantile(a_c, c(0.25, 0.10), na.rm = TRUE)), "\n")

  rr <- pm[!is.na(pm$aoh2) & pm$aoh2 < 20000, ]
  cat("\nRange-restricted species in pa:", nrow(rr), "(report text 104; Table 10 counts sum to 107)\n")
  cat("   of which marine:", sum(rr$marine_excl), "\n\nBy order:\n")
  print(sort(table(tolower(rr$order2), useNA = "ifany"), decreasing = TRUE))
  cat("\nThomasomys:", sum(grepl("^Thomasomys ", rr$sci_name)), "| Cricetidae:", sum(tolower(rr$family2) == "cricetidae", na.rm = TRUE), "\n")
  cat("Category of the restricted species (report Section 5: > 1/3 DD, ~2/5 LC, < 1/4 threatened):\n")
  print(table(factor(rr$category, levels = c("CR", "EN", "VU", "NT", "LC", "DD", "NE"))))
})

# =============================================================================
# E. Which report-table files feed Tables 6, 9, 10
# =============================================================================
section("E1. Files in the mammal report folders", {
  rt <- list.files(REP_DIR, recursive = TRUE)
  cat("Files under", REP_DIR, "(", length(rt), "):\n")
  print(utils::head(rt, 120))
})

section("E2. Peek at the report_tables that matter", {
  rtd <- file.path(REP_DIR, "report_tables")
  cat("report_tables folder:\n"); print(list.files(rtd))
  for (f in c("table01_both_bases.csv", "table04_endemics_by_area.csv", "wege_top_units_full.csv",
              "edit02_threatened_endemic_from_occurrences.csv")) {
    p <- file.path(rtd, f)
    if (!file.exists(p)) { cat("\n(missing:", f, ")\n"); next }
    d <- read.csv(p, stringsAsFactors = FALSE)
    cat("\n########", f, "########\n")
    print(utils::head(d, if (grepl("table01", f)) 12 else 14), row.names = FALSE)
  }
  more <- list.files(REP_DIR, pattern = "restrict|narrow|aoh|range_rest", recursive = TRUE, ignore.case = TRUE, full.names = TRUE)
  more <- more[grepl("\\.csv$", more)]
  for (p in utils::head(more, 8)) {
    d <- read.csv(p, stringsAsFactors = FALSE)
    cat("\n########", p, ":", nrow(d), "rows ########\n")
    print(utils::head(d, 6), row.names = FALSE)
  }
})

# =============================================================================
# F. Table 11, Sections 2, 3, 8 and Section 7 per-unit means
# =============================================================================
section("F1. Table 11: NCI vs worldwide assessed species by order", {
  w <- table(tolower(slim$order))
  n <- table(tolower(pm$order2))
  want <- c("paucituberculata", "pilosa", "cingulata", "sirenia", "didelphimorphia", "primates", "chiroptera")
  print(data.frame(order = want, in_NCI = as.integer(n[want]), worldwide_slim = as.integer(w[want]),
                   pct = round(100 * as.integer(n[want]) / as.integer(w[want]))), row.names = FALSE)
  cat("(report: Pauci 5/7 71, Pilosa 10/17 59, Cingulata 12/21 57, Sirenia 2/4 50, Didelphimorphia 40/96 42)\n")
  cat("Rows in slim:", nrow(slim), " (report footnote says 5,881)\n")
})

section("F2. Section 2/3 numbers: families, records per species, records per area, countries", {
  occ$sp <- ifelse(!is.na(occ$iucn_name) & nzchar(occ$iucn_name), occ$iucn_name, occ$sci_gbif)
  op <- occ[occ$layer == "pa" & !is.na(occ$sp), ]
  cat("Families predicted (pa):", length(unique(na.omit(pm$family2))), "(report 54)\n")
  cat("Families confirmed (occ$family, pa):", length(unique(na.omit(op$family))), "(report 48)\n")
  fam_pred <- table(pm$family2)
  cat("Predicted species: Cricetidae", fam_pred["Cricetidae"], "(201), Phyllostomidae", fam_pred["Phyllostomidae"], "(145)\n")
  for (f in c("Phyllostomidae", "Cricetidae")) {
    x <- op[op$family == f, ]
    cat(sprintf("Confirmed %s: %d species, %d records, %.1f records/species (report: Phyllostomidae 96, 21.6; Cricetidae 76, 20.8)\n",
                f, length(unique(x$sp)), nrow(x), nrow(x) / length(unique(x$sp))))
  }

  codes <- rich$area_code[rich$layer == "pa"]
  cnt <- table(factor(op$area_code, levels = codes))
  bins <- cut(as.integer(cnt), c(-1, 0, 9, 99, 999, Inf), labels = c("0", "1-9", "10-99", "100-999", "1000+"))
  cat("\nRecords per area (report Table 3: 73 / 48 / 39 / 18 / 7):\n"); print(table(bins))
  cat("Median", median(as.integer(cnt)), "| mean", round(mean(as.integer(cnt)), 1), "| max", max(cnt),
      "| top-7 share of all records", sprintf("%.1f%%", 100 * sum(sort(as.integer(cnt), decreasing = TRUE)[1:7]) / sum(cnt)),
      "(report: median 1, mean 97, max 2,681, 58%)\n")
  top7 <- sort(cnt, decreasing = TRUE)[1:7]
  print(data.frame(area = area_rep$norm_name[match(names(top7), area_rep$area_code)], records = as.integer(top7),
                   country = rich$pais[match(names(top7), rich$area_code)]), row.names = FALSE)

  ctry <- rich$pais[match(op$area_code, rich$area_code)]
  conf <- tapply(op$sp, ctry, function(x) length(unique(x)))
  pr <- rich[rich$layer == "pa", ]
  pred_c <- sapply(split(pr$spp_list, pr$pais), function(s) {
    v <- unique(trimws(unlist(strsplit(paste(s[!is.na(s)], collapse = "; "), "; ")))); length(v[nzchar(v)]) })
  cat("\nBy country (report Table 2: ranges Peru 432, Ecuador 431, Colombia 377, Bolivia 275, Mexico 95;\n",
      "  records Peru 101, Ecuador 245, Colombia 179, Bolivia 27, Mexico 31):\n", sep = "")
  print(data.frame(country = names(pred_c), ranges = as.integer(pred_c), records = as.integer(conf[names(pred_c)])), row.names = FALSE)
})

section("F3. Section 7: mean species per unit", {
  m <- tapply(rich$richness, rich$layer, mean)
  print(round(m, 1))
  cat("(report: NCI PAs 145, WDPA 139, KBA 127)\n")
})

section("F4. Section 8: threats and conservation actions (area report + species flags)", {
  cat("Predominant threat per area (report: agriculture 155, hunting 26, logging 4):\n")
  print(table(area_rep$dominant_threat, useNA = "ifany"))
  cat("\nHunted species per area: min", min(area_rep$n_hunted), "median", median(area_rep$n_hunted),
      "max", max(area_rep$n_hunted), "| areas with >= 1:", sum(area_rep$n_hunted >= 1), "of", nrow(area_rep),
      "(report: all 185, median 14, max 43)\n")
  cat("Species needing any protection: median", median(area_rep$n_needs_protection),
      "| site-specific: median", median(area_rep$n_needs_site_protect), "(report 20 and 15)\n")

  harv <- pm$sci_name[as.logical(unlist(lapply(pm$sci_name, slim_field, field = "needs_harvest_mgmt"))) %in% TRUE]
  pa_rows <- rich[rich$layer == "pa", ]
  hc <- vapply(seq_len(nrow(pa_rows)), function(i) {
    s <- pa_rows$spp_list[i]
    if (is.na(s) || !nzchar(trimws(s))) return(0L)
    sum(trimws(strsplit(s, "; ")[[1]]) %in% harv) }, integer(1))
  cat("Harvest-management species per area: median", median(hc), "| areas with >= 1:", sum(hc >= 1),
      "(report: median 3, present in 174 of 185)\n")
})

cat("\n\n==== DONE. Output saved to ", file.path(getwd(), OUT), " ====\n", sep = "")
sink()
