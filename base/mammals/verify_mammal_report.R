# =============================================================================
# verify_mammal_report.R
# Checks every doubtful number in "Report_Mammals_Test_version1.pdf" against
# the real data files. READ-ONLY: it never changes or overwrites any data.
#
# HOW TO RUN (RStudio):
#   1. Change ROOT below to the folder that contains your "Data" and "Docs"
#      folders (the same folder the Shiny app runs from).
#   2. Open this file and press Ctrl+Shift+Enter (Source), or run
#         source("verify_mammal_report.R", encoding = "UTF-8")
#   3. When it finishes it writes everything it printed to
#         verify_mammal_report_output.txt   (inside ROOT)
#      Paste that file's contents (or attach it) back to me.
#
# Each section is protected: if one fails, it prints "SECTION FAILED" with the
# reason and the script carries on with the next one. That is expected for
# at most a few sections, because I could not see every column name in your
# files; the "STRUCTURE" section at the top tells me what to fix.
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

OUT <- "verify_mammal_report_output.txt"
sink(OUT, split = TRUE)          # print to screen AND to the text file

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

  peek(rich, "richness summary (rich)")
  peek(resolved, "resolved")
  peek(syn, "manual synonyms (syn)")
  peek(taxrec, "taxonomy reconciliation (taxrec)")
  peek(iucn_idx, "IUCN index (iucn_idx)")
  peek(slim, "slim")
  peek(aoh, "AOH measured areas (aoh)")
  peek(area_rep, "area report (area_rep)")
  peek(occ, "occurrence records in areas (occ)")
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
# CHECK 1: the 677 vs 686 assessed terrestrial species
# =============================================================================
section("CHECK 1. Assessed terrestrial species: 677 (report) or 686 (my estimate)?", {
  n_all  <- nrow(pm)
  n_mar  <- sum(pm$marine_excl)
  n_terr <- n_all - n_mar
  n_ne   <- sum(pm$category == "NE")
  cat("All pa species ................:", n_all, " (report 815)\n")
  cat("Marine (not in terrestrial file):", n_mar, " (report 28)\n")
  cat("Terrestrial ...................:", n_terr, " (report 787)\n")
  cat("Unassessed (NE), all ..........:", n_ne, " (report 102)\n")
  cat("Marine AND unassessed .........:", sum(pm$marine_excl & pm$category == "NE"), "\n")
  ass_terr <- sum(!pm$marine_excl & pm$category != "NE")
  cat("ASSESSED TERRESTRIAL ..........:", ass_terr, " (report 677; my estimate 686)\n")

  inres  <- pm$sci_name[!pm$marine_excl]
  raw_ne <- inres[res_idx[inres, "category"] == "NE"]
  fixed  <- raw_ne[pm$category[match(raw_ne, pm$sci_name)] != "NE"]
  cat("\nTerrestrial species whose raw category is 'NE':", length(raw_ne), "\n")
  cat("   of which the synonym chain rescued (corrected):", length(fixed), " (report says 9)\n")
  if (length(fixed)) {
    print(data.frame(sci_name = fixed,
                     new_category = pm$category[match(fixed, pm$sci_name)]),
          row.names = FALSE)
  }

  cat("\n--- Categories, all 815 (compare Table 5, ranges column) ---\n")
  print(table(factor(pm$category, levels = c("CR","EN","VU","NT","LC","DD","NE"))))
  cat("Threatened (CR+EN+VU):", sum(pm$category %in% c("CR","EN","VU")), " (report 76)\n")
})

# =============================================================================
# CHECK 1b: Table 7 and order figures recomputed on the corrected categories
# =============================================================================
section("CHECK 1b. Table 7 (families) and order figures recomputed", {
  ta  <- pm[!pm$marine_excl & pm$category != "NE", ]
  thr <- ta$category %in% c("CR","EN","VU")

  by_group <- function(key) {
    d <- data.frame(g = key, thr = thr, stringsAsFactors = FALSE)
    do.call(rbind, lapply(split(d, d$g), function(x)
      data.frame(group = x$g[1], present = nrow(x), threatened = sum(x$thr),
                 pct = round(100 * mean(x$thr)), stringsAsFactors = FALSE)))
  }

  ord <- by_group(tolower(ta$order))
  cat("\n--- By ORDER (report: Primates 23/53, Rodentia 13/259, Chiroptera 10/224,\n",
      "    Artiodactyla 7/16, Perissodactyla 3/3, Sirenia 2/2, Paucituberculata 3/5) ---\n", sep = "")
  print(ord[order(-ord$present), ], row.names = FALSE)

  fam <- by_group(tolower(ta$family))
  cat("\n--- By FAMILY, families with >= 2 threatened (report Table 7) ---\n")
  print(fam[fam$threatened >= 2, ][order(-fam$pct[fam$threatened >= 2],
                                         -fam$present[fam$threatened >= 2]), ],
        row.names = FALSE)
  cat("\nReport values: Cricetidae 12/175, Phyllostomidae 4/125.\n")
  cat("Total assessed terrestrial used here:", nrow(ta), "\n")
})

# =============================================================================
# CHECK 2: marine composition (26 + 1 + manatees?)
# =============================================================================
section("CHECK 2. Marine composition and the manatees", {
  mar <- pm[pm$marine_excl, c("sci_name","order","family","category","marine_flag")]
  cat("Species treated as marine (absent from the terrestrial file):", nrow(mar), "\n\n")
  cat("--- By order ---\n");  print(table(tolower(mar$order), useNA = "ifany"))
  cat("\n--- By family ---\n"); print(table(tolower(mar$family), useNA = "ifany"))
  cat("\n--- Full list ---\n"); print(mar[order(mar$order, mar$sci_name), ], row.names = FALSE)

  cat("\n--- Manatees (Trichechidae) wherever they sit in the table ---\n")
  man <- pm[grepl("trichech", pm$family, ignore.case = TRUE) |
              grepl("^Trichechus", pm$sci_name), ]
  print(man[, c("sci_name","family","category","marine_excl","marine_flag")], row.names = FALSE)

  cat("\n--- Marine species that are threatened (report: 'four whales + two manatees' = 6) ---\n")
  print(mar[mar$category %in% c("CR","EN","VU"), ], row.names = FALSE)

  cat("\nSpecies flagged is_marine_only = TRUE in slim:", sum(pm$marine_flag %in% TRUE),
      " (report says 26)\n")
  cat("Flag TRUE but NOT in the 'marine' set (excl. definition):\n")
  print(pm[pm$marine_flag %in% TRUE & !pm$marine_excl, c("sci_name","family","category")],
        row.names = FALSE)
  cat("In the 'marine' set but flag is not TRUE:\n")
  print(pm[pm$marine_excl & !(pm$marine_flag %in% TRUE), c("sci_name","family","category","marine_flag")],
        row.names = FALSE)
})

# =============================================================================
# CHECK 3: "one in five" and the Section 2.2 agreement figures
# =============================================================================
section("CHECK 3. Ranges vs records: where does '20%' come from?", {
  ac <- find_col(occ, "^area_code$")
  if (is.na(ac)) stop("occ has no area_code column; columns are: ", paste(names(occ), collapse = ", "))
  occ$sp <- ifelse(!is.na(occ$iucn_name) & nzchar(occ$iucn_name), occ$iucn_name, occ$sci_gbif)
  occ_pa <- occ[occ$layer == "pa" & !is.na(occ$sp), ]
  cat("Records in pa layer:", nrow(occ_pa), " (report 17,947)\n")

  rec <- unique(data.frame(area_code = occ_pa[[ac]], sp = occ_pa$sp, stringsAsFactors = FALSE))

  pa_rows <- rich[rich$layer == "pa", ]
  pred <- do.call(rbind, lapply(seq_len(nrow(pa_rows)), function(i) {
    s <- pa_rows$spp_list[i]
    if (is.na(s) || !nzchar(trimws(s))) return(NULL)
    v <- trimws(strsplit(s, "; ")[[1]]); v <- v[nzchar(v)]
    data.frame(area_code = pa_rows$area_code[i], sp_mdd = v, sp = to_iucn(v),
               stringsAsFactors = FALSE)
  }))

  C  <- unique(rec$sp)
  Pd <- unique(pred$sp)
  cat("Confirmed species (pa layer) ...:", length(C), " (report 392)\n")
  cat("Predicted species (pa layer) ...:", length(unique(pred$sp_mdd)), " (report 815)\n")
  cat("Name-translation check: confirmed names found among translated predicted names:",
      pct(sum(C %in% Pd), length(C)), "\n")
  cat("   (report: 372/392 = 94.9% have an MDD counterpart - should be close)\n")

  rk <- paste(rec$area_code, rec$sp)
  pk <- paste(pred$area_code, pred$sp)
  both <- sum(rk %in% pk)
  cat("\nRecorded reserve-species pairs ...:", nrow(rec), " (report 1,353)\n")
  cat("   ...not predicted by the map ...:", nrow(rec) - both, " (report 312 =",
      sprintf("%.1f%%", 100 * (nrow(rec) - both) / nrow(rec)), ")\n")
  never <- C[!(C %in% rec$sp[rk %in% pk])]
  cat("Species NEVER predicted where found:", length(never), " (report 98)\n")

  cat("\n--- Candidate definitions of 'one in five (20%)' ---\n")
  cat("(a) species level: confirmed species that are also predicted in the layer / predicted species:\n    ",
      pct(sum(Pd %in% C), length(Pd)), "\n")
  cat("(b) species level, predicted species found in a reserve that predicts them:\n    ",
      pct(length(unique(pred$sp[pk %in% rk])), length(Pd)), "\n")
  cat("(c) pair level: predicted pairs that are recorded / all predicted pairs:\n    ",
      pct(sum(pk %in% rk), nrow(pred)), "\n")
  per_area <- tapply(pk %in% rk, pred$area_code, mean)
  cat("(d) per reserve: mean share of predicted species recorded (all 185):",
      sprintf("%.1f%%", 100 * mean(per_area)), "; median", sprintf("%.1f%%", 100 * median(per_area)), "\n")
  has_rec <- names(per_area) %in% rec$area_code
  cat("(e) same, only reserves with >= 1 record:", sprintf("mean %.1f%%, median %.1f%%",
      100 * mean(per_area[has_rec]), 100 * median(per_area[has_rec])), "\n")

  cat("\n--- The '20 best-sampled reserves' claim (report: 336 species, 250 predicted, 74%) ---\n")
  n_rec <- table(rec$area_code)
  best  <- names(n_rec)[n_rec >= 20]
  cat("Reserves with >= 20 recorded species:", length(best), " (report 20)\n")
  u_best <- unique(rec$sp[rec$area_code %in% best])
  cat("Distinct species recorded in them ..:", length(u_best), " (report 336)\n")
  pp <- unique(rec$sp[rec$area_code %in% best & rk %in% pk])
  cat("   of which predicted where found ..:", length(pp), " (report 250) ->",
      sprintf("%.1f%%", 100 * length(pp) / length(u_best)), "\n")
  inb <- rec$area_code %in% best
  cat("Pair level in those reserves .......:", pct(sum(rk[inb] %in% pk), sum(inb)), "\n")

  cat("\n--- Largest recorded richness per reserve (top 6) ---\n")
  print(head(sort(n_rec, decreasing = TRUE), 6))
})

# =============================================================================
# CHECK 4: Table 4 (adequate inventories) vs the Section 9.3 statement
# =============================================================================
section("CHECK 4. Is 'Sur del Ecuador' (small terrestrial) adequate? Where is it?", {
  cat("Files in the occurrence output folder:\n"); print(list.files(OCC_DIR))
  comp <- read.csv(file.path(OCC_DIR, "occ_completeness_by_guild_all_layers.csv"), stringsAsFactors = FALSE)
  peek(comp, "completeness by guild", n = 4)

  lay   <- find_col(comp, "^layer$")
  cp    <- if (!is.na(lay)) comp[comp[[lay]] == "pa", ] else comp
  acode <- find_col(cp, "^area_code$")
  gcol  <- find_col(cp, "guild|group")
  adq   <- find_col(cp, "adequa")
  covc  <- find_col(cp, "cover")
  cat("\nColumns used -> area:", acode, " guild:", gcol, " adequate:", adq, " coverage:", covc, "\n")

  nm_col <- find_col(area_rep, "name")
  cp$area_name <- if (!is.na(nm_col)) area_rep[[nm_col]][match(cp[[acode]], area_rep$area_code)] else cp[[acode]]
  ctry_col <- find_col(area_rep, "country")
  cp$country <- if (!is.na(ctry_col)) area_rep[[ctry_col]][match(cp[[acode]], area_rep$area_code)] else NA

  is_adq <- cp[[adq]] %in% c(TRUE, "TRUE", "True", "yes", "Yes", "adequate", "Adequate", 1)
  keep <- c("area_name","country", gcol, covc, adq)
  keep <- keep[!is.na(keep)]
  cat("\n--- ADEQUATE rows in the pa layer (report Table 4 has 14) ---\n")
  cat("Number of adequate rows:", sum(is_adq), "\n")
  print(cp[is_adq, keep], row.names = FALSE)

  cat("\n--- Number of adequate rows per guild ---\n")
  print(table(cp[[gcol]][is_adq]))

  cat("\n--- Every row (any adequacy) for the southern-Ecuador cluster areas ---\n")
  rx <- "Loja|Pasaje|Atahualpa|Catamayo|Portovelo|Chilla|Zamora|Sur del Ecuador"
  cl <- grepl(rx, cp$area_name, ignore.case = TRUE)
  print(cp[cl, keep], row.names = FALSE)

  cat("\n--- Where are the adequate areas and the cluster areas? (centroid lon/lat) ---\n")
  pa_sf <- readRDS("Data/RDS/pa_sf.rds")
  code_sf <- find_col(pa_sf, "^area_code$")
  cen <- suppressWarnings(sf::st_coordinates(sf::st_centroid(sf::st_geometry(pa_sf))))
  cdf <- data.frame(area_code = pa_sf[[code_sf]], lon = round(cen[, 1], 2), lat = round(cen[, 2], 2))
  focus <- unique(c(cp[[acode]][is_adq & grepl("small", cp[[gcol]], ignore.case = TRUE)],
                    cp[[acode]][cl]))
  cdf$area_name <- if (!is.na(nm_col)) area_rep[[nm_col]][match(cdf$area_code, area_rep$area_code)] else cdf$area_code
  print(cdf[cdf$area_code %in% focus, ], row.names = FALSE)
})

# =============================================================================
# CHECK 5: Table 1 - NCI Programs (627 species by records) etc.
# =============================================================================
section("CHECK 5. Species by ranges vs by records, every layer (Table 1)", {
  lids <- c("pa", "programs", "potenciales", "kba", "wdpa", "country")
  occ$sp <- ifelse(!is.na(occ$iucn_name) & nzchar(occ$iucn_name), occ$iucn_name, occ$sci_gbif)
  tab <- do.call(rbind, lapply(lids, function(l) {
    r <- rich[rich$layer == l, ]
    data.frame(layer = l,
               n_units = nrow(r),
               total_area_km2 = round(sum(r$area_sqkm, na.rm = TRUE)),
               species_ranges = length(spp_of(l)),
               records = sum(occ$layer == l, na.rm = TRUE),
               species_records = length(unique(occ$sp[occ$layer == l & !is.na(occ$sp)])),
               stringsAsFactors = FALSE)
  }))
  tab$share_confirmed <- sprintf("%.0f%%", 100 * tab$species_records / tab$species_ranges)
  print(tab, row.names = FALSE)
  cat("\nReport Table 1 (records): pa 392, programs 627, potenciales 224, country 1,302;\n",
      "  kba/wdpa: wdpa 1,082. Ranges: 815 / 776 / 697 / 1,430.\n", sep = "")
  cat("If programs has a much larger total_area_km2 and many more records, the 627 is plausible.\n")
})

# =============================================================================
# CHECK 6: Table 5 (occurrence column) and Table 8 (population trends)
# =============================================================================
section("CHECK 6. Table 5 (occurrences) and Table 8 (population trends)", {
  occ$sp <- ifelse(!is.na(occ$iucn_name) & nzchar(occ$iucn_name), occ$iucn_name, occ$sci_gbif)
  C <- unique(occ$sp[occ$layer == "pa" & !is.na(occ$sp)])
  ct <- unname(iucn_map[C])
  miss <- is.na(ct)
  ct[miss] <- vapply(C[miss], resolve_cat, character(1), USE.NAMES = FALSE)
  lv <- c("CR","EN","VU","NT","LC","DD","NE")
  tt <- table(factor(ct, levels = lv))
  cat("Confirmed species by category (report: CR 1, EN 12, VU 19, NT 22, LC 302, DD 36):\n")
  print(tt)
  cat("Total:", sum(tt), " | CR+EN+VU =", sum(tt[c("CR","EN","VU")]),
      "(report text says 30; table components add to 32)\n")
  cat("(category taken directly from the IUCN index for ", sum(!miss), " names, ",
      "via fallback for ", sum(miss), ")\n", sep = "")

  norm_trend <- function(x) {
    x <- tolower(trimws(x))
    ifelse(is.na(x) | x == "" | grepl("unknown|not assess|^ne$|^dd$", x), "Unknown",
      ifelse(grepl("decreas|declin", x), "Decreasing",
        ifelse(grepl("increas", x), "Increasing",
          ifelse(grepl("stable", x), "Stable", paste0("OTHER:", x)))))
  }

  cat("\n--- Raw trend values in slim (to see the spellings) ---\n")
  print(table(slim$population_trend, useNA = "ifany"))

  r_tr <- norm_trend(pm$trend)
  cat("\n--- RANGES basis (815 species): report page-3 chart shows Unknown 51%, Stable 27%,\n",
      "    Decreasing 20%, Increasing 2% ---\n", sep = "")
  tr <- table(r_tr); print(tr); print(round(100 * prop.table(tr), 1))

  o_tr <- norm_trend(unlist(lapply(C, slim_field, field = "population_trend")))
  cat("\n--- OCCURRENCE basis (", length(C), " species): Table 8 shows Unknown 162, Decreasing 85,",
      " Stable 141, Increasing 4 ---\n", sep = "")
  to <- table(o_tr); print(to); print(round(100 * prop.table(to), 1))
})

# =============================================================================
# CHECK 7: range-restricted species (Table 10, the '104', Section 6 and 9)
# =============================================================================
section("CHECK 7. Range-restricted species: 104 or 107? (Table 10)", {
  cat("pa species WITH a measured AOH:", sum(!is.na(pm$aoh)), "| without:", sum(is.na(pm$aoh)),
      "(species without AOH can never count as range-restricted)\n")

  ctry <- spp_of("country")
  a_c  <- aoh$aoh_meas_km2[match(ctry, aoh$BINOMIAL)]
  cat("\n25th percentile of AOH among the 5-country species with an AOH:",
      round(quantile(a_c, 0.25, na.rm = TRUE)), "km2 (report: 20,000), n =", sum(!is.na(a_c)), "\n")

  rr <- pm[!is.na(pm$aoh) & pm$aoh < 20000, ]
  cat("\nRANGE-RESTRICTED species in pa (< 20,000 km2):", nrow(rr), " (report 104; Table 10 counts add to 107)\n")
  cat("\n--- By order (report Table 10: Rodentia 69, Chiroptera 20, Didelphimorphia 5,\n",
      "    Primates 5, Paucituberculata 4, Eulipotyphla 3, Lagomorpha 1) ---\n", sep = "")
  print(sort(table(tolower(rr$order), useNA = "ifany"), decreasing = TRUE))

  cat("\nCricetidae among restricted:", sum(tolower(rr$family) == "cricetidae", na.rm = TRUE), "\n")
  cat("Thomasomys among restricted:", sum(grepl("^Thomasomys ", rr$sci_name)), " (report 23)\n")

  cat("\nTrying thresholds <= 20,000 and < 20,000 (boundary effect):",
      sum(!is.na(pm$aoh) & pm$aoh <= 20000), "vs", sum(!is.na(pm$aoh) & pm$aoh < 20000), "\n")

  pa_rows <- rich[rich$layer == "pa", ]
  cnt <- vapply(seq_len(nrow(pa_rows)), function(i) {
    s <- pa_rows$spp_list[i]
    if (is.na(s) || !nzchar(trimws(s))) return(0L)
    v <- trimws(strsplit(s, "; ")[[1]])
    sum(v %in% rr$sci_name)
  }, integer(1))
  names(cnt) <- pa_rows$area_code
  nm_col <- find_col(area_rep, "name")
  cat("\nReserves with >= 1 restricted species:", sum(cnt > 0), " (report 139); with none:", sum(cnt == 0), "(report 46)\n")
  cat("Median among ALL 185:", median(cnt), "| median among those with >= 1:", median(cnt[cnt > 0]), "(report 'four')\n")
  top <- sort(cnt, decreasing = TRUE)[1:15]
  top_nm <- if (!is.na(nm_col)) area_rep[[nm_col]][match(names(top), area_rep$area_code)] else names(top)
  cat("\nTop 15 reserves (report: Zamora Chinchipe 13; six Loja/El Oro units with 7):\n")
  print(data.frame(area = top_nm, restricted = as.integer(top)), row.names = FALSE)
})

# =============================================================================
# CHECK 8: Table 9 (endemics) - what each layer gives
# =============================================================================
section("CHECK 8. Table 9: endemic species per reserve (MDD range lists)", {
  cat("Endemic species in pa (slim flag, NA treated as not endemic):", sum(pm$endemic %in% TRUE),
      " (report 117 MDD / 101 IUCN; dashboard design doc says it computes 108)\n")
  cat("pa species with endemic = NA (unknown):", sum(is.na(pm$endemic)), "\n")

  endem <- pm$sci_name[pm$endemic %in% TRUE]
  pa_rows <- rich[rich$layer == "pa", ]
  cnt <- vapply(seq_len(nrow(pa_rows)), function(i) {
    s <- pa_rows$spp_list[i]
    if (is.na(s) || !nzchar(trimws(s))) return(0L)
    sum(trimws(strsplit(s, "; ")[[1]]) %in% endem)
  }, integer(1))
  names(cnt) <- pa_rows$area_code
  nm_col <- find_col(area_rep, "name")
  top <- sort(cnt, decreasing = TRUE)[1:12]
  top_nm <- if (!is.na(nm_col)) area_rep[[nm_col]][match(names(top), area_rep$area_code)] else names(top)
  cat("\nTop 12 by endemic count on MDD range lists + slim flag\n",
      "(Table 9 on IUCN layer: Paramo Maitama 18, Canones 16, Cuchillas 16, Alto San Miguel 14,\n",
      " Shunte y Mishollo 13, Marmoles y Pantagoras 13, Taulia Molinopampa 12, San Pedro 12;\n",
      " footnote: MDD gives Paramo 20, Cuchillas 18, Canones 18):\n", sep = "")
  print(data.frame(area = top_nm, endemics = as.integer(top)), row.names = FALSE)

  cat("\n--- Any report-table files that mention endemics? ---\n")
  print(list.files("Docs/Report_supp", pattern = "endem|table0[19]|table1", recursive = TRUE, ignore.case = TRUE))
  cat("\n--- Columns in the area report that look like endemic/n_ counts ---\n")
  print(grep("endem|restrict|wege|thre", names(area_rep), ignore.case = TRUE, value = TRUE))
})

# =============================================================================
# CHECK 9: WEGE table (Table 6) and the bird priority index
# =============================================================================
section("CHECK 9. Table 6 (WEGE) and what the bird report uses", {
  nm_col <- find_col(area_rep, "name")
  w <- area_rep[order(-area_rep$wege), ]
  cat("Top 10 pa areas by WEGE in mammal_area_report.csv (report Table 6: 0.896, 0.451, 0.449, 0.420,\n",
      "0.321, 0.306, 0.287, 0.238, 0.232, 0.229):\n", sep = "")
  print(utils::head(w[, intersect(c(nm_col, "area_code", find_col(w, "countr"), "richness_mdd",
                                    "richness", "n_threatened", "n_endemic", "wege"), names(w))], 10),
        row.names = FALSE)

  cat("\n--- Files anywhere in Docs / Data/Lists whose name mentions wege or tii ---\n")
  f1 <- list.files("Docs", pattern = "wege|tii", recursive = TRUE, ignore.case = TRUE, full.names = TRUE)
  f2 <- list.files("Data/Lists", pattern = "wege|tii", recursive = TRUE, ignore.case = TRUE, full.names = TRUE)
  print(c(f1, f2))

  cat("\n--- Lines in global.R that mention wege / tii (shows what the BIRD side uses) ---\n")
  if (file.exists("global.R")) {
    g <- readLines("global.R", warn = FALSE, encoding = "UTF-8")
    hit <- grep("wege|\\btii\\b", g, ignore.case = TRUE)
    print(utils::head(data.frame(line = hit, text = trimws(g[hit])), 12), row.names = FALSE)
  } else {
    cat("global.R not found in ROOT.\n")
  }
})

# =============================================================================
# CHECK 10: how the crosswalk was built ("published"?)
# =============================================================================
section("CHECK 10. What kind of crosswalk is mammal_taxonomy_reconciliation.csv?", {
  peek(taxrec, "taxonomy reconciliation", n = 6)
  for (cn in grep("method|match|source|pass|type|origin|status|note", names(taxrec),
                  ignore.case = TRUE, value = TRUE)) {
    cat("\nValues in column '", cn, "':\n", sep = "")
    print(utils::head(sort(table(taxrec[[cn]], useNA = "ifany"), decreasing = TRUE), 10))
  }
  cat("\nManual synonyms file rows:", nrow(syn), "\n")
  peek(syn, "manual synonyms", n = 6)
  cat("\nOther crosswalk-like files in the mammal list folder:\n")
  print(list.files(MAM_DIR, pattern = "cross|synonym|reconc|resolved|taxonom", recursive = TRUE))
})

cat("\n\n==== DONE. Output saved to ", file.path(getwd(), OUT), " ====\n", sep = "")
sink()
