#..............................................................................
#             NCI BIODIVERSITY - INDEPENDENT CHECK OF THE v5 DATABASES
#                       check_v5_databases.R   (25 Nov 2026)
#..............................................................................
#
# WHAT THIS DOES (plain language)
#   Opens the eight Excel databases exactly as a user (or Simon's tool) would,
#   and REBUILDS every number of Area Metrics for the NCI Protected Areas, NCI
#   Programs, Projected 2030 areas and countries from the two other sheets
#   (Species x Area + Species List). It does not use any pipeline file, so it
#   is a real outside check: if a number cannot be rebuilt, the database is
#   inconsistent. It also checks the rules of Simon's review (no species
#   missing from Species List, no extinct species, Yes/No only, same area
#   names in all files).
#
#   Use it after every new version of the databases, and give it to the
#   people who build tools on top of them: it shows how the sheets fit.
#
# HOW TO RUN: RStudio -> open -> Source. About 1-2 minutes.
#   Packages: openxlsx, data.table
#   Output: a console report and Data/Exports/check_v5_databases_report.csv
#..............................................................................

if (!exists("PROJECT_DIR") || !file.exists(file.path(PROJECT_DIR, "Scripts/Git/NCI_biodiversity_tool/base/nci_datasheets_common_v5.R")))
  PROJECT_DIR <- "Z:/NCI_2026/"   # ignore a PROJECT_DIR left over from another script
setwd(PROJECT_DIR)
suppressPackageStartupMessages({ library(data.table); library(openxlsx) })
EXP_DIR <- "Data/Exports/"
VERSION <- "v5"
GROUPS  <- c("Bird", "Mammal", "Reptile", "Amphibian")
EP <- c(LC = 0.0009, NT = 0.0071, VU = 0.0513, EN = 0.4276, CR = 0.9688, DD = 0.0513)   # Farooq et al. 2020
TOL <- 1e-3                      # tolerance for WEGE / rarity (rounding in the files)

rd <- function(f, sheet) as.data.table(read.xlsx(f, sheet = sheet, startRow = 2, check.names = FALSE, sep.names = " "))
res <- list(); add <- function(file, test, ok, detail = "") {
  res[[length(res) + 1]] <<- data.table(File = basename(file), Test = test, Result = if (ok) "OK" else "FAILED", Detail = detail)
  cat(sprintf("  %-7s %-60s %s\n", if (ok) "OK" else "FAILED", test, detail))
}
names_ref <- NULL

for (g in GROUPS) for (kind in c("Ranges", "Occurrences")) {
  f <- file.path(EXP_DIR, sprintf("NCI_%s_SpeciesByArea_%s_%s_2026.xlsx", g, kind, VERSION))
  cat(sprintf("\n=== %s ===\n", basename(f)))
  if (!file.exists(f)) { add(f, "file exists", FALSE, "not found"); next }
  sxa <- rd(f, "Species x Area"); sl <- rd(f, "Species List"); am <- rd(f, "Area Metrics")

  # --- Simon's rules
  miss <- setdiff(sxa$`Scientific Name`, sl$`Scientific Name`)
  add(f, "every species of Species x Area is in Species List", !length(miss), if (length(miss)) paste(head(miss, 3), collapse = ", ") else "")
  add(f, "no extinct (EX/EW) species", !any(sl$`IUCN Category` %in% c("EX", "EW")))
  yn_cols <- intersect(c("Country Endemic", "Range-Restricted", "In Richness Map", "In IUCN Range Map", "Predicted by Range Map"), c(names(sl), names(sxa)))
  bad_yn <- yn_cols[vapply(yn_cols, function(cn) { v <- c(sl[[cn]], sxa[[cn]]); any(!is.na(v) & !v %in% c("Yes", "No")) }, logical(1))]
  add(f, "flag columns hold only Yes / No / blank", !length(bad_yn), paste(bad_yn, collapse = ", "))
  caps <- any(na.omit(c(sl$Family, sl$Order)) == toupper(na.omit(c(sl$Family, sl$Order))) & nchar(na.omit(c(sl$Family, sl$Order))) > 3)
  add(f, "Family / Order not in capitals", !caps)
  add(f, "no leading/trailing spaces in Species List", !any(vapply(sl, function(v) is.character(v) && any(grepl("^\\s|\\s$", na.omit(v))), logical(1))))

  # --- same areas and names in every file
  ar <- am[`Layer Type` != "Layer Total (union of species)", .(`Area Code`, `Area Name`, Country)][order(`Area Code`)]
  if (is.null(names_ref)) names_ref <- ar
  add(f, sprintf("same %s areas, names and countries as the first file", format(nrow(names_ref), big.mark = ",")), isTRUE(all.equal(ar, names_ref, check.attributes = FALSE)))

  # --- rebuild Area Metrics from the two other sheets
  A <- copy(sl)
  A[, cat := fifelse(is.na(`IUCN Category`), "NE", `IUCN Category`)]
  marine <- if ("Realm" %in% names(A)) A$Realm %in% "Marine" else if ("Marine" %in% names(A)) A$Marine %in% "Yes" else rep(FALSE, nrow(A))
  rng <- suppressWarnings(as.numeric(A$`Global Range Area (km2)`)); rng[marine] <- NA
  A[, w := fifelse(!is.na(rng) & rng > 0 & cat %in% names(EP), sqrt(1 / rng) * EP[cat], 0)]
  A[, rar := fifelse(!is.na(rng) & rng > 0, 1 / rng, 0)]
  s <- merge(sxa, A[, .(`Scientific Name`, cat, end = `Country Endemic` %in% "Yes", rr = `Range-Restricted` %in% "Yes",
                        tr = `Population Trend`, w, rar)], by = "Scientific Name", all.x = TRUE)
  rich <- if ("In Richness Map" %in% names(s)) s[`In Richness Map` == "Yes"] else s
  iucn <- if ("In IUCN Range Map" %in% names(s)) s[`In IUCN Range Map` == "Yes"] else s
  r1 <- rich[, .(n = uniqueN(`Scientific Name`), end = sum(end)), by = `Area Code`]
  r2 <- iucn[, .(thr = sum(cat %in% c("CR", "EN", "VU")), rr = sum(rr), dec = sum(tr %in% "Decreasing"), sta = sum(tr %in% "Stable"),
                 inc = sum(tr %in% "Increasing"), dd = sum(cat %in% "DD"), wege = 100 * sum(w), rar = sum(rar)), by = `Area Code`]
  rb <- merge(r1, r2, by = "Area Code", all = TRUE)
  if (kind == "Occurrences") rb <- merge(rb, s[, .(rec = sum(Records)), by = `Area Code`], by = "Area Code", all = TRUE)
  long_types <- unique(sxa$`Layer Type`)
  m <- merge(am[`Layer Type` %in% long_types], rb, by = "Area Code", all.x = TRUE)
  for (v in setdiff(names(rb), "Area Code")) m[is.na(get(v)), (v) := 0]
  cmp <- list(c("Total Species", "n"), c("Endemic Species", "end"), c("Threatened Species (CR+EN+VU)", "thr"),
              c("Range-Restricted Species", "rr"), c("Decreasing Species", "dec"), c("Stable Species", "sta"),
              c("Increasing Species", "inc"), c("Data Deficient Species", "dd"))
  if (kind == "Occurrences") cmp <- c(cmp, list(c("Records", "rec")))
  for (cc in cmp) {
    d <- m[as.numeric(get(cc[1])) != get(cc[2])]
    add(f, sprintf("Area Metrics '%s' rebuilt from the sheets (%d areas)", cc[1], nrow(m)), !nrow(d),
        if (nrow(d)) sprintf("%d areas differ, e.g. %s", nrow(d), d$`Area Code`[1]) else "")
  }
  dw <- m[abs(as.numeric(`WEGE (x100)`) - wege) > TOL * pmax(1, wege)]
  add(f, "WEGE (x100) rebuilt with the Farooq et al. formula", !nrow(dw), if (nrow(dw)) sprintf("%d areas differ, e.g. %s", nrow(dw), dw$`Area Code`[1]) else "")
  dr <- m[abs(as.numeric(`Range Rarity`) - rar) > TOL * pmax(1e-6, rar)]
  add(f, "Range Rarity rebuilt", !nrow(dr), if (nrow(dr)) sprintf("%d areas differ", nrow(dr)) else "")
  # Layer Total = union of species of the layer
  tot <- am[`Layer Type` == "Layer Total (union of species)" & `Area Code` %in% c("TOTAL_COUNTRY", "TOTAL_PA", "TOTAL_PROGRAMS", "TOTAL_POTENCIALES")]
  lay <- c(TOTAL_COUNTRY = "Country", TOTAL_PA = "Protected Area (NCI)", TOTAL_PROGRAMS = "NCI Program Area", TOTAL_POTENCIALES = "Projected 2030 Area")
  okt <- all(vapply(seq_len(nrow(tot)), function(i) tot$`Total Species`[i] == uniqueN(rich[`Layer Type` == lay[[tot$`Area Code`[i]]], `Scientific Name`]), logical(1)))
  add(f, "Layer Total rows = union of species of the layer", okt)
}
out <- rbindlist(res)
fwrite(out, file.path(EXP_DIR, "check_v5_databases_report.csv"))
cat(sprintf("\n%d tests, %d FAILED. Report: %s\n", nrow(out), sum(out$Result == "FAILED"), file.path(EXP_DIR, "check_v5_databases_report.csv")))
