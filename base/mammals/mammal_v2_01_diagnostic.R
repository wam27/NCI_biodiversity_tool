# =============================================================================
# mammal_v2_01_diagnostic.R   --  READ-ONLY. Changes nothing.
# PURPOSE
#   Test, before we build anything, how much of the rebuild MDD can supply on its
#   own (endemism, status, marine flag) and which MDD version the range polygons
#   and the area lists follow.
# HOW TO RUN
#   1. Open this file in RStudio and click Source (Ctrl+Shift+S).
#   2. Section A reads polygon names from a 12 GB file and can take several
#      minutes. To skip it, set READ_POLYGON_NAMES <- FALSE below.
#   3. Send me the file  mammal_v2_01_diagnostic.txt  (saved in your working folder).
# =============================================================================

suppressPackageStartupMessages({ library(arrow); library(sf) })

LST <- "Z:/NCI_2026/Data/Lists/List of Mammals"
RNG <- "Z:/NCI_2026/Data/Ranges/MAMMALS_MDD"
IUC <- "Z:/NCI_2026/Data/Ranges/MAMMALS_IUCN/output_ranges"
READ_POLYGON_NAMES <- TRUE

sink("mammal_v2_01_diagnostic.txt", split = TRUE)

section <- function(title, expr) {
  cat("\n=====", title, "=====\n")
  tryCatch(expr, error = function(e) cat("  FAILED:", conditionMessage(e), "\n"))
  invisible(NULL)
}
norm <- function(x) trimws(gsub("_", " ", x))
rd   <- function(f) read.csv(f, check.names = FALSE, stringsAsFactors = FALSE, encoding = "UTF-8")

# ---- core tables used by several sections ----------------------------------
m23 <- rd(file.path(LST, "MDD", "MDD_v2.3_6836species.csv"))
m12 <- rd(file.path(RNG, "MDD_v1.2_all_6485species.csv"))
n23 <- norm(m23$sciName)
n12 <- norm(m12$sciName)
by_area <- rd(file.path(LST, "mammal_mdd_by_area.csv"))
pa_names <- unique(trimws(unlist(strsplit(by_area$spp_list[by_area$layer == "pa"], "; "))))
pa_names <- pa_names[!is.na(pa_names) & nzchar(pa_names)]
pa <- m23[n23 %in% pa_names, ]
cat("MDD v2.3 rows:", nrow(m23), "| v1.2 rows:", nrow(m12),
    "| PA species names in area lists:", length(pa_names),
    "| matched to v2.3:", nrow(pa), "\n")

# ---- A. range polygons ------------------------------------------------------
section("A. MDD range polygons: fields and names", {
  f <- file.path(RNG, "MDD_ALL_spatial.gpkg")
  lyr <- sf::st_layers(f)$name[1]
  cat("layer:", lyr, "\n")
  x <- sf::st_read(f, query = sprintf('SELECT * FROM "%s" LIMIT 3', lyr), quiet = TRUE)
  print(sf::st_drop_geometry(x))
  chr <- names(x)[vapply(sf::st_drop_geometry(x), is.character, logical(1))]
  nmcol <- intersect(c("sciname", "sci_name", "SCINAME", "sciName", "binomial", "BINOMIAL", "name"), names(x))[1]
  if (is.na(nmcol)) nmcol <- chr[1]
  cat("name column used:", nmcol, "\n")
  if (READ_POLYGON_NAMES) {
    t0 <- Sys.time()
    pn <- sf::st_read(f, query = sprintf('SELECT "%s" FROM "%s"', nmcol, lyr), quiet = TRUE)
    poly_names <<- norm(as.data.frame(pn)[[1]])
    cat("polygon names read:", length(poly_names), "in",
        round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), "min\n")
  }
})

# ---- B. which MDD version? --------------------------------------------------
section("B. Which MDD version do the polygons and the area lists follow?", {
  cat("v2.3 ids not in v1.2 (new since v1.2):", sum(!m23$id %in% m12$id), "\n")
  cat("v1.2 ids not in v2.3 (retired or merged):", sum(!m12$id %in% m23$id), "\n")
  both <- merge(m12[, c("id", "sciName")], m23[, c("id", "sciName")], by = "id", suffixes = c("_12", "_23"))
  cat("same id, different name between 1.2 and 2.3:", sum(both$sciName_12 != both$sciName_23), "\n")
  rep_set <- function(lab, v) {
    cat(lab, ": ", length(v), " names | in v2.3: ", sum(v %in% n23), " | in v1.2: ", sum(v %in% n12),
        " | v1.2 only: ", sum(v %in% n12 & !v %in% n23), " | v2.3 only: ", sum(v %in% n23 & !v %in% n12),
        " | neither: ", sum(!v %in% n23 & !v %in% n12), "\n", sep = "")
  }
  rep_set("PA area lists", pa_names)
  if (exists("poly_names")) rep_set("Polygon file (1,430)", poly_names)
  v12only <- pa_names[pa_names %in% n12 & !pa_names %in% n23]
  if (length(v12only)) { cat("examples of PA names that exist only in v1.2:\n"); print(head(v12only, 10)) }
})

# ---- C. endemism from MDD ---------------------------------------------------
section("C. Country endemism from MDD countryDistribution", {
  ctry <- function(s) { v <- trimws(gsub("\\?", "", unlist(strsplit(s, "[|;,]")))); v[nzchar(v)] }
  pa$n_ctry <- vapply(pa$countryDistribution, function(s) if (is.na(s)) NA_integer_ else length(ctry(s)), integer(1))
  cat("examples of the field:\n"); print(head(unique(pa$countryDistribution[which(pa$n_ctry > 1)]), 3))
  cat("PA species with one country in MDD:", sum(pa$n_ctry == 1, na.rm = TRUE), "(report: 117 on MDD layer)\n")
  cat("PA species with NA country field:", sum(is.na(pa$n_ctry)), "\n")
  one <- pa[which(pa$n_ctry == 1), ]
  print(sort(table(vapply(one$countryDistribution, function(s) ctry(s)[1], character(1))), decreasing = TRUE))
})

# ---- D. status, extinct, domestic ------------------------------------------
section("D. Status and flags from MDD", {
  cat("iucnStatus among PA species:\n"); print(table(pa$iucnStatus, useNA = "ifany"))
  cat("threatened (CR+EN+VU) by MDD iucnStatus:", sum(pa$iucnStatus %in% c("CR", "EN", "VU")), "(report: 76)\n")
  cat("extinct flag:\n");  print(table(pa$extinct, useNA = "ifany"))
  cat("domestic flag:\n"); print(table(pa$domestic, useNA = "ifany"))
})

# ---- E. marine / freshwater -------------------------------------------------
section("E. Realm and the marine, river-dolphin and manatee species", {
  cat("biogeographicRealm (top 12):\n"); print(head(sort(table(pa$biogeographicRealm), decreasing = TRUE), 12))
  chk <- pa[grepl("marine", pa$biogeographicRealm, ignore.case = TRUE) | tolower(pa$order) == "sirenia",
            c("sciName", "family", "order", "biogeographicRealm")]
  cat("\nmarine by realm, or Sirenia:", nrow(chk), "(report: 30)\n"); print(chk, row.names = FALSE)
  riv <- pa[grepl("^(Inia|Sotalia|Trichechus|Pontoporia) ", pa$sciName), c("sciName", "family", "biogeographicRealm")]
  cat("\nriver dolphins and manatees:\n"); print(riv, row.names = FALSE)
})

# ---- F. which taxonomy do the WEGE intersection files use? ------------------
section("F. Taxonomy of the WEGE intersection file (pa layer)", {
  ix <- rd(file.path(IUC, "intersections", "intersections_pa.csv"))
  slim <- as.data.frame(arrow::read_parquet(file.path(LST, "mam_spp_slim.parquet"), col_select = "sci_name"))
  slim_names <<- norm(slim$sci_name)
  u <- unique(norm(ix$sci_name))
  cat("rows:", nrow(ix), "| distinct species:", length(u),
      "| in MDD v2.3:", sum(u %in% n23), "| in IUCN list:", sum(u %in% slim_names), "\n")
  print(head(ix, 3)); print(table(ix$iucn, useNA = "ifany"))
})

# ---- G. how much of the crosswalk is trivial? -------------------------------
section("G. PA species with an identical name in the IUCN list", {
  if (!exists("slim_names")) {
    slim_names <<- norm(as.data.frame(arrow::read_parquet(file.path(LST, "mam_spp_slim.parquet"), col_select = "sci_name"))$sci_name)
  }
  exact <- norm(pa$sciName) %in% slim_names
  cat("identical name:", sum(exact), "of", nrow(pa), "\n")
  rest <- pa[!exact, ]
  cat("not identical:", nrow(rest), "| of these MDD gives a status:",
      sum(rest$iucnStatus %in% c("CR", "EN", "VU", "NT", "LC", "DD")),
      "| MDD gives none:", sum(!rest$iucnStatus %in% c("CR", "EN", "VU", "NT", "LC", "DD")), "\n")
  print(head(rest[, c("sciName", "family", "iucnStatus")], 15), row.names = FALSE)
})

cat("\n==== DONE. Output saved to", file.path(getwd(), "mammal_v2_01_diagnostic.txt"), "====\n")
sink()
