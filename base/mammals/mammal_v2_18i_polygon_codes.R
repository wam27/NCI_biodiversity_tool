# =============================================================================
# mammal_v2_18i_polygon_codes.R   Which IUCN polygons are "native extant", and does the choice change who is range-restricted?
#
# For every IUCN species linked to the 1,373 non-marine species of the five countries it reads ALL polygons of
# IUCN_ALL_spatial.gpkg and measures the range three ways (equal-area, km2):
#   strict   presence 1            and origin 1          (Extant, Native)
#   standard presence 1-2          and origin 1-2        (+ Probably extant, + Reintroduced)   <- what script 18f uses
#   all      every polygon, whatever its code
# It prints: (1) how many polygons / km2 carry each presence x origin code; (2) species whose class (<= 20,000 km2) changes
# between the three readings; (3) the polygon codes of the species whose gpkg area disagreed with the IUCN table in script 18f
# (Ctenomys boliviensis, Proechimys chrysaeolus, Chilonatalus micropus ...).
# Needs rr_iucn_species.csv (script 18f). Takes ~10 min. Restart R first. Send me the console output (and the csv).
# Output: Docs/Report_supp/Mammals/figures_v2/rr_iucn_range_variants.csv
# =============================================================================
suppressPackageStartupMessages({ library(sf); library(dplyr) })
PROJECT_DIR <- "Z:/NCI_2026/"; OUT_DIR <- "Docs/Report_supp/Mammals/figures_v2/"
SRC_IUCN <- "Data/Ranges/MAMMALS_IUCN/IUCN_ALL_spatial.gpkg"
THRESHOLD_KM2 <- 20000; BATCH <- 40
EA <- "+proj=eqearth +datum=WGS84 +units=m +no_defs"
LOG <- file.path(PROJECT_DIR, "Data/Lists/List of Mammals/v2/mammal_v2_18i_polygon_codes_log.txt")
setwd(PROJECT_DIR); sf::sf_use_s2(FALSE)

main <- function() {
  pop <- read.csv(file.path(OUT_DIR, "rr_iucn_species.csv"), stringsAsFactors = FALSE, encoding = "UTF-8")
  nm_all <- unique(trimws(unlist(strsplit(pop$iucn_name[!is.na(pop$iucn_name) & nzchar(pop$iucn_name)], ";"))))
  lyr <- sf::st_layers(SRC_IUCN)$name[1]
  cat(sprintf("%d IUCN names to read\n", length(nm_all)))
  poly <- list(); area <- list(); t0 <- Sys.time()
  for (i in seq(1, length(nm_all), by = BATCH)) {
    nm <- nm_all[i:min(i + BATCH - 1, length(nm_all))]
    g <- tryCatch(sf::st_read(SRC_IUCN, quiet = TRUE, query = sprintf('SELECT * FROM "%s" WHERE sci_name IN (%s)', lyr,
              paste0("'", gsub("'", "''", nm), "'", collapse = ","))), error = function(e) NULL)
    if (is.null(g) || !nrow(g)) next
    names(g) <- ifelse(names(g) == attr(g, "sf_column"), names(g), tolower(names(g)))
    g <- sf::st_transform(sf::st_make_valid(g), EA)
    g$km2 <- as.numeric(sf::st_area(g)) / 1e6
    if (!"seasonal" %in% names(g)) g$seasonal <- NA
    poly[[length(poly) + 1]] <- sf::st_drop_geometry(g)[, c("sci_name", "presence", "origin", "seasonal", "km2")]
    ff <- function(keep) { x <- g[keep, ]; if (!nrow(x)) return(NULL)
      data.frame(sci_name = unique(x$sci_name), a = vapply(unique(x$sci_name), function(s) as.numeric(sf::st_area(sf::st_union(sf::st_geometry(x[x$sci_name == s, ])))) / 1e6, 1), row.names = NULL) }
    area[[length(area) + 1]] <- list(strict = ff(g$presence %in% 1 & g$origin %in% 1), std = ff(g$presence %in% 1:2 & g$origin %in% 1:2), all = ff(rep(TRUE, nrow(g))))
    if ((i %/% BATCH) %% 5 == 0) cat(sprintf("  %d / %d  (%.1f min)\n", min(i + BATCH - 1, length(nm_all)), length(nm_all), as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  }
  P <- do.call(rbind, poly)
  cat("\n===== 1. Polygons by presence x origin (all linked species) =====\n")
  cat("presence: 1 Extant, 2 Probably extant, 3 Possibly extant, 4 Possibly extinct, 5 Extinct, 6 Uncertain | origin: 1 Native, 2 Reintroduced, 3 Introduced, 4 Vagrant, 5 Uncertain\n")
  tb <- P %>% group_by(presence, origin) %>% summarise(polygons = n(), species = n_distinct(sci_name), km2 = round(sum(km2)), .groups = "drop") %>% arrange(desc(km2))
  print(as.data.frame(tb), row.names = FALSE)

  get <- function(k) { x <- do.call(rbind, lapply(area, `[[`, k)); setNames(x$a, x$sci_name) }
  A <- list(strict = get("strict"), std = get("std"), all = get("all"))
  # species-level (sum over linked IUCN names, as in 18f)
  sp_area <- function(v) vapply(strsplit(ifelse(is.na(pop$iucn_name), "", pop$iucn_name), ";"), function(n) { n <- trimws(n); n <- n[nzchar(n)]
    a <- v[n]; a <- a[!is.na(a)]; if (!length(a)) NA_real_ else sum(a) }, 1)
  pop$km2_strict <- sp_area(A$strict); pop$km2_std <- sp_area(A$std); pop$km2_all <- sp_area(A$all)
  cls <- function(x) ifelse(is.na(x), "no polygon", ifelse(x <= THRESHOLD_KM2, "restricted", "not restricted"))
  pop$cls_strict <- cls(pop$km2_strict); pop$cls_std <- cls(pop$km2_std); pop$cls_all <- cls(pop$km2_all)

  cat("\n===== 2. Range-restricted counts under each reading (<= 20,000 km2) =====\n")
  for (sc in c("NCI areas", "five countries")) { p <- if (sc == "NCI areas") pop[pop$in_nci_areas, ] else pop
    cat(sprintf("%-15s strict %d | standard %d | all polygons %d | no polygon: strict %d, standard %d, all %d\n", sc,
        sum(p$cls_strict == "restricted"), sum(p$cls_std == "restricted"), sum(p$cls_all == "restricted"),
        sum(p$cls_strict == "no polygon"), sum(p$cls_std == "no polygon"), sum(p$cls_all == "no polygon"))) }
  ch <- pop[pop$in_nci_areas & (pop$cls_strict != pop$cls_std | pop$cls_std != pop$cls_all), c("name12", "iucn_name", "km2_strict", "km2_std", "km2_all", "cls_strict", "cls_std", "cls_all")]
  cat("\nNCI-area species whose class depends on the reading:\n"); print(ch, row.names = FALSE)

  cat("\n===== 3. Polygon codes of the species that disagreed with the IUCN table in 18f =====\n")
  chk <- c("Ctenomys boliviensis", "Proechimys chrysaeolus", "Chilonatalus micropus", "Leontocebus fuscicollis", "Alouatta palliata", "Tamarinus labiatus", "Sigmodon toltecus")
  print(as.data.frame(P[P$sci_name %in% chk, ] %>% mutate(km2 = round(km2)) %>% arrange(sci_name, presence, origin)), row.names = FALSE)

  write.csv(pop[, c("id12", "name12", "in_nci_areas", "iucn_name", "km2_strict", "km2_std", "km2_all", "cls_strict", "cls_std", "cls_all")],
            file.path(OUT_DIR, "rr_iucn_range_variants.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  cat("\nwritten: rr_iucn_range_variants.csv\n")
}
sink(LOG, split = TRUE)
tryCatch(main(), error = function(e) cat("\nSTOPPED:", conditionMessage(e), "\n"), finally = sink())
