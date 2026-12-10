#..............................................................................
#        NCI BIODIVERSITY — SPECIES PROTECTION INDEX (SPI), BIRDS AND MAMMALS
#                         spi_birds_mammals.R   (7 Dec 2026)
#..............................................................................
#
# WHAT THIS DOES
#   Computes the Species Protection Index (SPI; Map of Life / GEO BON) for the
#   five NCI countries and for the five countries together, with and without
#   the NCI conservation units, for birds and mammals.
#
#   Species Protection Score (SPS), one per species and region:
#       SPS = min(100, 100 x (protected habitat in the region / habitat in the region) / target)
#   Target (share of habitat that should be protected), from the species' GLOBAL
#   habitat area R: 100% if R < 10,000 km2, 15% if R > 250,000 km2, log-linear
#   in between (Map of Life rule).
#   SPI of a region = mean SPS weighted by stewardship
#       stewardship = habitat in the region / global habitat
#   (country endemics weigh most).
#
# HABITAT MAP USED FOR EACH SPECIES (column map_used in the outputs)
#   birds   : AOH (Huang 2021, else Lumbierres 2022); BirdLife range if no AOH
#   mammals : AOH (Lumbierres 2022; all-mammal file from preprocess_mammal_aoh_all.R
#             when it exists); MDD range if no AOH
#   Marine species are left out (the SPI here is for land); for birds, pelagic
#   seabird families are removed by name (the bird table has no marine flag).
#
# PROTECTED NETWORKS COMPARED IN EVERY REGION
#   official      all official protected areas (the national layer, 3,605 areas)
#   official_x    official areas WITHOUT the ones that are mostly NCI units
#                 (an official polygon is "mostly NCI" when >= NCI_SHARE of it
#                 lies inside NCI units; many ACUS/ACMUS are registered as both)
#   nci           NCI units only
#   official_x_nci official_x plus the NCI units  (=> NCI contribution =
#                 SPI(official_x_nci) - SPI(official_x))
#
# HOW AREAS ARE MEASURED
#   1-km equal-area grid (Mollweide). Each cell carries the exact fraction of it
#   covered by the country and each network (terra::rasterize, cover = TRUE);
#   the species polygon is overlaid exactly (exactextractr, partial cells
#   weighted by their covered fraction), so small ranges are not inflated.
#
# HOW TO RUN (RStudio, on your PC)
#   1. setwd("Z:/NCI_2026")
#   2. Check SECTION 0 (paths, GROUPS). TEST_N <- 20 runs 20 species per group
#      in a few minutes; set TEST_N <- NULL for the full run.
#   3. Source the script (Ctrl+Shift+S). It saves a checkpoint per group, so
#      if it stops you can source it again and it resumes. Mammals were already
#      run (7 Dec): their checkpoint is in Data/Exports/SPI, so they finish in
#      seconds and only birds are computed (about 1-2 hours).
#   MEMORY: the bird AOH file needs about 6 GB of memory once loaded. With less
#      than 16 GB of RAM, run spi_prep_aoh.R first (it writes a much smaller copy
#      that this script then uses automatically).
#   Outputs (Data/Exports/SPI/):
#     SPI_species_<group>.csv   one row per species x region
#     SPI_summary.csv           one row per group x region x network
#..............................................................................

suppressPackageStartupMessages({ library(sf); library(terra); library(data.table) })
sf_use_s2(FALSE)
terraOptions(progress = 0, memfrac = 0.5)

#### SECTION 0 — settings ######################################################
ROOT      <- Sys.getenv("NCI_ROOT", if (dir.exists("Data/RDS")) "." else "Z:/NCI_2026")
RDS       <- file.path(ROOT, "Data/RDS")
OUT_DIR   <- file.path(ROOT, "Data/Exports/SPI")
GROUPS    <- strsplit(Sys.getenv("SPI_GROUPS", "mammals,birds"), ",")[[1]]
TEST_N    <- if (nzchar(Sys.getenv("SPI_TEST"))) as.integer(Sys.getenv("SPI_TEST")) else NULL          # e.g. 20 for a quick test; NULL = all species
NCI_SHARE <- 0.5           # official polygon dropped from official_x when >= this share is NCI
CELL_M    <- 1000          # grid cell (m)
EA        <- "ESRI:54009"  # Mollweide equal-area
T_LOW     <- 10000; T_HIGH <- 250000; T_MIN <- 0.15   # Map of Life targets
COUNTRIES <- c("Mexico", "Colombia", "Ecuador", "Peru", "Bolivia")

SRC <- list(
  mammals = list(aoh = if (file.exists(file.path(RDS, "mammal_species_aoh_all_simplified.rds")))
                          "mammal_species_aoh_all_simplified.rds" else "mammal_species_aoh_simplified.rds",   # all-mammal AOH (preprocess_mammal_aoh_all.R) if made
                 range = "assess/mammal_mdd_all_simplified.rds",
                 species = "assess/species_mammals.rds", range_name = "MDD range"),
  birds   = list(aoh = "bird_species_aoh_simplified.rds",
                 range = "bird_species_iucn_ranges_simplified.rds",
                 species = "assess/species_birds.rds", range_name = "BirdLife range")
)
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)
say <- function(...) message(format(Sys.time(), "%H:%M:%S "), sprintf(...))

#### SECTION 1 — countries and protected networks (1-km cover rasters) #########
say("Preparing countries and networks...")
ctry <- readRDS(file.path(RDS, "countries_sf.rds"))
ctry$name <- if ("pais" %in% names(ctry)) ctry$pais else ctry$country
ctry <- st_make_valid(st_transform(ctry[ctry$name %in% COUNTRIES, ], EA))
off  <- st_make_valid(st_transform(readRDS(file.path(RDS, "wdpa_sf.rds")), EA))
nci  <- st_make_valid(st_transform(readRDS(file.path(RDS, "pa_sf.rds")), EA))

dissolve <- function(x) { if (!nrow(x)) return(NULL); g <- st_union(st_geometry(x)); vect(st_sf(geometry = g)) }

NET <- list()
NET_DIR <- file.path(OUT_DIR, "networks"); dir.create(NET_DIR, showWarnings = FALSE)
for (cn in COUNTRIES) {
  nf <- file.path(NET_DIR, sprintf("%s_%s.tif", cn, c("country", "official", "official_x", "nci", "official_x_nci")))
  if (all(file.exists(nf))) {            # networks already built in an earlier run
    r <- lapply(nf, rast); cfr <- r[[1]]
    NET[[cn]] <- list(tmpl = rast(cfr), cfr = cfr, nets = setNames(r[-1], c("official", "official_x", "nci", "official_x_nci")))
    say("  %-8s networks loaded from %s", cn, NET_DIR); next
  }
  cg   <- ctry[ctry$name == cn, ]
  tmpl <- rast(ext(vect(cg)), resolution = CELL_M, crs = EA)
  cfr  <- rasterize(vect(cg), tmpl, cover = TRUE, background = 0)
  o <- off[off$pais == cn, ]; n <- nci[nci$pais == cn, ]
  nfr <- if (nrow(n)) rasterize(dissolve(n), tmpl, cover = TRUE, background = 0) else cfr * 0
  # share of each official polygon that lies inside NCI units (exact, from the 1-km NCI cover raster)
  sh <- if (nrow(o) && nrow(n)) exactextractr::exact_extract(nfr, o, "mean", progress = FALSE) else numeric(nrow(o))
  sh[is.na(sh)] <- 0
  ox  <- o[sh < NCI_SHARE, ]
  rm(sh); gc()
  ofr <- if (nrow(o))  rasterize(dissolve(o),  tmpl, cover = TRUE, background = 0) else cfr * 0
  oxf <- if (nrow(ox)) rasterize(dissolve(ox), tmpl, cover = TRUE, background = 0) else cfr * 0
  both <- rbind(st_sf(geometry = st_geometry(ox)), st_sf(geometry = st_geometry(n)))
  uxn <- if (nrow(both)) rasterize(dissolve(both), tmpl, cover = TRUE, background = 0) else cfr * 0
  nets <- list(official = ofr, official_x = oxf, nci = nfr, official_x_nci = uxn)
  nets <- lapply(nets, function(r) min(r, cfr))           # protected land inside the country only
  writeRaster(cfr, nf[1], overwrite = TRUE)
  for (i in seq_along(nets)) writeRaster(nets[[i]], nf[i + 1], overwrite = TRUE)
  NET[[cn]] <- list(tmpl = tmpl, cfr = rast(nf[1]), nets = setNames(lapply(nf[-1], rast), names(nets)))
  say("  %-8s land %s km2 | official %d (%d mostly NCI) | NCI %d | protected %%: %s", cn,
      format(round(global(cfr, "sum", na.rm = TRUE)[[1]]), big.mark = ","), nrow(o), nrow(o) - nrow(ox), nrow(n),
      paste(sprintf("%s %.1f", names(nets), 100 * sapply(nets, function(r) global(r, "sum", na.rm = TRUE)[[1]]) /
                      global(cfr, "sum", na.rm = TRUE)[[1]]), collapse = ", "))
}
NETNAMES <- names(NET[[1]]$nets)
for (cn in COUNTRIES) NET[[cn]]$stack <- c(NET[[cn]]$cfr, rast(NET[[cn]]$nets))
REGION_BOX <- st_bbox(st_transform(ctry, 4326)) + c(-0.5, -0.5, 0.5, 0.5)   # lon/lat box of the five countries
ctry_bb  <- lapply(COUNTRIES, function(cn) ext(NET[[cn]]$tmpl)); names(ctry_bb) <- COUNTRIES

#### SECTION 2 — per-species measurement ######################################
target_fun <- function(R) pmin(1, pmax(T_MIN, 10^(approx(log10(c(T_LOW, T_HIGH)), log10(c(1, T_MIN)),
                                                         log10(pmax(R, 1)), rule = 2)$y)))

measure_species <- function(g) {
  # g: sf (1 row, EA). For each country it touches: sum over cells of
  # (species cover fraction x country/network cover fraction), via exactextractr (exact and fast).
  bb <- st_bbox(g); out <- list()
  for (cn in COUNTRIES) {
    ce <- ctry_bb[[cn]]
    if (bb["xmin"] > ce$xmax || bb["xmax"] < ce$xmin || bb["ymin"] > ce$ymax || bb["ymax"] < ce$ymin) next
    z <- unlist(exactextractr::exact_extract(NET[[cn]]$stack, g, "sum", progress = FALSE))  # country, then the 4 networks
    if (!length(z) || !is.finite(z[1]) || z[1] <= 0) next
    out[[cn]] <- as.data.table(c(list(country = cn, area_in_region = z[[1]]),
                                 setNames(as.list(z[-1]), paste0("prot_", NETNAMES))))
  }
  rbindlist(out)
}

score <- function(dt) {
  dt[, target := target_fun(R_km2)]
  dt[, stewardship := pmin(1, area_in_region / R_km2)]
  for (nn in NETNAMES) dt[, (paste0("SPS_", nn)) := pmin(100, 100 * (get(paste0("prot_", nn)) / area_in_region) / target)]
  dt
}

summary_rows <- list()
for (grp in GROUPS) {
  s <- SRC[[grp]]; ck <- file.path(OUT_DIR, sprintf("checkpoint_%s.rds", grp))
  say("== %s ==", grp)
  spp <- as.data.table(readRDS(file.path(RDS, s$species)))
  prep <- file.path(RDS, sub("\\.rds$", "_spi_prep.rds", s$aoh))      # smaller copy made by spi_prep_aoh.R, if present
  aoh <- readRDS(if (file.exists(prep)) prep else file.path(RDS, s$aoh)); names(aoh)[names(aoh) == attr(aoh, "sf_column")] <- "geometry"; st_geometry(aoh) <- "geometry"
  rng <- readRDS(file.path(RDS, s$range)); names(rng)[names(rng) == attr(rng, "sf_column")] <- "geometry"; st_geometry(rng) <- "geometry"
  # species universe: land species with a range or AOH map
  # seabirds: the bird species table marks every species as land, so pelagic seabird
  # families are removed here (effect tested 8 Dec: < 0.5 SPI points)
  SEABIRD_FAM <- c("procellariidae", "hydrobatidae", "oceanitidae", "diomedeidae", "sulidae", "fregatidae",
                   "phaethontidae", "spheniscidae", "stercorariidae", "pelecanidae", "phalacrocoracidae")
  if (grp == "birds") spp[tolower(family) %in% SEABIRD_FAM |
                          (tolower(family) == "laridae" & grepl("^(Anous|Sterna|Onychoprion|Gygis|Thalasseus|Sternula|Larus|Leucophaeus|Creagrus|Xema|Rynchops) ", sci_name)),
                          marine := TRUE]
  # aquatic mammals (river dolphins, manatee, marine otter) are not land species (added 9 Dec)
  if (grp == "mammals") spp[grepl("^(Inia|Sotalia|Trichechus) ", sci_name) | sci_name == "Lontra felina", marine := TRUE]
  univ <- spp[marine %in% FALSE & sci_name %in% union(aoh$sci_name, rng$sci_name), sci_name]
  if (!is.null(TEST_N)) univ <- head(univ, TEST_N)
  done <- if (file.exists(ck)) readRDS(ck) else list()
  todo <- setdiff(univ, names(done))
  # species done earlier with a range map that now have an AOH are measured again
  redo <- names(done)[vapply(done, function(d) nrow(d) > 0 && d$map_used[1] != "AOH", logical(1))]
  redo <- intersect(intersect(redo, aoh$sci_name), univ)
  if (length(redo)) { say("%d species now have an AOH and are measured again", length(redo)); todo <- c(todo, redo) }
  say("%d land species (%d with AOH); %d already done, %d to do", length(univ), sum(univ %in% aoh$sci_name), length(done), length(todo))
  t0 <- Sys.time()
  for (k in seq_along(todo)) {
    sn <- todo[k]
    use_aoh <- sn %in% aoh$sci_name
    g <- if (use_aoh) aoh[aoh$sci_name == sn, ] else rng[rng$sci_name == sn, ]
    # global habitat area, on the WHOLE map (AOH files are global; range files may be
    # clipped to the region, so for ranges the species-table value is used)
    R <- if (use_aoh && "R_km2" %in% names(g)) g$R_km2[1] else          # pre-computed (spi_prep_aoh.R)
         if (use_aoh) sum(as.numeric(suppressWarnings(st_area(st_make_valid(g))))) / 1e6 else spp[sci_name == sn, range_km2][1]
    # then keep only the part inside the five-country box (much faster to process)
    g <- suppressWarnings(st_crop(st_make_valid(g[, "geometry"]), REGION_BOX))
    if (!nrow(g) || all(st_is_empty(g))) { done[[sn]] <- data.table(); next }
    g <- st_make_valid(st_transform(g, EA))
    g <- st_sf(geometry = st_union(st_geometry(g)))
    if (!is.finite(R) || R <= 0) R <- as.numeric(st_area(g)) / 1e6
    m <- tryCatch(measure_species(g), error = function(e) { message("  ! ", sn, ": ", conditionMessage(e)); data.table() })
    if (nrow(m)) m[, `:=`(sci_name = sn, map_used = if (use_aoh) "AOH" else s$range_name, R_km2 = R)]
    done[[sn]] <- m
    if (k %% 50 == 0 || k == length(todo)) {
      saveRDS(done, ck)
      el <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
      say("  %d / %d species (%.1f min, ~%.0f min left)", k, length(todo), el, el / k * (length(todo) - k))
    }
    if (k %% 200 == 0) tmpFiles(remove = TRUE)
  }
  res <- rbindlist(done[univ], fill = TRUE)
  res <- merge(res, spp[, .(sci_name, common_name, order, family, category, endemic_country)], by = "sci_name", all.x = TRUE)
  # five-country region = sum of the five countries
  reg <- res[, c(list(area_in_region = sum(area_in_region)),
                 lapply(.SD, sum)), by = .(sci_name, map_used, R_km2, common_name, order, family, category, endemic_country),
             .SDcols = paste0("prot_", NETNAMES)]
  reg[, country := "Five countries"]
  res <- score(rbindlist(list(res, reg), use.names = TRUE, fill = TRUE))
  setcolorder(res, c("country", "sci_name", "common_name", "order", "family", "category", "map_used",
                     "R_km2", "area_in_region", "stewardship", "target"))
  fwrite(res, file.path(OUT_DIR, sprintf("SPI_species_%s.csv", grp)))
  sm <- res[, c(list(group = grp, species = .N, species_AOH = sum(map_used == "AOH")),
                setNames(lapply(NETNAMES, function(nn) round(sum(get(paste0("SPS_", nn)) * stewardship) / sum(stewardship), 1)),
                         paste0("SPI_", NETNAMES))), by = country]
  sm[, NCI_contribution := round(SPI_official_x_nci - SPI_official_x, 1)]
  summary_rows[[grp]] <- sm
  print(sm)
  rm(aoh, rng); gc()
}
SUM <- rbindlist(summary_rows)
sf_ <- file.path(OUT_DIR, "SPI_summary.csv")          # keep the rows of groups not run this time
if (file.exists(sf_)) { old <- fread(sf_); SUM <- rbindlist(list(old[!group %in% GROUPS], SUM), use.names = TRUE, fill = TRUE) }
fwrite(SUM, sf_)
say("DONE. Files in %s", OUT_DIR)
