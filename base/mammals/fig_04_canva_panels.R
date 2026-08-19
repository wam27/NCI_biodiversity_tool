# =============================================================================
# fig_04_canva_panels.R
# Panels for the two Canva infographic spreads, mirroring pages 3 and 4 of
# NCI Biodiversity Assessment Report No. 02 (birds).
#
#   PAGE A  "Potential Mammal Diversity"  — based on RANGES
#   PAGE B  "Documented Mammal Diversity" — based on OCCURRENCES
#
# Every panel is written with a TRANSPARENT background at 300 dpi so it drops
# straight onto the Canva layout over the existing coloured blocks.
# =============================================================================
# READ THIS BEFORE BUILDING PAGE B
#
# For birds the two pages are near-twins: 2,466 species predicted, 2,283
# confirmed - 93%. For mammals it is 674 predicted and 392 recorded - 58%, and
# 347 confirmed by both - 51.5%. Per area it is starker still: Pastaza is
# 895/863 for birds (96%) and 259/128 for mammals (49%).
#
# That gap is NOT a statement about mammal diversity. It is a statement about
# survey effort: 73 of 185 areas hold no mammal record at all, and only 1.58% of
# 1.65 M regional GBIF records fall inside an NCI reserve. Page B therefore
# carries one extra panel (B8, the survey gap) that the bird page did not need,
# so the smaller number is explained where the reader meets it.
# =============================================================================

if (!exists("save_fig")) source("fig_00_setup.R")
suppressPackageStartupMessages({ library(sf); library(ggplot2) })

# Panels go in their own folder - they are ingredients, not finished figures.
PAN <- file.path(P$fig_dir, "canva_panels")
dir.create(PAN, recursive = TRUE, showWarnings = FALSE)

save_pan <- function(plot, id, w = 6, h = 5, dpi = 300) {
  ggsave(file.path(PAN, paste0(id, ".png")), plot, width = w, height = h,
         dpi = dpi, bg = "transparent")
  cat(sprintf("  panel  %-32s %sx%s in\n", paste0(id, ".png"), w, h))
  invisible(NULL)
}

# Transparent, chrome-free theme for panels that sit on a coloured Canva block.
theme_pan <- function(base = 12) {
  theme_minimal(base_size = base) +
    theme(plot.background  = element_rect(fill = "transparent", colour = NA),
          panel.background = element_rect(fill = "transparent", colour = NA),
          legend.background = element_rect(fill = "transparent", colour = NA),
          legend.key = element_rect(fill = "transparent", colour = NA),
          panel.grid = element_blank(),
          plot.title = element_blank(),
          plot.margin = margin(2, 2, 2, 2))
}

# The bird pages use a warm-to-cool ramp running dark red (most species) to
# pale yellow-green (fewest). turbo, reversed, reproduces it closely.
ramp_rich   <- function(...) scale_fill_viridis_c(option = "turbo", direction = -1, ...)
# Threatened maps on the bird pages run white -> orange -> dark purple.
PAL_THREAT  <- c("#FDE7D9", "#F79256", "#C1436D", "#4A1942")


# =============================================================================
# 1. LOAD
# =============================================================================
met <- as_tibble(read_parquet(P$rng_parquet))
spp <- as_tibble(read_parquet(P$spp_slim))
pa  <- met |> filter(layer == "pa")

# --- occurrence side: rebuild per-area species lists from the record file ----
# master_mammal_occurrences.parquet carries counts but not composition, and the
# Canva page needs composition (categories, trends, countries, families).
recs <- fread(occf("occ_records_in_areas.csv.gz"))
recs_pa <- recs[layer == "pa" & !is.na(iucn_name)]

spp_key <- spp |>
  select(iucn_name = sci_name, family, order, category, iucn_group,
         population_trend, endemic, range_area_km2)

occ_pa <- as_tibble(recs_pa) |>
  distinct(area_code, iucn_name) |>
  left_join(spp_key, by = "iucn_name") |>
  left_join(pa |> select(area_code, norm_name, pais), by = "area_code")

occ_area <- occ_pa |>
  group_by(area_code, norm_name, pais) |>
  summarise(richness     = n_distinct(iucn_name),
            n_threatened = n_distinct(iucn_name[category %in% c("CR","EN","VU")]),
            n_endemic    = n_distinct(iucn_name[endemic %in% TRUE]),
            .groups = "drop")

cat(sprintf("\nRanges: %d areas | Occurrences: %d areas with records\n",
            nrow(pa), nrow(occ_area)))


# =============================================================================
# 2. HEADLINE NUMBERS  — type these into Canva by hand
# =============================================================================
pa_names <- unique(trimws(unlist(strsplit(paste(pa$spp_list, collapse = "; "), ";\\s*"))))
pa_names <- pa_names[nchar(pa_names) > 0]
net_rng  <- spp |> filter(sci_name %in% pa_names)
net_occ  <- spp |> filter(sci_name %in% unique(occ_pa$iucn_name))

headline <- function(d, label) {
  fam <- d |> count(family, sort = TRUE) |> filter(!is.na(family)) |> head(2)
  cat(sprintf("\n--- %s ---\n", label))
  cat(sprintf("  species  : %s\n", format(nrow(d), big.mark = ",")))
  cat(sprintf("  families : %d\n", n_distinct(d$family, na.rm = TRUE)))
  for (i in seq_len(nrow(fam)))
    cat(sprintf("  %-18s %d spp\n", fam$family[i], fam$n[i]))
  cat(sprintf("  threatened: %d | endemic: %d\n",
              sum(d$category %in% c("CR","EN","VU")), sum(d$endemic %in% TRUE)))
}
cat("\n=========== HEADLINE NUMBERS FOR THE CANVA PAGES ===========")
headline(net_rng, "PAGE A  Potential (ranges)")
headline(net_occ, "PAGE B  Documented (occurrences)")
cat(sprintf("\n  Confirmed by BOTH range and record: %d (%.1f%% of predicted)\n",
            length(intersect(net_rng$sci_name, net_occ$sci_name)),
            100 * length(intersect(net_rng$sci_name, net_occ$sci_name)) / nrow(net_rng)))
cat("===========================================================\n")


# =============================================================================
# 3. PANEL BUILDERS  (one function per panel type, called twice)
# =============================================================================

# --- 3.1 Top-20 areas, ranked horizontal bars -------------------------------
panel_top20 <- function(d, id, n = 20) {
  dd <- d |> arrange(desc(richness)) |> head(n) |>
    mutate(lab = str_trunc(norm_name, 32),
           lab = factor(lab, levels = rev(lab)))
  p <- ggplot(dd, aes(richness, lab, fill = richness)) +
    geom_col(width = 0.78) +
    geom_text(aes(label = richness), hjust = -0.25, size = 3.4, colour = "grey25") +
    ramp_rich(guide = "none") +
    scale_x_continuous(expand = expansion(mult = c(0, 0.14))) +
    theme_pan() +
    theme(axis.text.y = element_text(size = 9.5, colour = "grey15"),
          axis.text.x = element_blank(), axis.title = element_blank())
  save_pan(p, id, w = 6.2, h = 6.4)
}

# --- 3.2 Species per country, vertical bars ---------------------------------
panel_country <- function(d, id) {
  dd <- d |> filter(!is.na(pais)) |> arrange(desc(n)) |>
    mutate(pais = factor(pais, levels = pais))
  p <- ggplot(dd, aes(pais, n)) +
    geom_col(fill = "grey78", width = 0.62) +
    geom_text(aes(label = format(n, big.mark = ",")), vjust = -0.6,
              size = 3.6, colour = "grey20") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.16))) +
    theme_pan() +
    theme(axis.text.x = element_text(size = 10, colour = "grey15"),
          axis.text.y = element_blank(), axis.title = element_blank())
  save_pan(p, id, w = 4.6, h = 3.4)
}

# --- 3.3 Red List donut ------------------------------------------------------
panel_donut <- function(d, id) {
  dd <- d |> filter(!is.na(category)) |> count(category) |>
    mutate(pct = 100 * n / sum(n),
           category = factor(category, levels = c("CR","EN","VU","NT","LC","DD","NE"))) |>
    arrange(category)
  p <- ggplot(dd, aes(x = 2, y = n, fill = category)) +
    geom_col(width = 1, colour = "white", linewidth = 0.6) +
    coord_polar(theta = "y") + xlim(0.4, 2.5) +
    scale_fill_manual(values = PAL_IUCN, drop = FALSE, name = NULL) +
    theme_pan() +
    theme(axis.text = element_blank(), axis.title = element_blank(),
          legend.position = "right", legend.text = element_text(size = 9))
  save_pan(p, id, w = 5, h = 4)
  cat("     percentages: ",
      paste(sprintf("%s %.1f%%", dd$category, dd$pct), collapse = " | "), "\n")
}

# --- 3.4 Population trends, proportional circles ----------------------------
panel_trends <- function(d, id) {
  dd <- d |> mutate(tr = case_when(
        population_trend %in% c("Decreasing","Increasing","Stable") ~ population_trend,
        TRUE ~ "Unknown")) |>
    count(tr) |> mutate(pct = 100 * n / sum(n)) |>
    arrange(desc(pct)) |> mutate(x = cumsum(sqrt(pct)) - sqrt(pct)/2)
  p <- ggplot(dd, aes(x, 0, size = pct, fill = tr)) +
    geom_point(shape = 21, colour = "white", stroke = 1) +
    geom_text(aes(label = sprintf("%.0f%%", pct)), size = 3.6, colour = "grey15") +
    geom_text(aes(label = tr, y = -0.85), size = 3.2, colour = "grey35") +
    scale_size_area(max_size = 34, guide = "none") +
    scale_fill_manual(values = c(Decreasing = "#BDB2C4", Stable = "#4A3B52",
                                 Increasing = "#7E5A9B", Unknown = "#D8D2DB"),
                      guide = "none") +
    ylim(-1.4, 1.1) + theme_pan() +
    theme(axis.text = element_blank(), axis.title = element_blank())
  save_pan(p, id, w = 5.2, h = 2.8)
  cat("     trends: ", paste(sprintf("%s %.1f%%", dd$tr, dd$pct), collapse = " | "), "\n")
}

# --- 3.5 Top areas by threatened richness -----------------------------------
panel_threatbars <- function(d, id, n = 8) {
  dd <- d |> arrange(desc(n_threatened)) |> head(n) |>
    mutate(lab = str_trunc(norm_name, 30), lab = factor(lab, levels = rev(lab)))
  p <- ggplot(dd, aes(n_threatened, lab, fill = n_threatened)) +
    geom_col(width = 0.72) +
    geom_text(aes(label = n_threatened), hjust = -0.35, size = 3.4, colour = "grey25") +
    scale_fill_gradientn(colours = PAL_THREAT, guide = "none") +
    scale_x_continuous(expand = expansion(mult = c(0, 0.16))) +
    theme_pan() +
    theme(axis.text.y = element_text(size = 9, colour = "grey15"),
          axis.text.x = element_blank(), axis.title = element_blank())
  save_pan(p, id, w = 5.2, h = 3.2)
}


# =============================================================================
# 4. MAPS
# =============================================================================
# The bird pages show tiny reserves on a grey country basemap. At that scale a
# 30 km2 polygon is invisible, so we draw a CENTROID BUBBLE as well: the polygon
# carries the true shape, the bubble makes small areas readable.
make_map <- function(d, value_col, id, ramp = "rich") {
  if (!file.exists(P$gpkg_pa) || !file.exists(P$gpkg_ctry)) {
    cat("  [skip] map ", id, ": gpkg not found\n"); return(invisible(NULL))
  }
  ctry <- st_make_valid(st_read(P$gpkg_ctry, quiet = TRUE))
  pol  <- st_make_valid(st_read(P$gpkg_pa,   quiet = TRUE))
  idc  <- intersect(c("area_code","AREA_CODE","id","ID"), names(pol))[1]
  pol$area_code <- as.character(pol[[idc]])

  pol <- pol |> left_join(d |> select(area_code, val = all_of(value_col)),
                          by = "area_code") |> filter(!is.na(val))
  cent <- st_centroid(st_geometry(pol))
  cd   <- cbind(st_coordinates(cent), val = pol$val) |> as.data.frame()

  sc <- if (ramp == "rich")
    scale_colour_viridis_c(option = "turbo", direction = -1, name = "Number of\nspecies")
  else
    scale_colour_gradientn(colours = PAL_THREAT, name = "Threatened\nspecies")

  p <- ggplot() +
    geom_sf(data = ctry, fill = "grey88", colour = "white", linewidth = 0.3) +
    geom_point(data = cd, aes(X, Y, colour = val, size = val), alpha = 0.9) +
    sc + scale_size_continuous(range = c(1.2, 6), guide = "none") +
    coord_sf(expand = FALSE) +
    theme_pan() +
    theme(axis.text = element_blank(), axis.title = element_blank(),
          legend.position = "right", legend.title = element_text(size = 9),
          legend.text = element_text(size = 8))
  save_pan(p, id, w = 6, h = 7)
}


# =============================================================================
# 5. BUILD PAGE A  (ranges) AND PAGE B  (occurrences)
# =============================================================================
cat("\n--- PAGE A panels (ranges) ---\n")
panel_top20(pa, "A_top20_areas")

# NOTE the bird page footnote: "*Species in NCI areas for each country". So the
# country bars count species inside NCI AREAS per country, NOT whole-country
# richness. Take them from the pa layer grouped by pais, not from the country
# layer - the country layer would give a much larger and differently-defined
# number, and the two pages would stop being comparable.
ctry_rng <- pa |> filter(!is.na(pais)) |>
  transmute(pais, spp_list) |>
  mutate(s = strsplit(as.character(spp_list), ";\\s*")) |>
  tidyr::unnest(s) |> mutate(s = trimws(s)) |> filter(nchar(s) > 0) |>
  group_by(pais) |> summarise(n = n_distinct(s), .groups = "drop")
panel_country(ctry_rng, "A_species_per_country")
panel_donut(net_rng,  "A_redlist_donut")
panel_trends(net_rng, "A_population_trends")
panel_threatbars(pa,  "A_top_threatened_bars")
make_map(pa, "richness",     "A_map_richness",   ramp = "rich")
make_map(pa, "n_threatened", "A_map_threatened", ramp = "threat")

cat("\n--- PAGE B panels (occurrences) ---\n")
panel_top20(occ_area, "B_top20_areas")
ctry_occ <- occ_pa |> filter(!is.na(pais)) |>
  group_by(pais) |> summarise(n = n_distinct(iucn_name), .groups = "drop")
panel_country(ctry_occ, "B_species_per_country")
panel_donut(net_occ,  "B_redlist_donut")
panel_trends(net_occ, "B_population_trends")
panel_threatbars(occ_area, "B_top_threatened_bars")
make_map(occ_area, "richness",     "B_map_richness",   ramp = "rich")
make_map(occ_area, "n_threatened", "B_map_threatened", ramp = "threat")


# =============================================================================
# 6. PANEL B8 — THE SURVEY GAP  (page B only; birds did not need this)
# =============================================================================
# Put this on page B, next to the species count. It is the reason the number is
# smaller than page A, and a reader who meets the two figures without it will
# draw the wrong conclusion.
gapf <- occf("occ_survey_gap_by_guild.csv")
if (file.exists(gapf)) {
  g <- fread(gapf) |> as_tibble() |>
    pivot_longer(-c(guild, pct_adequate), names_to = "adequacy", values_to = "n") |>
    mutate(guild = factor(GUILD_LAB[guild], levels = rev(GUILD_LAB[GUILD_ORDER])),
           adequacy = factor(adequacy, levels = rev(names(PAL_ADQ))))

  pB8 <- ggplot(g, aes(n, guild, fill = adequacy)) +
    geom_col(width = 0.74) +
    scale_fill_manual(values = PAL_ADQ, name = NULL,
                      labels = c(no_records = "No records", insufficient = "Insufficient",
                                 `degenerate estimate` = "Degenerate", partial = "Partial",
                                 adequate = "Adequate"),
                      breaks = names(PAL_ADQ)) +
    scale_x_continuous(expand = c(0, 0)) +
    theme_pan() +
    theme(axis.text.y = element_text(size = 10, colour = "grey15"),
          axis.text.x = element_text(size = 8.5, colour = "grey40"),
          axis.title = element_blank(),
          legend.position = "bottom", legend.text = element_text(size = 8.5))
  save_pan(pB8, "B_survey_gap", w = 6.4, h = 3.6)
  cat("     >> B_survey_gap is the panel that explains why page B is smaller than page A.\n")
}

cat("\nPanels written to ", PAN, "\n", sep = "")
cat("Headline numbers are printed above - type those into Canva by hand.\n")
