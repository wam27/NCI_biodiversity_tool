# =============================================================================
# fig_01_ranges.R  —  report figures from the IUCN RANGE pipeline
# Inputs : master_mammal_ranges_iucn.parquet, mam_spp_slim.parquet,
#          mammal_assessment_gap_species.csv, mammal_taxonomy_reconciliation.csv
# Outputs: Outputs/Figures/Mammals/A1..A10 (.png and .pdf)
# =============================================================================
# Run:  source("fig_00_setup.R"); source("fig_01_ranges.R")
# Every block is independent - if one fails, comment it out and keep going.
# =============================================================================

if (!exists("save_fig")) source("fig_00_setup.R")

met <- as_tibble(read_parquet(P$rng_parquet))
spp <- as_tibble(read_parquet(P$spp_slim))

pa <- met |> filter(layer == "pa")
cat(sprintf("Loaded %d protected areas, %d species.\n", nrow(pa), nrow(spp)))

# The 674 species actually predicted in the PA network - not all 5,881 in spp.
pa_spp_names <- unique(trimws(unlist(strsplit(
  paste(pa$spp_list, collapse = "; "), ";\\s*"))))
pa_spp_names <- pa_spp_names[nchar(pa_spp_names) > 0]
net <- spp |> filter(sci_name %in% pa_spp_names)
cat(sprintf("Species predicted in the PA network: %d\n", nrow(net)))

CAT_LEVELS <- c("CR","EN","VU","NT","LC","DD","NE")
net <- net |> mutate(category = factor(category, levels = CAT_LEVELS))


# -----------------------------------------------------------------------------
# A1. Top 25 protected areas by predicted richness, threatened species overlaid
# -----------------------------------------------------------------------------
d <- pa |> arrange(desc(richness)) |> head(25) |>
  mutate(norm_name = factor(wrapname(norm_name), levels = rev(wrapname(norm_name))))

pA1 <- ggplot(d, aes(y = norm_name)) +
  geom_col(aes(x = richness), fill = "grey82", width = 0.75) +
  geom_col(aes(x = n_threatened), fill = "#D81E05", width = 0.45) +
  geom_text(aes(x = richness, label = richness), hjust = -0.25,
            size = 3, colour = "grey35") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.10))) +
  labs(title = "Predicted mammal richness in NCI protected areas",
       subtitle = "Grey = all species whose IUCN range overlaps the area; red = threatened (CR, EN, VU)",
       x = "Species", y = NULL,
       caption = "Source: IUCN Red List range polygons. Range maps predict presence; they do not document it (see Figure B1).")

save_fig(pA1, "A1_top25_richness", w = 9.5, h = 8)


# -----------------------------------------------------------------------------
# A2. Red List composition of the network fauna, by order
# -----------------------------------------------------------------------------
d <- net |> filter(!is.na(order)) |> count(order, category) |>
  group_by(order) |> mutate(tot = sum(n)) |> ungroup() |>
  filter(tot >= 5) |>
  mutate(order = factor(order, levels = unique(order[order(tot)])))

pA2 <- ggplot(d, aes(n, order, fill = category)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = PAL_IUCN, drop = FALSE, name = "Red List category") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.02))) +
  labs(title = sprintf("Conservation status of the %d mammal species predicted in NCI protected areas",
                       nrow(net)),
       subtitle = "Orders with at least five species. Colours are the official IUCN Red List palette.",
       x = "Species", y = NULL,
       caption = "NE = not evaluated; DD = Data Deficient. Rodents and bats dominate both the fauna and the uncertainty.")

save_fig(pA2, "A2_redlist_by_order", w = 9, h = 6)


# -----------------------------------------------------------------------------
# A3. Richness vs threatened species, all areas, by country
# -----------------------------------------------------------------------------
pA3 <- ggplot(pa, aes(richness, n_threatened, colour = pais)) +
  geom_abline(slope = 0.30, intercept = 0, linetype = 3, colour = "grey60") +
  geom_point(alpha = 0.85, size = 2.4) +
  scale_colour_manual(values = PAL_COUNTRY, name = NULL) +
  labs(title = "Threatened species scale with total richness, but not evenly",
       subtitle = "Each point is one NCI protected area. Dotted line = 30% of richness threatened.",
       x = "Predicted species richness", y = "Threatened species (CR, EN, VU)",
       caption = "Areas above the line hold a disproportionate share of threatened mammals for their size of fauna.")

save_fig(pA3, "A3_richness_vs_threatened", w = 8, h = 6)


# -----------------------------------------------------------------------------
# A4. WEGE vs richness  —  irreplaceability is NOT the same as richness
# -----------------------------------------------------------------------------
# This is the figure that justifies protecting a species-poor site. WEGE weights
# each species by how much of its global range the area holds and by its Red
# List category, so a small area holding the only population of a restricted
# endemic outranks a large, species-rich, but wholly replaceable one.
if ("wege" %in% names(pa)) {
  lab <- pa |> filter(wege >= quantile(wege, 0.97, na.rm = TRUE) |
                      richness >= quantile(richness, 0.97, na.rm = TRUE))

  pA4 <- ggplot(pa, aes(richness, wege)) +
    geom_point(aes(colour = pais), alpha = 0.85, size = 2.4) +
    ggrepel::geom_text_repel(data = lab, aes(label = str_trunc(norm_name, 34)),
                             size = 3, colour = "grey20", min.segment.length = 0,
                             box.padding = 0.5, max.overlaps = 20) +
    scale_colour_manual(values = PAL_COUNTRY, name = NULL) +
    labs(title = "Irreplaceability and richness are different questions",
         subtitle = "WEGE weights each species by the share of its global range the area holds and by its Red List category",
         x = "Predicted species richness", y = "WEGE score (irreplaceability)",
         caption = "A species-poor area high on the vertical axis is holding range that exists nowhere else. Requires ggrepel.")

  save_fig(pA4, "A4_wege_vs_richness", w = 9, h = 6.5)
} else cat("  [skip] A4: no 'wege' column in the metrics table.\n")


# -----------------------------------------------------------------------------
# A5a. Taxonomic inflation: IUCN vs MDD richness, per area
# -----------------------------------------------------------------------------
if (all(c("richness_mdd","pct_delta") %in% names(pa))) {
  pA5a <- ggplot(pa, aes(richness, richness_mdd, colour = pais)) +
    geom_abline(slope = 1, intercept = 0, colour = "grey45", linewidth = 0.6) +
    geom_point(alpha = 0.85, size = 2.4) +
    scale_colour_manual(values = PAL_COUNTRY, name = NULL) +
    coord_equal() +
    labs(title = "How many mammals an area holds depends on which taxonomy you use",
         subtitle = "IUCN Red List species count vs Mammal Diversity Database v2.3, same areas, same polygons",
         x = "Species (IUCN taxonomy)", y = "Species (MDD v2.3)",
         caption = "Every point above the 1:1 line is an area where current taxonomy recognises more species than the Red List assesses.")

  save_fig(pA5a, "A5a_iucn_vs_mdd_richness", w = 7.5, h = 7)

  # A5b. Where the extra species come from - by family.
  # Uses the crosswalk: MDD names with no IUCN counterpart are the inflation.
  if (file.exists(P$xwalk)) {
    xw <- read.csv(P$xwalk, stringsAsFactors = FALSE)
    d <- xw |> filter(match_type == "mdd_only", !is.na(family), family != "") |>
      count(family, sort = TRUE) |> head(15) |>
      mutate(family = factor(family, levels = rev(family)))

    pA5b <- ggplot(d, aes(n, family)) +
      geom_col(fill = "#7E5A9B", width = 0.72) +
      geom_text(aes(label = n), hjust = -0.3, size = 3, colour = "grey35") +
      scale_x_continuous(expand = expansion(mult = c(0, 0.10))) +
      labs(title = "Taxonomic inflation is concentrated in a few families",
           subtitle = "MDD v2.3 species with no counterpart in the IUCN Red List, by family",
           x = "Species recognised by MDD but not assessed by IUCN", y = NULL,
           caption = "These are mostly recent splits in rodents, bats and opossums - the groups that also dominate the survey gap.")

    save_fig(pA5b, "A5b_inflation_by_family", w = 8.5, h = 6)
  }
} else cat("  [skip] A5: no MDD columns in the metrics table.\n")


# -----------------------------------------------------------------------------
# A6. Dominant threat across the network
# -----------------------------------------------------------------------------
if ("dominant_threat" %in% names(pa)) {
  d <- pa |> filter(!is.na(dominant_threat)) |> count(dominant_threat, sort = TRUE) |>
    mutate(dominant_threat = str_to_sentence(str_replace_all(dominant_threat, "_", " ")),
           dominant_threat = factor(dominant_threat, levels = rev(dominant_threat)))

  pA6 <- ggplot(d, aes(n, dominant_threat)) +
    geom_col(fill = "#A4303F", width = 0.7) +
    geom_text(aes(label = n), hjust = -0.3, size = 3.2, colour = "grey35") +
    scale_x_continuous(expand = expansion(mult = c(0, 0.10))) +
    labs(title = "Agriculture is the leading threat in nearly every NCI protected area",
         subtitle = "Most frequently listed IUCN threat across the mammal species present in each area",
         x = "Protected areas where this is the leading threat", y = NULL,
         caption = "Counted from IUCN threat classifications of the species present, not from field observation of the area.")

  save_fig(pA6, "A6_dominant_threat", w = 8, h = 5)
}

# A6b. Threat profile as proportions - shows the shape of the pressure, not just the winner.
tcols <- grep("^n_threat_", names(pa), value = TRUE)
if (length(tcols) > 2) {
  d <- pa |> select(area_code, richness, all_of(tcols)) |>
    pivot_longer(all_of(tcols), names_to = "threat", values_to = "n") |>
    mutate(threat = str_to_sentence(str_replace_all(sub("^n_threat_", "", threat), "_", " "))) |>
    group_by(threat) |>
    summarise(median_pct = median(100 * n / pmax(richness, 1), na.rm = TRUE),
              .groups = "drop") |>
    arrange(desc(median_pct)) |>
    mutate(threat = factor(threat, levels = rev(threat)))

  pA6b <- ggplot(d, aes(median_pct, threat)) +
    geom_col(fill = "#3B7EA1", width = 0.7) +
    geom_text(aes(label = sprintf("%.0f%%", median_pct)), hjust = -0.25,
              size = 3.2, colour = "grey35") +
    scale_x_continuous(expand = expansion(mult = c(0, 0.12))) +
    labs(title = "What threatens mammals in NCI protected areas",
         subtitle = "Median share of the species present in an area that carry each IUCN threat",
         x = "Median % of species in an area affected", y = NULL,
         caption = "A species can carry several threats, so shares do not sum to 100%.")

  save_fig(pA6b, "A6b_threat_profile", w = 8, h = 5.5)
}


# -----------------------------------------------------------------------------
# A7. Conservation action already listed as NEEDED, per area
# -----------------------------------------------------------------------------
if ("n_needs_site_protect" %in% names(pa)) {
  d <- pa |> select(area_code, norm_name, richness,
                    site = n_needs_site_protect,
                    any_of(c(harvest = "n_needs_harvest_mgmt"))) |>
    pivot_longer(-c(area_code, norm_name, richness),
                 names_to = "action", values_to = "n") |>
    mutate(action = recode(action,
             site    = "Site / area protection",
             harvest = "Harvest management"))

  pA7 <- ggplot(d, aes(n, fill = action)) +
    geom_histogram(bins = 30, colour = "white", linewidth = 0.2) +
    facet_wrap(~action, ncol = 1, scales = "free_y") +
    scale_fill_manual(values = c("#1B7837", "#E2A03F"), guide = "none") +
    labs(title = "Conservation actions the Red List already lists as needed",
         subtitle = "Number of species per NCI protected area for which each action is a documented need",
         x = "Species per area", y = "Protected areas",
         caption = "Assessments with an empty action list count as FALSE, so these are FLOORS: phrase as 'listed as a need for at least N species here'.")

  save_fig(pA7, "A7_actions_needed", w = 8, h = 6)
}


# -----------------------------------------------------------------------------
# A8. The assessment gap - species of unknown status, by family
# -----------------------------------------------------------------------------
if (file.exists(P$gap_species)) {
  gs <- read.csv(P$gap_species, stringsAsFactors = FALSE)
  d <- gs |> count(family, gap_type) |>
    group_by(family) |> mutate(tot = sum(n)) |> ungroup() |>
    slice_max(tot, n = 30, with_ties = FALSE) |>
    mutate(family = factor(family, levels = unique(family[order(tot)])))

  pA8 <- ggplot(d, aes(n, family, fill = gap_type)) +
    geom_col(width = 0.72) +
    scale_fill_manual(values = c("Data Deficient" = "#D1D1C6",
                                 "Never assessed (MDD-only taxon)" = "#7E5A9B"),
                      name = NULL) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.02))) +
    labs(title = sprintf("%d mammal species in NCI areas have no usable conservation status",
                         nrow(gs)),
         subtitle = "Never assessed by IUCN, or assessed as Data Deficient",
         x = "Species", y = NULL,
         caption = "A Data Deficient listing means nobody has enough records - the same gap Figure B1 measures spatially.")

  save_fig(pA8, "A8_assessment_gap", w = 9, h = 7)
}


# -----------------------------------------------------------------------------
# A9. Endemism across the network
# -----------------------------------------------------------------------------
if ("n_endemic" %in% names(pa)) {
  d <- pa |> filter(n_endemic > 0) |> arrange(desc(n_endemic)) |> head(20) |>
    mutate(norm_name = factor(wrapname(norm_name), levels = rev(wrapname(norm_name))))

  pA9 <- ggplot(d, aes(n_endemic, norm_name, fill = pais)) +
    geom_col(width = 0.72) +
    geom_text(aes(label = n_endemic), hjust = -0.3, size = 3, colour = "grey35") +
    scale_fill_manual(values = PAL_COUNTRY, name = NULL) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.10))) +
    labs(title = "Where the single-country endemics are",
         subtitle = "Species whose entire IUCN range lies within one NCI country",
         x = "Endemic species", y = NULL,
         caption = "Endemism is taken from the IUCN assessment's own country list (Native + Extant), not from geometry.")

  save_fig(pA9, "A9_endemism_top20", w = 9, h = 7)
}


# -----------------------------------------------------------------------------
# A10. Global range size of the network fauna - the range-restriction story
# -----------------------------------------------------------------------------
d <- net |> filter(!is.na(range_area_km2), range_area_km2 > 0) |>
  mutate(grp = if_else(category %in% c("CR","EN","VU"), "Threatened", "Not threatened"))

pA10 <- ggplot(d, aes(range_area_km2, fill = grp)) +
  geom_histogram(bins = 40, colour = "white", linewidth = 0.2, position = "identity",
                 alpha = 0.8) +
  geom_vline(xintercept = 50000, linetype = 2, colour = "grey35") +
  annotate("text", x = 50000, y = Inf, label = "  50,000 km²", hjust = 0, vjust = 1.6,
           size = 3, colour = "grey35") +
  scale_x_log10(labels = label_number(scale_cut = cut_short_scale())) +
  scale_fill_manual(values = c(Threatened = "#D81E05", `Not threatened` = "grey72"),
                    name = NULL) +
  labs(title = "Most threatened mammals here are threatened because their range is small",
       subtitle = sprintf("Global IUCN range area of the %d species predicted in NCI protected areas", nrow(d)),
       x = "Global range area (km², log scale)", y = "Species",
       caption = "Species left of the dashed line are range-restricted by the common working definition.")

save_fig(pA10, "A10_range_size", w = 8.5, h = 5.5)


cat("\nBlock A complete. Figures in ", P$fig_dir, "\n", sep = "")
