# ═══════════════════════════════════════════════════════════════════════════════
# REPORT VERIFICATION SCRIPT
# Run after all pipeline fixes are applied and SPP_LEVEL rebuilt
# ═══════════════════════════════════════════════════════════════════════════════

country_code_map <- c(CO = "Colombia", EC = "Ecuador", PE = "Peru",
                      BO = "Bolivia",  MX = "Mexico")

# ═══════════════════════════════════════════════════════════════════════════════
# TABLE 1 — Layer-level summary
# ═══════════════════════════════════════════════════════════════════════════════
check_layer <- function(lid) {
  r <- SPP_LEVEL_RANGE[[lid]]
  o <- SPP_LEVEL_OCC[[lid]]
  
  # Endemic counts via home-country attribution (matches Table 2 logic)
  t2r <- build_country_table_final(metrics, spp_slim, layer_id = lid, endemic_col = "endemic")
  t2o <- build_country_table_final(occ_metrics, occ_spp_slim, layer_id = lid, endemic_col = "is_endemic_ebird")
  
  tibble::tibble(
    layer            = lid,
    spp_range        = dplyr::n_distinct(r$sci_name),
    spp_occ          = dplyr::n_distinct(o$sci_name),
    threat_range     = dplyr::n_distinct(r$sci_name[r$iucn %in% c("CR","EN","VU")]),
    threat_occ       = dplyr::n_distinct(o$sci_name[o$iucn %in% c("CR","EN","VU")]),
    endemic_range    = sum(t2r$endemic),
    endemic_occ      = sum(t2o$endemic)
  )
}

table1 <- purrr::map_dfr(c("pa", "programs", "potenciales", "country"), check_layer)
print(table1, width = Inf)
table1 <- purrr::map_dfr(c("pa", "programs", "potenciales", "country"), check_layer)
cat("═══ TABLE 1 ═══\n")
print(table1, width = Inf)


# ═══════════════════════════════════════════════════════════════════════════════
# TABLE 2 — Per-country breakdown for NCI PAs
# ═══════════════════════════════════════════════════════════════════════════════
# Handles both data sources:
#   - spp_slim (ranges): has 'countries' column with ISO codes (CO, PE, etc.)
#   - occ_spp_slim (occ): has 'endemic_countries' with full names (Colombia, Peru)
# Endemics attributed to HOME country, not the PA's country.
# ─────────────────────────────────────────────────────────────────────────────
build_country_table_final <- function(metrics_dt, spp_slim_df, layer_id = "pa",
                                      endemic_col = "endemic") {
  country_rows <- metrics_dt[layer == layer_id]
  
  # Expand spp_list per PA country
  country_spp <- country_rows |>
    as.data.frame() |>
    dplyr::select(pais, spp_list) |>
    dplyr::mutate(sci_name = strsplit(spp_list, "; ")) |>
    tidyr::unnest(sci_name) |>
    dplyr::select(pais, sci_name) |>
    dplyr::distinct() |>
    dplyr::left_join(
      spp_slim_df |> dplyr::select(sci_name, iucn = category,
                                   endemic_flag = !!rlang::sym(endemic_col),
                                   is_boreal),
      by = "sci_name"
    )
  
  # Species/threat/boreal grouped by PA country
  main <- country_spp |>
    dplyr::group_by(pais) |>
    dplyr::summarise(
      spp    = dplyr::n_distinct(sci_name),
      threat = dplyr::n_distinct(sci_name[iucn %in% c("CR","EN","VU")]),
      boreal = dplyr::n_distinct(sci_name[!is.na(is_boreal) & is_boreal]),
      .groups = "drop"
    )
  
  # Endemics attributed to HOME country
  spp_in_layer <- unique(country_spp$sci_name)
  
  if ("countries" %in% names(spp_slim_df)) {
    # Ranges path: ISO codes → map to full names
    endemic_home <- spp_slim_df |>
      dplyr::filter(!!rlang::sym(endemic_col) == TRUE,
                    sci_name %in% spp_in_layer) |>
      dplyr::mutate(home = country_code_map[countries]) |>
      dplyr::filter(!is.na(home))
  } else if ("endemic_countries" %in% names(spp_slim_df)) {
    # Occurrences path: endemic_countries already has full names
    endemic_home <- spp_slim_df |>
      dplyr::filter(!!rlang::sym(endemic_col) == TRUE,
                    sci_name %in% spp_in_layer) |>
      dplyr::mutate(home = endemic_countries) |>
      dplyr::filter(!is.na(home) & home != "")
  } else {
    endemic_home <- tibble::tibble(home = character(), sci_name = character())
  }
  
  endemic_counts <- endemic_home |>
    dplyr::group_by(pais = home) |>
    dplyr::summarise(endemic = dplyr::n_distinct(sci_name), .groups = "drop")
  
  main |>
    dplyr::left_join(endemic_counts, by = "pais") |>
    dplyr::mutate(endemic = tidyr::replace_na(endemic, 0L)) |>
    dplyr::left_join(
      country_rows |> as.data.frame() |> dplyr::count(pais, name = "n_areas"),
      by = "pais"
    ) |>
    dplyr::arrange(desc(spp))
}

# Ranges
cat("\n═══ TABLE 2 — RANGES ═══\n")
t2r <- build_country_table_final(metrics, spp_slim, endemic_col = "endemic")
print(t2r)
cat("Endemic sum (R):", sum(t2r$endemic), "\n")

# Occurrences
cat("\n═══ TABLE 2 — OCCURRENCES ═══\n")
t2o <- build_country_table_final(occ_metrics, occ_spp_slim, endemic_col = "is_endemic_ebird")
print(t2o)
cat("Endemic sum (O):", sum(t2o$endemic), "\n")


# ═══════════════════════════════════════════════════════════════════════════════
# SECTION 3 — Migration counts (NCI PAs)
# ═══════════════════════════════════════════════════════════════════════════════
r_pa <- SPP_LEVEL_RANGE$pa
o_pa <- SPP_LEVEL_OCC$pa

cat("\n═══ MIGRATION (NCI PAs) ═══\n")
cat("Full migrants (R):",        dplyr::n_distinct(r_pa$sci_name[r_pa$migration == "Full Migrant"]), "\n")
cat("Full migrants (O):",        dplyr::n_distinct(o_pa$sci_name[o_pa$migration == "Full Migrant"]), "\n")
cat("Altitudinal migrants (R):", dplyr::n_distinct(r_pa$sci_name[r_pa$migration == "Altitudinal Migrant"]), "\n")
cat("Nomadic (R):",              dplyr::n_distinct(r_pa$sci_name[r_pa$migration == "Nomadic"]), "\n")
cat("Boreal migrants (R):",     dplyr::n_distinct(r_pa$sci_name[!is.na(r_pa$is_boreal) & r_pa$is_boreal]), "\n")
cat("Boreal migrants (O):",     dplyr::n_distinct(o_pa$sci_name[!is.na(o_pa$is_boreal) & o_pa$is_boreal]), "\n")
cat("Total species (R):",       dplyr::n_distinct(r_pa$sci_name), "\n")


# ═══════════════════════════════════════════════════════════════════════════════
# CONSISTENCY CHECKS
# ═══════════════════════════════════════════════════════════════════════════════
cat("\n═══ CONSISTENCY CHECKS ═══\n")

# Table 1 PA endemic should be close to Table 2 endemic sum
# Small gap = species endemic to non-NCI countries whose ranges enter NCI PAs
t1_endemic_r <- table1$endemic_range[table1$layer == "pa"]
t1_endemic_o <- table1$endemic_occ[table1$layer == "pa"]
cat("Table 1 PA endemic (R):", t1_endemic_r, "| Table 2 sum (R):", sum(t2r$endemic), "\n")
cat("Table 1 PA endemic (O):", t1_endemic_o, "| Table 2 sum (O):", sum(t2o$endemic), "\n")

# Check non-NCI country endemics still in data
non_nci <- spp_slim |>
  dplyr::filter(endemic == TRUE, !countries %in% c("CO","EC","PE","BO","MX"))
cat("Non-NCI country endemics remaining:", nrow(non_nci),
    "(should be 0 after filter)\n")









#page6

r_pa <- SPP_LEVEL_RANGE$pa
o_pa <- SPP_LEVEL_OCC$pa

# ═══ TABLE 3 — Migration ═══
cat("═══ TABLE 3 ═══\n")
cat("Resident (R):",    dplyr::n_distinct(r_pa$sci_name[r_pa$migration == "Resident"]), "\n")
cat("Resident (O):",    dplyr::n_distinct(o_pa$sci_name[o_pa$migration == "Resident"]), "\n")
cat("Altitudinal (O):", dplyr::n_distinct(o_pa$sci_name[o_pa$migration == "Altitudinal Migrant"]), "\n")
cat("Nomadic (O):",     dplyr::n_distinct(o_pa$sci_name[o_pa$migration == "Nomadic"]), "\n")

# Mexico boreal: country-wide and top PA
cat("\n═══ MEXICO BOREAL ═══\n")
r_mx <- SPP_LEVEL_RANGE$country
cat("Mexico boreal (country-wide):", 
    dplyr::n_distinct(r_mx$sci_name[!is.na(r_mx$is_boreal) & r_mx$is_boreal]), "\n")

# Sierra de Tacuichamona boreal count
metrics |>
  as.data.frame() |>
  dplyr::filter(layer == "pa", grepl("Tacuichamona", norm_name)) |>
  dplyr::select(norm_name, n_boreal)

# Top 5 PAs by boreal count
metrics |>
  as.data.frame() |>
  dplyr::filter(layer == "pa") |>
  dplyr::arrange(desc(n_boreal)) |>
  dplyr::select(norm_name, pais, n_boreal) |>
  head(5)

# ═══ TABLE 4 — IUCN breakdown ═══
cat("\n═══ TABLE 4 ═══\n")
cat("CR (R):", dplyr::n_distinct(r_pa$sci_name[r_pa$iucn == "CR"]), "\n")
cat("EN (R):", dplyr::n_distinct(r_pa$sci_name[r_pa$iucn == "EN"]), "\n")
cat("VU (R):", dplyr::n_distinct(r_pa$sci_name[r_pa$iucn == "VU"]), "\n")
cat("NT (R):", dplyr::n_distinct(r_pa$sci_name[r_pa$iucn == "NT"]), "\n")
cat("LC (R):", dplyr::n_distinct(r_pa$sci_name[r_pa$iucn == "LC"]), "\n")
cat("DD (R):", dplyr::n_distinct(r_pa$sci_name[r_pa$iucn == "DD"]), "\n")

cat("CR (O):", dplyr::n_distinct(o_pa$sci_name[o_pa$iucn == "CR"]), "\n")
cat("EN (O):", dplyr::n_distinct(o_pa$sci_name[o_pa$iucn == "EN"]), "\n")
cat("VU (O):", dplyr::n_distinct(o_pa$sci_name[o_pa$iucn == "VU"]), "\n")
cat("NT (O):", dplyr::n_distinct(o_pa$sci_name[o_pa$iucn == "NT"]), "\n")
cat("LC (O):", dplyr::n_distinct(o_pa$sci_n))

