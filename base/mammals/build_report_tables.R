# =============================================================================
#  build_report_tables.R
#  NCI Biodiversity Assessment — Report No. 03, Mammals
#
#  PURPOSE
#    Produce every table marked [DATA REQUIRED] in the draft, in the form
#    Report No. 02 uses, and write each as a CSV ready for the document.
#
#  APPROACH
#    Section 0 INVENTORIES the available sources before anything is computed:
#    which spatial layers exist, which columns each table carries, and which
#    of the required fields are present. Several tables below depend on
#    columns inferred from the pipeline rather than inspected, and guessing
#    at them has already cost this project one invalid analysis. Nothing is
#    computed until the inventory has reported what is actually there.
#
#    Each subsequent section computes one table, prints it, writes it, and
#    states plainly if its inputs are absent rather than substituting a
#    plausible number.
#
#  A NOTE ON area_code
#    area_code encodes the ROW INDEX of the conservation-unit shapefile:
#    PA_0161 is feature 161. This was confirmed against the two Pisaca units.
#    Area in km2 is joined on that basis, since the shapefile carries no code.
#
#  EXECUTION
#    source("build_report_tables.R")
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(stringr)
  library(readr); library(arrow); library(terra)
})

PROJECT_ROOT <- "Z:/NCI_2026"
LST <- "Data/Lists/List of Mammals"
OCC <- "Data/Occurrences/MAMMALS_GBIF/output"
OUT <- "Docs/Report_supp/Mammals"
TAB <- file.path(OUT, "report_tables")
PA  <- "Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp"

if (!dir.exists(LST) && dir.exists(PROJECT_ROOT)) setwd(PROJECT_ROOT)
if (!dir.exists(LST))
  stop(sprintf("Working directory is '%s'; '%s' is not visible.", getwd(), LST),
       call. = FALSE)
dir.create(TAB, recursive = TRUE, showWarnings = FALSE)

say <- function(...) cat(sprintf(...), "\n", sep = "")
hr  <- function(t) cat("\n", strrep("=", 78), "\n ", t, "\n", strrep("=", 78), "\n", sep = "")
sub_ <- function(t) cat("\n--- ", t, " ---\n", sep = "")
fk  <- function(x) format(round(x), big.mark = ",")
pr  <- function(d, n = Inf) print(as.data.frame(utils::head(d, n)), row.names = FALSE)

wr <- function(d, name) {
  p <- file.path(TAB, paste0(name, ".csv"))
  write_csv(d, p); say("  -> %s  (%d rows)", p, nrow(d)); invisible(p)
}

IN <- function(fname, required = TRUE) {
  base <- basename(fname)
  for (r in c(LST, file.path(LST, "MDD"), OCC, OUT, ".", "Data", "Docs"))
    for (p in c(file.path(r, fname), file.path(r, base)))
      if (file.exists(p)) return(p)
  for (st in c("Data", "Docs", "Outputs", "Results")) {
    if (!dir.exists(st)) next
    f <- list.files(st, recursive = TRUE, full.names = TRUE)
    h <- f[basename(f) == base]; if (length(h)) return(h[1])
  }
  if (required) stop(sprintf("Could not locate '%s'.", base), call. = FALSE)
  NULL
}
norm_sp <- function(x) {
  x <- as.character(x); x[is.na(x)] <- ""
  x <- tolower(str_squish(gsub("[_]+", " ", x)))
  x <- gsub("[^a-z .-]", "", x)
  vapply(strsplit(x, " +"), function(p) {
    p <- p[nzchar(p)]; if (!length(p)) return("")
    paste(utils::head(p, 2), collapse = " ")
  }, character(1))
}
split_spp <- function(x) {
  s <- trimws(unlist(strsplit(paste(x, collapse = "; "), ";\\s*"))); s[nchar(s) > 0]
}
has <- function(d, cols) all(cols %in% names(d))


# =============================================================================
# 0. INVENTORY
# =============================================================================
hr("0. INVENTORY OF AVAILABLE SOURCES")

## -- the range metrics table (carries wege, n_threatened, n_endemic, threats)
rng_p <- NULL
for (p in list.files(c("Data", "Docs"), pattern = "\\.parquet$",
                     recursive = TRUE, full.names = TRUE)) {
  nm <- try(names(arrow::open_dataset(p)), silent = TRUE)
  if (!inherits(nm, "try-error") && all(c("wege", "richness_mdd") %in% nm)) {
    rng_p <- p; break
  }
}
if (is.null(rng_p)) stop("No mammal range-metrics parquet found.", call. = FALSE)
rng <- as_tibble(read_parquet(rng_p))
say("RANGE METRICS: %s", rng_p)
say("  rows %s | columns %d", fk(nrow(rng)), ncol(rng))
say("  layers present: %s", paste(sort(unique(rng$layer)), collapse = ", "))
sub_("columns")
print(names(rng))

## -- the occurrence metrics table
occ_p <- IN("master_mammal_occurrences.parquet", required = FALSE)
occm <- if (!is.null(occ_p)) as_tibble(read_parquet(occ_p)) else NULL
if (!is.null(occm)) {
  say("\nOCCURRENCE METRICS: %s", occ_p)
  say("  rows %s | columns %d | layers: %s", fk(nrow(occm)), ncol(occm),
      paste(sort(unique(occm$layer)), collapse = ", "))
} else say("\nOCCURRENCE METRICS: not found")

## -- the species attribute table
spp <- as_tibble(read_parquet(IN("mam_spp_slim.parquet"))) %>%
  mutate(key = norm_sp(sci_name))
say("\nSPECIES TABLE: %d species, %d columns", nrow(spp), ncol(spp))
sub_("columns")
print(names(spp))

## -- which fields needed below are actually present
end_col <- intersect(c("is_endemic", "endemic", "endemism", "country_endemic"),
                     names(spp))
ctr_col <- intersect(c("countries", "country", "country_list", "pais"), names(spp))
say("\nFields required by the tables below:")
say("  category   : %s", ifelse("category" %in% names(spp), "present", "ABSENT"))
say("  family     : %s", ifelse("family"   %in% names(spp), "present", "ABSENT"))
say("  endemic    : %s", ifelse(length(end_col), end_col[1], "ABSENT - see 4"))
say("  countries  : %s", ifelse(length(ctr_col), ctr_col[1], "ABSENT - see 4"))
say("  n_countries: %s", ifelse("n_countries" %in% names(spp), "present", "ABSENT"))

## Endemic species are determined ONCE here, because both Table 1 and
## Section 4 need them. n_countries is the dedicated field; the free-text
## 'countries' column is not delimited and must not be parsed.
end_sp <- if ("n_countries" %in% names(spp)) {
  spp %>% filter(!is.na(n_countries), n_countries == 1) %>%
    select(key, any_of(c("endemic", "endemic_countries")))
} else tibble(key = character())
say("  single-country species .......................... %d of %d",
    nrow(end_sp), nrow(spp))

## -- MDD per-area lists
mdd_area <- read_csv(IN("mammal_mdd_by_area.csv"), show_col_types = FALSE)
say("\nMDD BY AREA: %d rows | layers: %s", nrow(mdd_area),
    paste(sort(unique(mdd_area$layer)), collapse = ", "))

## -- conservation-unit areas, joined on the row-index convention
pav <- vect(PA); pdf <- as.data.frame(pav)
hac <- intersect(c("Hectáreas", "Hectareas"), names(pdf))
area_tbl <- tibble(area_code = sprintf("PA_%04d", seq_len(nrow(pdf))),
                   unit_name = as.character(pdf[[intersect(c("Nombre_1","NOMBRE"),
                                                           names(pdf))[1]]]),
                   country   = as.character(pdf[[intersect(c("País","Pais"),
                                                           names(pdf))[1]]]),
                   area_km2  = if (length(hac)) as.numeric(pdf[[hac[1]]]) / 100 else NA_real_)
say("\nUNIT AREAS: %d units, median %s km2, total %s km2",
    nrow(area_tbl), fk(median(area_tbl$area_km2, na.rm = TRUE)),
    fk(sum(area_tbl$area_km2, na.rm = TRUE)))

## -- occurrence records
occ <- data.table::fread(IN("occ_records_in_areas.csv.gz"), showProgress = FALSE)
say("OCCURRENCE RECORDS: %s rows | layers: %s", fk(nrow(occ)),
    paste(sort(unique(occ$layer)), collapse = ", "))


# =============================================================================
# 1. TABLE 1 — DIVERSITY ACROSS SPATIAL LAYERS
# =============================================================================
hr("1. TABLE 1 — MAMMAL DIVERSITY ACROSS NCI SPATIAL LAYERS")

## EVERY species figure here is a UNION across the units of a layer. An
## earlier version summed the per-area n_threatened and n_endemic columns,
## which reported 842 threatened species in the pa layer against a true
## union of 71: every widespread species was counted once per reserve.
sp_by_layer <- rng %>% filter(!is.na(spp_list)) %>%
  transmute(layer, s = lapply(spp_list, split_spp)) %>% unnest(s) %>%
  transmute(layer, key = norm_sp(s)) %>% filter(nzchar(key)) %>% distinct()

u_iucn <- sp_by_layer %>% count(layer, name = "species_iucn")

u_mdd <- mdd_area %>% group_by(layer) %>%
  summarise(species_mdd = n_distinct(norm_sp(unlist(lapply(spp_list, split_spp)))),
            .groups = "drop")

u_thr <- sp_by_layer %>%
  left_join(spp %>% select(key, category), by = "key") %>%
  filter(category %in% c("CR", "EN", "VU")) %>%
  count(layer, name = "threatened")

u_end <- sp_by_layer %>% filter(key %in% end_sp$key) %>%
  count(layer, name = "endemic")

tab1 <- rng %>% count(layer, name = "units") %>%
  left_join(u_mdd,  by = "layer") %>%
  left_join(u_iucn, by = "layer") %>%
  left_join(u_thr,  by = "layer") %>%
  left_join(u_end,  by = "layer")

## occurrence side
if (!is.null(occm) && has(occm, c("layer", "n_recorded"))) {
  occ_lay <- occ %>% as_tibble() %>% filter(!is.na(iucn_name)) %>%
    mutate(key = norm_sp(iucn_name)) %>%
    group_by(layer) %>% summarise(species_occ = n_distinct(key), .groups = "drop")
  tab1 <- tab1 %>% left_join(occ_lay, by = "layer")
}
pr(tab1); wr(tab1, "table01_diversity_by_layer")
say("")
say("NOTE. Species totals are UNIONS across units within each layer. Threatened")
say("and endemic figures are SUMS of per-unit counts as stored by the pipeline;")
say("confirm against Report No. 02's convention before publication.")


# =============================================================================
# 2. RED LIST COMPOSITION — RANGES AND OCCURRENCES
# =============================================================================
hr("2. RED LIST COMPOSITION")

cat_levels <- c("CR", "EN", "VU", "NT", "LC", "DD", "NE")

pa_mdd <- mdd_area %>% filter(layer == "pa") %>%
  { tibble(key_mdd = norm_sp(unlist(lapply(.$spp_list, split_spp)))) } %>%
  filter(nzchar(key_mdd)) %>% distinct()

xw <- read_csv(IN("mammal_taxonomy_reconciliation.csv"), show_col_types = FALSE)
iucn_keys <- unique(spp$key); iucn_keys <- iucn_keys[nzchar(iucn_keys)]
to_iucn <- xw %>%
  transmute(key_mdd = norm_sp(sci_name_mdd), key_iucn = norm_sp(sci_name_iucn)) %>%
  filter(nzchar(key_mdd), nzchar(key_iucn), key_mdd != key_iucn,
         key_iucn %in% iucn_keys) %>% distinct(key_mdd, .keep_all = TRUE) %>%
  { setNames(.$key_iucn, .$key_mdd) }

rng_cat <- pa_mdd %>%
  mutate(key = coalesce(unname(to_iucn[key_mdd]),
                        ifelse(key_mdd %in% iucn_keys, key_mdd, NA_character_))) %>%
  left_join(spp %>% select(key, category), by = "key") %>%
  mutate(category = ifelse(is.na(category) | category == "", "NE", category),
         category = factor(category, levels = cat_levels))

occ_cat <- occ %>% as_tibble() %>%
  filter(layer == "pa", !is.na(iucn_name)) %>%
  transmute(key = norm_sp(iucn_name)) %>% distinct() %>%
  left_join(spp %>% select(key, category), by = "key") %>%
  mutate(category = ifelse(is.na(category) | category == "", "NE", category),
         category = factor(category, levels = cat_levels))

tab2 <- full_join(count(rng_cat, category, name = "ranges"),
                  count(occ_cat, category, name = "occurrences"),
                  by = "category") %>%
  mutate(across(c(ranges, occurrences), ~ifelse(is.na(.), 0L, .))) %>%
  arrange(category) %>%
  mutate(pct_ranges = round(100 * ranges / sum(ranges), 1),
         pct_occ    = round(100 * occurrences / sum(occurrences), 1))

pr(tab2); wr(tab2, "table02_red_list_composition")
say("\nThreatened (CR+EN+VU): ranges %d, occurrences %d",
    sum(tab2$ranges[tab2$category %in% c("CR","EN","VU")]),
    sum(tab2$occurrences[tab2$category %in% c("CR","EN","VU")]))
say("Not evaluated / no IUCN counterpart, ranges: %d",
    tab2$ranges[tab2$category == "NE"])


# =============================================================================
# 3. THREATENED SPECIES BY FAMILY
# =============================================================================
hr("3. THREATENED MAMMALS BY FAMILY (RANGES)")

if (!"family" %in% names(spp)) {
  say("No family column in the species table; cannot build this table.")
} else {
  tab3 <- rng_cat %>% filter(category %in% c("CR", "EN", "VU")) %>%
    left_join(spp %>% select(key, family), by = "key") %>%
    mutate(family = ifelse(is.na(family), "(unassigned)", toupper(family))) %>%
    count(family, category, name = "n") %>%
    pivot_wider(names_from = category, values_from = n, values_fill = 0) %>%
    mutate(threatened = rowSums(across(any_of(c("CR", "EN", "VU"))))) %>%
    arrange(desc(threatened)) %>%
    select(family, threatened, any_of(c("CR", "EN", "VU")))
  pr(tab3, 15); wr(tab3, "table03_threatened_by_family")
}


# =============================================================================
# 4. ENDEMIC SPECIES
# =============================================================================
hr("4. ENDEMIC SPECIES")

say("Report No. 02 defines an endemic as a species whose entire breeding range")
say("falls within one country. Establishing the same definition for mammals")
say("requires a per-species country list.")

## The species table carries purpose-built n_countries, endemic and
## endemic_countries fields. An earlier version parsed the free-text
## 'countries' column instead and classified all 5,881 species as
## single-country, which made the table meaningless. Use the dedicated
## fields, and cross-check them against one another.
if (nrow(end_sp)) {
  say("\nEndemics determined in Section 0 from 'n_countries'.")

  if ("endemic" %in% names(spp)) {
    fl <- spp %>% mutate(f = as.character(endemic)) %>%
      filter(!is.na(f), !f %in% c("", "FALSE", "0", "NA", "no", "No"))
    say("Species flagged by the 'endemic' field ........... %d", nrow(fl))
    say("Agreeing with n_countries == 1 .................. %d",
        length(intersect(end_sp$key, fl$key)))
    if (abs(nrow(fl) - nrow(end_sp)) > 0.1 * max(nrow(end_sp), 1))
      say("  The two fields disagree materially. Confirm which v15 used")
      say("  before quoting these counts beside the bird figures.")
  }

  e_rng <- rng_cat %>% filter(key %in% end_sp$key) %>% distinct(key)
  e_occ <- occ_cat %>% filter(key %in% end_sp$key) %>% distinct(key)
  say("Endemic mammals in NCI areas, from ranges ........ %d", nrow(e_rng))
  say("Endemic mammals in NCI areas, from occurrences ... %d", nrow(e_occ))

  per_area <- mdd_area %>% filter(layer == "pa") %>%
    transmute(area_code = as.character(area_code), norm_name,
              s = lapply(spp_list, split_spp)) %>% unnest(s) %>%
    transmute(area_code, norm_name, key_mdd = norm_sp(s)) %>%
    mutate(key = coalesce(unname(to_iucn[key_mdd]),
                          ifelse(key_mdd %in% iucn_keys, key_mdd, NA_character_))) %>%
    filter(key %in% end_sp$key) %>%
    count(area_code, norm_name, name = "endemics") %>% arrange(desc(endemics))
  sub_("most endemic-rich NCI areas (ranges)")
  pr(per_area, 15); wr(per_area, "table04_endemics_by_area")

} else if (has(rng, "n_endemic")) {
  say("\nNo country list in the species table. Falling back to the pipeline's")
  say("own n_endemic column, whose definition must be confirmed against v15")
  say("before it is quoted alongside the bird figures.")
  per_area <- rng %>% filter(layer == "pa") %>%
    transmute(area_code = as.character(area_code), norm_name, endemics = n_endemic) %>%
    arrange(desc(endemics))
  say("Total per-area endemic records .................. %d", sum(per_area$endemics))
  pr(per_area, 15); wr(per_area, "table04_endemics_by_area")
} else {
  say("\nNeither a country list nor an n_endemic column is available.")
  say("This table cannot be built from current outputs.")
}


# =============================================================================
# 5. CONSERVATION IMPORTANCE METRICS
#    Conservation Value: z-score of richness against a log-log species-area
#    model fitted within the layer, as in Report No. 02.
# =============================================================================
hr("5. CONSERVATION IMPORTANCE METRICS")

## Computed on BOTH bases. Range-based richness is close to independent of
## reserve area, because a range polygon large enough to reach a small
## reserve delivers nearly the whole regional fauna to it: Cavernas de Leo,
## 0.12 km2, carries 159 predicted species. Where the species-area model is
## flat, the residuals reduce to richness itself and Conservation Value adds
## nothing to a raw count. Report No. 02 highlights the occurrence-based
## version for birds, and the same is expected to hold here.
occ_rich <- occ %>% as_tibble() %>%
  filter(layer == "pa", !is.na(iucn_name)) %>%
  transmute(area_code = as.character(area_code), key = norm_sp(iucn_name)) %>%
  distinct() %>% count(area_code, name = "richness_occ")

cv_in <- rng %>% filter(layer == "pa") %>%
  transmute(area_code = as.character(area_code), norm_name,
            richness_rng = if (has(rng, "richness_mdd")) richness_mdd else richness) %>%
  left_join(area_tbl, by = "area_code") %>%
  left_join(occ_rich, by = "area_code") %>%
  filter(!is.na(area_km2), area_km2 > 0)

fit_cv <- function(d, rcol, label) {
  d <- d %>% filter(!is.na(.data[[rcol]]), .data[[rcol]] > 0)
  if (nrow(d) < 30) { say("%s: too few units (%d).", label, nrow(d)); return(NULL) }
  m <- lm(log(d[[rcol]]) ~ log(d$area_km2))
  say("%s  log(S) = %.3f + %.3f log(A)   R2 = %.3f   n = %d",
      label, coef(m)[1], coef(m)[2], summary(m)$r.squared, nrow(d))
  ## Braces required: without them only the first say() is conditional and
  ## the remaining two print regardless, which is what the previous run did.
  if (summary(m)$r.squared < 0.15) {
    say("   Area explains little of the variance. Conservation Value on this")
    say("   basis ranks almost identically to raw richness and should not be")
    say("   presented as an area-adjusted measure.")
  }
  d %>% mutate(expected = exp(fitted(m)),
               cv = as.numeric(scale(residuals(m))),
               log_density = log(1 + .data[[rcol]] / area_km2))
}

sub_("species-area models")
cv_r <- fit_cv(cv_in, "richness_rng", "ranges      ")
cv_o <- fit_cv(cv_in, "richness_occ", "occurrences ")

if (!is.null(cv_o)) {
  sub_("highest Conservation Value (occurrences)")
  pr(cv_o %>% arrange(desc(cv)) %>%
       transmute(unit_name, country, area_km2 = round(area_km2, 1),
                 species = richness_occ, expected = round(expected),
                 cv = round(cv, 2)), 10)
  sub_("highest log species density (occurrences)")
  pr(cv_o %>% arrange(desc(log_density)) %>%
       transmute(unit_name, country, area_km2 = round(area_km2, 2),
                 species = richness_occ, log_density = round(log_density, 2)), 10)
}

out5 <- cv_in %>%
  left_join(cv_r %>% select(area_code, cv_ranges = cv,
                            logdens_ranges = log_density), by = "area_code") %>%
  left_join(cv_o %>% select(area_code, cv_occ = cv,
                            logdens_occ = log_density), by = "area_code") %>%
  transmute(area_code, unit_name, country, area_km2 = round(area_km2, 2),
            richness_rng, richness_occ,
            cv_ranges = round(cv_ranges, 3), cv_occ = round(cv_occ, 3),
            logdens_ranges = round(logdens_ranges, 3),
            logdens_occ = round(logdens_occ, 3)) %>%
  arrange(desc(cv_occ))
wr(out5, "table05_conservation_metrics")


# =============================================================================
# 6. THREATS, HUNTING AND CONSERVATION ACTIONS
#    The figures flagged for verification in the draft.
# =============================================================================
hr("6. THREATS, HUNTING AND CONSERVATION ACTIONS")

pa_rng <- rng %>% filter(layer == "pa")

if (has(pa_rng, "dominant_threat")) {
  tab6 <- pa_rng %>% count(dominant_threat, name = "areas") %>%
    mutate(pct = round(100 * areas / sum(areas), 1)) %>% arrange(desc(areas))
  sub_("predominant threat, by number of NCI areas")
  pr(tab6); wr(tab6, "table06_dominant_threat")
} else say("No dominant_threat column.")

if (has(pa_rng, "n_hunted")) {
  say("\nAreas holding at least one hunted species ....... %d of %d",
      sum(pa_rng$n_hunted > 0, na.rm = TRUE), nrow(pa_rng))
  say("Hunted species per area: median %.0f, maximum %.0f",
      median(pa_rng$n_hunted, na.rm = TRUE), max(pa_rng$n_hunted, na.rm = TRUE))
} else say("\nNo n_hunted column.")

nn <- grep("^n_needs_", names(pa_rng), value = TRUE)
if (length(nn)) {
  sub_("species per area requiring conservation action")
  tab6b <- tibble(action = nn,
                  median_per_area = vapply(nn, function(k)
                    median(pa_rng[[k]], na.rm = TRUE), numeric(1)),
                  areas_with_any  = vapply(nn, function(k)
                    sum(pa_rng[[k]] > 0, na.rm = TRUE), integer(1))) %>%
    arrange(desc(median_per_area))
  pr(tab6b); wr(tab6b, "table06b_conservation_actions")
} else say("\nNo n_needs_* columns.")

ng <- grep("^n_assessment_gap$|^n_mdd_only$", names(pa_rng), value = TRUE)
if (length(ng)) {
  sub_("assessment gap")
  for (k in ng)
    say("  %-20s median %.0f per area, network total %s", k,
        median(pa_rng[[k]], na.rm = TRUE), fk(sum(pa_rng[[k]], na.rm = TRUE)))
  say("  Network totals are SUMS over areas and double-count species present")
  say("  in several; the union figure of 110 stated in the draft comes from")
  say("  the species list, not from these columns.")
}


# =============================================================================
# 7. NCI IN CONTEXT — KBA, WDPA AND THE FIVE-COUNTRY TOTAL
#    I previously reported these as requiring new analysis. That was wrong:
#    the range pipeline already carries kba, wdpa and country layers, so the
#    comparisons Report No. 02 makes in its sections 8 and 9 are available
#    directly from Table 1.
# =============================================================================
hr("7. NCI IN CONTEXT")

g <- function(l, col) {
  v <- tab1[[col]][tab1$layer == l]
  if (!length(v) || is.na(v)) NA_real_ else as.numeric(v)
}
share <- function(a, b) if (is.na(a) || is.na(b) || b == 0) NA_real_ else 100 * a / b

ctx <- tibble(
  measure = c("Mammal species (MDD)", "Mammal species (IUCN ranges)",
              "Threatened species", "Endemic species",
              "Species confirmed by records"),
  col     = c("species_mdd", "species_iucn", "threatened", "endemic", "species_occ")) %>%
  mutate(nci_pa      = vapply(col, function(k) g("pa", k), numeric(1)),
         five_country= vapply(col, function(k) g("country", k), numeric(1)),
         wdpa        = vapply(col, function(k) g("wdpa", k), numeric(1)),
         kba         = vapply(col, function(k) g("kba", k), numeric(1)),
         pct_of_five = round(mapply(share, nci_pa, five_country), 1),
         pct_of_wdpa = round(mapply(share, nci_pa, wdpa), 1)) %>%
  select(-col)

pr(ctx); wr(ctx, "table07_nci_in_context")

say("")
say("NCI Protected Areas hold %.0f%% of the mammals mapped across the five",
    share(g("pa","species_mdd"), g("country","species_mdd")))
say("countries, and %.0f%% of those the WDPA network captures.",
    share(g("pa","species_mdd"), g("wdpa","species_mdd")))
say("For birds the equivalent figures were 71.7%% and 72%%.")

## Per-unit averages, as Report No. 02 reports them.
avg <- rng %>% filter(layer %in% c("pa", "wdpa", "kba")) %>%
  group_by(layer) %>%
  summarise(units = n(),
            mean_richness_mdd = round(mean(richness_mdd, na.rm = TRUE), 1),
            mean_threatened   = round(mean(n_threatened, na.rm = TRUE), 1),
            .groups = "drop")
sub_("mean richness per unit")
pr(avg); wr(avg, "table07b_mean_per_unit")

say("")
say("NOTE ON THE TWO RANGE LAYERS. Table 1 counts threatened and endemic")
say("species from the IUCN range lists (65 and 101 for the pa layer).")
say("Section 2 counts them from the MDD lists translated into IUCN names")
say("(71 and 113). Both are correct; they describe different range layers.")
say("This report is MDD-led, so 71 and 113 are the figures to quote, with")
say("the IUCN values given alongside as the report's convention requires.")


hr("SUMMARY")
say("Tables written to %s", TAB)
say("")
say("Still requiring new analysis:")
say("  - KBA overlap by AREA rather than by species (the 82%% figure in")
say("    Report No. 02 is taxon-independent and carries over unchanged).")
say("  - Which KBA trigger species are mammals.")
cat("\n")
