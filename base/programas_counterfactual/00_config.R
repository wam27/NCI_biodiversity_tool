# =============================================================================
# 00_config.R  -  Programas Counterfactual: project configuration
# -----------------------------------------------------------------------------
# The single source of truth for paths, folders, field names and every
# methodological value. No other script hard-codes a path or a threshold.
#
# Values not yet agreed are marked pending(). A script that needs one calls
# require_decided() and stops, so nothing ever runs on an assumption.
# Category mappings live as editable tables in <SCRIPT_DIR>/config/. A table
# counts as decided only when every row has status "confirmed".
# When a value is decided: set it here (or confirm it in its table), record it
# in PROTOCOL.md, and bump CONFIG_VERSION.
# Accented field names are written with \u escapes so the file reads the same
# under any text encoding.
# =============================================================================

CONFIG_VERSION <- "0.13 (2026-12-10)"  # v0.13: REPORT and GROUPS blocks (D56, D57)

# ---- Locations ---------------------------------------------------------------
ROOT     <- "Z:/NCI_2026"
PROJECT  <- "Programas_Counterfactual"
PROJ_DIR <- file.path(ROOT, PROJECT)       # outputs: outside the Git repository
if (!exists("SCRIPT_DIR"))
  SCRIPT_DIR <- file.path(ROOT, "Scripts/Git/NCI_biodiversity_tool/base/programas_counterfactual")
CONFIG_TABLE_DIR <- file.path(SCRIPT_DIR, "config")

source(file.path(SCRIPT_DIR, "R", "utils.R"))

# ---- Packages (checked first: the configuration tables need them) -------------
PKG_REQUIRED <- c("sf", "dplyr", "readr", "ggplot2")
PKG_OPTIONAL <- c("stringi", "rnaturalearth", "rnaturalearthdata")
missing_pkgs <- PKG_REQUIRED[!vapply(PKG_REQUIRED, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs))
  stop("Install these packages first:\n  install.packages(c(",
       paste0('"', missing_pkgs, '"', collapse = ", "), "))", call. = FALSE)
suppressPackageStartupMessages({
  library(sf); library(dplyr); library(readr); library(ggplot2)
})

# Source data. Read-only: no script in this project writes inside ROOT/Data.
IN <- list(
  programmes = file.path(ROOT, "Data/Protected_Areas/Programas/Programas_Regionales.shp"),
  nci        = file.path(ROOT, "Data/Protected_Areas/NCI_CA3/202610_NCI_UdC.shp"),   # D35: CA3 (with years)
  pa_zip_dir = file.path(ROOT, "Data/Protected_Areas/WDPA/National_PAs"),
  pilot_aoi  = file.path(ROOT, "Data/Protected_Areas/Programas/Supermosaicos/PA_AOI_threat.shp"),
  grip4_dir  = file.path(ROOT, "Data/Roads/GRIP4"),         # GRIP4 zipped file geodatabases
  # Pressure layers (D38, D39)
  geocatmin_dir  = file.path(ROOT, "Data/Pressures/GEOCATMIN"),       # Peru mining cadastre, 3 UTM zones
  raisg_mining   = file.path(ROOT, "Data/Pressures/RAISG/zonas_mineria_junho2026/mineria.shp"),
  raisg_oil      = file.path(ROOT, "Data/Pressures/RAISG/petroleo_junho2026/petroleo.shp"),
  raisg_illegal  = file.path(ROOT, "Data/Pressures/RAISG/MIneriaIlegal_2020/MineriaIlegal_pol.shp")
)

DIR <- list(
  inputs      = file.path(PROJ_DIR, "00_inputs"),      # unzipped working copies
  audit       = file.path(PROJ_DIR, "01_audit"),
  samples     = file.path(PROJ_DIR, "02_samples"),
  covariates  = file.path(PROJ_DIR, "03_covariates"),
  diagnostics = file.path(PROJ_DIR, "04_diagnostics"),
  results     = file.path(PROJ_DIR, "05_results"),
  report      = file.path(PROJ_DIR, "06_report"),
  cards       = file.path(PROJ_DIR, "programme_cards"),
  logs        = file.path(PROJ_DIR, "_logs")
)

# ---- Reproducibility ---------------------------------------------------------
SEED <- 20261203

# ---- Geometry engine (D7) ----------------------------------------------------
# Areas, distances and overlays are always computed in an equal-area projection
# centred on the features concerned (local_laea). Geographic coordinates are
# used only for storage and quick "does it touch" tests, so the spherical
# engine is switched off to keep a single geometry engine throughout.
USE_S2 <- FALSE

# ---- Coordinate systems missing from source files (D10) ------------------------
# Applied only when a file has no .prj. Keyed by file name without extension.
# Each entry states its evidence. The source file itself is never modified.
CRS_OVERRIDES <- list(
  # EC_ACUS_ACMUS_2026.zip ships without a .prj. Its .shp.xml metadata records
  # WKID 32717 (WGS 84 / UTM 17S); coordinates fall inside Ecuador only under
  # that system; the ministry's other two layers use the same one.
  ACUS_ACMUS_2026 = 32717
)

# ---- Field names: programme layer (confirmed 2026-12-03) ------------------------
PROG_FIELDS <- list(id = "No", nombre = "Nombre", name = "Name", type = "Tipo",
                    ecoregion = "Ecorregion", area_ha = "Area_ha")

# ---- Field names: NCI layer (D11) ------------------------------------------------
# Nivel_de_D is where the unit is REGISTERED (national system, sub-national, or
# private). Tipo_Gover is who MANAGES it. They are different things.
# CA3 (D35): accents removed from two field names; Anio = legal designation year.
NCI_FIELDS <- list(name       = "Nombre",
                   country    = "Pais",
                   level      = "Nivel_de_D",
                   governance = "Tipo_Gover",
                   category   = "Categoria",
                   area_ha    = "Hectareas",
                   year       = "Anio")

# ---- National protected-area layers ------------------------------------------------
# Name field of each layer (D11), keyed by the zip file name in slug form.
PA_NAME_FIELDS <- list(
  bo_sdsn_areas_protegidas_2025    = "NOMBRE",
  co_sinap_20261106                = "ap_nombre",
  ec_acus_acmus_2026               = "ACUS_ACMUS",
  ec_v_fa210_snap_dpolygon_abr2026 = "nam",
  ec_v_hd002_aph_apolygon_abr2026  = "nam",
  me_232_anp_itrf08_19162026       = "NOMBRE",
  me_623_advc_vigentes_junio_2026  = "ADVC",       # NOT NOM_059 (endangered-species list)
  pe_anp_nacional_definitivas      = "anp_nomb",
  pe_areas_conservacion_privada    = "acp_nomb",
  pe_areas_conservacion_regional   = "acr_nomb"
)

# Zips NOT used as official sources (D17), with the reason.
PA_EXCLUDE <- list(
  pe_areas_conservacion_ambiental = paste(
    "Copy of NCI's own data, not an official source: all five units match NCI units",
    "by name and by area to the hundredth of a hectare.")
)

# ---- Overlapping NCI units (D12, D15) ---------------------------------------------
# Area: every NCI hectare is counted once (dissolved footprint).
# Attributes: each location takes those of the SMALLEST NCI unit covering it,
#   and the number of overlapping designations is recorded.
# Umbrella class: land covered only by an umbrella unit (a unit containing two
#   or more other NCI units) is its own class. Separately, every unit carries a
#   designation type (landscape plan, protected area, water protection, private
#   reserve, indigenous or community territory).
NCI_STACK_RULE <- list(area = "footprint", attributes = "smallest_unit",
                       umbrella_class = TRUE)
UMBRELLA_UNITS        <- load_config_table("nci_umbrella_units.csv",   "Umbrella units")
NCI_DESIGNATION_TYPES <- load_config_table("nci_designation_types.csv", "NCI designation types")
NCI_GOVERNANCE_MAP    <- load_config_table("nci_governance_types.csv",  "NCI governance types")

# ---- Comparison groups (D13, D16) ---------------------------------------------------
# Zones per programme: NCI | other official protected land (official land not
# overlapping NCI), split by management type, with non-NCI water-protection
# areas as their own type | unprotected land.
PA_COMPARISON_RULE <- list(other_protected = "official_minus_nci",
                           split_by = "management_type", water_protection = "own_type")
PA_GOVERNANCE_MAP <- load_config_table("pa_management_types.csv", "Official PA management types")

# ---- Overlapping programmes (D14) ---------------------------------------------------
# Each programme is analysed on its full extent. Results are never summed across
# programmes; any network-wide figure counts shared land once.
PROGRAMME_OVERLAP_RULE <- "keep_whole_never_sum"

# ---- Zones (D19, D20) ---------------------------------------------------------------
# D19: where official areas of different management types overlap outside NCI
# land, the land takes the type of the SMALLEST area covering it - the same
# logic as D12 for NCI units. Example: a private reserve inside a regional
# district counts as private.
PA_OVERLAP_RULE <- "smallest_feature"
# D20: overlaying layers leaves tiny debris pieces along shared borders. Pieces
# smaller than one 30 m Landsat pixel (900 m2) cannot be measured by any of the
# satellite products, so they are dropped, and their total area is reported so
# that nothing disappears unseen.
SLIVER_MIN_KM2 <- 0.0009
# D20: random points per zone class, used only to DESCRIBE each zone in Earth
# Engine (terrain, land cover, past loss and fire). This is not the analysis
# sample. 1,000 points estimate a share to within about +/-3 percentage points
# (95% confidence); 2,000 to within about +/-2. Classes smaller than the target
# get at most one point per 30 m pixel.
PROFILE_POINTS <- list(nci_specific = 2000, nci_umbrella_only = 1000,
                       official_per_type = 1000, unprotected = 2000)

# ---- Zone profiles (step 2 and 3; D23, D24) ---------------------------------------
# Natural / human-use group of each MapBiomas class. The lists in
# gee/02b_profile_points.js are a copy; 03_profile.R stops if they differ.
LU_GROUPS <- load_config_table("mapbiomas_land_use_groups.csv", "MapBiomas land-use groups")
LC_SOURCE_COUNTRY <- c(`1` = "Ecuador", `2` = "Peru", `3` = "Colombia", `4` = "Bolivia", `5` = "Mexico")
# Settings used only to DESCRIBE zones and judge feasibility in 03_profile.R.
# None of them is the analysis forest definition (P3 stays pending).
PROFILE <- list(
  hansen_thresholds = c(10, 30),             # % canopy: two readings of "forest" in Hansen
  forest_classes    = c(1, 3, 4, 5, 6, 88, 89),  # MapBiomas woody forest classes (all countries)
  recent_from       = 2015,                  # "recent loss" = 2015-2024
  elev_band_m       = 500,                   # width of elevation bands
  smd_notable       = 0.10,                  # standardised difference: notable
  smd_large         = 0.25,                  # standardised difference: large (plain comparison unfair)
  min_events        = 30,                    # fewer sample points with an event = too few to test
  hansen_miss_flag  = 15,                    # % of MapBiomas forest that Hansen misses -> flag
  road_window_deg   = 1.5                    # roads are read up to this far outside the points
)

# ---- Analysis sample (step 1 of ANALYSIS_PLAN; D40, D41) ----------------------------
# A fixed grid per programme. Point IDs come from the grid position, so unchanged
# land always gives the same points. Spacing starts at the value below and is
# halved (never below min_spacing_m) until NCI land has min_events expected
# conversion events; any remaining shortfall is recorded, not hidden.
SAMPLE <- list(
  spacing_m        = c(`1` = 250, `2` = 250, `3` = 1000, `4` = 500, `5` = 250,
                       `6` = 1000, `7` = 250, `8` = 500, `9` = 1000, `10` = 250),
  min_spacing_m    = 250,
  min_events       = 100,     # expected NCI conversion events (whole 1985-2024 period)
  comparison_ratio = 5,       # comparison points per NCI point, per comparison group
  national_pa_programmes = c(3, 4, 6, 8, 9),   # national PAs as a second comparison (D28, D32, D33)
  exclusion_buffer_km = 1,    # comparison points closer than this to NCI land: excluded from main analysis
  rings_km         = c(0, 1, 5, 10),            # spillover rings
  min_unit_points  = 30,      # units with fewer points are flagged as too small to analyse alone
  area_check_tol   = 0.02,    # programme NCI area from points must match within 2%
  unit_area_tol    = 0.05     # per unit (>= 400 points): 2-5% = edge effect note; > 5% = investigate
)

# ---- Outcomes (step 3 of ANALYSIS_PLAN; D26, D27, D38, D39, D44) ------------------
OUTCOME <- list(
  lc_years            = 1985:2024,
  persistence_years   = 3,              # D27: human use must last this many consecutive years
  persistence_years_c21 = 5,            # D45 sensitivity: conversions to class 21 must last this long
  clip_second_country = c(2, 3, 5),     # D31: drop points outside the programme's main country
  # GEOCATMIN: which records are mining claims, and which of them have expired (D39)
  claim_pattern       = "D\\.M\\.|Acumulaci",                     # excludes plants, tailings, quarries
  expired_pattern     = "Exting|Ext\\.|Retiro"
)

# ---- Matching (step 4 of ANALYSIS_PLAN; D40, D46) -----------------------------------
MATCH <- list(
  ratio          = 3,       # comparison points per NCI point
  replace        = TRUE,    # a comparison point may serve several NCI points
  method         = "mahalanobis_within_ps_caliper",   # D47 (documentation; set in 06_match.R)
  caliper_sd     = 0.2,     # in standard deviations of the propensity score (logit)
  balance_gate   = 0.10,    # D48 tier 1: every |standardised difference| within this = good
  balance_gate_dr = 0.25,   # D48 tier 2: within this = acceptable ONLY with regression adjustment (doubly robust)
  sensitivity_calipers = c(log_pop = 0.5, log_travel = 0.5, log_road = 0.5),   # D48: extra-caliper sensitivity run
  recent_years   = 5,       # "recent conversion" = conversion in the 5 years before designation
  min_cohort_points = 30,   # cohorts with fewer NCI points are matched but flagged
  pipeline_from  = 2023,    # units designated from this year on also enter the selection test (D36)
  last_outcome_year = 2024  # cohorts designated after this year have no "after" (selection test only)
)

# ---- Effect estimation (step 5 of ANALYSIS_PLAN; D49) ------------------------------
ESTIMATE <- list(
  runs            = c("A_unprotected", "A_unprotected_nobuffer", "A_unprotected_calipers",
                      "A_national_pa", "U_unprotected"),
  outcomes        = c("conversion", "conversion_final", "conversion_c21strict", "hansen_loss", "tmf_disturbance"),
  horizon         = 5,     # headline: gap 5 years after designation
  min_years_after = 5,     # cohorts with fewer years after designation = "early signal" (D36)
  last_year       = 2024,
  event_max       = 15,    # event-time curve up to 15 years after designation
  pre_window      = 15,    # pre-designation event study: 15 years before
  placebo_shift   = 10,    # fake designation 10 years earlier (the 5 years before designation are matched on)
  placebo_window  = 5,     # placebo outcome: conversion in the 5 years after the fake date
  boot_reps       = 999,
  block_km        = 10,    # comparison land resampled in 10 x 10 km blocks; NCI land by unit
  moran_points    = 3000,  # subsample for Moran's I of residuals
  moran_band_km   = 2,     # neighbours = points within this distance
  min_cf_for_share = 0.005 # D50: share avoided reported only if counterfactual >= 0.5%
)

# ---- Placebo areas (step 8 of ANALYSIS_PLAN; D28, D29, D52) -------------------------
PLACEBO <- list(
  n_per_unit      = 2000,  # fake reserves per NCI unit (D54: raised from 500 so p-values are not capped)
  shape           = "compact",  # compact blobs of the same area grown around a random seed point
  min_unit_points = 30,    # units with fewer at-risk points: in the programme test only
  last_conf_year  = 2022,  # conversion counted up to the last confirmable year (D50)
  min_matched_seeds = 20   # D53: fewer seeds in the unit's 10-90% remoteness range -> use its full range
)

# ---- Extra analysis groups within a programme (D57) --------------------------------
# Each group is matched as its own run (A_unprotected_<group>, and A_national_pa_<group>
# where national PAs are a comparison), because comparison points cannot be split
# between groups after matching. Units are named as in the NCI layer (Nombre);
# designation as in config/nci_designation_types.csv.
GROUPS <- list(
  `3` = list(rest = list(label = "all units except ACUS Provincial de Pastaza (D33)",
                         exclude_units = c("ACUS PROVINCIAL DE PASTAZA"))),
  `5` = list(landscapes = list(label = "municipal multiple-use landscapes, incl. ACMUS Paltas umbrella land (D30)",
                               designation = "multiple_use_landscape", include_umbrella = TRUE),
             reserves   = list(label = "NCI private reserves (D30)", designation = "private_reserve"))
)

# ---- Spillover (step 9 of ANALYSIS_PLAN; D54) ---------------------------------------
SPILL <- list(
  rings_km      = c(0, 1, 5, 10),   # rings of unprotected land around NCI land
  far_km        = 10,               # comparison land: unprotected land at least this far from NCI
  min_far_km2   = 500,              # full test only if a country has this much far land in the programme
  last_conf_year = 2022             # conversion counted up to the last confirmable year (D50)
)

# ---- Reporting (step 10 of ANALYSIS_PLAN; Rules 1 and 9; D56) ------------------------
# Wording rules: the summary never says more than the evidence allows.
#   clear evidence      = main interval excludes zero AND remoteness-matched placebo p < placebo_alpha
#   consistent evidence = one of the two, and >= consistent_share of robustness checks share the sign
#   no detectable difference = otherwise
REPORT <- list(
  placebo_alpha      = 0.05,
  consistent_share   = 0.75,
  poor_balance_note  = 25,    # % of main-estimate area from cohorts over 0.25 that triggers a limitation note
  coverage_note      = 90,    # % of NCI land matched below which a limitation note is added
  moran_note         = 0.10,  # Moran's I above which residual spatial pattern is noted
  word               = TRUE   # also write a Word (.docx) version through pandoc
)

# ---- Still pending (settled in the geometry and terrain audit) -------------------
FOREST_DEFINITION <- pending("Forest definition per programme: product and canopy threshold")
LANDCOVER_SOURCE  <- pending("MapBiomas collection per programme, and class crosswalk")
TIME_WINDOW       <- pending("Analysis years per programme and data source")
OUTCOMES          <- pending("Outcomes in scope")
CROSS_BORDER_RULE <- pending("Small cross-border slivers in P2, P3, P5: keep or clip to main country")

# ---- Set up ------------------------------------------------------------------
invisible(suppressMessages(sf::sf_use_s2(USE_S2)))
invisible(lapply(DIR, dir.create, recursive = TRUE, showWarnings = FALSE))
set.seed(SEED)
