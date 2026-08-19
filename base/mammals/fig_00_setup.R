# =============================================================================
# fig_00_setup.R  —  shared setup for every mammal report figure
# Source this first, or let fig_01/02/03 source it themselves.
# =============================================================================
# Produces a consistent look across all figures and one save() helper so every
# file lands at the same size and resolution. Figures are written BOTH as PNG
# (for Word/Canva) and PDF (vector, for anything that gets printed or resized).
# =============================================================================

setwd("Z:/NCI_2026")

suppressPackageStartupMessages({
  library(data.table); library(dplyr); library(tidyr); library(tibble)
  library(stringr);    library(arrow); library(ggplot2); library(scales)
})

# --- paths -------------------------------------------------------------------
P <- list(
  rng_parquet = "Data/Ranges/MAMMALS_IUCN/output_ranges/master_mammal_ranges_iucn.parquet",
  spp_slim    = "Data/Lists/List of Mammals/mam_spp_slim.parquet",
  area_report = "Data/Lists/List of Mammals/mammal_area_report.csv",
  gap_species = "Data/Lists/List of Mammals/mammal_assessment_gap_species.csv",
  xwalk       = "Data/Lists/List of Mammals/mammal_taxonomy_reconciliation.csv",

  occ_dir     = "Data/Occurrences/MAMMALS_GBIF/output",

  gpkg_pa     = "Data/Protected_Areas/NCI_CA/202510_NCI_UdC_clean.gpkg",
  gpkg_ctry   = "Data/CountryBoundaries/MCEPB_clean.gpkg",

  fig_dir     = "Outputs/Figures/Mammals"
)
dir.create(P$fig_dir, recursive = TRUE, showWarnings = FALSE)

occf <- function(f) file.path(P$occ_dir, f)

# --- palette -----------------------------------------------------------------
# IUCN Red List official colours. Use these and nothing else for categories -
# a reviewer or a donor familiar with the Red List reads them instantly.
PAL_IUCN <- c(EX = "#000000", EW = "#542344", CR = "#D81E05", EN = "#FC7F3F",
              VU = "#F9E814", NT = "#CCE226", LC = "#60C659", DD = "#D1D1C6",
              NE = "#FFFFFF")

PAL_GROUP <- c(Threatened        = "#D81E05",
               `Near Threatened` = "#CCE226",
               `Least Concern`   = "#60C659",
               `Data Deficient`  = "#D1D1C6",
               Unknown           = "#9E9E9E")

# Adequacy: a diverging ramp from evidence to absence of evidence.
PAL_ADQ <- c(adequate              = "#1B7837",
             partial               = "#A6DBA0",
             `degenerate estimate` = "#C2A5CF",
             insufficient          = "#F0C9A0",
             no_records            = "#BDBDBD")

# Detection guilds, ordered from best to worst detected by general collecting.
GUILD_ORDER <- c("conspicuous_terrestrial","aquatic","small_terrestrial",
                 "volant","fossorial","arboreal_cryptic")
GUILD_LAB <- c(conspicuous_terrestrial = "Conspicuous terrestrial",
               small_terrestrial       = "Small terrestrial",
               arboreal_cryptic        = "Arboreal / cryptic",
               volant                  = "Bats",
               fossorial               = "Fossorial",
               aquatic                 = "Aquatic")

PAL_COUNTRY <- c(Colombia = "#3B7EA1", Ecuador = "#E2A03F", Peru = "#A4303F",
                 Bolivia  = "#5C8001", Mexico  = "#7E5A9B")

# --- theme -------------------------------------------------------------------
theme_nci <- function(base_size = 11) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title      = element_text(face = "bold", size = base_size + 3,
                                     margin = margin(b = 4)),
      plot.subtitle   = element_text(colour = "grey30", size = base_size,
                                     margin = margin(b = 10)),
      plot.caption    = element_text(colour = "grey45", size = base_size - 2,
                                     hjust = 0, margin = margin(t = 10)),
      axis.title      = element_text(colour = "grey25"),
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_line(colour = "grey92"),
      panel.grid.major.x = element_line(colour = "grey92"),
      legend.position = "bottom",
      legend.title    = element_text(size = base_size - 1),
      strip.text      = element_text(face = "bold", colour = "grey20"),
      plot.margin     = margin(12, 14, 10, 12)
    )
}
theme_set(theme_nci())

# --- save helper -------------------------------------------------------------
# Every figure gets a number so the report can reference it directly.
save_fig <- function(plot, id, w = 9, h = 6, dpi = 300) {
  base <- file.path(P$fig_dir, id)
  ggsave(paste0(base, ".png"), plot, width = w, height = h, dpi = dpi, bg = "white")
  ggsave(paste0(base, ".pdf"), plot, width = w, height = h, device = cairo_pdf)
  cat(sprintf("  saved  %-34s %sx%s in\n", paste0(id, ".png/.pdf"), w, h))
  invisible(base)
}

# Wrap long reserve names so axis labels stay readable.
wrapname <- function(x, n = 38) str_wrap(str_trunc(x, 60), n)

cat("fig_00_setup.R loaded. Figures -> ", P$fig_dir, "\n", sep = "")
