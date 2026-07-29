library(tidyverse)

setwd("Z:/NCI_2026")

# Load GEE extraction (has raster data but missing attributes)
gee <- read_csv("Output/Threat_Analysis_v2/Sampling/aoi_threat_extraction_v2.csv",
                show_col_types = FALSE)

# Load R sampling CSV (has all attributes including coordinates)
pts <- read_csv("Output/Threat_Analysis_v2/Sampling/sample_points_v2.csv",
                show_col_types = FALSE)

# Drop the empty columns from GEE, keep only pt_id + raster bands
gee_clean <- gee |>
  select(pt_id, zone,
         loss_year:ecoregion)   # all raster columns

# Join: R attributes + GEE raster data
dat_v2 <- pts |>
  left_join(gee_clean, by = "pt_id")

cat(sprintf("Joined dataset: %d rows\n", nrow(dat_v2)))
cat(sprintf("Columns: %d\n", ncol(dat_v2)))

# Verify
cat("\nZone check:\n")
dat_v2 |> count(zone_broad, zone, gov_type) |> print(n = 20)

cat("\nNCI establishment years:\n")
dat_v2 |> filter(zone_broad == "NCI") |> count(est_year) |> print(n = 30)

cat("\nLoss rates by zone:\n")
dat_v2 |>
  group_by(zone_broad) |>
  summarise(
    n = n(),
    loss_hist_pct    = round(mean(loss_any, na.rm = TRUE) * 100, 2),
    loss_recent_pct  = round(mean(loss_recent, na.rm = TRUE) * 100, 2),
    gain_any_pct     = round(mean(gain_any_2020, na.rm = TRUE) * 100, 2),
    stable_forest_pct = round(mean(stable_forest_2020, na.rm = TRUE) * 100, 2),
    treecover_mean   = round(mean(treecover2000, na.rm = TRUE), 1)
  ) |>
  print()

dat_v2 <- dat_v2 |>
  rename(zone_detail = zone.x) |>    # the GEE version with NCI_Nacional etc.
  mutate(
    zone_broad = case_when(
      str_detect(zone_detail, "NCI") ~ "NCI",
      zone_detail == "WDPA"          ~ "WDPA",
      zone_detail == "Unprotected"   ~ "Unprotected",
      TRUE                           ~ zone_detail
    )
  )

# Verify
dat_v2 |> count(zone_broad, zone_detail, gov_type) |> print(n = 10)


# Save the complete joined dataset
write_csv(dat_v2,
          "Output/Threat_Analysis_v2/Sampling/dat_v2_complete.csv")
cat("\n✓ Saved: dat_v2_complete.csv\n")
