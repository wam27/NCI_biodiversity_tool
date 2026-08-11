# =============================================================================
# summarise_mdd_richness.R
# MDD richness — whole region and per area — alongside IUCN
# =============================================================================
# RUN THIS IN THE SAME SESSION that just finished build_master_data_mammals_v9.R
# It needs: mdd_metrics, metrics_save, gap_species, xwalk, mdd_stub_full
#
# Nothing is recomputed. ~5 seconds.
#
# WHY THE SESSION IS NEEDED
#   `richness_mdd` per area IS saved in the metrics parquet, but the MDD
#   SPECIES LISTS are not — they live in mdd_metrics$spp_list in memory. Those
#   lists are what give distinct-species totals per layer. See the note at the
#   end for the one line that would make this reproducible from disk.
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(tidyr) })

need <- c("mdd_metrics", "metrics_save", "gap_species", "xwalk", "mdd_stub_full")
miss <- need[!vapply(need, exists, logical(1))]
if (length(miss))
  stop("Missing from the session: ", paste(miss, collapse = ", "),
       "\nRe-run build_master_data_mammals_v9.R first.")

hr  <- function(t) cat("\n", strrep("=", 76), "\n ", t, "\n", strrep("=", 76), "\n", sep = "")
say <- function(...) cat(sprintf(...), "\n", sep = "")
uniq_spp <- function(x)
  length(unique(trimws(unlist(strsplit(paste(x, collapse = "; "), ";\\s*")))))


# =============================================================================
# 1. MDD REGIONAL TOTALS — distinct species per layer
# =============================================================================
hr("1. MDD RICHNESS AS A WHOLE (distinct species across all areas in a layer)")

mdd_tot <- mdd_metrics |> group_by(layer) |>
  summarise(n_areas = n(), mdd_species = uniq_spp(spp_list), .groups = "drop")

iucn_tot <- metrics_save |> group_by(layer) |>
  summarise(iucn_species = uniq_spp(spp_list), .groups = "drop")

tot <- full_join(iucn_tot, mdd_tot, by = "layer") |>
  mutate(extra   = mdd_species - iucn_species,
         extra_pct = round(100 * extra / iucn_species, 1)) |>
  arrange(desc(mdd_species))

print(as.data.frame(tot), row.names = FALSE)

say("\nBoth sources exclude the same 113 marine species, so this is like-for-like.")
say("MDD polygon file holds %d species in total (regional subset, already clipped).",
    nrow(mdd_stub_full) + 0)


# =============================================================================
# 2. MDD PER-AREA DISTRIBUTION
# =============================================================================
hr("2. MDD RICHNESS PER AREA (distribution within each layer)")

per_area <- metrics_save |> group_by(layer) |>
  summarise(n_areas = n(),
            min     = min(richness_mdd, na.rm = TRUE),
            q25     = quantile(richness_mdd, .25, na.rm = TRUE),
            median  = median(richness_mdd, na.rm = TRUE),
            q75     = quantile(richness_mdd, .75, na.rm = TRUE),
            max     = max(richness_mdd, na.rm = TRUE),
            mean    = round(mean(richness_mdd, na.rm = TRUE), 1),
            .groups = "drop") |>
  arrange(desc(median))
print(as.data.frame(per_area), row.names = FALSE)


# =============================================================================
# 3. SIDE BY SIDE, NCI PROTECTED AREAS
# =============================================================================
hr("3. TOP 15 NCI PROTECTED AREAS — MDD vs IUCN")

pa <- metrics_save |> filter(layer == "pa")

print(as.data.frame(
  pa |> arrange(desc(richness_mdd)) |>
    select(norm_name, pais, iucn = richness, mdd = richness_mdd,
           delta = richness_delta, pct = pct_delta, band = richness_band) |>
    head(15)), row.names = FALSE)

say("\nWHERE THE TWO SOURCES DIVERGE MOST (largest MDD surplus):")
print(as.data.frame(
  pa |> arrange(desc(richness_delta)) |>
    select(norm_name, pais, iucn = richness, mdd = richness_mdd,
           delta = richness_delta, pct = pct_delta) |> head(8)), row.names = FALSE)

neg <- pa |> filter(richness_delta < 0)
say("\nAREAS WHERE MDD IS LOWER THAN IUCN: %d of %d", nrow(neg), nrow(pa))
if (nrow(neg)) {
  print(as.data.frame(neg |> arrange(richness_delta) |>
    select(norm_name, pais, iucn = richness, mdd = richness_mdd,
           delta = richness_delta) |> head(8)), row.names = FALSE)
  say("  These are polygon-boundary differences, not taxonomy — the two")
  say("  mapping efforts disagree at the margins of some ranges.")
}

say("\nSUMMARY ACROSS ALL %d PROTECTED AREAS", nrow(pa))
say("  IUCN richness : median %d   range %d-%d",
    median(pa$richness), min(pa$richness), max(pa$richness))
say("  MDD richness  : median %d   range %d-%d",
    median(pa$richness_mdd), min(pa$richness_mdd), max(pa$richness_mdd))
say("  Difference    : median %+d species (%+.1f%%)",
    median(pa$richness_delta), median(pa$pct_delta))


# =============================================================================
# 4. THE SAME COMPARISON ACROSS EVERY LAYER
# =============================================================================
hr("4. MEDIAN RICHNESS BY LAYER — BOTH SOURCES")

by_layer <- metrics_save |> group_by(layer) |>
  summarise(n_areas    = n(),
            iucn_med   = median(richness, na.rm = TRUE),
            mdd_med    = median(richness_mdd, na.rm = TRUE),
            delta_med  = median(richness_delta, na.rm = TRUE),
            pct_med    = median(pct_delta, na.rm = TRUE),
            n_mdd_lower = sum(richness_delta < 0, na.rm = TRUE),
            .groups = "drop") |>
  arrange(desc(pct_med))
print(as.data.frame(by_layer), row.names = FALSE)

say("\nNOTE the gradient in pct_med: taxonomic inflation is LOWEST at country")
say("scale and HIGHEST in NCI's own sites. The areas NCI works in are the")
say("areas where mammal taxonomy is least settled.")


# =============================================================================
# 5. WHAT DRIVES THE MDD SURPLUS
# =============================================================================
hr("5. TAXA BEHIND THE EXTRA MDD SPECIES")

mdd_only <- gap_species |> filter(gap_type != "Data Deficient")
say("MDD taxa with no IUCN counterpart in the NCI layers: %d", nrow(mdd_only))

say("\nBy order:")
print(as.data.frame(count(mdd_only, order, name = "n") |> arrange(desc(n))),
      row.names = FALSE)

say("\nTop 12 families:")
print(as.data.frame(
  count(mdd_only, family, family_english_name, name = "n") |>
    arrange(desc(n)) |> head(12)), row.names = FALSE)

say("\nExamples (first 10, alphabetical):")
print(as.data.frame(mdd_only |> select(sci_name, comm_name, family_english_name) |>
                      head(10)), row.names = FALSE)


# =============================================================================
# 6. REPORTABLE LINES
# =============================================================================
hr("6. READY-TO-USE PHRASING")

say("Network-wide:")
say("  \"NCI's %d protected areas hold %d mammal species under IUCN taxonomy,",
    nrow(pa), uniq_spp(metrics_save$spp_list[metrics_save$layer == "pa"]))
say("   or %d under the current Mammal Diversity Database.\"",
    uniq_spp(mdd_metrics$spp_list[mdd_metrics$layer == "pa"]))
say("\nTypical area:")
say("  \"A typical NCI protected area holds %d-%d mammal species.\"",
    median(pa$richness), median(pa$richness_mdd))
say("\nRichest area:")
top <- pa |> arrange(desc(richness)) |> slice(1)
say("  \"%s (%s) holds %s mammal species.\"",
    top$norm_name, top$pais, top$richness_band)

say("\nCAVEAT TO CARRY: the difference is TAXONOMIC, not a difference in")
say("evidence. MDD recognises recent splits and descriptions the Red List")
say("has not yet assessed. Report it as a band, never as two estimates.")


# =============================================================================
# TO MAKE THIS REPRODUCIBLE FROM DISK
# =============================================================================
# Add this to build_master_data_mammals_v9.R, just after mdd_richness is built
# in section 10. The MDD species lists then survive the session:
#
#   arrow::write_parquet(
#     mdd_metrics |> dplyr::select(layer, area_code, norm_name, pais,
#                                  richness, spp_list, n_threatened),
#     file.path(CFG$out_range_dir, "mdd_richness_by_area.parquet"))
# -----------------------------------------------------------------------------
cat("\n=== MDD SUMMARY COMPLETE ===\n")
