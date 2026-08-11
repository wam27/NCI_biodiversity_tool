# =============================================================================
# diagnose_v5_open_questions.R
# Run in the SAME R session that just finished build_master_data_mammals_v5.R
# (needs: spp_slim, metrics, metrics_save, iucn_n, iucn_backbone, F_mar, F_ter)
# Costs nothing — no API calls, no spatial work. About 5 seconds.
# =============================================================================

cat("\n=========================================================\n")
cat(" DIAGNOSTIC 1 — is n_migratory = 0 BROKEN or CORRECT?\n")
cat("=========================================================\n")

migs <- spp_slim$sci_name[spp_slim$migration != "not a migrant"]
cat(sprintf("Migratory species in spp_slim: %d\n", length(migs)))
print(as.data.frame(
  spp_slim |> dplyr::filter(migration != "not a migrant") |>
    dplyr::select(sci_name, comm_name, family, migration, migration_source)))

pa_spp <- unique(trimws(unlist(strsplit(
  paste(metrics$spp_list[metrics$layer == "pa"], collapse = "; "), ";\\s*"))))
hit <- intersect(migs, pa_spp)

cat(sprintf("\nOf those, %d occur inside at least one NCI protected area:\n", length(hit)))
if (length(hit)) print(hit) else cat("  (none)\n")

cat("\nVERDICT: ")
if (length(hit) == 0) {
  cat("CORRECT. n_migratory = 0 is a true zero — no migratory mammal\n")
  cat("         falls inside any NCI PA. Check the wider layers below.\n")
} else {
  cat("BROKEN. These species ARE inside PAs but n_migratory = 0, so\n")
  cat("        compute_metrics_v3.R is matching different strings.\n")
  cat("        See diagnostic 3 for the exact strings it expects.\n")
}

cat("\n-- migratory species by layer (wdpa/kba are much larger) --\n")
for (lyr in unique(metrics$layer)) {
  sp <- unique(trimws(unlist(strsplit(
    paste(metrics$spp_list[metrics$layer == lyr], collapse = "; "), ";\\s*"))))
  cat(sprintf("  %-12s %d of %d migratory species present | n_migratory sum = %d\n",
              lyr, length(intersect(migs, sp)), length(migs),
              sum(metrics_save$n_migratory[metrics_save$layer == lyr], na.rm = TRUE)))
}


cat("\n=========================================================\n")
cat(" DIAGNOSTIC 2 — why did the marine filter drop 0 polygons?\n")
cat("=========================================================\n")
# The v5 log said "Dropping strictly marine: 0 polygons" while the backbone has
# 159 families — close to the global total. If whales, dolphins and seals are
# still in the dataset they will inflate richness in every coastal PA and KBA.

cat("\n-- values in the `marine` field --\n")
print(table(as.character(iucn_n[[F_mar]][,1]), useNA = "ifany"))
if (!is.na(F_ter)) {
  cat("\n-- values in the `terrestrial` field --\n")
  print(table(as.character(iucn_n[[F_ter]][,1]), useNA = "ifany"))
  cat("\n-- cross-tabulation (marine x terrestrial) --\n")
  print(table(marine = as.character(iucn_n[[F_mar]][,1]),
              terrestrial = as.character(iucn_n[[F_ter]][,1]), useNA = "ifany"))
}

MARINE_FAM <- c("Delphinidae","Balaenopteridae","Balaenidae","Physeteridae",
                "Ziphiidae","Phocoenidae","Iniidae","Pontoporiidae","Kogiidae",
                "Eschrichtiidae","Neobalaenidae","Monodontidae",
                "Phocidae","Otariidae","Odobenidae","Trichechidae","Dugongidae")
present <- intersect(MARINE_FAM, unique(iucn_backbone$family))
n_marine_spp <- sum(iucn_backbone$family %in% MARINE_FAM)

cat(sprintf("\nMarine mammal families still present: %d (%s)\n",
            length(present), paste(present, collapse = ", ")))
cat(sprintf("Marine mammal species still in the backbone: %d\n", n_marine_spp))

cat("\nVERDICT: ")
if (n_marine_spp == 0) {
  cat("CLEAN. No marine mammals in the dataset.\n")
} else {
  cat(sprintf("%d marine species are inflating coastal richness.\n", n_marine_spp))
  cat("         The marine filter needs fixing — see the field values above.\n")
  cat("         Fallback fix: filter by family instead of by the marine flag.\n")
  cat("\n-- how much does this actually matter? richness by layer --\n")
  for (lyr in unique(metrics$layer)) {
    sp <- unique(trimws(unlist(strsplit(
      paste(metrics$spp_list[metrics$layer == lyr], collapse = "; "), ";\\s*"))))
    mar_here <- sum(sp %in% iucn_backbone$sci_name[iucn_backbone$family %in% MARINE_FAM])
    cat(sprintf("  %-12s %d marine species appear in this layer\n", lyr, mar_here))
  }
}


cat("\n=========================================================\n")
cat(" DIAGNOSTIC 3 — what strings does compute_metrics expect?\n")
cat("=========================================================\n")
# Settles the migration-string question permanently by reading the function.

fn <- "Scripts/Git/NCI_biodiversity_tool/base/birds/compute_metrics_v3.R"
if (file.exists(fn)) {
  src <- readLines(fn, warn = FALSE)
  keep <- grepl("migrat|nomadic|boreal", src, ignore.case = TRUE)
  cat(sprintf("\n-- lines mentioning migration in %s --\n", basename(fn)))
  for (i in which(keep)) cat(sprintf("%5d | %s\n", i, trimws(src[i])))
} else {
  cat("Could not find", fn, "\n")
}

cat("\n-- strings currently in spp_slim$migration --\n")
print(table(spp_slim$migration, useNA = "ifany"))

cat("\n=== DIAGNOSTIC COMPLETE — send the whole output back ===\n")
