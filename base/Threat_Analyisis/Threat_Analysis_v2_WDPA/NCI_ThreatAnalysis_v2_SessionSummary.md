# NCI Threat Analysis v2 — Complete Session Summary

**Project:** NCI Biodiversity Assessment — Conservation Effectiveness Analysis
**User:** Wilderson Medina PhD
**Scope:** Full four-step causal framework PLUS three v2 extensions (WDPA comparison, forest gain/recovery, governance analysis), with a major WDPA quality-filtering revision.
**To continue:** Load this file in a new chat and say "Load this summary — full context of my NCI conservation effectiveness analysis. Continue from here."

---

## 1. USER PROFILE & PREFERENCES

- Wilderson Medina PhD, lead analyst for NCI Biodiversity Assessment.
- NCI network: 185 conservation areas across Ecuador, Peru, Colombia, Bolivia, Mexico.
- Amateur coder — wants specific, instructional code. When fixing code, indicate exact lines/sections to change; provide full script if changes are extensive.
- Main tools: R (primary), ArcGIS Pro, Excel, Word, Canva. GEE JavaScript for extraction.
- Report style: **human-sounding, no AI jargon, no "for donors" framing.** Reports go to NCI colleagues. Describe methods/results descriptively as if the current design was always the intent (do not say "after filtering" or "after expanding").
- Wants critical, honest peer-level feedback and new ideas.

## 2. STUDY AREA & PATHS

- **AOI:** 34,966 km² southeastern Ecuador (Morona-Santiago, Zamora-Chinchipe, Pastaza).
- **Working dir:** `Z:/NCI_2026`
- **Equal-area CRS:** `+proj=aea +lat_1=-5 +lat_2=2 +lat_0=-1.5 +lon_0=-78 +datum=WGS84`
- **Shapefiles:**
  - NCI: `Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp`
  - WDPA: `Data/Protected_Areas/WDPA/WDPA_MCEPB.shp`
  - AOI: `Data/Protected_Areas/Programas/Supermosaicos/PA_AOI_threat.shp`
- **Output root:** `Output/Threat_Analysis_v2/`

## 3. FINAL THREE-ZONE STRUCTURE (after WDPA filtering)

| Zone | Area (km²) | % AOI | Sample pts | Definition |
|---|---|---|---|---|
| NCI | 18,770 | 53.7% | 5,900 | 41 areas, NCI-priority over WDPA |
| WDPA (state-managed) | 5,497 | 15.7% | 2,912 | 9 national parks, IUCN Cat Ib/II/IV only |
| Unprotected | 10,534 | 30.1% | 5,000 | AOI minus NCI minus all WDPA |
| Excluded | — | — | 88 | Community/international WDPA points reclassified |

NCI takes priority over WDPA where boundaries overlap.

## 4. DATA & SAMPLING (Phase A)

- **Sampling:** 13,900 stratified random points, equal-area projection, set.seed(42). Governance-stratified within NCI: Subnacional 3000, Nacional 2000, ONG 550, Comunidad 350; WDPA 3000; Unprotected 5000. Overlap priority for NCI governance: Comunidad > ONG > Nacional > Subnacional.
- Script: `script_A1_sampling_v2.R`
- **GEE extraction:** `script_A2_gee_extraction_v2.js`
- **Datasets:**
  - Hansen GFC **v1.13** (2000-2025): loss_year, loss_any, loss_recent (2020-2025), treecover2000. CRITICAL: `.unmask(0)` on lossyear or only loss pixels return.
  - **GLAD GLCLUC (Potapov et al. 2022)** for gain 2000-2020. Asset paths: `projects/glad/GLCLU2020/v2/LCLUC` (change layer), `LCLUC_2000` through `LCLUC_2020`. Legend pixel values: gain 73-96 (terra firma) & 173-196 (wetland); recovery 49-72 & 149-172; stable forest 25-48 & 125-148; deforest-no-recovery=240; crop-to-tree=248.
  - FIRMS (fire), SRTM (elevation/slope), GRIP4 (dist_roads), WorldPop 2020 (population), CHIRPS pentad->annual (precipitation), RESOLVE 2017 (ecoregion, ECO_ID field).
- **GEE dropped string columns** during sampleRegions — recovered via join on pt_id to R sampling CSV.
- **Governance regex fix:** must check "subnacional" BEFORE "nacional" (both end in "nacional"). Accents required Latin-ASCII handling / regex ignore_case.
- **Final data:** `Output/Threat_Analysis_v2/Sampling/dat_v2_complete.csv` (13,900 rows, 35 cols). Filtered version: `dat_v2_filtered.csv` (adds zone_broad="Excluded" for 88 WDPA pts).

### Data columns (dat_v2_complete.csv / dat_v2_filtered.csv)
pt_id, longitude, latitude, zone_detail (NCI_Nacional etc.), zone_broad (NCI/WDPA/Unprotected/Excluded), gov_type, ca_id, nombre_1, tipo_gover, categoria, est_year, age_years, zone_area_km2, loss_year, loss_any, loss_recent, treecover2000, gain_hansen_2012, gain_potapov_2020, recovery_2020, crop_to_tree_2020, gain_any_2020, deforest_no_recovery, stable_forest_2020, gain_height_2020, lcluc_change_class, fire_count_all, fire_count_recent, elevation, slope, dist_roads, population, precipitation, ecoregion.

## 5. NCI CHARACTERISTICS

- 41 areas, size 0.003–6,315 km² (Tarimiat Pujutai Nunka largest). Median 113 km². Top 3 (Tarimiat, Pastaza, Zamora Chinchipe) = 79.9% of NCI area.
- Governance: Subnacional 25 areas/19,815 km² (89%); Nacional 10/2,307 km² (10.4%); ONG 4/80 km² (0.4%); Comunidad 2/55 km² (0.2%).
- Establishment: 1996 (earliest, 47 pts), 2006, 2009 (303 pts), through 2025. Cohorts: pre-2015 (442 pts), 2015-2019 (3,168 pts primary DiD cohort), 2020+ (2,290 pts, too recent for DiD).
- tipo_gover exact values: "Autoridad Nacional", "Autoridad Subnacional", "Comunidad Local e Indígena", "Organización Sin Ánimo de Lucro".

## 6. PHASE B — THREE-ZONE DIAGNOSIS

Script: `script_B1_diagnosis_v2.R` (and WDPA-filtered re-run via `script_wdpa_filter_patch.R`).

### Raw loss rates (filtered WDPA)
| Zone | Hist loss (2001-2025) | Recent (2020-2025) | Stable forest | Treecover2000 |
|---|---|---|---|---|
| NCI | 2.32% | 0.75% | 93.9% | 89.5% |
| WDPA-Strict | 0.34% | 0.14% | 92.8% | 76.8% |
| Unprotected | 8.82% | 2.86% | 78.8% | 87.3% |

### Controlled gain metrics (the key innovation — raw gain penalises well-protected areas since less disturbance = less regrowth opportunity)
- **Recovery efficiency** (among LOST points): NCI 67.9% recovered / 2.2% permanent (BEST); Unprotected 62.4% / 9.1%; WDPA 50%/10% (only 10 lost pts, not interpretable).
- **Net forest retention** (baseline forested still forested/recovered by 2020): NCI 98.2%, WDPA 98.9%, Unprotected 93.1%.
- Key message: NCI permanence rate (2.2%) ≈ 1/4 of unprotected (9.1%) — disturbance inside NCI tends to be temporary.

### Covariate profiles (why raw comparisons mislead)
| Covariate | NCI | WDPA | Unprotected |
|---|---|---|---|
| Elevation (m) | 1,841 | 2,441 | 1,171 |
| Slope (°) | 20.9 | 24.3 | 16.0 |
| Dist roads (m) | 5,249 | 12,747 | 2,917 |
| Population | 0.047 | 0.016 | 0.210 |

### Terrain-adjusted ORs vs Unprotected (filtered)
NCI: hist loss 0.364, stable forest 2.98, fire 0.197 (all sig). WDPA: hist loss 0.123, stable forest 4.57, fire 0.528 (all sig). Both protected zones significantly less loss/fire, more stable forest. Gain/recovery ORs <1 (expected — less disturbance).

## 7. PHASE C — NCI vs UNPROTECTED MATCHING + DiD

Script: `script_C1_matching_did_gov_v2.R` (799 lines, unified with Phase D). NOT affected by WDPA filter (WDPA not involved in matching).

### Design
Full matching (MatchIt method="full"), ATT estimand, logit PS, 7 covariates: treecover2000, elevation, slope, log_dist_roads, log_population, precipitation, ecoregion. dist_settlement EXCLUDED (SMD≈0.028). HC3 cluster-robust SEs on subclass. set.seed(42).

### Balance
6/11 covariates balanced (SMD<0.1). log_population, precipitation, 2 ecoregion dummies remain marginally above. ESS control ~430-508.

### Matched ATT (6 outcomes) — KEY RESULTS
| Outcome | NCI | Control | OR | 95% CI | p |
|---|---|---|---|---|---|
| Historical loss | 2.32% | 5.33% | **0.422** | 0.304-0.586 | <0.001 ★ |
| Recent loss | 0.75% | 1.28% | **0.578** | 0.376-0.891 | 0.013 ★ |
| Any gain | 2.44% | 6.69% | 0.349 | — | <0.001 ★ |
| Recovery | 2.37% | 6.02% | 0.380 | — | <0.001 ★ |
| **Stable forest** | 93.92% | 91.07% | **1.513** | 1.149-1.993 | 0.003 ★ (KEY new finding — NCI 51% more likely to keep intact forest) |
| Fire presence | 1.07% | 1.50% | 0.711 | — | 0.121 (ns) |

### Sensitivity (ecoregion 590 excluded, 72 pts)
Hist loss OR 0.422→0.399 (Δ0.023, robust). Recent loss 0.578→0.650 (Δ0.072, borderline, p just reaches ~0.052).

### DiD (2015-2019 cohort, 3,168 pts, control break 2017)
- **Parallel trends VIOLATED p=0.007** (changed from v1's p=0.781 — governance-stratified sampling added high-elevation Nacional pts that shifted the NCI pre-trend down).
- **Placebo OR=0.431 (p<0.001, FAILED)** — NCI areas already had 57% lower loss BEFORE establishment.
- **DiD OR=0.843 (p=0.48, ns)** — cannot detect additional formal-designation effect within 5-9yr window.
- Post-period combined OR=0.363.
- **Honest interpretation:** NCI formalizes pre-existing community stewardship. Report DiD with parallel-trends caveat; v1 DiD (passed) more defensible. Cite Nepstad 2006, Blackman 2017 on community lands.

## 8. PHASE D — GOVERNANCE (within NCI)

### D1: Nacional vs Subnacional matched (2000 vs 3000 pts)
No significant loss diff after terrain matching (hist OR=0.597, p=0.35). Nacional more stable forest OR=2.192 (p=0.001) but residual precipitation SMD=0.31, ESS=201. Raw differences almost entirely elevation-driven (Nacional 2,669m vs Subnacional 1,202m).

### D2: Buffer comparison (Comunidad/ONG/WDPA-community vs 10km NCI neighbours)
- **Tiwi Nunka** (Comunidad, 350pts, 2,471m): 0% loss = identical to neighbours. Landscape effect, not governance.
- **MAYCU** (ONG, 168pts, 1,196m frontier): 4.8% loss vs neighbours 7.4%; stable 95.8% vs 88.9%. **ONLY case suggesting real governance effect at clearable elevation.**
- Jamboe/Numbala/San Francisco (ONG): trivial differences, tiny neighbour samples.
- **Siete Iglesias** (WDPA Cat VI community, 85pts, 2,557m): 0% loss vs NCI neighbours 0.3% at 2,711m. Landscape effect.

### D3: Governance regression (Nacional + ONG vs Subnacional; Comunidad EXCLUDED — complete separation, 0 events/350pts)
Nacional/ONG no significant loss diff vs Subnacional. Both more stable forest: Nacional OR=1.88 (p=0.006), ONG OR=3.13 (p=0.001).

### Honest governance conclusion
No evidence any governance type outperforms others on deforestation after terrain control. Geographic segregation by elevation prevents separating governance from landscape. Suggest network-wide multi-AOI analysis.

## 9. WDPA QUALITY FILTER (MAJOR REVISION)

### Overlap diagnostic (`overlap_diagnostic.R`)
- WDPA: 4 overlap pairs, 3 NESTED, 42.3% area inflation. Same parks under different designations: Sangay=Parc national Sangay (World Heritage); Yacuri=Sistema Lacustre Yacuri (Ramsar); Podocarpus=Sistema Lacustre Lagunas del Compadre (Ramsar).
- NCI: 33 overlap pairs, 18.6% inflation — INTENTIONAL provincial-municipal hierarchy (ACUS Provincial Zamora Chinchipe contains 16 municipal/ONG areas; ACUS Provincial Pastaza contains ACMUS Fuentes de Agua). Runahurco pair = boundary-update duplicate.
- **Impact: sampling/matching/DiD NOT affected** (used dissolved unions + zone_broad + largest=TRUE). Only map labels cosmetically affected.

### WDPA IUCN classification (from wdpa_aoi DESIG_TYPE + IUCN_CAT)
- **Strict national (KEPT): DESIG_TYPE=="National" & IUCN_CAT in Ib/II/IV** = 9 areas, 5,967 km², 2,912 pts. Parque Nacional (II)×5, Reserva Biológica (Ib)×3, Refugio de Vida Silvestre (IV)×1. Names: Ichigkat Muja-Cordillera del Cóndor, Cerro Plateado, Yacuri, El Quimi, El Zarza, El Cóndor, Sangay, Podocarpus, Llanganates.
- **International (DROPPED, nested dup):** 3 areas, 2,807 km² — World Heritage + 2 Ramsar.
- **Community Cat VI (DROPPED):** 6 areas + 2 indigenous, 569 km². After NCI subtraction only Siete Iglesias remains (85 pts). Yacuambi→NCI, Tiwi Nunka→NCI. WDPA-Community NOT viable as independent comparison zone (1 area).
- **Decision:** filter WDPA to strict state-managed only. Community WDPA treated descriptively via buffer comparison. Rationale: international designations are recognition layers on national parks (managed by national authority, not separately); Cat VI community areas are conceptually closer to NCI than to state parks — including them would blur the NCI-vs-state-protection comparison.

### Filter patch script: `script_wdpa_filter_patch.R` (4 parts)
1. Reclassify 179 WDPA pts (94 international + 85 community) → but net 88 flagged "Excluded" in dat_v2_filtered.csv.
2. Re-run B1 diagnosis with WDPA-Strict (2,912 pts) → `*_filtered.csv/png` outputs.
3. Add Siete Iglesias to buffer_comparison.csv.
4. Update zone map (9 strict areas only).
- **Filtered results barely changed** — filter cleaned methodology, not findings.

## 10. KEY DECISIONS (PRESERVED)

1. dist_settlement excluded (SMD≈0.028). 2. Ecoregion soft covariate (exact match lost 419 pts). 3. Full matching over NN. 4. Hansen `.unmask(0)` critical. 5. CHIRPS pentad→annual. 6. Fire null after matching = terrain placement, report honestly. 7. Placebo failure = pre-existing community stewardship, report honestly. 8. Comunidad excluded from regression (complete separation). 9. NCI vs WDPA: regression only, NOT matching (terrain gap 600m elevation too large). 10. WDPA filtered to Cat Ib/II/IV national only. 11. GLAD GLCLUC change layer encodes gain type directly by pixel value. 12. Governance regex: subnacional before nacional.

## 11. ALL SCRIPTS

| Script | Purpose |
|---|---|
| `script_A1_sampling_v2.R` | Stratified sampling 13,900 pts by governance |
| `script_A2_gee_extraction_v2.js` | GEE extraction (Hansen v1.13 + GLAD GLCLUC + FIRMS + covariates) |
| `script_B1_diagnosis_v2.R` | Three-zone diagnosis with controlled gain metrics |
| `script_C1_matching_did_gov_v2.R` | Unified: NCI-vs-Unprot matching+DiD, governance matching+buffer+regression (799 lines) |
| `overlap_diagnostic.R` | WDPA/NCI within-layer overlap detection |
| `script_wdpa_filter_patch.R` | WDPA quality filter + B1 re-run + Siete Iglesias + map update |
| `fig1_zone_map_v3.R` | Two-panel map (left) + coloured grouped legend (right), WDPA-strict filtered |

## 12. FINAL REPORTS (in /mnt/user-data/outputs/)

- **`NCI_Conservation_Effectiveness_Report_v2_expanded.pdf`** — 19-page PDF, filtered WDPA, written fresh (no "after filtering" language). Study area map Fig 1, 3 method boxes (PSM/DiD/Andam placebo in plain language), 12 figures, 6 sections + 19 refs.
- **`NCI_Conservation_Effectiveness_Report_v2.docx`** — 14-page editable Word version (Calibri, docx-js), all 12 figures embedded, same content.

### Report references (19)
Abadie&Spiess 2022, Andam 2008, Blackman 2017, Dinerstein 2017, Farr 2007, Ferraro&Pressey 2015, Funk 2015, Geldmann 2019, Giglio 2016, Hansen 2013, Ho 2011, Joppa&Pfaff 2009, Meijer 2018, Nepstad 2006, Nolte 2013, Potapov 2022, Rosenbaum 1991, Stuart&Green 2008, Tatem 2017.

## 13. MAP FILE NOTES (fig1_zone_map)

Final map = two-panel patchwork: map left (60%), custom legend right (40%). Legend has 3 coloured squares (green NCI / blue WDPA-strict / tan unprotected) each with header (area+%) and numbered area list below. NCI labelled >200km², WDPA-strict labelled >50km². Numbered white dots + ggrepel white label boxes with leader lines. WDPA loaded WITHOUT clean_names to keep uppercase DESIG_TYPE/IUCN_CAT/NAME. Common bugs fixed: st_sf needs st_geometry() wrapper; can't use paste0() as name inside c() (build named vector with setNames first); axis.title=element_blank() to remove x/y labels.

## 14. PENDING / FUTURE

- [ ] Dashboard integration: pre-computed 1km grid moving-window architecture discussed, NOT built. Only descriptive Step-1-equivalent metrics feasible per arbitrary polygon (not matching/DiD). Existing biodiversity dashboard at project files (app.R, global.R, mod_*.R) — parquet pipeline pattern identified.
- [ ] Replicate framework for Peru, Colombia, Bolivia, Mexico AOIs.
- [ ] 2030 DiD re-run with 10-15 post-establishment years.
- [ ] Community survey to validate pre-existing stewardship hypothesis.
- [ ] Network-wide multi-AOI governance analysis (to separate governance from elevation).

## 15. SOFTWARE

R 4.5: tidyverse, sf, terra, MatchIt, cobalt, sandwich, lmtest, ggrepel, patchwork, janitor, stringi, arrow. GEE JavaScript. Python reportlab (PDF). docx-js/node (Word). LibreOffice (docx→pdf preview).

---
*End of v2 session summary. All analytical results are final. Reports complete in both PDF and DOCX. Ready to continue with dashboard, other-country replication, or refinements.*
