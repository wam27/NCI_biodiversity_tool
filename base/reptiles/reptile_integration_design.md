# Reptile Integration — Design Notes

**Status (2026-10-06, v3):**
- `build_master_data_reptiles_v3.R` replaces v2.
- v3 was rebuilt after testing on the **real** files on Z:, read through the attribute tables only:
  - GARD 1.7
  - IUCN `REPTILES_PART1/2`
  - Reptile Database checklist (June 2026), the 2023 synonym CSV and the `RD_<country>.csv` lists
  - the earlier `Reptiles_MCEPB_2117.csv` and `Reptiles_in_CA.csv`
- The spatial run (geometries) has **not** happened yet. It must run on the user's machine.

**v3.1 (same file name):**
- **First real run.** It completed sections 1–4 on the real data:
  - 2,122 GARD species and 1,808 IUCN species in the study region.
  - Only 2 GARD names ambiguous.
  - Computed areas match GARD's `area` field (ratio 1.000 on 2,004 species).
- **Crash and fix.** The run then crashed while merging multi-piece IUCN ranges (GEOS "unable to assign free hole to a shell", near the 180° meridian). Fixes:
  - geometries are repaired again after projection;
  - species are merged one at a time with a repair ladder (`safe_union`);
  - overlap areas use the same ladder (`safe_inter_km2`).
  A species that cannot be repaired is named in the console instead of stopping the run.
- **Range cache.** Reading the ranges took 24 minutes over Z:, so they are now cached (`cache/ranges_read_v3.rds`).
- **Faster global quartile.** It now reads GARD's `area` column from the `.dbf` table.

Files:
- `claude/build_master_data_reptiles_v3.R`
- `claude/reptile_gbif_download_v1.R`
- `Z:/NCI_2026/Data/Lists/List of Reptiles/reptile_manual_synonyms.csv` (17 names to complete by hand)

## 0f. First real occurrence run (v1) and the v1.1 fixes (8 Oct 2026)

**v1 run completed in 4 min.** Main results (NCI areas = `pa` layer, GARD basis):
- 8,838 records. 116 of the 185 areas have at least one record; median 2 records per area.
- Records are very concentrated: one area (PA_0122) holds 3,732 records (42%).
- 461 species recorded vs 752 predicted. Precision 0.80, recovery 0.49.
- Only 14 areas have at least one detection group that counts as adequately documented. By group, the area × group combinations rated adequate: 13 lizards, 5 snakes, 2 fossorial, 1 turtles & crocodilians.

**Problems found by auditing the v1 outputs (fixed in v1.1):**
1. **Invalid names were counted (bug).** `crosswalk_names()` keeps an unresolved name under its own spelling. The occ script then kept every non-NA name, so 41 invalid names entered the counts.
   - About 20 are fossil species: Titanoboa, Gavialis colombianus, Purussaurus-era crocodilians from La Venta and Pebas.
   - These records are tagged PRESERVED_SPECIMEN or MATERIAL_CITATION, not FOSSIL_SPECIMEN, so the download filter missed them.
   - Fix (step 5a): a record counts only if its name is a valid RDB 2026 species. Removed names go to `occ_names_not_valid_removed.csv`.
2. **Out-of-country records.** 246 species × country pairs are neither listed by RDB for that country nor predicted there by any range map. Examples:
   - pets and zoo animals entered as wild (Vipera berus and Chamaeleo calyptratus in MX, Bungarus in CO/EC);
   - old broad names (Mabuya mabouya and Lampropeltis triangulum in all countries, Chelydra serpentina in CO/EC, Epictia albifrons);
   - US species in MX;
   - a few genuine new records and recently described species missing from the RD country lists (Nov 2025 export).
   - Fix (step 5c): a record must be expected in its country, meaning it is in an RD list or a range map, or in `reptile_occ_country_whitelist.csv` (sci_name, iso2, note). Removed records go to `occ_out_of_country_review.csv`, with a GBIF link for each pair.
3. **More introduced species:** Hemidactylus angulatus (CO), H. parvimaculatus (MX), Anolis cristatellus (CO, MX), and Anolis sagrei outside MX.
4. **Spelling:** GBIF's Erythrolamprus epinephalus is now epinephelus in RDB 2026. Fixed in `OCC_NAME_FIXES`, which is applied to both GBIF names and RD lists.
5. **Still open:** RDB 2026 has no Phrynonax polylepis (the synonym table points nowhere). Five NCI areas in EC are affected. Check RDB and add the name to `OCC_NAME_FIXES` if it is now P. poecilonotus.

**Expected effect on NCI areas:** about 21 area-species pairs drop, and recorded species go from 461 to about 449.
- Of the 373 recorded-not-predicted pairs, 283 (76%) are species that GARD maps in the same country but whose polygon misses the area (range-edge gaps). The fixes leave these unchanged; they are the genuine "map vs field" signal.
- Cache renamed to `cache_clean_records_v2.rds`, so the next run rebuilds it automatically (about 2 minutes).

**v1.2 (8 Oct 2026): museum specimens.** The user proposed dropping all preserved specimens. Measured share of specimens in the v1 run:
- 46% of all records (MX 61%, PE 52%, EC 37%, BO 28%, CO 15%);
- 33% of records inside NCI areas, where 8 areas are known only from specimens.

Decision: a record class instead of a blanket drop.
- A specimen is **trusted** if it comes from a national collection (`TRUSTED_INSTITUTIONS`, a starter list), or if it passes three checks: year ≥ 1950, a stated georeference precision, and no GBIF coordinate flag.
- `SPECIMEN_MODE` chooses which records count: `trusted` (default), `all` or `none`.
- Section 6b prints the cost of each mode and writes `occ_specimen_sensitivity*.csv` and `occ_specimen_institutions.csv`.
- No new GBIF download is needed, because every field used is already in the download.

**v1.3 (8 Oct 2026): the user decided to count human observations only.** `SPECIMEN_MODE` now defaults to `"observations"` (`OBS_BASIS` = HUMAN_OBSERVATION). `TRUSTED_INSTITUTIONS` was rebuilt from the real institution codes in the file, and long names are matched by the acronym in brackets.

Measured on the v1.1 data for NCI areas (`pa` layer):

| Mode | Species recorded | Threatened | Endemic | Areas with records |
|---|---|---|---|---|
| all | 449 | 38 | 108 | 116 |
| trusted specimens + observations | 443 | 37 | 106 | — |
| human observations only | 316 | 3 | 59 | 93 |

- Out-of-country records are 2,743 in all, 78% of them specimens. That is only ~0.5% of the ~437k specimens.
- Threatened species collapse under observations-only because iNaturalist blurs their locations, which removes them at the 10-km filter.
- QCAZ alone documents 75 of the 133 species lost.
- Recommendation given to the user: use `trusted`, and report the observations-only numbers as a sensitivity check.

**v1.4 (8 Oct 2026): rule for out-of-country records (user decision; clarifies v1.3).** The user's concern was only the out-of-country review list, so `SPECIMEN_MODE` is back to `"all"`.

**Verification.** I fetched one record per species × country pair from the GBIF API: 243 of 264 came back, the rest were rate-limited.
- **Specimens were overwhelmingly wrong.** Examples:
  - MCZ "Europe" specimens (Vipera berus, Lacerta agilis, Zamenis, Acanthodactylus) placed in Sonora;
  - 1858–1873 SMNS specimens at Mexico's centroid (24.367, −101.733);
  - old broad names (Mabuya mabouya, Epictia albifrons, Erythrolamprus cobella);
  - exotics: Chlamydosaurus in Jalisco, Scincus on Malpelo, Emoia in Arequipa, a zoo Phelsuma, and a Plestiodon "from a tourist's backpack".
  - Only a few recent national-collection border records looked plausible (IAvH Bachia lineata in Arauca 2015, QCAZ samples in northern Peru).
- **Human observations were mixed:** 85 pairs. 38 look plausible (border records and new species), 10 need checking, and 37 are wrong:
  - escaped pets and pet-trade turtles;
  - company monitoring with impossible IDs (Agropecuaria Aliar recorded Bungarus, Emys and Hemorrhois in Meta);
  - old names (Mabuya mabouya, 84 records; Lampropeltis triangulum; Chelydra serpentina).

**Rule (section 5c):**
- Out-of-country specimens are never counted.
- Out-of-country human observations are counted unless their pair is marked `reject` in `Data/Lists/List of Reptiles/reptile_occ_country_review_decisions.csv`. Decisions are keep / check / reject / keep_all, with a reason and an example URL. The file was written to the user's folder.
- Pairs not yet in the file are treated as keep and printed as "not reviewed".

The cache is now `cache_clean_records_v4.rds`. gbifID is read as text.

**v1.4 real run (8 Oct 2026): final occurrence numbers.**

Filter funnel (records): 1,026,465 → 1,002,537 → 939,894 → 934,714 → 933,664 (valid names) → 916,317 (introduced removed) → **913,769** (country check).
- In the decisions file the user changed the 10 "check" pairs to keep: 48 keep, 37 reject. 195 human observations are rescued.

Results for NCI areas (O = occurrences, R = range maps):
- Records: 8,827. 116 of 185 areas have at least one record; the median is 2 per area.
- Species: **452 O vs 752 R**. 400 are in both sources, 352 are predicted but not yet confirmed, and 52 are confirmed but not on the range maps (26 of those have no map at all).
- Families: 35 O vs 39 R.
- Threatened 38 O vs 77 R. Endemic 108 vs 233. Range-restricted 77 vs 131.
- By country, O / R: EC 318/382, CO 151/272, PE 55/295, MX 34/94, BO 9/159. Peru and Bolivia are badly under-documented.
- Sources: museum specimens 63% of records, iNaturalist 31%, other field observations 6%. 130 species are known only from specimens.
- Acus Pastaza holds 3,729 records (42%). 14 areas have at least one group rated adequately documented.
- Network totals: precision 0.814, recovery 0.489.

`fig_reptiles_occ_v1.R` produces fig01–fig10 and `infographic_numbers_occ.csv` (O and R side by side, as in Report No. 2), written to `Docs/Report_supp/Reptiles/figures_occurrences/`. It was tested on the real tables; the maps were tested only on synthetic geometry.

**Manual synonyms resolved (8 Oct 2026).** The RDB website's species search only returns valid names; old names live in the synonymy, and the site blocks synonym-search requests from scripts. The June 2026 checklist xlsx has a "species-level changes" sheet that resolved 3 names. The rest were confirmed on the RDB species pages.
- bitectus→binotatus; nietoi→megapholidotus; nigrolineatus→festae; paravertebralis and umbrivagus→solitarius; stevepoei→nebuloides.
- Atractus: taeniatus→paraguayensis; tamaensis→pamplonensis (medium confidence); vertebrolineatus→indistinctus.
- Liolaemus erguetae→erroneus.
- Micrurus nebularis and pachecogili→ephippifer (medium).
- Sceloporus edbelli→cowlesi (medium; Lemos-Espinal puts it under S. consobrinus).
- Sonora annulatus→annulata. This is gender agreement only, so add -us/-a/-um matching to the crosswalk later.
- Storeria hidalgoensis→occipitomaculata.
- Thamnophis conanti→bogerti.
- Phyllodactylus andysabini→simpsoni (low-medium confidence).
- Also added Phrynonax polylepis→sexcarinatus and Erythrolamprus epinephalus→epinephelus.

The file was written as `reptile_manual_synonyms_filled.csv` because the original was open in Excel. The user must replace the original with it, then re-run the master. Occurrence script v1.5 rebuilds its cache automatically when `taxonomy_backbone.rds` is newer than the cache.

Phrynonax polylepis → P. sexcarinatus (Lopes & Passos 2023, Zootaxa 5244). This is now in `OCC_NAME_FIXES`.

**For the range master:** GARD's "P. poecilonotus" in South America corresponds to RDB 2026 P. sexcarinatus; RDB lists P. poecilonotus only for MX among the 5 countries. IUCN P. polylepis = P. sexcarinatus. Add both to `reptile_manual_synonyms.csv`. The GARD case is a concept split, so it needs a country rule: poecilonotus in MX, sexcarinatus in South America.

**Range master note (not urgent):** 16 GARD-mapped names in the country layer are not valid in RDB 2026 (e.g. Anolis bitectus, Micrurus nebularis, Sceloporus edbelli). None is in the 752 for NCI areas. They inflate country totals only, so fix them before `global_reptiles.R`.

## 0h. Report No. 4 (reptiles): readiness check against Report No. 3 (mammals), 10 Oct 2026

Both infographic pages were checked. The confirmed page is correct. The range page still shows 755: it must say 752, with the footnote. Its threatened bars also cut a 6-way tie at 9 (Zamora, Piñas, Loja, Puyango, Catamayo, Oña).

**Already available:**
- §2 overview by layer: table01 plus occ_table_layer_totals.
- §2.1 per country, R vs O.
- §3 effort bins.
- §4 IUCN composition, R and O.
- §4.3 trends.
- WEGE per area (rept_metrics_combined$wege).
- Endemic and range-restricted counts.
- §7 KBA/WDPA species totals.

**Needs a new `build_report_tables_reptiles.R`:**
- §2.2 map–record agreement: precision in reserves with ≥ 20 recorded species, and reserve-species records outside the maps.
- §3 adequate inventories, adding a Chao incidence estimate.
- §4.1 WEGE top 10 with a confirmed column.
- §4.2 threatened species by family and by group (lizards, snakes, amphisbaenians, turtles, crocodilians).
- §5 DD/NE, including the assessment status of range-restricted species: 39 of 131 are DD or NE.
- §6.1 endemic-rich areas.
- §6.2 range-restricted composition, and reserves with ≥ 1.
- §6.3 global responsibility: NCI species ÷ world species per family/genus, from the RDB 2026 checklist.
- §8 threats and conservation actions per area, from IUCN threat codes: 349 of 752 species have codes. Reptile-specific threats: pet trade (5.1.1) and road kill.

**Reptile-specific additions:**
- Species described recently: 73 since 2000, and 0 since 2020 in GARD. Newer species are found only in occurrences.
- 291 RDB species with no range map.
- Sea turtles and the marine component.

**AOH:** no reptile AOH comparable to Lumbierres et al. 2022 exists. The ESSD 2026 preprint is 10 km and ecoregion-level, so it is not usable at reserve scale. Options:
- (a) stack the GARD polygons of the 131 range-restricted species;
- (b) elevation-refine those polygons with IUCN elevation limits and a DEM (99 of 131 have limits);
- (c) full AOH using the Lumbierres method (Jung habitat map plus the IUCN habitat crosswalk).

## 0k. Per-unit means and Table 1 (13–14 Oct 2026)

**Per-unit means now on the GARD basis, with medians** (new table T14b). The old means were on the combined basis; switching moved them by only 1–2 species, so the conclusion held.

| Network | Median (GARD) | Mean (GARD) | Old mean (combined) |
|---|---|---|---|
| NCI | 62 | 71 | 72 |
| WDPA | 82 | 81 | 82 |
| KBA | 73 | 75 | 77 |

**Table 1 shows both GARD and IUCN richness**, as for mammals. In NCI areas: GARD 752, IUCN 648, 568 in both.
- **GARD only: 184.** 74 have no IUCN map (46 NE); for 110 the IUCN map misses NCI areas.
- **IUCN only: 80.** 16 have no GARD map (the sea turtles and *Hydrophis platurus*); for 64 the GARD map misses NCI areas.

The other Table 1 columns stay on the GARD basis.

## 0j. Report No. 04 first draft (13 Oct 2026)

Delivered as `NCI_Report_04_Reptiles_DRAFT.docx` (20 pages). It follows Report No. 03's structure and adds "Key findings" and §10 "Species new to science". It embeds both infographic pages and the 1-km NCI range-restricted map; the five-country map is still a 5-km preview. Red "[EDIT]" notes mark the places to check.

**Corrections found while drafting:**
- 22 of the 73 post-2000 species are NE (not 59).
- 25 of the 44 range-restricted Dipsadidae are *Atractus*.
- The WEGE lead of ACMUS San Lorenzo comes from *Tantilla petersi* (CR, ~20 km² range) and *Enyalioides altotambo* (EN, ~15 km²).
- The second-ranked area, Cóndor Andino, is driven by *Holcosus orcesi* (CR, ~124 km²).

## 0i. Report tables and range-restricted map (10 Oct 2026)

**Decision:** option (a). The range-restricted page stacks the GARD range maps of range-restricted species (< 10,000 km²); there is no AOH map for reptiles. The caption must say "range maps", not habitat.

**New scripts:**
- `build_report_tables_reptiles.R`: tables T01–T17 and `report_numbers.csv`, written to `Docs/Report_supp/Reptiles/report_tables/`.
- `fig_reptiles_rr_map_v1.R`: two versions of the map, NCI species (131) and all five-country range-restricted species (780). It also writes GeoTIFFs and `rr_map_numbers.csv`, to `Docs/Report_supp/Reptiles/figures_rr/`.

Both were tested on the real tables. The map was tested at 5 km; production runs at 1 km.

**Key results** (NCI = 185 protected areas, GARD basis):
- **Coverage of the regional fauna:** NCI holds 36% of the five-country reptiles (mammals 57%, birds 72%).
  - Threatened 33%, endemic 23%, range-restricted 17%.
  - Mean species per unit: NCI 72, WDPA 82, KBA 77 (combined basis).
- **Records vs range maps:**
  - In the 26 reserves with ≥ 20 recorded species, maps predicted 79% of what was recorded.
  - 24% of reserve-species records fall outside the species' map.
  - 400 of 752 predicted species (53%) are confirmed.
  - Recovery per reserve tracks the number of records (Spearman 0.95).
- **Survey adequacy:** 22 of 464 area × group combinations are adequate (lizards 14, snakes 5, fossorial 2, turtles & crocodilians 1). Observed 569 vs 790 estimated (72%).
- **Red List:** 77 threatened predicted, 35 confirmed (45%). Turtles are the most threatened group: 55% of assessed species, 12 of 22.
- **WEGE:** ACMUS San Lorenzo leads (1.239), three times the next area (Cóndor Andino 0.363). For birds and mammals, Zamora Chinchipe leads.
- **Endemism:** country endemics 233 predicted (23% of the five countries' 1,028). Mexico's four areas are the most endemic-rich: El Chirimole 32, Monte Mojino 31, Tacuichamona 30, La Colorada 28.
- **Range-restricted species:**
  - 131 predicted, 64 confirmed. 137 reserves hold at least one (median 3); Zamora Chinchipe holds the most (22).
  - 30% are DD or NE, and 34% are threatened.
  - Map peak inside NCI: 11 species (Zamora Chinchipe / ACMUS Zamora / San Francisco).
  - Five-country peak: 19 species on the western slope of Pichincha, Ecuador, outside any NCI area. This is the gap story.
- **Global responsibility:**
  - Genera: Polychrus 7/8, Podocnemis 5/6, Riama 12/15, Bothrocophias 7/9, Synophis 7/9.
  - Family: Hoplocercidae 12/22.
- **Threats:**
  - Agriculture is the predominant threat in all 185 areas.
  - Species targeted by hunting or collecting (5.1.1) occur in all 185 areas (median 6).
  - Persecution affects 47 species, roads 33.
- **New species:** 73 of the predicted species were described in 2000 or later. 25 confirmed species have no range map at all, most of them described 2019–2023.

## 0g. Final infographic numbers, checked 9 Oct 2026

The user ran both figure scripts on the real data; the arrow-path fix works. All internal sums check:
- IUCN categories sum to the species totals (752 R; 452 O).
- Trends sum to the totals minus NE (706 R; 398 O).
- CR + EN + VU equals the threatened count (77 R; 38 O).
- 752 = 400 confirmed + 352 not yet confirmed. 452 = 400 + 52 confirmed but not predicted, of which 25 have no range map.

**Footnotes for the occurrence page:**
- Confirmed = GBIF occurrence download, DOI 10.15468/dl.y3q8gb, cleaned as described.
- Predicted = GARD 1.7.
- NE on the occurrence page includes 25 species with no range map, for which no IUCN category was linked.

## 0e. GBIF download done (8 Oct 2026)

- **Download:** key 0017289-260928105237408, **DOI 10.15468/dl.y3q8gb**. 1,026,465 records from 1,082 datasets; SIMPLE_CSV, 115 MB zip in `Data/Occurrences/REPTILES_GBIF/raw/`.
- **GBIF backbone (Oct 2026):** Squamata (11592253), Testudines (11418114) and Crocodylia (11493978) are each ranked CLASS. There is no Reptilia class, so downloading by the three groups was necessary.
- **Georeferenced records before cleaning:**

  | | Squamata | Testudines | Crocodylia |
  |---|---|---|---|
  | MX | 567,634 | 40,171 | 10,063 |
  | CO | 227,588 | 25,413 | 7,891 |
  | EC | 93,785 | 14,711 | 1,295 |
  | PE | 28,564 | 1,269 | 1,390 |
  | BO | 6,786 | 813 | 836 |

  Effort is very uneven: Peru and Bolivia hold about 4% of the records. Expect low recovery there. That reflects documentation, not absence of species.
- **Citation:** GBIF.org (8 October 2026) GBIF Occurrence Download https://doi.org/10.15468/dl.y3q8gb

## 0d. Occurrence pipeline v1 (8 Oct 2026)

**Range page review:** all panels verified against the data. Two open fixes:
- the headline still said 755 (must be 752, plus the footnote);
- five areas tie at 9 threatened species.

**New files:**
- `build_master_data_reptiles_occ_v1.R`
- `reptile_taxonomy_helpers.R`: the name-matching functions, extracted verbatim from the master, so GBIF and range names follow identical rules.

**Pipeline steps:**
1. Read GBIF SIMPLE_CSV (tab-separated, `quote = ""`).
2. Drop only fossil and living specimens. MATERIAL_CITATION is kept.
3. Taxonomy, via the helper and `taxonomy_backbone.rds`.
4. Uncertainty **audit** by threat status and iNaturalist share, then the ≤10 km filter.
5. CoordinateCleaner (optional package).
6. Remove introduced species (`establishmentMeans` plus a list; *Trachemys scripta* is native in Mexico).
7. Join records to the 6 layers.
8. Effort per area: records, 1-km cells, datasets, years, % iNaturalist, % specimens.
9. Sample coverage (Chao & Jost 2012) per area × detection group (lizards, snakes, fossorial, turtles & crocodilians). The mammal adequacy rule applies: coverage ≥ 0.8, ≥ 20 detections, ≥ 5 cells.
10. Predicted (GARD) vs recorded: precision and recovery.

**Outputs:** `occ_metrics_by_area`, `occ_table_layer_totals`, `occ_adequacy_area_by_group`, `occ_recorded_not_predicted`, `occ_records_in_areas`, `occ_filter_funnel`, `occ_uncertainty_audit`. Cleaned records are cached.

**Tested** on a synthetic GBIF zip.

## 0c. DECISION (7 Oct 2026): infographic richness = GARD only, 752 species

- **Richness panels use GARD ranges only** (`BASIS <- "gard"` in `fig_reptiles_ranges_v1.R`). IUCN supplies attributes only (category, trend, threats; endemism with the GARD fallback).
- **752, not 755.** These are the same species and the same ranges as Report No. 1. Three GARD name pairs are now one species each in RDB 2026:
  - *Mesoclemmys heliostemma* → *M. raniceps*
  - *Ptychoglossus festae* → *Alopoglossus festae*
  - *Micrurus catamayensis* → *M. bocourti*
- **Families: 39** (GARD naming): Dipsadidae 200, Colubridae 87. A bug that labelled *Atractus roulei* Colubridae is fixed in the master (needs a re-run).
- **GARD-basis page numbers (NCI areas):**

  | Measure | Value |
  |---|---|
  | Species | 752 |
  | By country | EC 382, PE 295, CO 272, BO 159, MX 94 |
  | Threatened | 77 |
  | Endemic | 233 |
  | Range-restricted | 131 |
  | Red List | LC 71.5%, VU 6.6%, DD 6.4%, NE 6.1%, NT 5.7%, EN 2.8%, CR 0.8% |
  | Trends | Unknown 50%, Stable 42%, Decreasing 7%, Increasing <1% |
  | Top richness | Pastaza 194 |
  | Top threatened | Zamora Chinchipe 14, San Lorenzo 13, Sur del Ecuador 11 |

- **Footnote for the page:** "752 species following the Reptile Database (June 2026) taxonomy; 755 under GARD 1.7 names. Ranges: GARD 1.7 (Caetano et al. 2022). Conservation status: IUCN Red List."

## 0b. v3.3: changes for the report figures and GBIF (7 Oct 2026)

Report No. 1 (Reptiles, Canva) was built from GARD with GARD family names. It shows:
- 755 species and 39 families (Dipsadidae 200, Colubridae 87);
- species per country (EC 384, PE 296, CO 272, BO 159, MX 94).

v3.3 keeps what those figures need:
- `family_report` (GARD/IUCN family, e.g. Dipsadidae) next to `family` (RDB 2026, where Dipsadidae is part of Colubridae);
- `area_country` on every presence row;
- `taxonomy_backbone.rds`, so the GBIF script reuses identical name rules.

**Figure-basis choice:** the GARD basis (752 species in NCI areas) is closest to the report's 755. The combined basis (768) adds the IUCN-only species: 6 sea turtles and the marine iguana among them. Label whichever is used.

## 0a. FIRST COMPLETE RUN (v3.1, 6 Oct 2026, 2 h 50 min), plus the v3.2 correction

**Run health:**
- 0 union fallbacks, 0 skipped overlaps, 0 failed IUCN lookups.
- 1,901 of 2,138 species are on the Red List.
- The GARD-basis richness reproduces the earlier `Reptiles_in_CA.csv`: identical in 164/185 areas, all within ±3, rho 1.00.

**Bug found in v3.1, fixed in v3.2:**
- IUCN locations mix country codes (`CO`) with regional codes (`CLM`, `ECU`, `GAL`, `MXN`…). Counting both made national endemics look like 2-country species: mammal bug #3 again.
- After the fix (estimated from the v3.1 outputs; v3.2 re-run pending), IUCN vs range-test endemism agreement rises from 79% to **92%**.
- `ENDEMIC_RANGE_SHARE` is calibrated to 0.98 (75 false-yes vs 56 false-no).

| Layer | Species (combined) | Threatened | Endemic v3.1 → **v3.2** | Range-restricted (≤10,000 km²) | DD | Not assessed |
|---|---|---|---|---|---|---|
| NCI areas (pa) | 768 | 81 | 125 → **234** | 132 | 48 | 47 |
| programs | 693 | 61 | 136 → **183** | 111 | 41 | 48 |
| potenciales | 600 | 44 | 74 → **129** | 66 | 29 | 33 |
| WDPA | 1,912 | 219 | 665 → **883** | 614 | 206 | 191 |
| KBA | 1,972 | 232 | 723 → **956** | 685 | 228 | 210 |
| 5 countries | 2,130 | 248 | 780 → **1,047** | 800 | 288 | 237 |

**What drives the 1,047 endemics (5 countries):**
- 867 are endemic according to IUCN; 180 are unassessed endemics found by the range test.
- By country: Mexico 541, Peru 166, Colombia 165, Ecuador 153, Bolivia 27.

**Threshold:**
- Measured 5-country quartile: 2,393 km² (n = 2,129). The KBA floor gives **10,000 km²**.
- Robustness: rho 0.98, with 27/30 top areas shared (mammals 0.93, 27/30).

**Top areas:**
- Richness: ACUS Provincial de Pastaza, 195 species (also the mammal richness leader).
- Priority: ACUS Provincial de Zamora Chinchipe, with 14 threatened, 22 range-restricted and 11 endemic species (v3.1 count). It also leads mammal and bird WEGE: three taxa, same answer.

**Mapping gap (293 RDB species with no map in the region):**
- **229** have no map anywhere (132 described or revised since 2016).
- **64** have a map that misses the 5 countries: introduced species, or polygons stopping at a border.

**Border spill-over:** 72 NCI-area species have at least one presence in an area whose country's RDB list omits them.

**Taxonomy note:** RDB 2026 lumps the 14 Galápagos giant tortoises into *Chelonoidis niger* (IUCN: VU), while IUCN assesses several of the old units as CR or EX. Taxonomy choice therefore lowers the threatened count. Say so in the report.

## 0. Real-data findings (Oct 2026) — the numbers that matter

**Range-restricted threshold.** GARD's own `area` field holds each species' global range in km². My computed areas match it, ratio 1.000.

| Species population | n | Lowest quartile | Median |
|---|---|---|---|
| World (all GARD) | 10,914 | 565 km² | 19,281 km² |
| **5 NCI countries** | 2,117 | **2,133 km²** | 36,212 km² |
| NCI protected areas | 755 | 29,488 km² | 273,065 km² |

- **The measured 5-country quartile (2,133 km²) is below the KBA floor**, so the KBA rule gives **10,000 km²**.
  - Mammals' measured quartile (20,000 km² AOH) happened to fall inside the KBA window. Both taxa follow the same rule.
  - At 10,000 km², 38% of the 5-country fauna and **132 of 755 NCI-area species** are range-restricted.
  - **137 of 185 NCI areas** hold at least one. Mammals: 139 of 185 at 20,000 km².
- **Robustness across the 185 NCI areas:**

  | Comparison | Spearman rho | Top-30 areas shared |
  |---|---|---|
  | 10k vs 15k km² | 0.98 | 27/30 |
  | 10k vs 20k km² | 0.95 | 22/30 |
  | 2.1k vs 10k km² | 0.80 | 21/30 |

  The pure 2,133 km² value is the least stable option.
- **The count of restricted species is unrelated to richness** (rho 0.07), so it adds genuinely new information.
- **Leaders:** ACUS Provincial de Zamora Chinchipe (23 restricted species) and ACMUS Zamora (18). Zamora Chinchipe also leads mammal WEGE.
- **Composition:**
  - *Atractus* (25), *Stenocercus* (18), *Anolis* (10), *Dipsas* (10), *Riama* (8)
  - by family: Dipsadidae 44 (now Colubridae in the RDB), Gymnophthalmidae 24, Tropiduridae 19
  - *Atractus* plays the role of *Thomasomys* for mammals: many species known from few specimens, so small ranges partly reflect ignorance (state this in the report).
- **Recommendation: 10,000 km²**, labelled "KBA rule (lowest quartile, floor 10,000 km²); measured quartile 2,133 km²".

**Taxonomy (2,117 GARD species of the 5 countries vs RDB 2026):**
- 1,983 match exactly.
- 118 are resolved by rules: synonyms, 2023→2026 chains, tie-breaks, spelling/gender variants, and **7 genus mergers**:
  - *Morunasaurus* → *Enyalioides*
  - *Trachyboa* → *Tropidophis*
  - *Varzea* → *Mabuya*
- **17 names (GARD + RDB lists) need a human.** These are mostly species lumped after 2023 (6 *Anolis*, 2 *Atractus*, 2 *Micrurus*, …). They are pre-filled in `reptile_manual_synonyms.csv` with a Reptile Database search link per name. The script applies that file before every automatic rule.

**Mapping gap.**
- The RDB country lists hold **2,299 species** for the 5 countries.
- **229 (10%) have no range map at all**: 2,054 have a GARD map and 16 have an IUCN map only.
- By country: Mexico 83, Peru 62, Colombia 58, Ecuador 45, Bolivia 20.
- Of the 229, 132 were described or revised in 2016 or later. Most of the 96 "old" names are species **elevated from a wider parent species** after GARD:
  - *Bothriechis nigroadspersus*, the *Holcosus* split, *Boa sigma*, *Erythrolamprus fraseri*
  - the parent's GARD polygon still covers them, unnamed.
- **Every reptile richness figure is therefore a floor.** This is a strong, honest donor message: one reptile in ten in these countries has never been mapped.

**Border spill-over.**
- 118 species that GARD places in the 5 countries are **not** on the RDB list for any of them. Examples:
  - Panamanian *Anolis* along the Colombian border
  - US species in northern Mexico
  - older concepts since split (*Anniella pulchra* in Baja is now *A. stebbinsi*)
- v3 flags each species–area presence that isn't backed by the country list (`listed_in_country`, `n_not_country_listed`). It flags; it doesn't delete.

**Other:**
- GARD still draws two **extinct** Galápagos tortoises (*Chelonoidis abingdonii*, *C. niger*). v3 removes EX/EW species from every count.
- The IUCN shapefile's own `marine` flag identifies the 9 marine/coastal reptiles of the region:
  - 6 sea turtles
  - *Hydrophis platurus*
  - *Amblyrhynchus cristatus*
  - *Crocodylus acutus*

  v3 uses these flags first.
- The earlier `Reptiles_in_CA.csv` (185 NCI areas, 755 GARD names) is used as a comparison printout, like `richness_mdd` for mammals.

## 1. Data sources

| Role | Mammals | Reptiles | Status (Oct 2026) |
|---|---|---|---|
| Taxonomic backbone | MDD v2.3 | **Reptile Database checklist, release 17 June 2026** | 12,650 species in 94 families. Every species has a family, order and author/year. 1,069 were described from 2021 onward. |
| Synonyms | MDD synonyms | **RDB synonym export, April 2023** | 49,691 rows. 35,052 are usable as binomials; the rest are trinomials, "var." forms and malformed entries. Of the 12,012 species the file calls "current", **248 are no longer valid in 2026**. Each is re-checked (§3). |
| Primary ranges | MDD polygons | **GARD 1.7** | Still the latest public release (Apr 2022, Caetano et al. 2022). Covers 10,914 terrestrial species. Its taxonomy is ~2021, so it predates most of the 1,069 recent species. |
| Parallel ranges | IUCN polygons | **IUCN reptile polygons** | Assessed species only. They also supply the marine species GARD excludes. |
| Status, threats, countries | IUCN API v4 | **IUCN API v4** | Same as mammals. |
| Occurrences | GBIF DOI download | **GBIF DOI download** | See §7. |
| Area of Habitat | Lumbierres 2022 | **none** | Range size = GARD polygon area. |

## 2. Range-restricted threshold: measured, with an external rule

**External reference found:** KBA Guidelines (IUCN 2019, §2.5.1). A restricted-range species has a range at or below the 25th percentile of its taxonomic group's range sizes. The value is never below 10,000 km² and never above 50,000 km². The mammal 20,000 km² (lowest AOH quartile of 5-country mammals) is the same method.

**What the script does (section 7b):**
- **Population:** species present in the 5 NCI countries, excluding marine-only species. This is the same as mammals. Setting `THRESHOLD_POPULATION = "pa"` uses NCI areas instead. I don't recommend that, because defining "rare" from NCI's own portfolio is circular.
- **Measure:** each species' **whole global** GARD range (IUCN range for IUCN-only species).
- **Value:** the lowest-quartile value, then clamped to the KBA bounds.
- **Context printed alongside:**
  - the quartile over NCI areas only;
  - the quartile over all ~10,900 GARD species worldwide (the strict KBA reading).
- **Saved** to `range_threshold_reptiles.csv`, so the dashboard label can read the actual number.
- **Robustness:** NCI areas are ranked by restricted-species count at the threshold and at 1.5×. The script prints the Spearman rho and the overlap of the top 30. The mammal equivalent gave rho 0.93 and 27/30.

**Honest caveats to carry into the report:**
- The reptile and mammal thresholds are **not comparable**. Mammals use AOH (suitable habitat only); reptiles use the range polygon, which also covers unsuitable habitat and is always larger. Each number is valid only within its own taxon.
- If the regional quartile falls below 10,000 km², the KBA floor applies. The script says which rule decided.
- **Some small reptile ranges reflect ignorance, not rarity.** A species known from 3 localities gets a small polygon. The script lists range-restricted species by family and genus: read it and check which are "known from the type locality only".

## 3. Taxonomy, tested on the real files

Backbone = 2026 checklist. Matching passes, in order:
1. **exact**: the name is a valid 2026 species.
2. **synonym**: the 2023 synonym resolves to one valid 2026 species. The 2023 target is re-checked in 2026 first; a re-mapped target is labelled `*_chained`.
3. **family guard**: of several candidates, keep the one in the same family.
4. **epithet tie-break**: the candidate that keeps the epithet. Nomenclature rule: the name stays with its type.
5. **genus transfer**: same or near-identical epithet, same family, unique.

Also:
- **"Same family"** also accepts the 2026 family of the source name's genus, plus aliases (Dactyloidae → Anolidae, Dipsadidae → Colubridae). Without this, every *Anolis* fails the guard.
- **Spelling and gender variants** (≤ 2 letters, same first 4 letters) are allowed only to re-check 2023 targets or genus transfers. They are never used to choose between different species, which was the flaw in the old v2 script.
- **The run stops if zero names resolve through a synonym** (mammal handoff §4.2).

**Real-data check** (3,000 random old names plus 20 hand-picked Neotropical names, 2 seconds):

| Result | Count |
|---|---|
| exact | 1,041 |
| synonym (incl. merges) | 1,717 |
| re-mapped 2023 → 2026 | 22 |
| epithet tie-break | 89 |
| family guard | 6 |
| ambiguous (for manual review) | 64 (was 166 before the tie-break) |
| 2023 target gone, unresolved | 39 |

20 of 20 sampled tie-break decisions were correct by eye. Examples:
- *Phenacosaurus heterodermus* → *Anolis heterodermus*
- *Pelamis platura* → *Hydrophis platurus*
- *Geochelone denticulata* → *Chelonoidis denticulatus*
- *Liophis epinephelus* → *Erythrolamprus epinephelus* (the 2023 file misspells the target)
- *Leptotyphlops macrolepis* → *Trilepida macrolepis*

**Split flag:** `possible_split_daughters` lists GARD species whose old concept the synonym file now partly assigns to other species. Their GARD polygon probably over-states the range. These are labelled "check", because misidentifications look the same in the file.

## 4. Lessons from `summary_mammals_for_dashboard.md` applied

| Handoff item | Reptile implementation |
|---|---|
| §4.1 Union, never sum | Layer totals are distinct-species unions. Per-area counts are labelled per-area only. |
| §4.2 "NE"-as-string trap | Three distinct states: `assessed`, `not_on_red_list` (NE), and `lookup_failed` (NA, never NE). The final run stops if any lookup failed (`FINAL_RUN = TRUE`). |
| §4.2 guard | `stop()` if no name resolves through a synonym. |
| §4.6 Marine flag | Not from IUCN `systems` alone. Order of rules: explicit marine list, then GARD membership (= non-marine), then `systems`, then unknown. |
| §4.7 WEGE | CR/EN/VU only, same weights as `compute_metrics_v4.R`. DD/NT/LC are excluded, not down-weighted. |
| §4.8 MATERIAL_CITATION | Kept in the GBIF download. |
| §3 Duality | Three bases are kept: `gard`, `iucn` and `combined`. Pick one per dashboard view and label it. |
| §6 Remove Conservation value | `biodiv_surplus_std` = NA. |
| §6 Single threshold | Reptiles get one measured threshold, like mammals. The bird tier columns are NA. |
| §6 "Not assessed" level | **Dashboard to-do:** `iucn_group` must show NE separately. Expect many unassessed reptiles. |
| §7 Show unassessed count | `n_unassessed`, `n_lookup_failed` and `n_outdated_assessment` per area. |
| Open item 4 (establishmentMeans) | Note added to the GBIF script: keep that column. |

## 5. Reptile-specific choices (unchanged from v1)

- **Combined basis** (GARD + IUCN-only species) is primary. **Your decision to confirm.**
- **Range-based endemism fallback** for unassessed species: ≥ 95% of the GARD range inside one NCI country. The script prints an agreement table with IUCN.
- **Sea turtles are `marine_coastal`** (they nest on beaches). *Hydrophis* is `marine_only`. The marine iguana is coastal.
- **The study region includes marine protected areas.**
- **IUCN assessments older than 10 years are flagged.**

## 6. Old script (`SpeciesList_Rept_IUCN_v2.R`): problems by line

| Lines | Problem | Fixed by |
|---|---|---|
| 35–40 | Loads all 10,914 GARD species worldwide, with no spatial filter | Regional species only |
| 56–77 | One API call per species with a 2 s pause, for all 10,914: about 6+ hours, no cache, a crash loses everything | Only ~2–3k regional species, with a per-species disk cache that resumes after a crash |
| 80 | 2023 synonyms used as the backbone | 2026 checklist as the backbone |
| 101–127 | Picks the closest-spelled name among candidates | Ordered passes, guards and tie-break |
| 162 | `restricted` assigned without `[i]`, so every loop overwrites the whole column | Rewritten |
| 179 | `rbind()` of tables with different columns errors | Rewritten |
| 175–176 | "Not found" written as "NE" | Separate `iucn_status` |
| 188 | latin1 output | UTF-8 output |

## 7. Occurrences: plan

- Download by order (Squamata, Testudines, Crocodylia).
- The 10 km uncertainty filter is applied only after an audit, because iNaturalist blurs threatened species by ~20 km.
- Detection guilds:
  - diurnal lizards
  - snakes
  - fossorial (amphisbaenians, blind snakes, *Atractus*)
  - turtles & crocodilians

  Snakes and fossorial species will likely mirror the mammals' bats: no area adequately documented.
- Keep `establishmentMeans`, and screen introduced species (*Hemidactylus frenatus/mabouia*, *Lepidodactylus lugubris*, *Indotyphlops braminus*, *Trachemys scripta*).
- Supplementary sources not in GBIF: BIOWEB/QCAZ (Ecuador), CORBIDI (Peru), Museo Noel Kempff (Bolivia).
- Dashboard framings to reuse from mammals:
  - precision vs recovery
  - record count shown beside confirmed richness
  - WEGE is not a richness proxy

## 8. Next steps

1. **Fill `reptile_manual_synonyms.csv`.** It has 17 rows. Look each name up on the Reptile Database with the link in `check_here` and type the valid 2026 name in `sci_name_2026`. Leave a row blank if unsure: blank rows are ignored.
2. **Run `reptile_gbif_download_v1.R`.**
3. **Run `build_master_data_reptiles_v3.R`** with `FINAL_RUN = FALSE`. Tip: copy the GARD and IUCN folders to a local disk first, because Z: is a network drive. Re-run until `lookup_failed` = 0. Then send back the console output, especially:
   - the `[check]` lines
   - the threshold table and the robustness line
   - the MAPPING GAP block
   - the spill-over list
   - the layer totals
4. **Then:** the occurrence cleaning script, `global_reptiles.R`, and the Taxon toggle.

## 9. Ideas

- **CITES appendix per species** (`rcites`). It is highly relevant to NCI's legality focus and reptiles are heavily traded.
- **Mapping-gap metric:** species described since 2021 that occur in the 5 countries but have no range map. Needs RDB distribution data (`letsRept::reptSearch` or the `reptiledb.data` package).
- **Newer synonym export.** Ask the Reptile Database (info@reptile-database.org) for a current synonym export. The chain logic copes with 2023, but 39 unresolved targets in a sample of 3,000 means roughly 1–2% of old names will still need a manual look.
