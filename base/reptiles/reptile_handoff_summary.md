# NCI Biodiversity Dashboard — Reptile analysis: handoff summary (15 Oct 2026)

Paste or attach this at the start of a new chat. The full decision log is in the project doc `claude/reptile_integration_design.md`.

## 1. Goal and status

- **Goal.** Build the reptile part of the NCI Biodiversity Dashboard and **Report No. 04 (Reptiles)**, following the mammal pipeline and Report No. 03.
- **Status.**
  - All analyses are done.
  - A Word draft exists: `NCI_Report_04_Reptiles_DRAFT.docx`, 21 pages. It has a cover, Key findings, sections 1–12, a glossary and references.
  - The dashboard module (`global_reptiles.R`) has **not** been started.

## 2. Data sources

| Role | Source |
|---|---|
| Taxonomy (backbone) | The Reptile Database (RDB), checklist of 17 June 2026, plus its 2023 synonym export |
| Range maps (richness) | **GARD 1.7** (Caetano et al. 2022) |
| Second range source + attributes | IUCN Red List range maps and API v4: category, trend, threats, elevation, countries |
| Occurrences | GBIF download, **DOI 10.15468/dl.y3q8gb** (8 Oct 2026), 1,026,465 raw records |
| Area of Habitat | **None exists for reptiles.** The range-restricted map stacks GARD range maps instead (decision of 10 Oct). |
| Spatial layers | 185 NCI Protected Areas (`pa`), 14 Programs, 62 Projected 2030, five countries, WDPA (3,474 units), KBA (889) |

## 3. Key decisions (do not change without discussion)

1. **Richness basis = GARD only (7 Oct).** Every species count in the report uses GARD: 752 species in NCI areas, not the 755 of Report No. 01.
   - The difference of three is taxonomic: three GARD name pairs are now single species in RDB 2026.
   - IUCN supplies **attributes only**: Red List category, trend, threats, elevation and the endemism test.
   - The pipeline keeps three bases in the `basis` column: `gard`, `iucn` and `combined` (GARD plus species mapped only by IUCN, such as sea turtles).
   - Combined richness in NCI areas = 768 species.
2. **WEGE is on the combined basis on purpose,** so that threatened sea turtles count toward priority. The Methods section says so.
   - Formula (Farooq 2020): sum of sqrt(range fraction) × EP over CR/EN/VU species.
   - EP weights: CR 0.9688, EN 0.4276, VU 0.0513.
3. **Endemic** = found in a single NCI country. The IUCN country list is used first; otherwise ≥ 98% of the GARD range must lie in one country.
4. **Range-restricted** = global GARD range < 10,000 km².
   - This follows the KBA rule: the lowest quartile, with a floor of 10,000 km².
   - The measured five-country quartile is only ~2,100–2,500 km², so the floor applies.
   - It is not comparable with the mammal threshold (20,000 km² of AOH).
5. **Occurrence cleaning.** Record funnel:
   1,026,465 → 1,002,537 → 939,894 → 934,714 → 933,664 (valid RDB names) → 916,317 (introduced species removed) → **913,769** (country plausibility).
   - Out-of-country **specimens** are never counted.
   - Out-of-country **human observations** are counted unless marked `reject` in `reptile_occ_country_review_decisions.csv`: 48 keep, 37 reject.
6. **Survey adequacy** = coverage ≥ 0.80 (Chao & Jost 2012), ≥ 20 detections and ≥ 5 cells of 1 km. Richness is estimated with Chao2.
   - The four detection groups are lizards, snakes, fossorial species, and turtles & crocodilians.
7. **Range-restricted map = option (a):** the GARD ranges of range-restricted species stacked on a 1-km grid (Mollweide projection).
   - The caption must say "range maps", never "habitat".
8. **Per-unit richness (section 7) uses the GARD basis and reports the median as well as the mean (13–14 Oct).**
9. **Table 1 shows both GARD and IUCN richness**, as the mammal report did (14 Oct). All other Table 1 columns use GARD.

## 4. Headline numbers (NCI Protected Areas, GARD basis unless stated)

**Species and families**
- 752 predicted species in 39 families; 452 confirmed by records, in 35 families, from 8,827 records.
- Snakes 398, lizards 306, turtles 32, crocodilians 8, worm lizards 8.
- Largest families: Dipsadidae 200, Colubridae 87.

**IUCN range maps (Table 1)**
- IUCN maps place **648** species in NCI areas; **568** are predicted by both sources.
- **184 species are predicted by GARD only.** 74 have no IUCN map (46 never assessed); for the other 110, the IUCN map does not reach an NCI unit.
- **80 species are predicted by IUCN only.** 16 have no GARD map (the 5 sea turtles, *Hydrophis platurus* and others); 64 have GARD ranges that stop just short of an NCI unit.

**Table 1 by layer (GARD / IUCN)**

| Layer | GARD | IUCN |
|---|---|---|
| NCI Protected Areas | 752 | 648 |
| Programs | 678 | 562 |
| Projected 2030 | 585 | 506 |
| Five countries | 2,074 | 1,753 |
| WDPA | 1,863 | 1,584 |
| KBA | 1,923 | 1,639 |

**By country** (predicted / confirmed): EC 382/318, PE 295/55, CO 272/151, BO 159/9, MX 94/34. Peru and Bolivia are badly under-surveyed.

**Records against range maps**
- 400 of 752 predicted species (53%) are confirmed.
- Precision 0.81, recovery 0.49.
- Recovery per reserve follows the number of records (Spearman 0.95).
- ACUS Provincial de Pastaza alone holds 42% of all records.

**Survey adequacy**
- 22 of 464 area × group combinations are adequate.
- Across those, 569 species were observed against 790 estimated (72%).

**Red List**
- 77 threatened species predicted, 35 of them confirmed.
- Turtles are the most threatened group: 12 of 22 assessed species (55%).

**WEGE**
- ACMUS San Lorenzo leads with 1.239. This comes from *Tantilla petersi* (CR) and *Enyalioides altotambo* (EN).
- Cóndor Andino is second with 0.363 (*Holcosus orcesi*, CR).

**Endemics**
- 233 predicted.
- Mexico's four areas are the most endemic-rich: El Chirimole 32, Monte Mojino 31, Tacuichamona 30, La Colorada 28.

**Range-restricted species**
- 131 predicted, 64 confirmed.
- 137 reserves hold at least one; ACUS Zamora Chinchipe holds the most (22).
- 30% are DD or NE and 34% are threatened. 25 of the 44 range-restricted Dipsadidae are *Atractus*.

**Range-restricted map (1 km)**
- Peak inside NCI: 11 species (Zamora Chinchipe / ACMUS Zamora / San Francisco).
- Peak across the five countries: 17 species on the western slope of Pichincha, Ecuador, outside any NCI area. This is the gap story.

**Networks (section 7)**
- NCI holds 36% of the five-country reptile species (mammals 57%, birds 72%).
- Species per unit, GARD basis:

  | Network | Median | Mean |
  |---|---|---|
  | NCI | 62 | 71 |
  | WDPA | 82 | 81 |
  | KBA | 73 | 75 |

- NCI units are not richer per unit, but the small reserves hold the narrow-range species.

**Global responsibility**
- Genera: *Polychrus* 7/8, *Podocnemis* 5/6, *Riama* 12/15.
- Family: Hoplocercidae 12/22.

**Threats**
- Agriculture is the main threat in all 185 areas.
- Species targeted by hunting or collecting (IUCN code 5.1.1) occur in every area.

**New species**
- 73 predicted species were described in 2000 or later; 22 of them are NE.
- 25 confirmed species have no range map at all.

**Mapping gap**
- About 10% of the RDB species of the five countries have no range map.
- So every richness figure is a floor.

## 5. Scripts (R; copies in the project's `claude/` folder)

Run order:
1. `reptile_taxonomy_helpers.R` — name-matching functions; sourced by the other scripts.
2. `build_master_data_reptiles_v3.R` — ranges, taxonomy, IUCN and metrics. Main outputs:
   - `rept_spp_master`
   - `reptile_species_by_area_long`
   - `rept_metrics_combined`
   - `table01_reptiles_both_bases`
3. `reptile_gbif_download_v1.R`, then `build_master_data_reptiles_occ_v1.R` (v1.5) — occurrence cleaning, effort, adequacy, precision and recovery.
4. `fig_reptiles_ranges_v1.R` and `fig_reptiles_occ_v1.R` — infographic figures and numbers.
5. `fig_reptiles_rr_map_v1.R` (v1.1) — range-restricted maps, GeoTIFFs and `rr_map_numbers.csv`.
6. `build_report_tables_reptiles.R` — tables T01–T17, T14b (species per unit) and `report_numbers.csv`, written to `Docs/Report_supp/Reptiles/report_tables/`.

The Word draft is built outside R (Node docx-js plus a Python data step): A4 page, Roboto font, navy 1B0F8C.

Your hand-edited files (on Z:, under `Data/Lists/List of Reptiles/`):
- `reptile_manual_synonyms.csv` — 19 resolved names
- `reptile_occ_country_review_decisions.csv`

## 6. Open items

**In the report (you)**
- Replace the 5-km five-country range-restricted map with the 1-km version.
- Insert the Canva range-restricted page and the infographic pages.
- Add the IUCN Red List version and date.
- Check that *Tantilla petersi* and *Enyalioides altotambo* are really known from San Lorenzo.
- In section 7, check that the richest NCI units are mostly Amazonian lowland reserves; otherwise delete that clause.
- Footnotes on the range page: the 752/755 note, and the tie at 9 threatened species (Zamora, Piñas, Loja, Puyango, Catamayo, Oña).
- Remaining red [EDIT] notes in the draft.

**Data and code (later)**
- `global_reptiles.R` for the dashboard. Show NE as its own category, and label the basis in every view.
- Fix the GARD *Phrynonax poecilonotus* → *P. sexcarinatus* mapping for South America; it needs a country rule.
- Fix 16 GARD names in the country layer that are not valid in RDB 2026 (they affect country totals only).
- Add gender-agreement matching (-us/-a/-um) to the name crosswalk.

**Ideas not yet used**
- CITES appendix per species (`rcites` package): relevant to the reptile trade.
- Elevation-refined range maps (option b): 99 of the 131 range-restricted species have IUCN elevation limits.
- A newer synonym export from the Reptile Database.

## 7. Working style (project instructions)

- Think thoroughly; be critical but kind; propose new ideas.
- The user is an amateur R coder: give the exact sections and lines changed, and whole scripts when practical.
- Write for donors and the general public.
- Tools: R, ArcGIS Pro, Excel, Word, Canva.
