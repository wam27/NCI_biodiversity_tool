# Mammals — handoff for dashboard integration

**Purpose.** Everything needed to add mammals to the NCI biodiversity dashboard
that currently serves birds. Written to be read cold, without the conversation
that produced it.

**Project root:** `Z:/NCI_2026`
**Taxonomic convention:** this assessment is **MDD-led**. Read §3 before using
any threatened or endemic figure, because two valid answers exist for each.

---

## 1. Headline numbers — NCI Protected Areas (the `pa` layer, 185 units)

| Quantity | Value | Basis |
|---|---|---|
| Potential species | **815** | MDD ranges, marine-inclusive |
| — terrestrial | 787 | |
| — marine | 28 | 26 cetaceans + *Otaria byronia* + *Mesoplodon ginkgodens* |
| Confirmed species | **392** | GBIF occurrences |
| Occurrence records | 17,947 | |
| Families (potential / confirmed) | 54 / 48 | |
| Threatened (CR+EN+VU) | **76** | MDD layer — see §3 |
| — CR / EN / VU | 5 / 25 / 46 | |
| Threatened confirmed by records | 30 of the 76 (39%) | |
| Country-endemic | **117** | MDD layer — see §3 |
| — confirmed by records | 40 | |
| Data Deficient | 95 | |
| Not assessed (no IUCN counterpart) | 102 | |
| Range-restricted (<20,000 km² AOH) | 104 | |
| Units holding ≥1 range-restricted sp. | 139 of 185 | |

### Red List composition (`pa` layer)

| Category | Ranges (of 815) | % | Confirmed (of 392) | % |
|---|---|---|---|---|
| CR | 5 | 0.6 | 1 | 0.3 |
| EN | 25 | 3.1 | 12 | 3.1 |
| VU | 46 | 5.6 | 19 | 4.8 |
| **Threatened** | **76** | **9.3** | **32** | **8.2** |
| NT | 37 | 4.5 | 22 | 5.6 |
| LC | 505 | 62.0 | 302 | 77.0 |
| DD | 95 | 11.7 | 36 | 9.2 |
| NE (no counterpart) | 102 | 12.5 | — | — |

Both columns sum exactly (815 and 392). The confirmed column's 32 includes the
invasive hippopotamus; the native figure is 31, of which 30 are also predicted.

### Population trends

| Trend | Confirmed (of 392) | % | Predicted (of 815) | % |
|---|---|---|---|---|
| Unknown | 162 | 41.3 | — | 51 |
| Stable | 141 | 36.0 | — | 27 |
| Decreasing | 85 | 21.7 | — | 20 |
| Increasing | 4 | 1.0 | — | 2 |

**The two columns have different denominators and will not match.** Label them
separately in the UI or users will report it as a bug.

---

## 2. All six spatial layers

Layer codes are identical to the bird app: `pa`, `programs`, `potenciales`,
`kba`, `wdpa`, `country`.

| Layer | Units | Species (MDD) | marine | Species (IUCN) | Threat (MDD) | Threat (IUCN) | Endemic (MDD) | Endemic (IUCN) | Confirmed |
|---|---|---|---|---|---|---|---|---|---|
| `pa` | 185 | 815 | 28 | 674 | 76 | 65 | 117 | 101 | 392 |
| `programs` | 14 | 776 | 28 | 651 | 59 | 56 | 99 | 98 | 627 |
| `potenciales` | 62 | 697 | 31 | 581 | 57 | 58 | 87 | 75 | 224 |
| `kba` | 885 | 1,409 | 55 | 1,188 | 200 | 195 | 316 | 324 | 1,175 |
| `wdpa` | 3,767 | 1,415 | 55 | 1,175 | 201 | 184 | 319 | 312 | 1,082 |
| `country` | 5 | 1,430 | 55 | 1,215 | 203 | 201 | 322 | 338 | 1,302 |

Terrestrial = MDD minus marine: 787, 748, 666, 1,354, 1,360, 1,375.

**Every figure is a UNION across the units of a layer, never a sum.** See §4.1.

### NCI in context

NCI Protected Areas hold **57%** of the five-country mammal fauna and 58% of
what the national systems hold (birds: 72% in both). Threatened **37.4%**,
endemic **36.3%**. Mean species per unit: `pa` 145, `wdpa` 139, `kba` 127 — NCI
units are the richest of the three networks per unit.

---

## 3. THE DUALITY — read before wiring any threatened or endemic figure

Two range layers exist and they hold different species. **Neither is wrong.**

| | MDD layer | IUCN layer |
|---|---|---|
| Source | `cache/mdd_richness_summary.parquet` | `master_mammal_ranges_iucn.parquet` |
| Species, `pa` | 815 | 674 |
| Threatened, `pa` | 76 | 65 |
| Endemic, `pa` | 117 | 101 |

They share 61 threatened species. Fifteen are MDD-only — including four whales,
the manatee, Baird's tapir, the Andean cat and two Critically Endangered
primates. Four are IUCN-only.

**Rule for the dashboard: pick one basis per view and label it.** The report
quotes MDD throughout. Mixing them produced a sentence in an early draft that
divided an occurrence numerator by an IUCN denominator inside an MDD-led
section, and understated verification by ten percentage points.

A second consequence: the stored `n_threatened` and `n_endemic` columns in the
range parquet are **IUCN-layer and pre-synonym**. They differ from the MDD
figures for 170 of 185 units, by up to a factor of two (ACMUS Loja 6 vs 12).
Do not surface them as "threatened species" without recomputation.

---

## 4. Traps that have already cost this project rework

### 4.1 Union, never sum
Summing per-area `n_threatened` across the `pa` layer once gave **842**
threatened species against a true union of 71. A species in forty reserves is
counted forty times. Per-area counts are valid per area and must never be
aggregated by addition.

### 4.2 The `"NE"`-as-string trap
`mammal_mdd_species_resolved.csv` writes unmatched species as the **literal
string `"NE"`**, not `NA`. Any `coalesce()` that does not `na_if(x, "NE")` first
sees a non-missing value, never consults the synonym file, and silently returns
the old numbers.

Correct resolution order, from `fig_donut_815_v16.R`:

```r
cat_res_clean = na_if(na_if(cat_res, ""), "NE"),
category      = coalesce(cat_res_clean, na_if(cat_iucn, ""), "NE")
```

Skipping it gives **75 threatened and 111 unassessed** instead of 76 and 102.
Guard with `stop()` if zero species resolve through a synonym.

### 4.3 The nine manual synonyms are not in the pipeline
`mammal_manual_synonyms.csv` is applied in the figure scripts only.
`build_report_tables.R` does **not** apply it, so its CSV outputs differ from
the report by nine species. Apply the correction wherever categories are read.

### 4.4 Finding the right parquet
Matching on `wege` alone picks up an eBird table. Require **both**:

```r
all(c("wege", "richness_mdd") %in% names(arrow::open_dataset(p)))
```

### 4.5 `richness_incl_marine` is an IUCN column
Despite the name it counts IUCN-layer species, not MDD. It is *lower* than
`richness_mdd` for 183 of 185 units. It is not "MDD richness including marine".

### 4.6 Marine flag
Use `is_marine_only` or `marine_class` from `mam_spp_slim.parquet`. **Do not
derive it from `systems`**, which is `NA` for 4,627 of 5,881 species and returns
1 marine species where there are 28.

### 4.7 WEGE excludes DD, NT and LC entirely
`compute_metrics_v4.R` builds WEGE from **CR/EN/VU intersections only**:

```r
GE <- c(LC = 0.0009, NT = 0.0071, VU = 0.0513, EN = 0.4276, CR = 0.9688)
```

A Data Deficient species has no row in the intersections file and cannot affect
WEGE by any amount. This is exclusion, not a small weight — treating DD as a
nominal 0.0001 produced a spurious cascade of 143 units apparently changing rank.

### 4.8 `MATERIAL_CITATION` is a valid record
It means a specimen cited in literature, not a captive animal. Excluding it
would discard 24 bat records from `pa` and 1,558 from `country`. Only
`LIVING_SPECIMEN` and `FOSSIL_SPECIMEN` are non-wild, and there are none of
either.

### 4.9 Duplicate unit name: Pisaca
Two units share the name. **Área de Protección Hídrica** 24.5 km², 123 species;
**Reserva Privada** 4.1 km², 122 species. Report No. 01 gave 245, which is the
sum. Keep them separate and distinguish them in any dropdown.

### 4.10 `area_code` is a row index
`PA_0161` is feature 161 of the shapefile. Confirmed against the two Pisaca
units. The shapefile carries no code of its own.

---

## 5. Data sources

| File | Contents |
|---|---|
| `Data/Lists/List of Mammals/cache/mdd_richness_summary.parquet` | **The 815.** Per-area MDD lists. `area_code, norm_name, layer, pais, richness, spp_list, area_sqkm, area_ha` |
| `Data/Lists/List of Mammals/mammal_mdd_by_area.csv` | The same minus marine (787). Strict subset. Do not use for richness |
| `Data/Ranges/MAMMALS_IUCN/output_ranges/master_mammal_ranges_iucn.parquet` | 4,918 rows, 65 cols. `wege`, `richness_mdd`, `richness_incl_marine`, `n_marine_only`, `n_threatened`, `n_endemic`, threats, `needs_*` |
| `Data/Lists/List of Mammals/mam_spp_slim.parquet` | 5,881 species × 57 attributes |
| `Data/Occurrences/MAMMALS_GBIF/output/occ_records_in_areas.csv.gz` | 2,081,863 records. `gbifID, iucn_name, sci_gbif, family, layer, area_code, year, basisOfRecord, datasetKey, decimalLatitude, decimalLongitude` |
| `Data/Occurrences/MAMMALS_GBIF/output/occ_adequacy_area_by_guild.csv` | 1,110 rows: `area_code, norm_name, guild, n_species_obs, n_species_est, n_cells, n_detections, Q1, Q2, coverage, completeness, degenerate, adequacy` |
| `Data/Lists/List of Mammals/mammal_taxonomy_reconciliation.csv` | 1,430-row MDD↔IUCN crosswalk |
| `Data/Lists/List of Mammals/mammal_manual_synonyms.csv` | 213 rows; 9 resolve |
| `Data/Lists/List of Mammals/mammal_mdd_species_resolved.csv` | 1,375 rows, `category` (the `"NE"` trap) |
| `Data/Protected_Areas/NCI_CA/202510_NCI_UdC.shp` | 185 units |
| `Data/AOHs/Lumbierres_2022/Mammals/` | AOH rasters, 28 order folders, 100 m |
| `Docs/Report_supp/Mammals/report_tables/*.csv` | All verified outputs |

`mam_spp_slim.parquet` columns relevant to the dashboard: `sci_name, comm_name,
family, family_english_name, order, category, countries, range_area_km2,
population_trend, endemic, n_countries, min_elev, max_elev, systems, eoo_km2,
aoo_km2, is_forest_dependent, n_threats, threat_max_impact, thr_agriculture,
thr_hunting, thr_logging, …, needs_site_protection, needs_any_protection,
needs_harvest_mgmt, used_food, marine_class, is_marine_only`.

---

## 6. What the bird dashboard has that mammals must not

| Element | Action |
|---|---|
| `endemic_ebird`, `n_endemic_ebird` | **Remove.** No eBird for mammals |
| Boreal migrants | **Remove.** A bird phenomenon |
| `biodiv_surplus_std` (Conservation Value) | **Remove.** Area explains almost none of the variance in mammal richness (R² 0.058); it collapses to a raw species count on ranges and to survey effort on occurrences |
| Migration type / full / altitudinal / nomadic | Reduce. `movement_patterns` exists but mammal migration is marginal |
| Range-restricted `<50,000 km²` | **Change to `<20,000 km²`, applied to measured AOH** — see §7 |
| `modules/info_tooltips.R` | Contains "Top 15 **bird** families by number of threatened species". Several tooltips need rewriting |
| `iucn_group` `case_when` | Lumps NE into "Unknown". For birds that was ~2 species; for mammals it is **102**, plus 95 DD. Give "Not assessed" its own level or a quarter of the fauna vanishes into an unlabelled bucket |

---

## 7. What mammals need that birds did not

### Detection guilds and survey adequacy
Six guilds (Voss & Emmons 1996): volant, small terrestrial, arboreal cryptic,
fossorial, conspicuous terrestrial, aquatic. Adequacy = sample coverage
(Chao & Jost 2012) ≥ 0.80, ≥20 detections, ≥5 occupied cells.

**14 of 1,110 reserve-guild combinations are adequate.** No reserve in the
network has an adequate inventory for bats or for burrowing mammals.

ACUS Provincial de Pastaza is the only unit adequate for more than one guild and
supplies four of the fourteen. Ecuador 9, Colombia 3, Peru 1, Bolivia 0,
Mexico 0. The full fourteen are in `recon_adequate_reserves_named.csv`.

An "Adequate guilds (0–6)" per-unit metric is the single most informative new
field the mammal dashboard can carry.

### Survey effort
**The median NCI Protected Area holds one mammal record.**

| Records | Areas | % |
|---|---|---|
| 0 | 73 | 39.5 |
| 1–9 | 48 | 25.9 |
| 10–99 | 39 | 21.1 |
| 100–999 | 18 | 9.7 |
| 1,000+ | 7 | 3.8 |

Mean 97, max 2,681. Seven units hold 58% of all records. Any map of confirmed
richness is a map of survey effort unless record count is shown beside it.

### Area of Habitat
Measured directly from the Lumbierres rasters with latitude-corrected cell
areas, **not** inferred from range × prevalence. Agreement with the inferred
value is 96.5%.

Range restriction threshold **20,000 km²** — the smallest quartile of AOH among
mammals of the five NCI countries, derived from the data. The bird report's
50,000 km² is a landbird convention (BirdLife EBA) and does not transfer.
Thresholds of 20,000 and 30,000 identify the same priority reserves
(Spearman 0.93; 27 of the top 30 shared).

104 range-restricted species: Rodentia 69 (66%), Chiroptera 20 (19%),
Didelphimorphia 5, Primates 5, Paucituberculata 4, Eulipotyphla 3, Lagomorpha 1.
*Thomasomys* alone contributes 23.

Cumulative AOH map peaks at **8 species per km²** in ACMUS Quijos (the bird
equivalent peaks at 55). Zamora Chinchipe holds 13 range-restricted species,
more than any unit. 46 reserves hold none.

### Marine component
28 of the 815. Must be separable: marine species cannot appear in AOH views.

### Unassessed species
102 species with no IUCN counterpart carry no category, trend, threat or habitat
data. Every filter and chart driven by an IUCN attribute silently drops them.
Show the count.

---

## 8. Per-unit figures for the top ten by WEGE

| NCI area | Country | WEGE | Species | Threatened | Endemic | Confirmed |
|---|---|---|---|---|---|---|
| ACUS Provincial de Zamora Chinchipe | Ecuador | 0.896 | 233 | 14 | 10 | 89 |
| Tarimiat Pujutai Nunka | Ecuador | 0.451 | 253 | 16 | 11 | 69 |
| Bosques de Shunté y Mishollo | Peru | 0.449 | 171 | 9 | 14 | **0** |
| ACUS Provincial de Pastaza | Ecuador | 0.419 | 274 | 19 | 10 | 128 |
| ACMUS Pangui | Ecuador | 0.321 | 186 | 9 | 4 | 8 |
| Cuchillas de El Tigre, El Calón y La Osa | Colombia | 0.306 | 193 | 16 | 18 | 28 |
| Páramo de Vida Maitamá — Sonsón | Colombia | 0.287 | 195 | 15 | 20 | 13 |
| Cañones de los ríos Melcocho y Santo Domingo | Colombia | 0.238 | 185 | 12 | 18 | 43 |
| ACMUS San Lorenzo | Ecuador | 0.232 | 161 | 9 | 4 | 25 |
| Alto Nanay–Pintuyacu–Chambira | Peru | 0.229 | 201 | 12 | 4 | 23 |

Full 185 units in `wege_top_units_full.csv`.

**WEGE is not a richness proxy and the dashboard should not let users read it as
one.** Pastaza holds the most species (274) and the most threatened (19) yet
ranks fourth. Zamora Chinchipe leads with 41 fewer species. The same unit leads
the bird report (WEGE 0.835) — two independent faunas, same answer.

**Bosques de Shunté y Mishollo: third-highest priority, zero records.** The
clearest case for showing priority and survey effort side by side.

---

## 9. Scripts

All in the outputs folder; all defensive, all print verification against known
values before computing.

| Script | Produces |
|---|---|
| `export_species_area_mammals.R` | The two Excel workbooks matching the bird format. **Start here** — it already assembles every field the dashboard needs |
| `wege_table_detail.R` | Per-unit species, threatened, CR/EN/VU, endemic, unassessed, confirmed, records |
| `verify_threatened_basis.R` | The MDD/IUCN duality, per layer; §3 of this document |
| `reconcile_815.R` | 815 vs 787; marine split; adequacy by guild; order representation |
| `verify_precision_figures.R` | Precision, omissions, union vs pair framings |
| `screen_nonnative_records.R` | Non-native and captive screen |
| `wege_sensitivity.R` | WEGE exposure to range errors |
| `build_aoh_surfaces.R`, `measure_aoh_areas.R` | AOH rasters and measured areas |
| `fig_recovery_canva_v2.R`, `fig_simple_bars.R` | Precision/recovery figures |
| `build_report_tables.R` | Report tables — **lacks the 9 synonyms**, see §4.3 |
| `fix_outstanding_items.R` | **Mislabelled.** Its "range_area corruption" is a 2019-vs-current Red List vintage difference, not corruption |

---

## 10. Open items

1. **The 23% map-omission rate is an upper bound, not an estimate.** 312 of
   1,353 reserve-species records fall outside the predicted range, but the 47
   species no map predicts anywhere are dominated by taxa split since the
   records were identified — *Metachirus nudicaudatus* (145 records),
   *Dermanura watsoni* (124) — and include *Sorex araneus*, a Eurasian shrew
   that cannot be present. Where a record carries a name the maps do not use,
   the disagreement is taxonomic. Partitioning the 312 is the highest-value
   outstanding analysis.
2. **Table 9 of the report (endemic-rich units) is still on the IUCN layer**
   while everything else is MDD. Rebuild before reuse.
3. **`build_report_tables.R` lacks the nine synonyms** (§4.3).
4. **One invasive species**: *Hippopotamus amphibius*, 12 records in `pa`, 158
   in `country`, 25 in `wdpa`, 4 in `kba`. Excluded from all counts. GBIF's
   `establishmentMeans` was not retained at download; add it when the
   occurrence set is rebuilt.
5. **Three outdated identifications**: *Saimiri sciureus* (79 records in
   Ecuador and Peru, where that species does not occur — now *S. macrodon* /
   *S. cassiquiarensis*); *Nasua narica* and *Procyon lotor* are correct, being
   Mexican units only.
6. **KBA trigger species have not been linked to mammals.** 82% of NCI
   Protected Area extent lies within KBAs and 145 of 185 units overlap at least
   one, but which mammals trigger them is unknown.

---

## 11. Framings that carried the report, and are worth preserving in the UI

- **Precision vs recovery.** Of species *recorded*, 74% were predicted by the
  maps — a property of the maps, stable across a six-fold range of survey
  effort. Of species *predicted*, 20% have been confirmed — a property of
  fieldwork, still climbing. Showing only the second makes the maps look wrong
  when the fieldwork is what is missing.
- **Where survey is near-complete the maps still over-predict.** In the ten
  reserves adequate for medium and large terrestrial mammals, 180 of 208
  estimated species were observed (87% complete) yet only 43% of what the maps
  predict. Both numbers are needed; either alone misleads.
- **Primates are the most threatened order**: 23 of 53 (43%), against 13 of 259
  rodents (5%) and 10 of 224 bats (4%). Ranking families by count puts
  Cricetidae first (12 of 175, 7%); ranking by proportion puts tapirs and
  manatees first at 100%. The proportion is the more useful.
- **More mammals lack a conservation status than carry a threatened one**: 197
  DD or unassessed against 76 threatened. Among 2,466 birds, two were DD.
- **Phyllostomidae are both the best-documented family and the worst-mapped**:
  96 of 145 predicted species confirmed, yet 105 of 312 map corrections.
