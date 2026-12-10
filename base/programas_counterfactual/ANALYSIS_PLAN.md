# Programas Counterfactual: analysis plan

Version 0.1, 8 December 2026. Wilderson Medina. **Approved 8 December 2026 with all recommended defaults (PROTOCOL D40).** Scripts are written one step at a time, each after its design is agreed.

Decisions cited as D## are recorded in `PROTOCOL.md`. This plan turns them into concrete steps. Where a choice is still open it is marked **[to decide]**, with a recommended default.

---

## 1. Purpose, in one paragraph

For each of NCI's ten regional programmes we ask: did NCI conservation units keep natural land natural, compared with what would have happened without them? Because we cannot observe the same land both protected and unprotected, we build a credible stand-in, a **counterfactual**: land that looked the same (same ecosystem, terrain, remoteness, population and history) but was not protected. The difference between what happened inside NCI units and what happened on that matched land is the estimated effect. The pilot in south-eastern Ecuador used this logic; this plan keeps its core and strengthens it where the pilot was weakest.

## 2. Where we are

| Stage (PROTOCOL) | Status |
|---|---|
| 0 Configuration | Done (config v0.7) |
| 1 Inventory of all layers | Done |
| 2 Zones and feasibility | Done: zones (02a), zone profiles in Earth Engine (02b, 02c), profile and programme cards (03) |
| 3 Analysis sample | **This plan** |
| 4 Extraction (Earth Engine) | **This plan** |
| 5 Diagnostics | **This plan** |
| 6 Estimation | **This plan** |
| 7 Reporting | **This plan** (outputs and claims register) |

What stage 2 established (details in the programme cards):

- NCI land differs strongly from unprotected land in every programme, above all in **past human use** (NCI land was used far less since 1985) and **remoteness**. A plain comparison would overstate NCI's effect; matching is essential.
- **MapBiomas** (natural land turned to human use) is the main outcome everywhere; **Hansen** forest loss is a second outcome only where the two products agree (D26).
- Most NCI units are **young**: in eight programmes the area-weighted median designation year is 2017–2021, and several large units date from 2025–2026 (D35, D36).

## 3. The four kinds of analysis (D36)

| | Question | Needs | Answer looks like |
|---|---|---|---|
| **A. Full counterfactual** | What difference did NCI units make, on average, in this programme? | Several units, ≥5 years after designation, enough events, comparable land | "NCI units avoided X% of the conversion expected on comparable land (95% interval ...)" |
| **B. Case-study counterfactual** | What difference did *this* unit make? | One large or old unit with a long record | A year-by-year line for the unit and its "virtual twin" since 1985, and its rank among hundreds of look-alike areas |
| **C. Selection test** | Did NCI choose places that were already doing better? | Units designated 2023–2026 (no effect possible yet) | "Before designation, this land was already X% less converted than comparable land" |
| **D. Baseline for re-evaluation** | Can we measure the effect properly later? | Units designated 2023–2026 | A stored, matched comparison to re-run in about 2030 |

An "effect" is reported only where a unit has at least 5 years after designation; shorter periods are labelled "early signal" (D36).

## 4. Building blocks shared by all programmes

### 4.1 Who is "treated", and from when

- **Treated land**: NCI land, attributed to its most specific unit (D12). Umbrella-only land is a separate treatment where analysed (P3, P4; D15, D32, D33).
- **Treatment year**: the unit's legal designation year (`Anio`, D35). "Before" = 1985 to the year before designation; "after" = designation year to 2024 (MapBiomas) or 2001–2024 (Hansen).
- **Excluded**: slivers (D20), comparison zones under 10 km² (D29), second-country slivers in P2, P3, P5 (D31); country taken from the MapBiomas map covering each pixel (D34).

### 4.2 Analysis sample: a fixed grid (new)

Points on a **fixed grid**, not random draws, so that unchanged land always gives the same points (the profiling sample reshuffled whenever an input changed). The grid origin is offset by a recorded random shift so it is not aligned with any boundary.

- **Spacing** per programme, chosen so that each analysed group has enough events (target: at least 100 event points per group where the land allows) while keeping the extraction manageable. **[to decide]** Recommended starting values: 250 m for small programmes or units (P1, P2, P5, P7, P10, P5 private reserves), 500 m for P4 and P8, 1 km for P3, P6 and P9. Exact values are set by a feasibility table computed from the profiles (expected events = area x observed rate / spacing²).
- **All** NCI grid points are kept; comparison points are kept up to a fixed ratio per ecosystem stratum **[to decide; recommended 5 comparison points per NCI point where available]**.
- **Buffer exclusion**: comparison points within 1 km of NCI land are excluded from the main analysis **[to decide]**, because land right next to a unit may be affected by it (spillover), which would contaminate the counterfactual. They are used in the spillover analysis instead (4.10).
- **Spatial autocorrelation**: the spacing is checked against the distance over which outcomes stay correlated (estimated from the profile points). Where points are closer than that distance, uncertainty is computed with cluster and spatial-block methods (4.11), never as if points were independent (Rule 8).

### 4.3 Extraction in Earth Engine: lighter tasks (new)

The 02b timeouts showed that one large stack per task is fragile. The extraction is split into small, independent exports per programme:

| Task | Content | Resolution |
|---|---|---|
| E1 Static | Elevation, slope, travel time, population 2000/2020, Hansen tree cover 2000 | 30 m (population 100 m, travel 1 km) |
| E2 Land-cover series | MapBiomas class for every year 1985–2024 (40 values per point, stored compactly) | 30 m |
| E3 Forest series | Hansen loss year; JRC TMF annual change 1990–2024 (humid programmes only, D38) | 30 m |
| E4 Fire series | MODIS burned area per year 2001–2024, computed alone at its 500 m pixel (lesson from 02b/02c) | 500 m |

Roads (GRIP4) and concessions (GEOCATMIN, RAISG; D38, D39) are added in R. Each task has a preflight (sources found, counts, five test points) as in 02b.

### 4.4 Outcomes (D26, D27, D38)

All outcomes are built per point and per year, so they can be cut "before" and "after" any designation year.

| Outcome | Definition | Where |
|---|---|---|
| **Main: conversion** | Natural land becomes human use and stays so for ≥3 consecutive years (D27) | All programmes |
| Conversion by driver | The same, split by what replaced natural land: pasture, agriculture, mosaic, plantation, urban, mining (D38) | All (no mining class in P10) |
| Forest loss (Hansen) | Loss year within the period, on land with ≥30% canopy in 2000 (10% as sensitivity) | P1, P2, P3, P4, P6, P8, P9 (in P9 read as disturbance) |
| Degradation (TMF) | Forest degraded but not cleared | P3, P4, P6, P8 (humid parts of P1, P2) |
| Fire | Burned in a given year | Outcome in P9; described elsewhere |
| Recovery (pilot's "retention") | Human-use land returning to natural cover for ≥3 years | All, secondary |

Reported as both **km²** and **share of the expected conversion avoided** (avoided / counterfactual conversion), because absolute effects are small wherever threat is low (D33, D37).

### 4.5 Matching (pilot method, strengthened)

The pilot matched NCI pixels to unprotected pixels on a propensity score and reported ATT, ATC and ATO. We keep that core and add four things:

1. **Exact matching** on ecosystem type in the baseline year (D31) and on country in P4 (D31, D34).
2. **History before designation**: years under human use, and conversion, from 1985 to the year before each unit's designation. This is the most important addition: it directly addresses the pattern found in every programme (NCI land was less used before it was protected), and the pilot's failed parallel-trends check.
3. **Pre-existing pressure**: concessions filed before the designation year (Peru, D39), distance to road, travel time, population 2000.
4. **Calipers and overlap**: a match is accepted only if close enough **[to decide; recommended 0.2 standard deviations of the propensity score]**; NCI land with no comparable land is reported, not forced into a poor match. The share of NCI land that could be matched is reported for every estimate.

Balance target (D48): every standardised difference within ±0.1 after matching is good; up to ±0.25 is acceptable only with regression adjustment for the same variables in the effect model (doubly robust); beyond ±0.25 the estimate is reported as "not estimable".

Estimand: **ATT** (effect on the land NCI actually protects) is the main result; ATO (overlap-weighted) is kept as a robustness check, as in the pilot.

### 4.6 Before/after by designation year (A)

Units created in different years are analysed with a **staggered difference-in-differences** (method of Callaway and Sant'Anna, 2021) on the matched sample: each unit is compared with matched land over the same years, before and after its own designation. Not-yet-designated units serve as additional comparison until their designation year.

Outputs: an **event-study plot** per programme (difference by year relative to designation, from −15 to +the available years), which shows directly whether the two groups moved together before designation (the pilot's parallel-trends issue, now shown rather than only tested).

### 4.7 Case studies (B): synthetic twin

For single large or old units (D28, D33, D36):

- Comparison land is divided into **donor blocks** of similar size **[to decide; recommended 5 x 5 km]**, each with its yearly conversion series.
- A weighted combination of donor blocks is fitted to the unit's series and characteristics from 1985 to the year before designation (**augmented synthetic control**). The fit before designation is shown and must be close; after designation, the gap between unit and twin is the effect.
- **Placebo in time**: the same method with a false designation year (e.g., 5 years early) must show no gap.

### 4.8 Placebo areas, all programmes (D28, D29)

- Hundreds of look-alike areas **[to decide; recommended 500 per unit or group]**: the real unit's shape, moved and rotated onto comparison land of the same ecosystem and similar remoteness, not overlapping any protected land.
- Each is measured exactly like the real unit. The real result's **rank** among them is reported ("better than 96 of 100 look-alike areas") and gives a p-value that does not assume points are independent.

### 4.9 Selection test (C)

For units designated in 2023–2026:

- Matched on static characteristics only (terrain, access, population, ecosystem, country), **not** on history, because history is what is being tested.
- Compare conversion from 1985 to the year before designation, NCI vs matched land. Any gap is selection, not effect.
- The gaps are used to judge how much of the A and B estimates in the same programme could be selection: if the selection gap is as large as the A estimate, the A estimate is not credible.

### 4.10 Spillover (pilot buffer analysis)

Rings around NCI units **[to decide; recommended 0–1, 1–5 and 5–10 km]** are compared with matched land further away, before and after designation. A higher conversion rate in the rings after designation suggests clearing was displaced to the neighbours (leakage); a lower rate suggests a protective halo. Reported for A programmes (P3, P4, P5) and for case-study units with enough surrounding land.

### 4.11 Uncertainty (D29)

- **Wild cluster bootstrap by unit** wherever a programme has several units (standard cluster methods are unreliable below about 30 units).
- **Spatial block bootstrap** for single units.
- **Placebo-area rank** for every estimate.
- **Moran's I** of the residuals is reported for every estimate (Rule 8).

### 4.12 Sensitivity checks, every programme

| Check | Why |
|---|---|
| Conversions to class 21 (farmland) must last ≥5 years instead of 3 | Separates lasting farmland from forest–farm flicker; replaces the earlier "class 21 as natural" test (D45) |
| Persistence: human use in the final year instead of ≥3 years | D27 |
| Hansen at 10% instead of 30% canopy | D26 |
| Without the 1 km buffer exclusion | Tests spillover contamination |
| Expired Peruvian claims removed | D39 |
| Caliper halved / doubled | Robustness of matching |

## 5. Programme by programme

Each programme's card (`programme_cards/`) is updated with its final choices before estimation.

| | NCI land | Analyses | Comparisons | Outcomes beyond the main one | Main risk | Expected result |
|---|---|---|---|---|---|---|
| **P1** Colombian Andes west | 284 km², 2 units | B Alegrías (2015); C + D Cuchilla (2023) | Unprotected | Hansen | Few events after designation (12 sample loss points) | Weak evidence; wide intervals |
| **P2** Colombian Andes south | ~259 km², 3 units (Colombian part) | A light (2018–2019 units) + placebo | Unprotected | Hansen; TMF where humid | Low pressure (páramo) | Likely "no detectable difference", with low threat explaining it |
| **P3** Amazonian platform | 52,354 km², 37 units | A rest-of-units; B Pastaza (2017); C + D Tarimiat (2023), Orellana (2026), Runahurco (2025); umbrella separate | Unprotected; national PAs | Hansen; TMF; drivers; oil and mining exposure (snapshot) | Remoteness gap (travel time difference 1.6): overlap may be limited | Large raw gap, partly selection; C quantifies how much |
| **P4** Andes–Amazon corridor | 9,223 km², 44 units | **A flagship**; umbrella separate; C with 2025–26 units; pilot cross-check | Unprotected; national PAs; within country | Hansen; TMF; drivers (incl. mining); Peru concessions (dated) | Country imbalance (handled by exact matching) | The network's most credible estimate of avoided conversion |
| **P5** Ecuador dry forest | 1,410 km², 12 units | A/B NCI private reserves (2003–2010, 14–21 years after); A early signal for municipal landscapes (2020) | Unprotected | Drivers; class 21 decisive | Class 21 (mosaic) is 18–39% of the land | Reserves: clear avoided conversion likely; landscapes: too early |
| **P6** Peruvian Amazon | 21,441 km², 3 units | B Alto Nanay (2011), Maijuna Kichwa (2015); C + D Tsapuni (2026) | Unprotected; national PAs | Hansen; TMF; Peru concessions | Very low pressure; river threats invisible | Near-zero absolute effect ("intact, as is comparable land"); Tsapuni selection gap |
| **P7** Marañón dry forest | 656 km², 6 units | C + D; descriptive | Unprotected | Drivers; Peru concessions | 1 sample loss point after designation; mostly young units | No effect test now; natural-cover baseline |
| **P8** Huánuco | 2,893 km², 3 units | B Shunté y Mishollo (2018); C + D San Pedro de Chonta (2025) | Unprotected; national PAs | Hansen; TMF; Peru concessions | Remoteness gap; few events after designation | Small effect, wide interval |
| **P9** Chaco | 11,289 km², 1 unit | **B Ñembi Guasu (2019)** | Unprotected; national PAs | Fire as outcome; Hansen as disturbance; drivers (soy, pasture) | Fires in the designation year | Large avoided conversion vs the frontier (to be confirmed by the twin); fire not attributable |
| **P10** Northern Mexico | 75 km², 1 unit | B Monte Mojino (2004, longest record) | Unprotected (matched) | None beyond main (no mining class) | Tiny area, low pressure | Probably intact, as are its look-alikes |

## 6. What is recycled from the pilot, and what is new

| Element | Pilot | This plan |
|---|---|---|
| Matching | Propensity score on pixels; ATT, ATC, ATO | Same core; plus exact ecosystem and country matching, pre-designation history, calipers, overlap reporting |
| Outcome | Hansen-based forest classes (GLCLUC); retention = stable + recovered | MapBiomas natural cover 1985–2024 with persistence rule; Hansen where valid; retention kept as "recovery"; drivers; TMF degradation |
| Time | One before/after split | Each unit's own designation year (staggered); event-study plots |
| Parallel trends | Tested (and not satisfied) | Matched on history and shown year by year |
| Spillover | Buffer comparison | Same idea, in rings, before/after designation |
| Balance | Balance plots (e.g. by ecoregion) | Same, per programme and comparison, with a ±0.1 gate |
| Uncertainty | Pixel-level | Cluster and spatial-block bootstrap, placebo areas, Moran's I |
| New analyses | — | Case-study twins (B), selection test (C), baselines (D), threat drivers, concession exposure |
| Reproducibility | Partly manual | Rules 1–9 (PROTOCOL): every number from a script, claims register |

## 7. Outputs

- **Results files** (`05_results/`), one row per programme x analysis x comparison x outcome: estimate, interval, placebo rank, share of NCI land matched, balance summary, years after designation, flags.
- **Diagnostics** (`04_diagnostics/`): balance tables and plots, overlap maps, event-study plots, synthetic-twin fit plots, placebo distributions, Moran's I.
- **Programme cards** updated with the final design and a one-page results summary.
- **Claims register** (`06_report/claims_register.csv`): every sentence that states a result, the result file and row it rests on, and the run that produced it (Rule 9).
- **Baselines** (`05_results/baselines/`): matched comparison sets for every 2023–2026 unit (D), stored to re-run later.

## 8. Order of work (scripts proposed, none written yet)

| Step | Script | Does | Gate before the next step |
|---|---|---|---|
| 1 | `04_sample.R` | Fixed grid per programme; spacing from the feasibility table; buffer exclusion; writes the Earth Engine upload | Expected events per group meet targets, or the shortfall is accepted and recorded |
| 2 | `gee/04_extract_static.js`, `_landcover.js`, `_forest.js`, `_fire.js` | E1–E4 (4.3), each with a preflight | Preflights pass; no blanks above 1% except where expected (e.g. TMF outside humid forest) |
| 3 | `05_outcomes.R` | Builds yearly outcomes (4.4), roads, concessions; checks coordinates against the upload | Outcome rates agree with the profiles within sampling error |
| 4 | `06_match.R` | Matching per programme, analysis and comparison; balance and overlap diagnostics | Balance gate (±0.1) |
| 5 | `07_estimate_A.R` | Staggered DiD, event studies, bootstrap | |
| 6 | `07_estimate_B.R` | Synthetic twins, placebo in time | Pre-designation fit acceptable |
| 7 | `07_selection_C.R` and baselines (D) | Selection tests; stored baselines | |
| 8 | `08_placebo_areas.R` | Look-alike areas, ranks | |
| 9 | `09_spillover.R` | Buffer rings | |
| 10 | `10_results.R` | Assembles results, updates cards, drafts the claims register | Claims register reviewed |
| 11 | Network module (D37) | Only after steps 1–10 are complete for all programmes | |

Recommended first run: **P4** end to end (it can exercise every component and contains the pilot area for cross-checking), then the others.

## 9. Decisions needed before step 1

| # | Decision | Recommended default |
|---|---|---|
| 1 | Grid spacing per programme | 250 m small / 500 m medium / 1 km large; refined by the feasibility table |
| 2 | Comparison-to-NCI ratio per stratum | 5:1 where available |
| 3 | Exclusion buffer around NCI land | 1 km |
| 4 | Matching caliper | 0.2 SD of the propensity score |
| 5 | Donor block size for synthetic twins | 5 x 5 km |
| 6 | Number of placebo areas | 500 per unit or group |
| 7 | Spillover rings | 0–1, 1–5, 5–10 km |
| 8 | Minimum years after designation to call a result an "effect" | 5 (D36) |
| 9 | First programme to run end to end | P4 |
