// ============================================================================
// NCI THREAT ANALYSIS v2 — SCRIPT A2: GEE DATA EXTRACTION
// ============================================================================
// Hansen GFC v1.13 (2025) + GLAD GLCLUC (Potapov 2022) + FIRMS + covariates
//
// GAIN from GLAD GLCLUC change layer (pixel values encode change type):
//   73-96:   Tree height gain (terra firma) — non-forest 2000 → forest 2020
//   173-196: Tree height gain (wetland) — non-forest 2000 → forest 2020
//   49-72:   Recovery after disturbance (terra firma)
//   149-172: Recovery after disturbance (wetland)
//   248:     Cropland loss to tree
//
// Author:   Wilderson Medina PhD / NCI Biodiversity Assessment
// Date:     June 2026
// ============================================================================

// ─── 1. SAMPLE POINTS ──────────────────────────────────────────────────────
// CHANGE THIS to your uploaded asset path
var samplePts = ee.FeatureCollection(
  'projects/ee-wildersonmedina/assets/sample_points_v2'
);

print('Total sample points:', samplePts.size());
var aoi = samplePts.geometry().bounds().buffer(5000);


// ─── 2. HANSEN GFC v1.13 (2000-2025) ────────────────────────────────────────
var hansen = ee.Image('UMD/hansen/global_forest_change_2025_v1_13');

// CRITICAL: unmask lossyear — without this only loss pixels returned
var lossYear = hansen.select('lossyear').unmask(0).rename('loss_year');
var treecover = hansen.select('treecover2000').rename('treecover2000');

// Derived binary outcomes
var lossAny    = lossYear.gt(0).rename('loss_any');
var lossRecent = lossYear.gte(20).and(lossYear.lte(25)).rename('loss_recent');

// Hansen gain (2000-2012 only — never updated, kept for comparison)
var hansenGain = hansen.select('gain').unmask(0).rename('gain_hansen_2012');


// ─── 3. GLAD GLCLUC — FOREST GAIN 2000-2020 (Potapov et al. 2022) ──────────
var lclucChange = ee.Image('projects/glad/GLCLU2020/v2/LCLUC');

// Forest gain: non-forest in 2000 → forest (≥5m) in 2020
// Terra firma gain: pixel values 73-96
// Wetland gain: pixel values 173-196
var gainTerraFirma = lclucChange.gte(73).and(lclucChange.lte(96));
var gainWetland    = lclucChange.gte(173).and(lclucChange.lte(196));
var gainPotapov    = gainTerraFirma.or(gainWetland)
  .unmask(0)
  .rename('gain_potapov_2020');

// Recovery after disturbance: forest lost then regrew by 2020
// Terra firma recovery: 49-72; Wetland recovery: 149-172
var recovTerraFirma = lclucChange.gte(49).and(lclucChange.lte(72));
var recovWetland    = lclucChange.gte(149).and(lclucChange.lte(172));
var recovery = recovTerraFirma.or(recovWetland)
  .unmask(0)
  .rename('recovery_2020');

// Cropland to tree conversion: value 248
var cropToTree = lclucChange.eq(248)
  .unmask(0)
  .rename('crop_to_tree_2020');

// Combined gain: any type of forest establishment or recovery
var gainAll = gainPotapov.or(recovery).or(cropToTree)
  .unmask(0)
  .rename('gain_any_2020');

// Deforested and NOT recovered: value 240
var deforestNotRecovered = lclucChange.eq(240)
  .unmask(0)
  .rename('deforest_no_recovery');

// Stable forest: values 25-48 (terra firma) + 125-148 (wetland)
var stableForestTF = lclucChange.gte(25).and(lclucChange.lte(48));
var stableForestWL = lclucChange.gte(125).and(lclucChange.lte(148));
var stableForest   = stableForestTF.or(stableForestWL)
  .unmask(0)
  .rename('stable_forest_2020');

// Tree height in 2020 (for gain and recovery pixels)
// Within each gain range, subtract base to get height
// Terra firma gain: height = pixel - 73 + 3 (starts at 3m for value 73)
// Wetland gain: height = pixel - 173 + 3
// For non-gain pixels: 0
var heightFromGainTF = lclucChange.subtract(70).clamp(0, 28)
  .multiply(gainTerraFirma);
var heightFromGainWL = lclucChange.subtract(170).clamp(0, 28)
  .multiply(gainWetland);
var gainHeight = heightFromGainTF.add(heightFromGainWL)
  .unmask(0)
  .rename('gain_height_2020');

// Raw LCLUC change value (for detailed analysis in R if needed)
var lclucRaw = lclucChange.unmask(0).rename('lcluc_change_class');

print('GLAD GLCLUC gain layers loaded successfully');


// ─── 4. FIRMS FIRE DATA ─────────────────────────────────────────────────────
var firms = ee.ImageCollection('FIRMS')
  .select('T21')
  .filterBounds(aoi);

var fireAll    = firms.count().unmask(0).rename('fire_count_all');
var fireRecent = firms.filterDate('2020-01-01', '2025-12-31')
  .count().unmask(0).rename('fire_count_recent');


// ─── 5. TERRAIN AND COVARIATES ──────────────────────────────────────────────
var srtm      = ee.Image('USGS/SRTMGL1_003');
var elev      = srtm.select('elevation').rename('elevation');
var slope     = ee.Terrain.slope(srtm).rename('slope');

// Distance to roads (GRIP4)
var grip4 = ee.FeatureCollection(
  'projects/sat-io/open-datasets/GRIP4/Central-South-America'
);
var roadRaster = grip4
  .reduceToImage({properties: ['GP_RTP'], reducer: ee.Reducer.first()})
  .gt(0).rename('road_presence');
var distRoads = roadRaster
  .fastDistanceTransform(1024).sqrt()
  .multiply(ee.Image.pixelArea().sqrt())
  .rename('dist_roads');

// Population (WorldPop 2020)
var pop = ee.ImageCollection('WorldPop/GP/100m/pop')
  .filter(ee.Filter.eq('country', 'ECU'))
  .filter(ee.Filter.eq('year', 2020))
  .first().unmask(0).rename('population');

// Precipitation (CHIRPS pentad → annual sum → 15-year mean)
var chirps = ee.ImageCollection('UCSB-CHG/CHIRPS/PENTAD')
  .filterBounds(aoi);
var years = ee.List.sequence(2010, 2024);
var annualPrecip = ee.ImageCollection(years.map(function(year) {
  year = ee.Number(year);
  return chirps
    .filter(ee.Filter.calendarRange(year, year, 'year'))
    .sum().set('year', year);
}));
var meanPrecip = annualPrecip.mean().rename('precipitation');

// Ecoregions (RESOLVE 2017)
var ecoregionImg = ee.FeatureCollection('RESOLVE/ECOREGIONS/2017')
  .reduceToImage({properties: ['ECO_ID'], reducer: ee.Reducer.first()})
  .rename('ecoregion');


// ─── 6. COMBINE ALL BANDS ───────────────────────────────────────────────────
var allBands = lossYear
  .addBands(lossAny)
  .addBands(lossRecent)
  .addBands(treecover)
  // Gain layers
  .addBands(hansenGain)
  .addBands(gainPotapov)
  .addBands(recovery)
  .addBands(cropToTree)
  .addBands(gainAll)
  .addBands(deforestNotRecovered)
  .addBands(stableForest)
  .addBands(gainHeight)
  .addBands(lclucRaw)
  // Fire
  .addBands(fireAll)
  .addBands(fireRecent)
  // Covariates
  .addBands(elev)
  .addBands(slope)
  .addBands(distRoads)
  .addBands(pop)
  .addBands(meanPrecip)
  .addBands(ecoregionImg);

print('Combined image bands:', allBands.bandNames());


// ─── 7. EXTRACT AT SAMPLE POINTS ────────────────────────────────────────────
var extracted = allBands.sampleRegions({
  collection: samplePts,
  properties: [
    'pt_id', 'zone', 'zone_broad', 'gov_type',
    'ca_id', 'nombre_1', 'tipo_gover', 'categoria',
    'est_year', 'age_years', 'longitude', 'latitude'
  ],
  scale: 30,
  geometries: false
});

print('Extracted rows:', extracted.size());
print('First row:', extracted.first());


// ─── 8. EXPORT TO DRIVE ─────────────────────────────────────────────────────
Export.table.toDrive({
  collection:  extracted,
  description: 'aoi_threat_extraction_v2',
  folder:      'GEE_NCI_Threat_v2',
  fileNamePrefix: 'aoi_threat_extraction_v2',
  fileFormat:  'CSV',
  selectors: [
    // IDs and zone labels
    'pt_id', 'zone', 'zone_broad', 'gov_type',
    'longitude', 'latitude',
    // NCI area attributes
    'ca_id', 'nombre_1', 'tipo_gover', 'categoria', 'est_year', 'age_years',
    // Hansen v1.13 outcomes
    'loss_year', 'loss_any', 'loss_recent', 'treecover2000',
    // Gain — Hansen (2000-2012)
    'gain_hansen_2012',
    // Gain — Potapov/GLAD GLCLUC (2000-2020)
    'gain_potapov_2020',        // strict gain: non-forest → forest
    'recovery_2020',            // disturbed forest that regrew
    'crop_to_tree_2020',        // cropland → trees
    'gain_any_2020',            // any of the three above
    'deforest_no_recovery',     // lost forest, NOT recovered
    'stable_forest_2020',       // forest throughout 2000-2020
    'gain_height_2020',         // height of gained trees (metres)
    'lcluc_change_class',       // raw GLCLUC pixel value for custom analysis
    // Fire
    'fire_count_all', 'fire_count_recent',
    // Covariates
    'elevation', 'slope', 'dist_roads', 'population',
    'precipitation', 'ecoregion'
  ]
});

print('Export task submitted — check Tasks tab.');
print('Expected: ~14,000 rows (after governance fix)');


// ─── 9. VERIFICATION MAP ────────────────────────────────────────────────────
Map.centerObject(aoi, 8);

Map.addLayer(lossRecent.selfMask(),
  {palette: ['red'], opacity: 0.7}, 'Recent loss 2020-2025');

Map.addLayer(gainPotapov.selfMask(),
  {palette: ['00ff00'], opacity: 0.7}, 'Forest gain 2000-2020 (Potapov)');

Map.addLayer(recovery.selfMask(),
  {palette: ['ffaa00'], opacity: 0.7}, 'Recovery after disturbance');

Map.addLayer(stableForest.selfMask(),
  {palette: ['004400'], opacity: 0.3}, 'Stable forest 2000-2020');

var nciPts    = samplePts.filter(ee.Filter.stringContains('zone', 'NCI'));
var wdpaPts   = samplePts.filter(ee.Filter.eq('zone', 'WDPA'));
var unprotPts = samplePts.filter(ee.Filter.eq('zone', 'Unprotected'));

Map.addLayer(unprotPts, {color: 'c8a96e'}, 'Unprotected pts');
Map.addLayer(wdpaPts,   {color: '4a7dc4'}, 'WDPA pts');
Map.addLayer(nciPts,    {color: '2d8a4e'}, 'NCI pts');
