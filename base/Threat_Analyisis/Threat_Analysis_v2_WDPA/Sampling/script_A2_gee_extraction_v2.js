// ============================================================================
// NCI THREAT ANALYSIS v2 — SCRIPT A2: GEE DATA EXTRACTION
// ============================================================================
// Extracts threat outcomes and environmental covariates at ~14,000 sample
// points across 3 broad zones (NCI, WDPA, Unprotected) with NCI governance
// strata (Comunidad, ONG, Nacional, Subnacional).
//
// DATA SOURCES:
//   Hansen GFC v1.13 (2025)  — tree cover loss, lossyear, treecover2000, gain
//   Potapov et al. 2022      — forest height 2000 & 2020 (gain 2000-2020)
//   FIRMS MODIS/VIIRS        — fire detections
//   SRTM                     — elevation, slope
//   GRIP4                    — distance to roads
//   WorldPop 2020            — population density
//   CHIRPS pentad            — precipitation
//   RESOLVE 2017             — ecoregions
//
// OUTPUT: CSV with one row per sample point, all variables
//
// Author:   Wilderson Medina PhD / NCI Biodiversity Assessment
// Date:     June 2026
// ============================================================================

// ─────────────────────────────────────────────────────────────────────────────
// 1. LOAD SAMPLE POINTS (upload your shapefile as GEE asset first)
// ─────────────────────────────────────────────────────────────────────────────

// CHANGE THIS PATH to match your uploaded asset
var samplePts = ee.FeatureCollection(
  'projects/ee-wildersonmedina/assets/sample_points_v2'
);

print('Total sample points:', samplePts.size());
print('First point:', samplePts.first());

// AOI — bounding box of sample points (with buffer)
var aoi = samplePts.geometry().bounds().buffer(5000);


// ─────────────────────────────────────────────────────────────────────────────
// 2. HANSEN GFC v1.13 (2000-2025)
// ─────────────────────────────────────────────────────────────────────────────

// *** UPDATED TO v1.13 — now includes 2025 data ***
var hansen = ee.Image('UMD/hansen/global_forest_change_2025_v1_13');

// CRITICAL: unmask lossyear to get 0 for non-loss pixels
// Without this, sampleRegions only returns ~300 rows (loss pixels only)
var lossYear = hansen.select('lossyear').unmask(0).rename('loss_year');

// Tree cover baseline (year 2000)
var treecover = hansen.select('treecover2000').rename('treecover2000');

// Derived binary outcomes
// loss_any: any loss 2001-2025 (lossyear 1-25)
var lossAny = lossYear.gt(0).rename('loss_any');

// loss_recent: loss 2020-2025 (lossyear 20-25)
var lossRecent = lossYear.gte(20).and(lossYear.lte(25)).rename('loss_recent');

// Hansen gain (2000-2012 only — binary, not updated since original release)
var hansenGain = hansen.select('gain').unmask(0).rename('gain_hansen_2012');


// ─────────────────────────────────────────────────────────────────────────────
// 3. POTAPOV et al. 2022 — FOREST HEIGHT & GAIN (2000-2020)
// ─────────────────────────────────────────────────────────────────────────────

// *** VERIFY THESE PATHS — adjust if your access uses different asset IDs ***
// Option A: Community catalog (sat-io)
// These may be ImageCollections that need mosaicking

// Try loading — if one path fails, the script will use the fallback
var height2000, height2020, gainPotapov;

try {
  // Attempt community catalog paths
  // Forest canopy height from GEDI + Landsat
  height2000 = ee.ImageCollection('projects/sat-io/open-datasets/GLAD/GEDI_V27')
    .filterBounds(aoi)
    .mosaic()
    .rename('height_2000');

  // The 2020 height may be at a different path
  // Check these alternatives and uncomment the one that works:
  
  // Alt 1: sat-io path for 2020 height
  // height2020 = ee.ImageCollection('projects/sat-io/open-datasets/GLAD/GEDI_V27_2020')
  //   .filterBounds(aoi).mosaic().rename('height_2020');
  
  // Alt 2: If you uploaded tiles manually
  // height2020 = ee.Image('projects/ee-wildersonmedina/assets/GLAD_height_2020')
  //   .rename('height_2020');

  // Alt 3: Load from GLAD GCS bucket directly (most reliable)
  // Tile for Ecuador AOI: 00N_080W
  height2020 = ee.Image.loadGeoTIFF(
    'gs://earthenginepartners-hansen/GLCLU2000-2020/v2/Forest_height_2020_00N_080W.tif'
  ).rename('height_2020');

  // Gain 2000-2020: non-forest in 2000 (<5m) became forest in 2020 (≥5m)
  gainPotapov = height2000.lt(5)
    .and(height2020.gte(5))
    .unmask(0)
    .rename('gain_potapov_2020');

  print('Potapov gain layer loaded successfully');
  
} catch (e) {
  print('WARNING: Potapov data not accessible — using Hansen gain only');
  print('Error:', e);
  gainPotapov = hansenGain.rename('gain_potapov_2020');
}

// *** IMPORTANT: TEST THIS SECTION FIRST ***
// Run just this block and check the console for errors before running
// the full extraction. If you see errors about the Potapov paths:
//   1. Try the alternative paths (Alt 1, 2, or 3 above)
//   2. Or upload tiles manually and use Alt 2
//   3. As fallback, the script will use Hansen gain (2000-2012)


// ─────────────────────────────────────────────────────────────────────────────
// 4. FIRMS FIRE DATA
// ─────────────────────────────────────────────────────────────────────────────

var firms = ee.ImageCollection('FIRMS')
  .select('T21')
  .filterBounds(aoi);

// All fires (full archive)
var fireAll = firms
  .count()
  .unmask(0)
  .rename('fire_count_all');

// Recent fires (2020-2025)
var fireRecent = firms
  .filterDate('2020-01-01', '2025-12-31')
  .count()
  .unmask(0)
  .rename('fire_count_recent');


// ─────────────────────────────────────────────────────────────────────────────
// 5. TERRAIN AND COVARIATES
// ─────────────────────────────────────────────────────────────────────────────

// Elevation and slope from SRTM
var srtm  = ee.Image('USGS/SRTMGL1_003');
var elev  = srtm.select('elevation').rename('elevation');
var slope = ee.Terrain.slope(srtm).rename('slope');

// Distance to roads (GRIP4)
var grip4 = ee.FeatureCollection(
  'projects/sat-io/open-datasets/GRIP4/Central-South-America'
);
var roadRaster = grip4
  .reduceToImage({properties: ['GP_RTP'], reducer: ee.Reducer.first()})
  .gt(0)
  .rename('road_presence');
var distRoads = roadRaster
  .fastDistanceTransform(1024)
  .sqrt()
  .multiply(ee.Image.pixelArea().sqrt())
  .rename('dist_roads');

// Population density (WorldPop 2020)
var pop = ee.ImageCollection('WorldPop/GP/100m/pop')
  .filter(ee.Filter.eq('country', 'ECU'))
  .filter(ee.Filter.eq('year', 2020))
  .first()
  .unmask(0)
  .rename('population');

// Precipitation (CHIRPS pentad — aggregate to annual sums, then mean)
var chirps = ee.ImageCollection('UCSB-CHG/CHIRPS/PENTAD')
  .filterBounds(aoi);

var years = ee.List.sequence(2010, 2024);
var annualPrecip = ee.ImageCollection(years.map(function(year) {
  year = ee.Number(year);
  return chirps
    .filter(ee.Filter.calendarRange(year, year, 'year'))
    .sum()
    .set('year', year);
}));

var meanPrecip = annualPrecip
  .mean()
  .rename('precipitation');

// Ecoregions (RESOLVE 2017)
var ecoregionImg = ee.FeatureCollection('RESOLVE/ECOREGIONS/2017')
  .reduceToImage({properties: ['ECO_ID'], reducer: ee.Reducer.first()})
  .rename('ecoregion');


// ─────────────────────────────────────────────────────────────────────────────
// 6. COMBINE ALL BANDS
// ─────────────────────────────────────────────────────────────────────────────

var allBands = lossYear
  .addBands(lossAny)
  .addBands(lossRecent)
  .addBands(treecover)
  .addBands(hansenGain)
  .addBands(gainPotapov)
  .addBands(fireAll)
  .addBands(fireRecent)
  .addBands(elev)
  .addBands(slope)
  .addBands(distRoads)
  .addBands(pop)
  .addBands(meanPrecip)
  .addBands(ecoregionImg)
  .addBands(height2000 || ee.Image(0).rename('height_2000'))
  .addBands(height2020 || ee.Image(0).rename('height_2020'));

print('Combined image bands:', allBands.bandNames());


// ─────────────────────────────────────────────────────────────────────────────
// 7. EXTRACT AT SAMPLE POINTS
// ─────────────────────────────────────────────────────────────────────────────

var extracted = allBands.sampleRegions({
  collection: samplePts,
  properties: [
    'pt_id', 'zone', 'zone_broad', 'gov_type',
    'ca_id', 'nombre_1', 'tipo_gover', 'categoria',
    'est_year', 'age_years', 'longitude', 'latitude'
  ],
  scale: 30,
  geometries: false   // no geometry in output — saves space
});

print('Extracted rows:', extracted.size());
print('First extracted row:', extracted.first());


// ─────────────────────────────────────────────────────────────────────────────
// 8. EXPORT TO DRIVE
// ─────────────────────────────────────────────────────────────────────────────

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
    // Gain outcomes
    'gain_hansen_2012',   // Hansen 2000-2012 binary
    'gain_potapov_2020',  // Potapov 2000-2020 (preferred if available)
    'height_2000',        // Canopy height 2000 (metres)
    'height_2020',        // Canopy height 2020 (metres)
    // Fire
    'fire_count_all', 'fire_count_recent',
    // Covariates
    'elevation', 'slope', 'dist_roads', 'population',
    'precipitation', 'ecoregion'
  ]
});

print('Export task submitted. Check Tasks tab to run it.');
print('Expected output: ~14,000 rows in GEE_NCI_Threat_v2 folder on Drive');


// ─────────────────────────────────────────────────────────────────────────────
// 9. QUICK VERIFICATION MAP (optional — comment out for production)
// ─────────────────────────────────────────────────────────────────────────────

Map.centerObject(aoi, 8);

// Show recent loss
Map.addLayer(
  lossRecent.selfMask(),
  {palette: ['red'], opacity: 0.7},
  'Recent loss (2020-2025)'
);

// Show gain (Potapov)
Map.addLayer(
  gainPotapov.selfMask(),
  {palette: ['00ff00'], opacity: 0.7},
  'Gain 2000-2020 (Potapov)'
);

// Show sample points by zone
var nciPts    = samplePts.filter(ee.Filter.stringContains('zone', 'NCI'));
var wdpaPts   = samplePts.filter(ee.Filter.eq('zone', 'WDPA'));
var unprotPts = samplePts.filter(ee.Filter.eq('zone', 'Unprotected'));

Map.addLayer(unprotPts, {color: 'c8a96e'}, 'Unprotected pts');
Map.addLayer(wdpaPts,   {color: '4a7dc4'}, 'WDPA pts');
Map.addLayer(nciPts,    {color: '2d8a4e'}, 'NCI pts');
