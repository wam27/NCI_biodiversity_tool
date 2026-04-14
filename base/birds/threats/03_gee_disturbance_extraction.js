// ===========================================================================
// NCI THREAT ANALYSIS — STEP 3: GEE DISTURBANCE EXTRACTION
// ===========================================================================
// Purpose:  Extract DIST-ALERT, FIRMS fire, and Hansen tree cover loss data
//           for NCI priority conservation areas and their buffer zones.
//
// HOW TO USE:
//   1. Upload the GeoJSON files from Step 2 as GEE Assets:
//        - threat_inside_polygons.geojson  → users/YOUR_USERNAME/nci_inside
//        - threat_buffer_10km.geojson      → users/YOUR_USERNAME/nci_buffer_10km
//   2. Update the ASSET PATHS below with your actual GEE username
//   3. Run each section separately (comment/uncomment as needed)
//   4. Exported CSVs will appear in your Google Drive
//
// Author:   Wilderson Medina PhD / NCI Biodiversity Assessment
// Date:     April 2026
// ===========================================================================

// ─────────────────────────────────────────────────────────────────────────────
// CONFIGURATION — UPDATE THESE PATHS
// ─────────────────────────────────────────────────────────────────────────────

var insideAreas = ee.FeatureCollection('users/YOUR_USERNAME/nci_inside');
var bufferAreas = ee.FeatureCollection('users/YOUR_USERNAME/nci_buffer_10km');

// Date range for analysis
var START_DATE = '2024-01-01';
var END_DATE   = '2025-12-31';

// Print basic info to verify uploads
print('Inside areas:', insideAreas.size());
print('Buffer areas:', bufferAreas.size());

// ===========================================================================
// SECTION A: OPERA DIST-ALERT — Vegetation Disturbance
// ===========================================================================
// DIST-ALERT detects vegetation loss at 30m resolution every 2-4 days.
// VEG_DIST_STATUS values:
//   0 = no disturbance detected
//   1 = provisional (first detection, not yet confirmed)
//   2 = confirmed (detected in multiple observations)
//   3 = finished (disturbance no longer ongoing)

// Load DIST-ALERT collection for the date range
var distAlert = ee.ImageCollection('OPERA/DIST/DIST-ALERT-HLS_V1')
  .filterDate(START_DATE, END_DATE)
  .select('VEG_DIST_STATUS');

// Create binary mask: 1 where confirmed or finished disturbance, 0 otherwise
var distBinary = distAlert.map(function(img) {
  return img.gte(2).rename('disturbed').copyProperties(img, ['system:time_start']);
});

// Maximum composite: was each pixel EVER disturbed during the period?
var everDisturbed = distBinary.max().rename('ever_disturbed');

// Also get the maximum vegetation anomaly for severity assessment
var vegAnom = ee.ImageCollection('OPERA/DIST/DIST-ALERT-HLS_V1')
  .filterDate(START_DATE, END_DATE)
  .select('VEG_ANOM_MAX');

var maxAnom = vegAnom.max().rename('max_veg_anomaly');

// Combine into single image
var distComposite = everDisturbed.addBands(maxAnom);

// ── Zonal statistics: INSIDE conservation areas ──────────────────────────

var insideDistStats = distComposite.reduceRegions({
  collection: insideAreas,
  reducer: ee.Reducer.sum().combine(ee.Reducer.count(), '', true)
    .combine(ee.Reducer.mean(), '', true),
  scale: 30,
  crs: 'EPSG:4326'
});

// Export inside stats
Export.table.toDrive({
  collection: insideDistStats,
  description: 'NCI_DIST_inside_' + START_DATE.slice(0,4) + '_' + END_DATE.slice(0,4),
  fileNamePrefix: 'NCI_DIST_inside',
  fileFormat: 'CSV',
  selectors: ['poly_id', 'pais', 'tier',
              'ever_disturbed_sum', 'ever_disturbed_count',
              'max_veg_anomaly_mean']
});

// ── Zonal statistics: BUFFER zones ───────────────────────────────────────

var bufferDistStats = distComposite.reduceRegions({
  collection: bufferAreas,
  reducer: ee.Reducer.sum().combine(ee.Reducer.count(), '', true)
    .combine(ee.Reducer.mean(), '', true),
  scale: 30,
  crs: 'EPSG:4326'
});

Export.table.toDrive({
  collection: bufferDistStats,
  description: 'NCI_DIST_buffer10km_' + START_DATE.slice(0,4) + '_' + END_DATE.slice(0,4),
  fileNamePrefix: 'NCI_DIST_buffer10km',
  fileFormat: 'CSV',
  selectors: ['poly_id', 'pais', 'tier',
              'ever_disturbed_sum', 'ever_disturbed_count',
              'max_veg_anomaly_mean']
});


// ===========================================================================
// SECTION B: FIRMS — Active Fire Detections
// ===========================================================================
// FIRMS provides near-real-time fire hotspots from VIIRS and MODIS sensors.
// Each pixel represents a thermal anomaly (potential fire).

var firms = ee.ImageCollection('FIRMS')
  .filterDate(START_DATE, END_DATE)
  .select('T21');  // brightness temperature band

// Count: how many fire observations per pixel
var fireCount = firms.count().rename('fire_count');

// Max brightness: peak intensity
var fireMaxTemp = firms.max().rename('fire_max_temp');

var fireComposite = fireCount.addBands(fireMaxTemp);

// ── Inside ────────────────────────────────────────────────────────────────

var insideFireStats = fireComposite.reduceRegions({
  collection: insideAreas,
  reducer: ee.Reducer.sum().combine(ee.Reducer.count(), '', true),
  scale: 1000  // FIRMS native resolution is ~375m for VIIRS, 1km for MODIS
});

Export.table.toDrive({
  collection: insideFireStats,
  description: 'NCI_FIRMS_inside_' + START_DATE.slice(0,4) + '_' + END_DATE.slice(0,4),
  fileNamePrefix: 'NCI_FIRMS_inside',
  fileFormat: 'CSV',
  selectors: ['poly_id', 'pais', 'tier', 'fire_count_sum', 'fire_count_count']
});

// ── Buffer ────────────────────────────────────────────────────────────────

var bufferFireStats = fireComposite.reduceRegions({
  collection: bufferAreas,
  reducer: ee.Reducer.sum().combine(ee.Reducer.count(), '', true),
  scale: 1000
});

Export.table.toDrive({
  collection: bufferFireStats,
  description: 'NCI_FIRMS_buffer10km_' + START_DATE.slice(0,4) + '_' + END_DATE.slice(0,4),
  fileNamePrefix: 'NCI_FIRMS_buffer10km',
  fileFormat: 'CSV',
  selectors: ['poly_id', 'pais', 'tier', 'fire_count_sum', 'fire_count_count']
});


// ===========================================================================
// SECTION C: HANSEN — Historical Tree Cover Loss (2001-2023)
// ===========================================================================
// Hansen Global Forest Change provides annual tree cover loss data.
// This gives historical context for deforestation trends.

var hansen = ee.Image('UMD/hansen/global_forest_change_2023_v1_11');

// Tree cover in 2000 (baseline)
var treecover2000 = hansen.select('treecover2000');

// Total loss (binary: was this pixel ever lost?)
var totalLoss = hansen.select('loss');

// Loss year (which year was each pixel lost?)
var lossYear = hansen.select('lossyear');

// Create annual loss layers for recent years (2020-2023)
var recentYears = [20, 21, 22, 23];  // corresponds to 2020, 2021, 2022, 2023

var annualLoss = ee.Image.cat(
  recentYears.map(function(yr) {
    return lossYear.eq(yr).rename('loss_20' + yr);
  })
);

// Add baseline tree cover and total loss
var hansenComposite = treecover2000
  .addBands(totalLoss)
  .addBands(annualLoss);

// ── Inside ────────────────────────────────────────────────────────────────

var insideHansenStats = hansenComposite.reduceRegions({
  collection: insideAreas,
  reducer: ee.Reducer.sum().combine(ee.Reducer.mean(), '', true)
    .combine(ee.Reducer.count(), '', true),
  scale: 30,
  crs: 'EPSG:4326'
});

Export.table.toDrive({
  collection: insideHansenStats,
  description: 'NCI_Hansen_inside',
  fileNamePrefix: 'NCI_Hansen_inside',
  fileFormat: 'CSV',
  selectors: ['poly_id', 'pais', 'tier',
              'treecover2000_mean', 'loss_sum', 'loss_count',
              'loss_2020_sum', 'loss_2021_sum', 'loss_2022_sum', 'loss_2023_sum']
});

// ── Buffer ────────────────────────────────────────────────────────────────

var bufferHansenStats = hansenComposite.reduceRegions({
  collection: bufferAreas,
  reducer: ee.Reducer.sum().combine(ee.Reducer.mean(), '', true)
    .combine(ee.Reducer.count(), '', true),
  scale: 30,
  crs: 'EPSG:4326'
});

Export.table.toDrive({
  collection: bufferHansenStats,
  description: 'NCI_Hansen_buffer10km',
  fileNamePrefix: 'NCI_Hansen_buffer10km',
  fileFormat: 'CSV',
  selectors: ['poly_id', 'pais', 'tier',
              'treecover2000_mean', 'loss_sum', 'loss_count',
              'loss_2020_sum', 'loss_2021_sum', 'loss_2022_sum', 'loss_2023_sum']
});


// ===========================================================================
// SECTION D: VISUALIZATION (optional — for verification)
// ===========================================================================

// Visualize disturbance alerts on map
Map.centerObject(insideAreas, 6);

Map.addLayer(everDisturbed.selfMask(), {min: 0, max: 1, palette: ['red']},
             'DIST-ALERT confirmed disturbance');

Map.addLayer(insideAreas, {color: '00FF00'}, 'NCI Priority Areas');
Map.addLayer(bufferAreas, {color: 'FFFF00', opacity: 0.3}, 'Buffer Zones');
