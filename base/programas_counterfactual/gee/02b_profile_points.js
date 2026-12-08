// =============================================================================
// 02b_profile_points.js  -  Programas Counterfactual, step 2            (v0.4)
// v0.4: P09/P10 timed out -> road distance moved to R (ROADS_IN_GEE = false);
//       exports can be limited to some programmes and split into parts.
// v0.3: Peru C4 codes 51, 52, 70, 92 and Mexico C1 codes 45, 88, 89 (natural);
//       Mexico-only override: 25 = other.
// v0.2: lossyear blank -> 0 where observed; natural/human-use history
//       (lu_human_years, lu_switches, lu_unmapped_years); class check in preflight.
// -----------------------------------------------------------------------------
// WHAT IT DOES
//   Reads the profiling points made by 02a_zones.R and, for every point,
//   samples the layers below. The result describes each zone (NCI, other
//   official land, unprotected) so that step 3 can judge what each programme
//   can and cannot test. Nothing here estimates any effect.
//
//   Terrain     elev_m, slope_deg            Copernicus GLO-30 DEM
//   Forest      treecover2000, lossyear      Hansen GFC v1.12 (lossyear 1-24 =
//               datamask                     2001-2024; 0 = no loss)
//   Land cover  lc_1985, lc_2000, lc_2024    MapBiomas, each country's own
//               lc_changes, lc_source        collection (lc_source: 1 Ecuador,
//                                            2 Peru, 3 Colombia, 4 Bolivia,
//                                            5 Mexico). lc_changes = number of
//                                            year-to-year class changes 1985-2024
//               lu_human_years               years (of 40) under human use
//               lu_switches                  natural <-> human-use switches
//               lu_unmapped_years            years with a class missing from
//                                            the group table (must be 0)
//   Fire        fire_months, fire_years      MODIS MCD64A1 burned area, 2001-2024
//   People      pop_km2_2000, pop_km2_2020   WorldPop 100 m, converted from
//                                            people per pixel (1 ha) to people
//                                            per km2 (x100) - pilot lesson
//   Access      travel_min                   travel time to the nearest city of
//                                            50,000+ (Weiss et al. 2018, Nature)
//               road_dist_m                  distance to nearest GRIP4 road,
//                                            computed at ROAD_SCALE metres
//
// HOW TO RUN (once per project)
//   1. In RStudio, make a clean copy of the points for Earth Engine (the
//      project CSVs carry an Excel marker that Earth Engine misreads):
//        pts <- readr::read_csv("Z:/NCI_2026/Programas_Counterfactual/01_audit/zones/profile_points.csv")
//        readr::write_csv(pts[, c("pt_id","prog_id","zone_class","longitude","latitude")],
//          "Z:/NCI_2026/Programas_Counterfactual/02_samples/profile_points_gee.csv")
//   2. code.earthengine.google.com > Assets > NEW > CSV file (.csv) > choose
//      profile_points_gee.csv. Name it nci_profile_points. Check that the X and
//      Y columns are "longitude" and "latitude". Wait until the upload task in
//      the Tasks tab is finished.
//   3. Paste this script into a new file. Edit POINTS_ASSET below with the path
//      of your asset (shown in the Assets tab, e.g. projects/xxx/assets/...).
//   4. Run with PREFLIGHT = true. Read the Console: every data source must say
//      FOUND, and the point counts must match 02a. Paste the Console to Claude.
//   5. Set PREFLIGHT = false and Run. Ten tasks appear in the Tasks tab
//      (P01_profile ... P10_profile). Click RUN on each.
//   6. When done, copy the ten CSVs from Google Drive folder DRIVE_FOLDER to
//      Z:/NCI_2026/Programas_Counterfactual/03_covariates/profile/
// =============================================================================

// ---- Settings ----------------------------------------------------------------
var PREFLIGHT    = true;                                              // true = checks only
var POINTS_ASSET = 'projects/YOUR-PROJECT/assets/nci_profile_points';  // EDIT
var DRIVE_FOLDER = 'NCI_Programas_step2';
var PROGRAMMES   = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10];
var LC_FIRST = 1985, LC_MID = 2000, LC_LAST = 2024;   // 2024 = last year all five countries share
// v0.4 (P09 and P10 timed out): road distance is now computed in R from GRIP4
// for ALL programmes (one method everywhere); Earth Engine road values from
// the first P01-P08 exports are ignored. Large programmes export in parts.
var ROADS_IN_GEE = false;    // false = no road distance here (computed in R)
var EXPORT_ONLY  = [9, 10];  // programmes to export in this run ([] = all)
var CHUNK_SIZE   = 2000;     // points per export task (random, fixed-seed split)
var ROAD_SCALE   = 250;      // metres per pixel for the road-distance grid
var ROAD_SEARCH  = 1024;     // pixels searched: 1024 x 250 m = 256 km maximum distance

// MapBiomas: candidate asset paths per country, tried in order. The first is
// the common "lulc/v1" form (one image per year, band "classification"); the
// second, where given, is the country site's own path (one image, bands
// "classification_YYYY"). The preflight shows which one was found.
var MAPBIOMAS = [
  {code: 1, country: 'Ecuador',  ids: ['projects/mapbiomas-public/assets/ecuador/lulc/v1']},
  {code: 2, country: 'Peru',     ids: ['projects/mapbiomas-public/assets/peru/lulc/v1',
                                       'projects/mapbiomas-public/assets/peru/collection4/mapbiomas_peru_collection4_coverage_v1']},
  {code: 3, country: 'Colombia', ids: ['projects/mapbiomas-public/assets/colombia/lulc/v1',
                                       'projects/mapbiomas-colombia/assets/LULC/COLECCION3/INTEGRACION/COLOMBIA-1']},
  {code: 4, country: 'Bolivia',  ids: ['projects/mapbiomas-public/assets/bolivia/lulc/v1']},
  {code: 5, country: 'Mexico',   ids: ['projects/mapbiomas-public/assets/mexico/lulc/v1'],
   override: {25: 2}}   // Mexico only: 25 = bare soil, counted as "other" (table row applies_to = Mexico)
];

// Natural / human-use groups of MapBiomas classes. COPY OF
// config/mapbiomas_land_use_groups.csv - the two must match (step 3 checks it).
// 0 = natural, 1 = human use, 2 = other (water, bare parent class, beaches,
// not observed). Any code not listed becomes 3 = UNMAPPED and is counted.
var LU_NATURAL = [1, 3, 4, 5, 6, 49, 10, 11, 12, 13, 29, 32, 50, 61, 66, 68, 81, 82, 34,
                  51, 52, 70, 92,     // Peru C4
                  45, 88, 89];        // Mexico C1
var LU_HUMAN   = [9, 14, 15, 18, 19, 20, 21, 35, 36, 39, 40, 41, 46, 47, 48, 62, 72, 24, 25, 30, 31];
var LU_OTHER   = [23, 22, 26, 33, 27, 0];

var HANSEN   = 'UMD/hansen/global_forest_change_2024_v1_12';
var DEM      = 'COPERNICUS/DEM/GLO30';
var BURNED   = 'MODIS/061/MCD64A1';
var WORLDPOP = 'WorldPop/GP/100m/pop';
var ACCESS   = 'Oxford/MAP/accessibility_to_cities_2015_v1_0';
var ROADS    = ['projects/sat-io/open-datasets/GRIP4/Central-South-America',
                'projects/sat-io/open-datasets/GRIP4/North-America'];

// ---- Helpers -------------------------------------------------------------------
function pad2(n) { return (n < 10 ? '0' : '') + n; }

// Returns {id, type} of the first candidate that exists, or null.
function findAsset(ids) {
  for (var i = 0; i < ids.length; i++) {
    try {
      var a = ee.data.getAsset(ids[i]);
      if (a) return {id: ids[i], type: a.type};
    } catch (e) { /* not found or no access: try the next one */ }
  }
  return null;
}

// Land cover of one year from either asset form.
function lcYear(info, year, cid) {
  if (info.type === 'IMAGE') {
    return ee.Image(info.id).select('classification_' + year).rename('y' + year);
  }
  var ic = ee.ImageCollection(info.id).filter(ee.Filter.eq('year', year));
  if (cid !== null) ic = ic.filter(ee.Filter.eq('collection_id', cid));
  return ic.select('classification').mosaic().rename('y' + year);
}

// Latest collection_id inside an ImageCollection (some hold more than one).
function latestCollectionId(info) {
  if (info.type === 'IMAGE') return null;
  var ids = ee.ImageCollection(info.id).aggregate_array('collection_id').distinct().getInfo();
  if (!ids.length) return null;
  return Math.max.apply(null, ids);
}

var LU_FROM = LU_NATURAL.concat(LU_HUMAN, LU_OTHER);
var LU_TO   = LU_NATURAL.map(function () { return 0; })
                .concat(LU_HUMAN.map(function () { return 1; }), LU_OTHER.map(function () { return 2; }));

// ---- Points ----------------------------------------------------------------------
var points = ee.FeatureCollection(POINTS_ASSET);

// ---- Land cover: one mosaic of the five national collections -------------------
// Each national map covers only its own country, so mosaicking them gives every
// point the map of the country it falls in; lc_source records which one.
var lcImages = [];
var lcReport = [];
MAPBIOMAS.forEach(function (m) {
  var info = findAsset(m.ids);
  if (!info) { lcReport.push(m.country + ': NOT FOUND (points there get no land cover)'); return; }
  var cid = latestCollectionId(info);
  var years = [];
  for (var y = LC_FIRST; y <= LC_LAST; y++) years.push(lcYear(info, y, cid));
  var stack = ee.Image.cat(years);
  var changes = ee.Image(0), huYears = ee.Image(0), switches = ee.Image(0), unmapped = ee.Image(0);
  // Country-specific overrides of the shared table (e.g. Mexico code 25).
  var from = LU_FROM.slice(), to = LU_TO.slice();
  if (m.override) {
    Object.keys(m.override).forEach(function (c) {
      var i = from.indexOf(Number(c));
      if (i >= 0) to[i] = m.override[c]; else { from.push(Number(c)); to.push(m.override[c]); }
    });
  }
  var grp = function (k) { return stack.select(k).remap(from, to, 3); };
  var gPrev = grp(0);
  huYears  = huYears.add(gPrev.eq(1));
  unmapped = unmapped.add(gPrev.eq(3));
  for (var k = 1; k < years.length; k++) {
    var g = grp(k);
    changes  = changes.add(stack.select(k).neq(stack.select(k - 1)));
    huYears  = huYears.add(g.eq(1));
    unmapped = unmapped.add(g.eq(3));
    // a switch = natural <-> human use between consecutive years
    switches = switches.add(g.neq(gPrev).and(g.lt(2)).and(gPrev.lt(2)));
    gPrev = g;
  }
  var img = ee.Image.cat([
    stack.select('y' + LC_FIRST).rename('lc_' + LC_FIRST),
    stack.select('y' + LC_MID).rename('lc_' + LC_MID),
    stack.select('y' + LC_LAST).rename('lc_' + LC_LAST),
    changes.rename('lc_changes'),
    huYears.rename('lu_human_years'),
    switches.rename('lu_switches'),
    unmapped.rename('lu_unmapped_years'),
    ee.Image.constant(m.code).rename('lc_source')
  ]).updateMask(stack.select('y' + LC_LAST).mask()).toInt16();
  lcImages.push(img);
  lcReport.push(m.country + ': FOUND ' + info.id + ' (' + info.type +
                (cid !== null ? ', collection_id ' + cid : '') + ')');
});
var landcover = ee.ImageCollection(lcImages).mosaic();

// ---- Terrain -------------------------------------------------------------------
var demIc = ee.ImageCollection(DEM).select('DEM');
var dem   = demIc.mosaic().setDefaultProjection(demIc.first().projection());
var terrain = ee.Image.cat([dem.rename('elev_m'),
                            ee.Terrain.slope(dem).rename('slope_deg')]);

// ---- Forest (Hansen) ------------------------------------------------------------
// lossyear: Hansen hides "no loss" as a masked pixel. It is set to 0 wherever
// the satellite observed the ground (datamask 1 = land, 2 = water), so a blank
// in the output always means "no data", never "no loss".
var gfc = ee.Image(HANSEN);
var forest = ee.Image.cat([
  gfc.select('treecover2000'),
  gfc.select('lossyear').unmask(0).updateMask(gfc.select('datamask').gt(0)),
  gfc.select('datamask')]);

// ---- Fire (MODIS burned area) -----------------------------------------------------
var burned = ee.ImageCollection(BURNED).filterDate('2001-01-01', '2025-01-01').select('BurnDate');
var fireMonths = burned.map(function (i) { return i.gt(0).unmask(0); }).sum();
var fireYearsList = [];
for (var fy = 2001; fy <= 2024; fy++) {
  fireYearsList.push(burned.filterDate(fy + '-01-01', (fy + 1) + '-01-01')
                           .map(function (i) { return i.gt(0).unmask(0); }).max());
}
var fireYears = ee.ImageCollection(fireYearsList).sum();
var fire = ee.Image.cat([fireMonths.rename('fire_months'), fireYears.rename('fire_years')]).toInt16();

// ---- People (WorldPop; people per 100 m pixel x 100 = people per km2) ----------
function popKm2(year) {
  return ee.ImageCollection(WORLDPOP).filter(ee.Filter.eq('year', year))
           .select('population').mosaic().multiply(100).rename('pop_km2_' + year);
}
var people = ee.Image.cat([popKm2(2000), popKm2(2020)]);

// ---- Access -----------------------------------------------------------------------
var travel = ee.Image(ACCESS).select('accessibility').rename('travel_min');

// Distance to the nearest road, built per programme (see export loop). The grid
// is in Web Mercator, whose metres are stretched by 1/cos(latitude); multiplying
// by cos(latitude) gives true distance to within about 1% at these latitudes.
var roadsAll = ee.FeatureCollection(ROADS[0]).merge(ee.FeatureCollection(ROADS[1]));
function roadDistance(region) {
  var proj  = ee.Projection('EPSG:3857').atScale(ROAD_SCALE);
  var grid  = ee.Image(0).byte().paint(roadsAll.filterBounds(region), 1);
  var dist  = grid.reproject(proj).fastDistanceTransform(ROAD_SEARCH).sqrt()
                  .multiply(ROAD_SCALE).reproject(proj);
  var coslat = ee.Image.pixelLonLat().select('latitude').multiply(Math.PI / 180).cos();
  return dist.multiply(coslat).rename('road_dist_m');
}

var BASE = ee.Image.cat([terrain, forest, landcover, fire, people, travel]);
var OUT_COLS = ['pt_id', 'prog_id', 'zone_class',
                'elev_m', 'slope_deg', 'treecover2000', 'lossyear', 'datamask',
                'lc_' + LC_FIRST, 'lc_' + LC_MID, 'lc_' + LC_LAST, 'lc_changes', 'lc_source',
                'lu_human_years', 'lu_switches', 'lu_unmapped_years',
                'fire_months', 'fire_years', 'pop_km2_2000', 'pop_km2_2020',
                'travel_min', 'road_dist_m'];

// ---- Preflight: checks only, nothing exported --------------------------------------
if (PREFLIGHT) {
  print('=== DATA SOURCES ===');
  lcReport.forEach(function (s) { print('MapBiomas ' + s); });
  [HANSEN, ACCESS, DEM, BURNED, WORLDPOP].concat(ROADS).forEach(function (id) {
    print((findAsset([id]) ? 'FOUND ' : 'NOT FOUND ') + id);
  });

  print('=== POINTS ===');
  print('Total points (02a reported 70,557):', points.size());
  print('Points per programme:', points.aggregate_histogram('prog_id'));
  print('Columns of the first point:', points.first().propertyNames());

  print('=== LAND-COVER CLASSES (about 3% of points, all programmes) ===');
  print('Every code below must be in config/mapbiomas_land_use_groups.csv.');
  print('lu_unmapped_years must be {0: ...} only; any other key = a class missing from the table.');
  var sub = points.randomColumn('r', 20261203).filter(ee.Filter.lt('r', 0.03));
  var sv  = landcover.reduceRegions({collection: sub, reducer: ee.Reducer.first(),
                                     scale: 30, tileScale: 4});
  MAPBIOMAS.forEach(function (m) {
    var s = sv.filter(ee.Filter.eq('lc_source', m.code));
    print(m.country + ': points', s.size(),
          'classes 1985', s.aggregate_histogram('lc_' + LC_FIRST),
          'classes 2024', s.aggregate_histogram('lc_' + LC_LAST),
          'unmapped years', s.aggregate_histogram('lu_unmapped_years'));
  });

  print('=== TEST: 5 points of P05 ===');
  var test = points.filter(ee.Filter.eq('prog_id', 5)).limit(5);
  var testImg = BASE.addBands(roadDistance(test.geometry().bounds().buffer(300000)));
  print(testImg.reduceRegions({collection: test, reducer: ee.Reducer.first(),
                               scale: 30, tileScale: 4}));
  Map.addLayer(points, {color: 'red'}, 'profiling points');
  Map.centerObject(points, 4);
}

// ---- Export: one CSV per programme ----------------------------------------------------
if (!PREFLIGHT) {
  var cols  = ROADS_IN_GEE ? OUT_COLS : OUT_COLS.filter(function (c) { return c !== 'road_dist_m'; });
  var progs = EXPORT_ONLY.length ? EXPORT_ONLY : PROGRAMMES;
  var nTasks = 0;
  progs.forEach(function (p) {
    var pts = points.filter(ee.Filter.eq('prog_id', p));
    var img = BASE;
    if (ROADS_IN_GEE) img = img.addBands(roadDistance(pts.geometry().bounds().buffer(300000)));
    // Split into parts of about CHUNK_SIZE points with a fixed random number, so
    // every point is in exactly one part and the split is the same on every run.
    var n = pts.size().getInfo();
    var k = Math.max(1, Math.ceil(n / CHUNK_SIZE));
    var ptsR = pts.randomColumn('split', 20261203);
    for (var i = 0; i < k; i++) {
      var part = ptsR.filter(ee.Filter.and(ee.Filter.gte('split', i / k),
                                           ee.Filter.lt('split', (i + 1) / k)));
      var name = 'P' + pad2(p) + '_profile' + (k > 1 ? '_part' + (i + 1) + 'of' + k : '');
      Export.table.toDrive({
        collection: img.reduceRegions({collection: part, reducer: ee.Reducer.first(),
                                       scale: 30, tileScale: 8}),
        description: name, folder: DRIVE_FOLDER, fileNamePrefix: name,
        fileFormat: 'CSV', selectors: cols
      });
      nTasks++;
    }
    print('P' + pad2(p) + ': ' + n + ' points in ' + k + ' part(s)');
  });
  print(nTasks + ' export tasks created: open the Tasks tab and click RUN on each.');
}
