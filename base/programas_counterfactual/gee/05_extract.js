// =============================================================================
// 05_extract.js  -  Programas Counterfactual, analysis extraction (step 2)  v0.2
// v0.2: single-band images keep their band name (P05 lossyear came out as 'first').
// -----------------------------------------------------------------------------
// Step 2 of ANALYSIS_PLAN.md. Measures, at every analysis-sample point of ONE
// programme, what the analysis needs, in four light tasks (lesson from the 02b
// timeouts: no single heavy stack):
//
//   E1 static     elev_m, slope_deg, treecover2000, datamask, pop_km2_2000,
//                 pop_km2_2020, travel_min
//   E2 landcover  lc_1985 ... lc_2024 (MapBiomas class every year, each country's
//                 own collection) and lc_source (1 Ecuador, 2 Peru, 3 Colombia,
//                 4 Bolivia, 5 Mexico; the country of the point, D34)
//   E3 forest     lossyear (Hansen; 0 = no loss where observed); in humid
//                 programmes also tmf_1990 ... tmf_2024 (JRC TMF yearly status:
//                 1 undisturbed, 2 degraded, 3 deforested, 4 regrowth, 5 water,
//                 6 other; blank = outside tropical moist forest), tmf_degr_year,
//                 tmf_defor_year (first year of degradation / deforestation)
//   E4 fire       fire_2001 ... fire_2024 (1 = burned that year, MODIS MCD64A1,
//                 computed alone at its own 500 m pixel; dates kept, cf. 02c)
//
// Roads and concessions are added in R (step 3).
//
// HOW TO RUN (per programme; P04 first)
//   1. Upload Z:/NCI_2026/Programas_Counterfactual/02_samples/analysis/gee_upload/
//      P04_points.csv as a CSV table asset named nci_P04_points (X = longitude,
//      Y = latitude). Wait until the upload task finishes.
//   2. Set POINTS_ASSET and PROGRAMME below. Keep PREFLIGHT = true. Run.
//      Every source must say FOUND; read the TMF band names, the point count and
//      the blanks table. Paste the Console to Claude.
//   3. Set PREFLIGHT = false. Run. Click RUN on every task in the Tasks tab
//      (4 parts x 4 tasks for P04). A failed part can be re-run alone: run the
//      script again and click RUN only on that part (the split is fixed).
//   4. Copy the CSVs from Drive folder DRIVE_FOLDER into
//      Z:/NCI_2026/Programas_Counterfactual/03_covariates/analysis/P04/
// =============================================================================

// ---- Settings ------------------------------------------------------------------
var PREFLIGHT    = true;
var PROGRAMME    = 4;
var POINTS_ASSET = 'projects/YOUR-PROJECT/assets/nci_P04_points';   // EDIT
var TASKS        = ['E1', 'E2', 'E3', 'E4'];   // which tasks to create
var CHUNK_SIZE   = 20000;                      // points per export task
var DRIVE_FOLDER = 'NCI_Programas_step4';
var SPLIT_SEED   = 20261209;
var HUMID        = [1, 2, 3, 4, 6, 8];         // programmes with TMF (D38)
var LC_FIRST = 1985, LC_LAST = 2024;
var TMF_FIRST = 1990, TMF_LAST = 2024;
var FIRE_FIRST = 2001, FIRE_LAST = 2024;

var MAPBIOMAS = [
  {code: 1, country: 'Ecuador',  id: 'projects/mapbiomas-public/assets/ecuador/lulc/v1'},
  {code: 2, country: 'Peru',     id: 'projects/mapbiomas-public/assets/peru/lulc/v1'},
  {code: 3, country: 'Colombia', id: 'projects/mapbiomas-public/assets/colombia/lulc/v1'},
  {code: 4, country: 'Bolivia',  id: 'projects/mapbiomas-public/assets/bolivia/lulc/v1'},
  {code: 5, country: 'Mexico',   id: 'projects/mapbiomas-public/assets/mexico/lulc/v1'}
];
var HANSEN   = 'UMD/hansen/global_forest_change_2024_v1_12';
var DEM      = 'COPERNICUS/DEM/GLO30';
var BURNED   = 'MODIS/061/MCD64A1';
var WORLDPOP = 'WorldPop/GP/100m/pop';
var ACCESS   = 'Oxford/MAP/accessibility_to_cities_2015_v1_0';
var TMF_ANNUAL = 'projects/JRC/TMF/v1_2025/AnnualChanges';
var TMF_DEGR   = 'projects/JRC/TMF/v1_2025/DegradationYear';
var TMF_DEFOR  = 'projects/JRC/TMF/v1_2025/DeforestationYear';

// ---- Helpers -------------------------------------------------------------------
function pad2(n) { return (n < 10 ? '0' : '') + n; }
function years(a, b) { var y = []; for (var i = a; i <= b; i++) y.push(i); return y; }
function found(id) {
  try { return ee.data.getAsset(id) ? true : false; } catch (e) { return false; }
}
var isHumid = HUMID.indexOf(PROGRAMME) >= 0;
var P = 'P' + pad2(PROGRAMME);

// ---- E1 static -----------------------------------------------------------------
function imageE1() {
  var demIc = ee.ImageCollection(DEM).select('DEM');
  var dem = demIc.mosaic().setDefaultProjection(demIc.first().projection());
  var gfc = ee.Image(HANSEN);
  var pop = function (y) {
    return ee.ImageCollection(WORLDPOP).filter(ee.Filter.eq('year', y)).select('population')
             .mosaic().multiply(100).rename('pop_km2_' + y);   // people per 100 m pixel x 100 = per km2
  };
  return ee.Image.cat([
    dem.rename('elev_m'), ee.Terrain.slope(dem).rename('slope_deg'),
    gfc.select('treecover2000'), gfc.select('datamask'),
    pop(2000), pop(2020),
    ee.Image(ACCESS).select('accessibility').rename('travel_min')]);
}
var BANDS_E1 = ['elev_m', 'slope_deg', 'treecover2000', 'datamask', 'pop_km2_2000', 'pop_km2_2020', 'travel_min'];

// ---- E2 land cover ---------------------------------------------------------------
function imageE2() {
  var perCountry = MAPBIOMAS.filter(function (m) { return found(m.id); }).map(function (m) {
    var ic = ee.ImageCollection(m.id);
    var cids = ic.aggregate_array('collection_id').distinct().getInfo();
    if (cids.length) ic = ic.filter(ee.Filter.eq('collection_id', Math.max.apply(null, cids)));
    var bands = years(LC_FIRST, LC_LAST).map(function (y) {
      return ic.filter(ee.Filter.eq('year', y)).select('classification').mosaic().rename('lc_' + y);
    });
    var stack = ee.Image.cat(bands);
    return stack.addBands(ee.Image.constant(m.code).rename('lc_source')
                .updateMask(stack.select('lc_' + LC_LAST).mask())).toInt16();
  });
  return ee.ImageCollection(perCountry).mosaic();
}
var BANDS_E2 = years(LC_FIRST, LC_LAST).map(function (y) { return 'lc_' + y; }).concat(['lc_source']);

// ---- E3 forest ---------------------------------------------------------------------
function imageE3() {
  var gfc = ee.Image(HANSEN);
  var img = gfc.select('lossyear').unmask(0).updateMask(gfc.select('datamask').gt(0)).rename('lossyear');
  if (isHumid) {
    var ann = ee.ImageCollection(TMF_ANNUAL).mosaic();
    var tmfBands = years(TMF_FIRST, TMF_LAST).map(function (y) { return 'Dec' + y; });
    var tmfNames = years(TMF_FIRST, TMF_LAST).map(function (y) { return 'tmf_' + y; });
    img = img.addBands(ann.select(tmfBands, tmfNames))
             .addBands(ee.ImageCollection(TMF_DEGR).mosaic().select([0], ['tmf_degr_year']))
             .addBands(ee.ImageCollection(TMF_DEFOR).mosaic().select([0], ['tmf_defor_year']));
  }
  return img.toInt16();
}
var BANDS_E3 = ['lossyear'].concat(isHumid
  ? years(TMF_FIRST, TMF_LAST).map(function (y) { return 'tmf_' + y; }).concat(['tmf_degr_year', 'tmf_defor_year'])
  : []);

// ---- E4 fire -----------------------------------------------------------------------
var burned = ee.ImageCollection(BURNED).select('BurnDate');
var fireProj = burned.first().projection();
function imageE4() {
  var bands = years(FIRE_FIRST, FIRE_LAST).map(function (y) {
    // filter by date FIRST (images still carry their dates), then turn into burned yes/no
    return burned.filterDate(y + '-01-01', (y + 1) + '-01-01')
                 .map(function (i) { return i.gt(0).unmask(0); })
                 .max().rename('fire_' + y);
  });
  return ee.Image.cat(bands).toInt16().setDefaultProjection(fireProj);
}
var BANDS_E4 = years(FIRE_FIRST, FIRE_LAST).map(function (y) { return 'fire_' + y; });

var TASK_DEF = {
  E1: {name: 'static',    image: imageE1, bands: BANDS_E1, native: false},
  E2: {name: 'landcover', image: imageE2, bands: BANDS_E2, native: false},
  E3: {name: 'forest',    image: imageE3, bands: BANDS_E3, native: false},
  E4: {name: 'fire',      image: imageE4, bands: BANDS_E4, native: true}
};
// With a single-band image, reduceRegions names the output after the reducer
// ("first"), not the band; setOutputs keeps the band name (v0.2 fix: P05 lossyear).
function sample(img, fc, native, bands) {
  var red = (bands && bands.length === 1) ? ee.Reducer.first().setOutputs(bands) : ee.Reducer.first();
  var args = {collection: fc, reducer: red, tileScale: 4};
  if (native) { args.crs = fireProj; args.scale = fireProj.nominalScale(); } else { args.scale = 30; }
  return img.reduceRegions(args);
}

// ---- Points --------------------------------------------------------------------------
var points = ee.FeatureCollection(POINTS_ASSET);

// ---- Preflight -------------------------------------------------------------------------
if (PREFLIGHT) {
  print('=== ' + P + ' | humid (TMF): ' + isHumid + ' ===');
  print('=== DATA SOURCES ===');
  MAPBIOMAS.forEach(function (m) { print((found(m.id) ? 'FOUND ' : 'NOT FOUND ') + 'MapBiomas ' + m.country); });
  [HANSEN, DEM, BURNED, WORLDPOP, ACCESS].concat(isHumid ? [TMF_ANNUAL, TMF_DEGR, TMF_DEFOR] : [])
    .forEach(function (id) { print((found(id) ? 'FOUND ' : 'NOT FOUND ') + id); });
  if (isHumid) {
    var tb = ee.ImageCollection(TMF_ANNUAL).first().bandNames();
    print('TMF annual bands (count, first, last):', tb.size(), tb.get(0), tb.get(-1));
  }
  print('=== POINTS ===');
  print('Points in asset:', points.size());
  print('Programme ids in asset (expect only ' + PROGRAMME + '):', points.aggregate_histogram('prog_id'));
  print('Columns:', points.first().propertyNames());

  print('=== BLANKS on 500 random points (expect ~0; TMF blank = outside moist forest) ===');
  var test = points.randomColumn('r', 1).sort('r').limit(500);
  TASKS.forEach(function (t) {
    var d = TASK_DEF[t];
    var out = sample(d.image(), test, d.native, d.bands);
    var counts = ee.Dictionary.fromLists(d.bands,
      d.bands.map(function (b) { return out.filter(ee.Filter.notNull([b]).not()).size(); }));
    print(t + ' ' + d.name + ': blanks per column', counts);
  });
  print('=== TEST: 3 points, all tasks ===');
  var t3 = points.limit(3);
  TASKS.forEach(function (t) { var d = TASK_DEF[t]; print(t, sample(d.image(), t3, d.native, d.bands)); });
}

// ---- Export ---------------------------------------------------------------------------------
if (!PREFLIGHT) {
  var n = points.size().getInfo();
  var k = Math.max(1, Math.ceil(n / CHUNK_SIZE));
  var pr = points.randomColumn('split', SPLIT_SEED);
  var created = 0;
  TASKS.forEach(function (t) {
    var d = TASK_DEF[t];
    var img = d.image();
    for (var i = 0; i < k; i++) {
      var part = pr.filter(ee.Filter.and(ee.Filter.gte('split', i / k), ee.Filter.lt('split', (i + 1) / k)));
      var name = P + '_' + t + '_' + d.name + '_part' + (i + 1) + 'of' + k;
      Export.table.toDrive({collection: sample(img, part, d.native, d.bands), description: name,
                            folder: DRIVE_FOLDER, fileNamePrefix: name, fileFormat: 'CSV',
                            selectors: ['pt_id'].concat(d.bands)});
      created++;
    }
  });
  print(P + ': ' + n + ' points, ' + k + ' part(s) per task; ' + created + ' tasks created. Click RUN on each.');
}
