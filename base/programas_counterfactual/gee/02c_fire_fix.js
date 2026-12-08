// =============================================================================
// 02c_fire_fix.js  -  Programas Counterfactual, step 2 fire fix          (v0.2)
// v0.2: monthly images keep their dates (v0.1 returned all blanks).
// -----------------------------------------------------------------------------
// WHY
//   In the main export (02b) fire came back blank for whole areas of P08 and
//   P09, although MODIS has data there for all 288 months (diagnostic run of
//   3 Dec 2026). The fire layer was sampled at 30 m inside a large mixed stack;
//   here it is computed alone and sampled at MODIS's own 500 m pixel, which
//   gives the same value a 30 m sample would (one MODIS pixel = 500 m).
//
// WHAT
//   Re-exports fire_months and fire_years for EVERY point of P08 and P09, not
//   only the blank ones: the points that were not blank act as a control
//   (their values must be identical to 02b). 03_profile.R reads the files
//   (named fire_fix_*.csv) and uses them in place of the 02b fire values.
//
// HOW
//   1. Paste into a new file in the Code Editor; set POINTS_ASSET as in 02b.
//   2. Run. Two tasks appear (fire_fix_P08, fire_fix_P09): click RUN on both.
//   3. Copy the two CSVs from Drive folder NCI_Programas_step2 to
//      Z:/NCI_2026/Programas_Counterfactual/03_covariates/profile/
// =============================================================================

var POINTS_ASSET = 'projects/YOUR-PROJECT/assets/nci_profile_points';  // EDIT (same as 02b)
var DRIVE_FOLDER = 'NCI_Programas_step2';
var PROGRAMMES   = [8, 9];

var burned = ee.ImageCollection('MODIS/061/MCD64A1')
               .filterDate('2001-01-01', '2025-01-01').select('BurnDate');
var proj = burned.first().projection();                  // MODIS sinusoidal, ~463 m

// copyProperties keeps each month's date: without it the yearly filter below
// finds no images and every value comes out blank (the v0.1 bug).
var monthly = burned.map(function (i) {
  return i.gt(0).unmask(0).copyProperties(i, ['system:time_start']);
});
var fireMonths = monthly.sum();
var years = [];
for (var y = 2001; y <= 2024; y++) {
  years.push(monthly.filterDate(y + '-01-01', (y + 1) + '-01-01').max());
}
var fireYears = ee.ImageCollection(years).sum();
var fire = ee.Image.cat([fireMonths.rename('fire_months'), fireYears.rename('fire_years')])
             .toInt16().setDefaultProjection(proj);

var points = ee.FeatureCollection(POINTS_ASSET);
PROGRAMMES.forEach(function (p) {
  var pts = points.filter(ee.Filter.eq('prog_id', p));
  var out = fire.reduceRegions({collection: pts, reducer: ee.Reducer.first(),
                                crs: proj, scale: proj.nominalScale(), tileScale: 4});
  var name = 'fire_fix_P' + (p < 10 ? '0' : '') + p;
  Export.table.toDrive({collection: out, description: name, folder: DRIVE_FOLDER,
                        fileNamePrefix: name, fileFormat: 'CSV',
                        selectors: ['pt_id', 'fire_months', 'fire_years']});
});

// Quick check before exporting: 200 points in the area of P08 that was blank
// in 02b (south of 8.6 S). Expect 0 blanks.
var blankArea = ee.Geometry.Rectangle([-78, -10.5, -75, -8.6]);
var test = fire.reduceRegions({collection: points.filter(ee.Filter.eq('prog_id', 8))
                                                 .filterBounds(blankArea).limit(200),
                               reducer: ee.Reducer.first(), crs: proj,
                               scale: proj.nominalScale()});
print('P08 test: points with blank fire (expect 0):',
      test.filter(ee.Filter.notNull(['fire_months', 'fire_years']).not()).size());
print('P08 test: first 5 values (expect numbers, mostly 0):', test.limit(5));
print('Monthly images with a date (expect 288):',
      monthly.filter(ee.Filter.notNull(['system:time_start'])).size());
print('Two export tasks created: open the Tasks tab and click RUN on both.');
