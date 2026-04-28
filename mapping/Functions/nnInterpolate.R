nnInterpolate <- function(points, extent, crs = CRS("+proj=longlat +ellps=WGS84 +datum=WGS84 +no_defs")){
  require(gstat)
  nn.rcl <- matrix(
    c(0, 0.5, 0.5, 1,NA, 1),
    nrow = 2, ncol = 3)
  
  blank.raster <- raster(extent(extent))
  res(blank.raster) = res(extent)
  crs(blank.raster) <- crs
  print("Running Nearest Neighbor...")
  gs <- gstat(formula = nn.points$Presence ~ 1, locations = nn.points, nmax = 1)
  nn <- interpolate(blank.raster, gs)
  nn.rc <- reclassify(nn, nn.rcl, right = FALSE)
  
  return(nn.rc)
}