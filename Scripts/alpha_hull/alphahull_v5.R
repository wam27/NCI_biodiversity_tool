alphahull_sf <- function(points,
                         polygon = NULL,
                         concavity = 2,
                         length_threshold = 0,
                         crs_work = 8858,   # global equal earth metric CRS
                         buffer = 0) {
  
  require(sf)
  require(concaveman)
  
  points <- points %>% 
    st_as_sf(coords = c("decimalLongitude", "decimalLatitude"), crs = 4326, remove = FALSE)
  
  if (!inherits(points, "sf"))
    stop("points must be an sf object.")
  
  if (!"POINT" %in% unique(sf::st_geometry_type(points)))
    stop("points must contain POINT geometries.")
  
  # ---------------------------------------
  # 1. Project to metric CRS (EPSG:8858 is global)
  # ---------------------------------------
  
  
  pts_proj <- st_transform(points, crs_work)
  
  # extract coords
  coords <- st_coordinates(pts_proj)
  pts_sf <- st_as_sf(data.frame(id = 1:nrow(coords)), coords = coords, crs = crs_work)
  
  # ---------------------------------------
  # 2. Handle polygon if provided
  # ---------------------------------------
  if (!is.null(polygon)) {
    
    if (!inherits(polygon, "sf"))
      stop("polygon must be an sf polygon.")
    
    poly_proj <- st_transform(polygon, crs_work)
    
    # densify polygon boundary
    poly_dens <- st_segmentize(poly_proj, dfMaxLength = units::set_units(500, m))
    
    # fill polygon interior with points
    bbox <- st_bbox(poly_dens)
    grid <- st_make_grid(poly_dens, cellsize = 500, what = "centers")
    grid <- st_intersection(grid, poly_dens)
    
    # combine: points + polygon boundary + interior fill
    pts_sf <- rbind(
      pts_sf,
      st_as_sf(poly_dens),
      st_as_sf(grid)
    )
  }
  
  # ---------------------------------------
  # 3. concave hull
  # ---------------------------------------
  ch <- concaveman(pts_sf,
                   concavity = concavity,
                   length_threshold = length_threshold)
  
  # ---------------------------------------
  # 4. buffer if needed
  # ---------------------------------------
  if (!buffer == 0)
    ch <- st_buffer(ch, dist = buffer)
  
  return(ch)
}
