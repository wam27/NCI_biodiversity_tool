# Load custom ahull2 function
ahull2 <- dget("Scripts/Git/NCI_biodiversity_tool/alpha_hull/ahull.R")

# Main alphahull function
alphahull <- function(points, 
                      polygon = NULL, 
                      buffer,
                      crs1 = CRS("+proj=utm +zone=19 +south +datum=WGS84 +units=m +no_defs"),
                      crs2 = CRS("+proj=longlat +datum=WGS84 +no_defs")) {
  
  require(sf)
  require(alphahull)
  require(SpatialPosition)
  require(sp)
  require(terra)
  
  print("Generating Alpha Hull...")
  
  # Check if points is SpatVector and convert to data.frame
  if (inherits(points, "SpatVector")) {
    points_df <- as.data.frame(points, geom = "XY")
    # Rename columns if needed
    if ("x" %in% names(points_df) && "y" %in% names(points_df)) {
      names(points_df)[names(points_df) == "x"] <- "decimalLongitude"
      names(points_df)[names(points_df) == "y"] <- "decimalLatitude"
    }
    points <- points_df
  }
  
  # Remove duplicate coordinates BEFORE converting to spatial
  points <- points[!duplicated(points[, c("decimalLongitude", "decimalLatitude")]), ]
 
  # Convert to spatial points
  coordinates(points) <- ~ decimalLongitude + decimalLatitude
  proj4string(points) <- CRS("+proj=longlat +datum=WGS84")
  
  # Transform to projected CRS
  presences <- spTransform(points, crs1)
  hull.coords <- presences@coords
  
  # Calculate distances and alpha
  pair.dist <- distance(hull.coords, lonlat = FALSE)
  diag(pair.dist) <- NA
  alpha <- median(pair.dist, na.rm = TRUE)
  
  # Handle polygon if provided
  if (!is.null(polygon) && length(polygon) > 0) {
    
    # Convert polygon if it's SpatVector
    if (inherits(polygon, "SpatVector")) {
      polygon <- as(st_as_sf(polygon), "Spatial")
    }
    
    poly.p <- spTransform(polygon, crs1)
    poly.p <- as_Spatial(st_segmentize(st_as_sf(poly.p), 
                                       units::set_units((alpha/4), m)))
    
    for (k in 1:length(poly.p@polygons[[1]]@Polygons)) {
      poly.coords <- poly.p@polygons[[1]]@Polygons[[k]]@coords
      colnames(poly.coords) <- colnames(hull.coords)
      hull.coords <- rbind(hull.coords, poly.coords)
    }
    
    if (is.na(alpha)) {
      pair.dist <- distance(hull.coords, lonlat = FALSE)
      diag(pair.dist) <- NA
      alpha <- median(pair.dist, na.rm = TRUE)
    }
    
    fill.points <- CreateGrid(poly.p, (alpha/2))
    fill.points <- fill.points[poly.p, ]
    hull.coords <- rbind(hull.coords, fill.points@coords)
  }
  
  # Remove duplicates after adding polygon points
  hull.coords <- hull.coords[!duplicated(hull.coords), ]
  
  # IMPROVED: Use data.frame for more robust deduplication
  hull.df <- as.data.frame(hull.coords)
  colnames(hull.df) <- c("x", "y")
  
  # Round to handle floating point precision
  hull.df$x <- round(hull.df$x, digits = 3)  # ~1 meter precision
  hull.df$y <- round(hull.df$y, digits = 3)
  
  # Remove duplicates using data.frame method
  hull.df <- hull.df[!duplicated(hull.df), ]
  
  # Convert back to matrix
  hull.coords <- as.matrix(hull.df)
  colnames(hull.coords) <- NULL
  
  
  # Check if we have enough points
  if (nrow(hull.coords) < 3) {
    stop("Not enough unique points to create alpha hull (need at least 3)")
  }
  
  # ADDED: Add tiny jitter if duplicates still exist
  # Check by creating temporary hull
  tryCatch({
    test_hull <- ahull(x = hull.coords[, 1], y = hull.coords[, 2], alpha = alpha)
  }, error = function(e) {
    if (grepl("duplicate", e$message)) {
      print("Adding tiny jitter to remaining duplicates...")
      hull.coords[, 1] <<- jitter(hull.coords[, 1], amount = 1)  # 1 meter jitter
      hull.coords[, 2] <<- jitter(hull.coords[, 2], amount = 1)
    }
  })
  
  # Create alpha hull - use ahull from package if ahull2 has issues
  a.hull <- tryCatch({
    ahull2(x = hull.coords[, 1], y = hull.coords[, 2], alpha = alpha)
  }, error = function(e) {
    print("ahull2 failed, trying standard ahull...")
    ahull(x = hull.coords[, 1], y = hull.coords[, 2], alpha = alpha)
  })
  
  ah.lines <- ahull2lines(a.hull)
  ah.poly <- spLines2poly(ah.lines)
  proj4string(ah.poly) <- crs1
  
  # Apply buffer using sf (replaced gBuffer)
  ah.poly_sf <- st_as_sf(ah.poly)
  st_crs(ah.poly_sf) <- st_crs(crs1)
  alpha.hull_sf <- st_buffer(ah.poly_sf, dist = buffer)
  alpha.hull <- as(alpha.hull_sf, "Spatial")
  
  # Transform back to lon/lat
  alpha.hull <- spTransform(alpha.hull, crs2)
  
  return(list(alpha.hull, alpha))
}