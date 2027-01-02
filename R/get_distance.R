#' Calculates an average distance between non-NA cells
#'
#' @param p A matrix
#' @param x A SpatRaster defining the grid geometry
#'
#' @details Distances are measured between cell centers.
#' Without a coordinate reference system, distances are Euclidean in grid units.
#'
#' @return An average distance between points
get_distance = function(p, x){
  new_r = terra::as.points(terra::rast(x, vals = p, nlyr = 1))
  if (nrow(new_r) < 2){
    return(NA_real_)
  }
  if (terra::crs(new_r) == ""){
    return(mean(stats::dist(terra::crds(new_r))))
  }
  mean(as.vector(terra::distance(new_r, method="geo")))
}
