#' Cushman's configurational entropy for point patterns
#' 
#' Calculates Cushman's configurational entropy from the mean pairwise distance between points
#' \insertCite{cushmanGeneralizingBoltzmannConfigurational2021a}{bespatial}.
#'
#' @param x SpatRaster, stars, RasterLayer, RasterStack, RasterBrick, matrix, or array containing one or more rasters with one value and NAs
#' @param nr_of_permutations Number of permutations (an integer of at least 2).
#' @param independent If `FALSE` (default), the function uses permutations of
#'   the first layer to score all layers.
#'   Set to `TRUE` to permute each layer separately if layers contain
#'   different numbers of points.
#'
#' @details For matrices, arrays and rasters without a coordinate reference
#' system, distances are Euclidean distances between cell centers in grid units.
#'
#' @return A tibble with one row per layer and four columns.
#'
#'   * `layer` is the layer number.
#'   * `type` is `"point_pattern"`.
#'   * `metric` is `"cushman"`.
#'   * `value` is the configurational entropy score.
#'
#'   The function fits a normal distribution to the mean pairwise distances
#'   of the permuted layers.
#'   The score is the log density of the observed mean pairwise distance
#'   under this distribution.
#'
#'   The score is `NA` if a layer has fewer than two points or all permutations
#'   give the same mean pairwise distance.
#'   With `independent = FALSE`, all scores are `NA` if the first score is `NA`.
#' @export
#' 
#' @references \insertAllCited{}
#'
#' @examples
#' \donttest{
#'   library(terra)
#'   library(bespatial)
#'   point_pattern = rast(system.file("raster/point_pattern.tif", package = "bespatial"))
#'   ce3 = bes_p_cushman(point_pattern, 100)
#'   plot(point_pattern, main = round(ce3$value, 2))
#'   ce3b = bes_p_cushman(point_pattern, 100, independent = TRUE)
#'   plot(point_pattern, main = round(ce3b$value, 2))
#' }
bes_p_cushman = function(x, nr_of_permutations, independent = FALSE){
  if (!inherits(x, "SpatRaster")){
    x = to_terra(x)
  }
  if (independent){
    result = lapply(terra::as.list(x), bes_p_cushman,
                    nr_of_permutations, independent = FALSE)
    result = do.call(rbind, result)
    result$layer = seq_len(nrow(result))
  } else {
    x_dist = apply(terra::as.array(x), 3, get_distance, x)
    if (anyNA(x_dist)){
      warning("Fewer than two points in layer(s) ",
              paste(names(x)[is.na(x_dist)], collapse = ", "), ".", call. = FALSE)
    }
    p_dist = NA_real_
    if (!is.na(x_dist[1])){
      # Shuffle the first layer to estimate the null distribution of mean pairwise distance.
      p_dist = permute_raster(x, nr_of_permutations, get_distance, x)
    }
    mean_dist = mean(p_dist)
    sd_dist = stats::sd(p_dist)
    if (isTRUE(sd_dist == 0)){
      warning("Permuted distances have zero variance for layer '", names(x)[1], "'.",
              call. = FALSE)
      sd_dist = NA_real_
    }
    lnp_dist = stats::dnorm(x_dist, mean = mean_dist, sd = sd_dist, log = TRUE)
    result = tibble::tibble(layer = seq_along(lnp_dist),
                            type = "point_pattern",
                            metric = "cushman", 
                            value = lnp_dist)
  }
  return(result)
}

