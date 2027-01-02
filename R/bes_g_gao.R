#' Gao's methods for calculating the Boltzmann entropy of a landscape gradient
#'
#' Calculates the Boltzmann entropy of a landscape gradient using Gao's methods
#' as implemented in the `belg` package
#' \insertCite{nowosadBelgToolCalculating2020}{bespatial}.
#'
#' @param x SpatRaster, stars, RasterLayer, RasterStack, RasterBrick, matrix, or array.
#' @param base A logarithm base ("log", "log2" or "log10").
#' @param relative Should a relative or absolute entropy be calculated? TRUE or FALSE (default).
#' @param method Use `"hierarchy"` for the hierarchy-based method
#'   \insertCite{gaoHierarchybasedSolutionCalculate2017a,Gao2018}{bespatial}
#'   or `"aggregation"` (default) for the aggregation-based method
#'   \insertCite{gaoAggregationbasedMethodComputing2019b}{bespatial}.
#' @param na_adjust Should the output value be adjusted to the proportion of not missing cells? Either TRUE (default) or FALSE
#'
#' @details Both methods use negative values directly.
#' They round each cell value to the nearest integer.
#' For example, `1.5` rounds to `2` and `-1.5` rounds to `-2`.
#' The same rounding rule applies to the average of each 2 by 2 block of cells.
#'
#' @references \insertAllCited{}
#'
#' @return A tibble with one row per layer and four columns.
#'
#'   * `layer` is the layer number.
#'   * `type` is `"gradient"`.
#'   * `metric` is `"gao"`.
#'   * `value` is the Boltzmann entropy.
#' @export
#'
#' @examples
#' library(terra)
#' library(bespatial)
#' gradient = rast(system.file("raster/gradient.tif", package = "bespatial"))
#' gg1 = bes_g_gao(gradient)
#' plot(gradient, main = round(gg1$value, 2))
bes_g_gao = function(x,
                         method = "aggregation",
                         na_adjust = TRUE,
                         base = "log10",
                         relative = FALSE){
  direct_matrix = is.matrix(x) && length(x) > 0
  if (!direct_matrix && !inherits(x, "SpatRaster")){
    x = to_terra(x)
  }
  value = belg::get_boltzmann(x = x, method = method, na_adjust = na_adjust,
                        base = base, relative = relative)
  result = tibble::tibble(layer = seq_along(value),
                          type = "gradient",
                          metric = "gao", 
                          value = value)
  return(result)
}
