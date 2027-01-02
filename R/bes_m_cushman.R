#' Configurational entropy for landscape mosaics
#' 
#' Calculates Cushman's configurational entropy for landscape mosaics (2015)
#'
#' @param x SpatRaster, stars, RasterLayer, RasterStack, RasterBrick, matrix, or array containing one or more categorical rasters.
#'   Use whole numbers for class IDs and `NA` for missing cells.
#' @param nr_of_permutations Number of permutations (an integer of at least 2).
#' @param independent If `FALSE` (default), the function uses permutations of
#'   the first layer to score all layers.
#'   Set to `TRUE` to permute each layer separately if layers differ in the
#'   number of cells in any class or the number of missing cells.
#'
#' @return A tibble with one row per layer and four columns.
#'
#'   * `layer` is the layer number.
#'   * `type` is `"mosaic"`.
#'   * `metric` is `"cushman"`.
#'   * `value` is the configurational entropy score.
#'
#'   The function fits a normal distribution to the total edge lengths of
#'   the permuted layers.
#'   The score is the log density of the observed total edge length under
#'   this distribution.
#'
#'   The score is `NA` if all permutations give the same total edge length.
#' @export
#'
#' @references Cushman, S. A. (2015). Calculating the configurational entropy of a landscape mosaic. In Landscape Ecology (Vol. 31, Issue 3, pp. 481–489). Springer Science and Business Media LLC. https://doi.org/10.1007/s10980-015-0305-2 
#' @examples
#' library(terra)
#' library(bespatial)
#' mosaic = rast(system.file("raster/mosaic.tif", package = "bespatial"))
#' ce1 = bes_m_cushman(mosaic, 1000)
#' plot(mosaic, main = round(ce1$value, 2))
#' bes_m_cushman(mosaic, 1000, independent = TRUE)
bes_m_cushman = function(x, nr_of_permutations, independent = FALSE){
  if (!inherits(x, "SpatRaster")){
    x = to_terra(x)
  }
  if (independent){
    result = lapply(terra::as.list(x), bes_m_cushman,
                    nr_of_permutations, independent = FALSE)
    result = do.call(rbind, result)
    result$layer = seq_len(nrow(result))
  } else {
    # Shuffle the first layer to estimate the null distribution of total edge length.
    p_te = permute_raster(x, nr_of_permutations, get_total_edge, resolution = terra::res(x))
    mean_te = mean(p_te)
    sd_te = stats::sd(p_te)
    if (isTRUE(sd_te == 0)){
      warning("Permuted edge lengths have zero variance for layer '", names(x)[1], "'.",
              call. = FALSE)
      sd_te = NA_real_
    }
    x_te = apply(terra::as.array(x), 3, get_total_edge, resolution = terra::res(x))
    lnp_te = stats::dnorm(x_te, mean = mean_te, sd = sd_te, log = TRUE)
    result = tibble::tibble(layer = seq_along(lnp_te), 
                            type = "mosaic",
                            metric = "cushman",
                            value = lnp_te)
  }
  return(result)
}
