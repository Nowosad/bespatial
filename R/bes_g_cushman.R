#' Configurational entropy for surfaces
#' 
#' Calculates Cushman's configurational entropy for surfaces (2021)
#'
#' @param x SpatRaster, stars, RasterLayer, RasterStack, RasterBrick, matrix, or array containing one or more continuous rasters
#' @param nr_of_permutations Number of permutations (an integer of at least 2).
#' @param independent If `FALSE` (default), the function uses permutations of
#'   the first layer to score all layers.
#'   Set to `TRUE` to permute each layer separately if any value (including
#'   `NA`) occurs a different number of times across layers.
#'
#' @return A tibble with one row per layer and four columns.
#'
#'   * `layer` is the layer number.
#'   * `type` is `"gradient"`.
#'   * `metric` is `"cushman"`.
#'   * `value` is the configurational entropy score.
#'
#'   The function fits a normal distribution to the mean slopes of the permuted layers.
#'   The score is the log density of the observed mean slope under this distribution.
#'
#'   The score is `NA` if all permutations give the same slope.
#' @export
#' 
#' @references Cushman, S. A. (2021). Generalizing Boltzmann Configurational Entropy to Surfaces, Point Patterns and Landscape Mosaics. In Entropy (Vol. 23, Issue 12, p. 1616). MDPI AG. https://doi.org/10.3390/e23121616 
#'
#' @examples
#' \donttest{
#'   library(bespatial)
#'   library(terra)
#'   gradient = rast(system.file("raster/gradient.tif", package = "bespatial"),
#'                        lyrs = 1)
#'   ce2 = bes_g_cushman(gradient, 100)
#'   plot(gradient, main = round(ce2$value, 2))
#'   bes_g_cushman(gradient, 1000, independent = TRUE)
#' }
bes_g_cushman = function(x, nr_of_permutations = 1000, independent = FALSE){
  if (!inherits(x, "SpatRaster")){
    x = to_terra(x)
  }
  if (independent){
    result = lapply(terra::as.list(x), bes_g_cushman,
                    nr_of_permutations, independent = FALSE)
    result = do.call(rbind, result)
    result$layer = seq_len(nrow(result))
  } else {
    # Shuffle the first layer to estimate the null distribution of mean slope.
    p_slope = permute_raster(x, nr_of_permutations, get_slope)
    mean_slope = mean(p_slope)
    sd_slope = stats::sd(p_slope)
    if (isTRUE(sd_slope == 0)){
      warning("Permuted slopes have zero variance for layer '", names(x)[1], "'.",
              call. = FALSE)
      sd_slope = NA_real_
    }
    x_slope = apply(terra::as.array(x), 3, get_slope)
    lnp_slope = stats::dnorm(x_slope, mean = mean_slope, sd = sd_slope, log = TRUE)
    result = tibble::tibble(layer = seq_along(lnp_slope),
                            type = "gradient",
                            metric = "cushman",
                            value = lnp_slope)
  }
  return(result)
}
