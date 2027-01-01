#' Permute values in the input raster
#'
#' @param x SpatRaster object ([terra::rast()]) containing one or more rasters
#' @param nr_of_permutations Number of permutations performed on each input raster
#'
#' @return A list of matrices
permute_raster = function(x, nr_of_permutations){
    n = nr_of_permutations
    if (!is.numeric(n) || length(n) != 1 || !is.finite(n) || n < 2 || n != trunc(n)){
      stop("`nr_of_permutations` must be a whole number of at least 2.", call. = FALSE)
    }
    all_vals = terra::values(x, mat = FALSE)
    all_vals_permuted = replicate(n, sample(all_vals), simplify = FALSE)
    all_vals_permuted = lapply(all_vals_permuted, matrix,
                               ncol = ncol(x), nrow = nrow(x))
    all_vals_permuted
}
