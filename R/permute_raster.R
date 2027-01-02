#' Calculate a statistic for each permutation of a raster
#'
#' @param x A SpatRaster. Only its first layer is permuted.
#' @param nr_of_permutations Number of permutations (an integer of at least 2).
#' @param fun A function that takes a matrix and returns one number.
#' @param ... Additional arguments passed to `fun`.
#'
#' @return A numeric vector with one value per permutation.
permute_raster = function(x, nr_of_permutations, fun, ...){
  n = nr_of_permutations
  if (!is.numeric(n) || length(n) != 1 || !is.finite(n) || n < 2 || n != trunc(n)){
    stop("`nr_of_permutations` must be a whole number of at least 2.", call. = FALSE)
  }

  if (terra::nlyr(x) > 1){
    x = x[[1]]
  }
  values = terra::values(x, mat = FALSE)
  n_cells = length(values)
  raster_dim = dim(x)[1:2]

  vapply(seq_len(n), function(i){
    permuted = values[sample.int(n_cells)]
    dim(permuted) = raster_dim
    fun(permuted, ...)
  }, numeric(1))
}
