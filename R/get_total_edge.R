#' Calculate total edge based on the input matrix
#'
#' @param x A matrix
#' @param resolution A numeric vector with two values representing the input matrix
#'   resolution on the x and y axis
#' @param neighbourhood The number of directions in which cell adjacencies are
#'   considered as neighbours: 4 (rook's case), 8 (queen's case) or a binary matrix
#'   where the ones define the neighbourhood. The default is 4.
#'
#' @return A total edge value
get_total_edge = function(x, resolution, neighbourhood = as.matrix(4)){
  resolution_x = resolution[[1]]
  resolution_y = resolution[[2]]
  storage.mode(x) = "integer" # Use the same class IDs as comat.
  neighbor_matrix = comat::get_coma(x, neighbourhood = neighbourhood)
  edge_count = sum(neighbor_matrix[lower.tri(neighbor_matrix)])
  if (resolution_x != resolution_y && length(neighbourhood) == 1 && neighbourhood == 4){
    vertical = sum(x[, -1] != x[, -ncol(x)], na.rm = TRUE)
    return((edge_count - vertical) * resolution_x + vertical * resolution_y)
  }
  return(edge_count * resolution_x)
}
