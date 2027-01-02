test_that("distances without a CRS use the grid's cell spacing without warnings", {
  x = terra::rast(nrows = 2, ncols = 2, xmin = 0, xmax = 6, ymin = 0, ymax = 8, crs = "")
  p = matrix(c(1, 1, NA, 1), nrow = 2)

  distance = expect_silent(get_distance(p, x))
  expect_equal(distance, mean(c(3, 4, 5)))
})

test_that("bes_p_cushman returns one entropy value per point-pattern layer", {
  set.seed(2021-10-11)
  ce3 = bes_p_cushman(point_pattern, 100)

  expect_equal(nrow(ce3), 11)
  expect_equal(ncol(ce3), 4)
  # expect_equal(ce3$mean_distance[[1]], 1806823, tolerance = 0.001)
  # expect_equal(ce3$sd_distance[[1]], 51536, tolerance = 0.001)
  expect_equal(ce3$value[[1]], -12.6, tolerance = 0.001)
  # expect_equal(ce3$distance[[1]], 1873657, tolerance = 0.001)
})

# ce3b = bes_p_cushman(point_pattern, 100, independent = TRUE)
# 
# test_that("bes_p_cushman works with independent=TRUE", {
#   expect_true(sd(ce3b$mean_distance) > 0)
# })

