test_that("slope preserves fractional and large differences and skips missing neighbors", {
  x = matrix(c(0, 0.75, NA, 0.25), nrow = 2)
  expect_equal(cslope(x, matrix(4)), matrix(c(0.75, 1.25, 0, 0.5), nrow = 2))
  expect_equal(get_slope(matrix(c(-2e9, 2e9), nrow = 1)), 4e9)
})

test_that("bes_g_cushman returns one entropy value per gradient layer", {
  set.seed(2021-10-11)
  ce2 = bes_g_cushman(gradient, 1000)

  expect_equal(nrow(ce2), 11)
  expect_equal(ncol(ce2), 4)
  # expect_equal(ce2$mean_slope[[1]], 12.8, tolerance = 0.001)
  # expect_equal(ce2$sd_slope[[1]], 0.181, tolerance = 0.001)
  expect_equal(ce2$value[[1]], 0.482, tolerance = 0.001)
  # expect_equal(ce2$slope[[1]], 12.66, tolerance = 0.001)
})

# ce2b = bes_g_cushman(gradient, 1000, independent = TRUE)
# 
# test_that("bes_g_cushman works with independent=TRUE", {
#   expect_true(sd(ce2b$mean_slope) > 0)
# })

