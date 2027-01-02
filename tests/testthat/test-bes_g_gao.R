test_that("bes_g_gao computes absolute and relative entropy for a two-level gradient", {
  x = matrix(rep(c(-1, 0), each = 8), nrow = 4)
  absolute = bes_g_gao(x)
  relative = bes_g_gao(x, method = "hierarchy", relative = TRUE, base = "log2")

  expect_equal(absolute$value, log10(6))
  expect_equal(relative$value, 3 * log2(6))
})

test_that("Gao entropy agrees for matrices and rasters with fractional and missing values", {
  x = matrix(c(-1.5, 0.5, NA, 0.5), nrow = 2)
  expect_equal(bes_g_gao(x), bes_g_gao(terra::rast(x)))
})
