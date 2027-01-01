test_that("bes_g_gao computes absolute and relative entropy for a two-level gradient", {
  x = matrix(rep(c(-1, 0), each = 8), nrow = 4)
  absolute = bes_g_gao(x)
  relative = bes_g_gao(x, method = "hierarchy", relative = TRUE, base = "log2")

  expect_equal(absolute$value, log10(6))
  expect_equal(relative$value, 3 * log2(6))
})
