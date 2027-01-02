test_that("bes_m_zhao matches reference entropy values for five mosaic configurations", {
  m1 = matrix(1, nrow = 7, ncol = 7)
  m2 = matrix(c(rep(1, 16), rep(2, 14), rep(3, 12), rep(4, 7)),
              nrow = 7, ncol = 7)
  m3 = matrix(c(1, 3, 1, 3, 1, 2, 2,
                3, 1, 3, 1, 2, 1, 2,
                1, 1, 1, 1, 2, 1, 1,
                3, 3, 3, 3, 3, 2, 1,
                4, 4, 3, 3, 2, 1, 2,
                4, 4, 3, 1, 2, 2, 1,
                2, 2, 2, 2, 4, 4, 4), nrow = 7, ncol = 7)
  m4 = matrix(c(2, 4, 1, 3, 4, 1, 3,
                3, 1, 3, 2, 1, 3, 2,
                3, 4, 1, 4, 3, 1, 1,
                1, 3, 2, 1, 3, 1, 3,
                3, 2, 4, 1, 2, 2, 2,
                2, 2, 4, 3, 4, 1, 2,
                1, 2, 1, 2, 1, 2, 1), nrow = 7, ncol = 7)
  m5 = matrix(1:49, nrow = 7, ncol = 7)

  zhao1 = bes_m_zhao(m1)
  zhao2 = bes_m_zhao(m2)
  zhao3 = bes_m_zhao(m3)
  zhao4 = bes_m_zhao(m4)
  zhao5 = bes_m_zhao(m5)

  expect_equal(nrow(zhao2), 1)
  expect_equal(ncol(zhao2), 4)
  expect_equal(c(zhao1$value, zhao2$value, zhao3$value, zhao4$value, zhao5$value),
               c(0, 0.1733, 0.3219, 0.3849, 1), tolerance = 0.001)
})

test_that("Zhao's entropy keeps patches on opposite edges of a global raster separate", {
  x = terra::rast(nrows = 2, ncols = 3, vals = c(1, NA, 1, NA, 2, NA))
  composition = 1 - log(2) / log(6)
  expect_equal(bes_m_zhao(x)$value, composition)
})
