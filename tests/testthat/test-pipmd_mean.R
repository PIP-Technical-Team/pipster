test_that("pipmd_mean computes a weighted mean from individual observations", {
  expect_identical(pipster::pipmd_mean(c(2, 8), c(1, 2)), list(mean = 6))
  expect_identical(pipster::pipmd_mean(c(2L, 8L), c(0L, 2L)), list(mean = 8))
  expect_equal(pipster::pipmd_mean(c(2, 1e308), c(1, 2))$mean, 1e308 * (2 / 3))
})

test_that("pipmd_mean preserves cancellation when products would overflow", {
  welfare <- 2^1020 * c(7, -3)
  expect_identical(pipster::pipmd_mean(welfare, c(3, 7)), list(mean = 0))
})

test_that("pipmd_mean rejects invalid inputs rather than dropping observations", {
  expect_error(pipster::pipmd_mean(c(2, NA_real_), c(1, 0)), "finite.*vector")
  expect_error(pipster::pipmd_mean(c(2, Inf), c(1, 2)), "finite.*vector")
  expect_error(pipster::pipmd_mean(matrix(c(2, 8)), c(1, 2)), "finite.*vector")
  expect_error(pipster::pipmd_mean(stats::ts(c(2, 8)), c(1, 2)), "unclassed")
  expect_error(pipster::pipmd_mean(c(2, 8), stats::ts(c(1, 2))), "unclassed")
  expect_error(pipster::pipmd_mean(c(2, 8), 1), "same length")
  expect_error(pipster::pipmd_mean(c(2, 8), c(1, NA_real_)), "finite.*vector")
  expect_error(pipster::pipmd_mean(c(2, 8), c(3, -1)), "nonnegative")
  expect_error(pipster::pipmd_mean(c(2, 8), c(0, 0)), "positive total")
  expect_error(pipster::pipmd_mean(numeric(), numeric()), "positive total")
  expect_error(pipster::pipmd_mean(c(2, 8), rep(1e308, 2)), "positive total")
})
