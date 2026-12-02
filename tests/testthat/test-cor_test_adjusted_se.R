# Uncertainty of corrected correlations (#181) ---------------------------------
#
# A biserial correlation is the point-biserial divided by a constant that
# depends only on the split, so its CI is the point-biserial CI divided by that
# constant, and its test of zero is the point-biserial test.

test_that("biserial CI is the point-biserial CI divided by the correction (#181)", {
  d <- iris
  d$wide <- as.numeric(d$Petal.Width > 1.2)

  b <- cor_test(d, "Sepal.Width", "wide", method = "biserial")
  pb <- cor_test(d, "Sepal.Width", "wide", method = "pointbiserial")

  ratio <- b$rho / pb$rho
  expect_equal(
    c(b$CI_low, b$CI_high),
    c(pb$CI_low, pb$CI_high) * ratio,
    tolerance = 1e-10
  )
  expect_equal(b$t, pb$t, tolerance = 1e-10)
  expect_identical(b$df_error, pb$df_error)
  expect_equal(b$p, pb$p, tolerance = 1e-10)
})

test_that("biserial CI stays within -1 and 1 (#181)", {
  set.seed(181)
  x <- rnorm(30)
  d <- data.frame(x = x, g = as.numeric(x + rnorm(30, sd = 0.2) > 1))

  out <- cor_test(d, "x", "g", method = "biserial")
  expect_lte(out$CI_high, 1)
  expect_gte(out$CI_low, -1)
})
