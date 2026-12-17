test_that("cor_diff compares independent correlations", {
  skip_if_not_installed("cocor")

  a <- iris[iris$Species == "setosa", ]
  b <- iris[iris$Species == "virginica", ]
  r1 <- cor_test(a, "Sepal.Length", "Sepal.Width")
  r2 <- cor_test(b, "Sepal.Length", "Sepal.Width")
  out <- cor_diff(r1, r2)

  # Fisher's z test by hand
  z <- (atanh(r1$r) - atanh(r2$r)) / sqrt(1 / (50 - 3) + 1 / (50 - 3))
  expect_equal(out$Difference, r1$r - r2$r)
  expect_equal(out$z, z)
  expect_equal(out$p, 2 * pnorm(-abs(z)))
  expect_lt(out$CI_low, out$Difference)
  expect_gt(out$CI_high, out$Difference)

  expect_error(cor_diff(r1, mtcars), "cor_test")
})

test_that("cor_diff compares Bayesian correlations", {
  skip_if_not_installed("BayesFactor")
  skip_if_not_installed("bayestestR")

  a <- iris[iris$Species == "setosa", ]
  b <- iris[iris$Species == "virginica", ]
  r1 <- cor_test(a, "Sepal.Length", "Sepal.Width", bayesian = TRUE)
  r2 <- cor_test(b, "Sepal.Length", "Sepal.Width", bayesian = TRUE)
  set.seed(1)
  out <- cor_diff(r1, r2)
  expect_equal(out$Difference, r1$rho - r2$rho, tolerance = 0.1)
  expect_true(out$pd > 0.5 && out$pd <= 1)
  expect_error(
    cor_diff(r1, cor_test(b, "Sepal.Length", "Sepal.Width")),
    "both"
  )
})
