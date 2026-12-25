test_that("cor_diff compares independent correlations", {
  skip_if_not_installed("cocor")

  a <- iris[iris$Species == "setosa", ]
  b <- iris[iris$Species == "virginica", ]
  r1 <- cor_test(a, "Sepal.Length", "Sepal.Width")
  r2 <- cor_test(b, "Sepal.Length", "Sepal.Width")
  out <- cor_diff(r1, r2)

  # Fisher's z test by hand
  z <- (atanh(r1$r) - atanh(r2$r)) / sqrt(1 / (50 - 3) + 1 / (50 - 3))
  expect_equal(out$Difference, r1$r - r2$r, tolerance = 1e-8)
  expect_equal(out$z, z, tolerance = 1e-8)
  expect_equal(out$p, 2 * pnorm(-abs(z)), tolerance = 1e-8)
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
  expect_gt(out$pd, 0.5)
  expect_lte(out$pd, 1)
  expect_error(
    cor_diff(r1, cor_test(b, "Sepal.Length", "Sepal.Width")),
    "both"
  )
})

test_that("cor_diff uses the prior of the Bayesian correlations", {
  skip_if_not_installed("BayesFactor")
  skip_if_not_installed("bayestestR")

  a <- iris[1:8, ]
  b <- iris[101:108, ]
  width <- vapply(c(0.05, 1), function(prior) {
    r1 <- cor_test(a, "Sepal.Length", "Sepal.Width", bayesian = TRUE, bayesian_prior = prior)
    r2 <- cor_test(b, "Sepal.Length", "Sepal.Width", bayesian = TRUE, bayesian_prior = prior)
    set.seed(1)
    out <- cor_diff(r1, r2)
    out$CI_high - out$CI_low
  }, 1)
  # the narrow prior shrinks both correlations to 0
  expect_lt(width[1], 0.7 * width[2])
})

test_that("cor_diff rejects methods other than Pearson", {
  skip_if_not_installed("BayesFactor")
  a <- iris[iris$Species == "setosa", ]
  b <- iris[iris$Species == "virginica", ]
  for (bayesian in c(FALSE, TRUE)) {
    for (m in c("spearman", "kendall", "shepherd", "gaussian")) {
      r1 <- suppressWarnings(cor_test(a, "Sepal.Length", "Sepal.Width", method = m, bayesian = bayesian))
      r2 <- suppressWarnings(cor_test(b, "Sepal.Length", "Sepal.Width", method = m, bayesian = bayesian))
      expect_error(cor_diff(r1, r2), "pearson")
    }
  }
})

test_that("cor_diff reduces the sample size of partial correlations", {
  skip_if_not_installed("cocor")
  a <- iris[iris$Species == "setosa", 1:3]
  b <- iris[iris$Species == "virginica", 1:3]
  r1 <- cor_test(a, "Sepal.Length", "Sepal.Width", partial = TRUE)
  r2 <- cor_test(b, "Sepal.Length", "Sepal.Width", partial = TRUE)
  out <- cor_diff(r1, r2)

  # one covariate: the variance of Fisher's z is 1 / (n - 1 - 3)
  z <- (atanh(r1$r) - atanh(r2$r)) / sqrt(2 / (50 - 1 - 3))
  expect_equal(out$z, z, tolerance = 1e-8)
  expect_equal(out$p, 2 * stats::pnorm(-abs(z)), tolerance = 1e-8)

  skip_if_not_installed("BayesFactor")
  skip_if_not_installed("bayestestR")
  r1 <- cor_test(a, "Sepal.Length", "Sepal.Width", partial = TRUE, bayesian = TRUE)
  r2 <- cor_test(b, "Sepal.Length", "Sepal.Width", partial = TRUE, bayesian = TRUE)
  set.seed(1)
  expect_equal(cor_diff(r1, r2)$Difference, r1$rho - r2$rho, tolerance = 0.1)
})
