test_that("cor_to_cov", {
  cor <- cor(iris[1:4])
  cov <- cov(iris[1:4])
  cov2 <- cor_to_cov(cor, variance = vapply(iris[1:4], var, numeric(1)))
  expect_equal(max(cov - cov2), 0, tolerance = 0.0001)
})

test_that("matrix_inverse works", {
  m <- matrix_inverse(cor(iris[1:4]))
  m2 <- solve(cor(iris[1:4]))
  expect_equal(max(m - m2), 0, tolerance = 0.0001)
})

test_that("is.cor works", {
  expect_true(is.cor(cor(mtcars)))
  expect_false(is.cor(as.matrix(anscombe)))
})

test_that("z_fisher works", {
  expect_equal(z_fisher(r = 0.7), 0.8673005, tolerance = 0.001)
  expect_equal(z_fisher(z = 0.867), 0.6998467, tolerance = 0.001)
})

test_that("z_fisher_se works", {
  expect_identical(z_fisher_se(n = 50), 1 / sqrt(47))
  expect_identical(
    z_fisher_se(n = 50, method = "spearman"),
    sqrt(1.06 / 47)
  )
  expect_identical(z_fisher_se(n = 50, method = "kendall"), sqrt(0.437 / 46))
  expect_identical(
    z_fisher_se(n = 50, method = "spearman", r = 0.4, correction = "bw"),
    sqrt((1 + 0.4^2 / 2) / 47)
  )
  # Bonett and Wright (2000) use the formula of Fieller et al. for Kendall
  expect_identical(
    z_fisher_se(n = 50, method = "kendall", correction = "bw"),
    sqrt(0.437 / 46)
  )
  expect_identical(
    z_fisher_se(n = 50, method = "kendall", correction = "none"),
    1 / sqrt(47)
  )
  expect_error(
    z_fisher_se(n = 50, method = "spearman", correction = "bw"),
    regexp = "required"
  )

  # cor_to_ci() uses the same standard errors
  ci <- cor_to_ci(0.5, n = 50, method = "spearman")
  expect_identical(
    c(ci$CI_low, ci$CI_high),
    tanh(atanh(0.5) + c(-1, 1) * qnorm(0.975) * sqrt(1.06 / 47))
  )

  # The Pearson interval on ranked data uses the same coefficient and sample size.
  set.seed(298)
  x <- rnorm(40)
  y <- x + rnorm(40)
  r <- cor(x, y, method = "spearman")
  ci <- cor_to_ci(r, n = 40, method = "spearman", correction = "none")
  ref <- stats::cor.test(rank(x), rank(y))$conf.int
  expect_equal(c(ci$CI_low, ci$CI_high), as.numeric(ref), tolerance = 1e-6)
})

test_that("simulate_simpson works", {
  skip_if_not_or_load_if_installed("MASS")
  set.seed(123)
  df <- bayestestR::simulate_simpson(n = 100, groups = 5, r = 0.5)
  expect_length(df[[1]], 500L)
  expect_length(df, 3L)
})
