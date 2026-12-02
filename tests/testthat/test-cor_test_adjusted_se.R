# Uncertainty of corrected correlations (#181) ---------------------------------
#
# Each corrected correlation is zero exactly when the observed (Pearson)
# correlation of the codes is zero, so t, df and p are those of the observed
# test. A biserial is the point-biserial times a constant, so its CI is the
# point-biserial CI times that constant. Tetrachoric, polychoric and polyserial
# CIs are Fisher-z intervals from polycor's standard error.

test_that("biserial CI is the point-biserial CI scaled like the estimate (#181)", {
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

test_that("biserial CI stays within -1 and 1 and in order (#181)", {
  set.seed(181)
  x <- rnorm(30)
  d <- data.frame(x = x, g = as.numeric(x + rnorm(30, sd = 0.2) > 1))
  out <- cor_test(d, "x", "g", method = "biserial")
  expect_lte(out$CI_high, 1)
  expect_gte(out$CI_low, -1)

  # an estimate above 1
  d <- data.frame(x = c(0, 1, 2, 100, 101, 102), g = rep(0:1, each = 3))
  out <- cor_test(d, "x", "g", method = "biserial")
  expect_gt(out$rho, 1)
  expect_lte(out$CI_low, out$CI_high)
  expect_lte(out$CI_high, 1)
})

fisher_ci <- function(r, se_z, ci = 0.95) {
  tanh(atanh(r) + c(-1, 1) * stats::qnorm((1 + ci) / 2) * se_z)
}

fit_se_z <- function(fit) sqrt(fit$var[1, 1]) / (1 - fit$rho^2)

expect_observed_test <- function(out, x, y) {
  ref <- stats::cor.test(as.numeric(x), as.numeric(y))
  expect_equal(out$t, ref$statistic[[1]], tolerance = 1e-10)
  expect_equal(out$df_error, ref$parameter[[1]], tolerance = 1e-10)
  expect_equal(out$p, ref$p.value, tolerance = 1e-10)
}

test_that("tetrachoric rows use polycor's standard error (#181)", {
  skip_if_not_installed("psych")
  skip_if_not_installed("polycor")
  d <- iris
  d$a <- as.numeric(d$Sepal.Width > 3)
  d$b <- as.numeric(d$Petal.Width > 1.2)

  out <- cor_test(d, "a", "b", method = "tetrachoric")
  ref <- polycor::polychor(d$a, d$b, std.err = TRUE)

  expect_equal(
    c(out$CI_low, out$CI_high),
    fisher_ci(out$rho, fit_se_z(ref)),
    tolerance = 1e-8
  )
  expect_observed_test(out, d$a, d$b)
})

test_that("tetrachoric rows with an empty cell keep a finite interval (#181)", {
  skip_if_not_installed("psych")
  skip_if_not_installed("polycor")
  d <- data.frame(
    a = rep(c(0, 1, 0, 1), c(20, 0, 15, 15)),
    b = rep(c(0, 0, 1, 1), c(20, 0, 15, 15))
  )

  out <- suppressMessages(cor_test(d, "a", "b", method = "tetrachoric"))
  expect_true(all(is.finite(c(out$p, out$CI_low, out$CI_high))))
  expect_lt(out$CI_low, out$rho)
  expect_gt(out$CI_high, out$rho)
})

test_that("a strong tetrachoric correlation keeps an interval (#181)", {
  skip_if_not_installed("psych")
  skip_if_not_installed("polycor")
  # polycor's two-step fit stops at its 0.9999 bound here; the ML fit does not
  d <- data.frame(
    b = as.numeric(iris$Petal.Width > 1.2),
    c = as.numeric(iris$Petal.Length > 4)
  )
  ref <- polycor::polychor(d$b, d$c, std.err = TRUE, ML = TRUE)

  out <- cor_test(d, "b", "c", method = "tetrachoric")
  expect_equal(
    c(out$CI_low, out$CI_high),
    fisher_ci(out$rho, fit_se_z(ref)),
    tolerance = 1e-6
  )
})

test_that("near-perfect agreement stays significant (#181)", {
  skip_if_not_installed("psych")
  skip_if_not_installed("polycor")
  d <- data.frame(
    a = rep(c(0, 1, 0, 1), c(50, 0, 0, 50)),
    b = rep(c(0, 0, 1, 1), c(50, 0, 0, 50))
  )
  out <- suppressMessages(cor_test(d, "a", "b", method = "tetrachoric"))
  expect_lt(out$p, 1e-10)
})

test_that("polychoric rows use polycor's standard error (#181)", {
  skip_if_not_installed("psych")
  skip_if_not_installed("polycor")
  d <- iris
  d$pw <- as.factor(round(d$Petal.Width))
  d$sl <- as.factor(round(d$Sepal.Length))

  out <- cor_test(d, "pw", "sl", method = "polychoric")
  ref <- polycor::polychor(as.numeric(d$pw), as.numeric(d$sl), std.err = TRUE)

  expect_equal(
    c(out$CI_low, out$CI_high),
    fisher_ci(out$rho, fit_se_z(ref)),
    tolerance = 1e-8
  )
  expect_observed_test(out, d$pw, d$sl)
})

test_that("polyserial rows use polycor's standard error (#181)", {
  skip_if_not_installed("polycor")
  d <- iris
  d$sl <- as.factor(round(d$Sepal.Length))

  out <- cor_test(d, "Sepal.Width", "sl", method = "polychoric")
  ref <- polycor::polyserial(d$Sepal.Width, as.numeric(d$sl), std.err = TRUE)

  # the estimate stays the one polyserial() gives without std.err
  expect_identical(out$Method, "Polyserial")
  expect_equal(
    out$rho,
    polycor::polyserial(d$Sepal.Width, as.numeric(d$sl)),
    tolerance = 1e-8
  )
  expect_equal(
    c(out$CI_low, out$CI_high),
    fisher_ci(out$rho, fit_se_z(ref)),
    tolerance = 1e-8
  )
  expect_observed_test(out, d$Sepal.Width, d$sl)
})

test_that("one-sided tests give one-sided intervals (#181)", {
  skip_if_not_installed("psych")
  skip_if_not_installed("polycor")
  d <- iris
  d$a <- as.numeric(d$Sepal.Width > 3)
  d$b <- as.numeric(d$Petal.Width > 1.2)

  out <- cor_test(d, "a", "b", method = "tetrachoric", alternative = "greater")
  ref <- stats::cor.test(d$a, d$b, alternative = "greater")
  expect_equal(out$p, ref$p.value, tolerance = 1e-10)
  expect_identical(out$CI_high, 1)
  se_z <- fit_se_z(polycor::polychor(d$a, d$b, std.err = TRUE))
  expect_equal(
    out$CI_low,
    tanh(atanh(out$rho) - stats::qnorm(0.95) * se_z),
    tolerance = 1e-8
  )
})

test_that("bootstrap replicates skip polycor's standard error (#181)", {
  skip_if_not_installed("psych")
  skip_if_not_installed("polycor")
  d <- iris
  d$a <- as.numeric(d$Sepal.Width > 3)
  d$b <- as.numeric(d$Petal.Width > 1.2)

  n_calls <- 0
  local_mocked_bindings(
    .polycor_se_z = function(...) {
      n_calls <<- n_calls + 1
      0.1
    }
  )
  set.seed(1)
  out <- cor_test(
    d,
    "a",
    "b",
    method = "tetrachoric",
    bootstrap = TRUE,
    iterations = 20
  )
  expect_true(is.finite(out$CI_low))
  expect_lte(n_calls, 1)
})

test_that("logical tetrachoric inputs and three pairs still work (#181)", {
  skip_if_not_installed("psych")
  skip_if_not_installed("polycor")
  d <- data.frame(a = iris$Sepal.Width > 3, b = iris$Petal.Width > 1.2)
  out <- cor_test(d, "a", "b", method = "tetrachoric")
  expect_observed_test(out, d$a, d$b)

  d <- data.frame(
    x = factor(c(1, 2, 3), ordered = TRUE),
    y = factor(c(1, 3, 2), ordered = TRUE)
  )
  out <- suppressWarnings(cor_test(d, "x", "y", method = "polychoric"))
  expect_true(is.finite(out$p))
})
