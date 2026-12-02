# Uncertainty of corrected correlations (#181) ---------------------------------
#
# A biserial correlation is the point-biserial divided by a constant that
# depends only on the split, so its CI is the point-biserial CI divided by that
# constant, and its test of zero is the point-biserial test.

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

test_that("biserial CI stays within -1 and 1 (#181)", {
  set.seed(181)
  x <- rnorm(30)
  d <- data.frame(x = x, g = as.numeric(x + rnorm(30, sd = 0.2) > 1))

  out <- cor_test(d, "x", "g", method = "biserial")
  expect_lte(out$CI_high, 1)
  expect_gte(out$CI_low, -1)
})

# Tetrachoric, polychoric and polyserial rows take polycor's two-step standard
# error for a Fisher-z interval and z test.

wald_fisher <- function(r, se, ci = 0.95) {
  se_z <- se / (1 - r^2)
  z <- atanh(r) / se_z
  list(
    z = z,
    p = 2 * stats::pnorm(-abs(z)),
    ci = tanh(atanh(r) + c(-1, 1) * stats::qnorm((1 + ci) / 2) * se_z)
  )
}

test_that("tetrachoric rows use polycor's standard error (#181)", {
  skip_if_not_installed("psych")
  skip_if_not_installed("polycor")
  d <- iris
  d$a <- as.numeric(d$Sepal.Width > 3)
  d$b <- as.numeric(d$Petal.Width > 1.2)

  out <- cor_test(d, "a", "b", method = "tetrachoric")
  ref <- polycor::polychor(d$a, d$b, std.err = TRUE)
  w <- wald_fisher(out$rho, sqrt(ref$var[1, 1]))

  expect_equal(out$z, w$z, tolerance = 1e-8)
  expect_equal(out$p, w$p, tolerance = 1e-8)
  expect_equal(c(out$CI_low, out$CI_high), w$ci, tolerance = 1e-8)
  expect_false(any(c("t", "df_error") %in% names(out)))
})

test_that("tetrachoric rows with an empty cell keep a finite interval (#181)", {
  skip_if_not_installed("psych")
  skip_if_not_installed("polycor")
  d <- data.frame(
    a = rep(c(0, 1, 0, 1), c(20, 0, 15, 15)),
    b = rep(c(0, 0, 1, 1), c(20, 0, 15, 15))
  )

  out <- suppressMessages(cor_test(d, "a", "b", method = "tetrachoric"))
  expect_true(all(is.finite(c(out$z, out$p, out$CI_low, out$CI_high))))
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
  w <- wald_fisher(out$rho, sqrt(ref$var[1, 1]))
  expect_equal(c(out$CI_low, out$CI_high), w$ci, tolerance = 1e-6)
})

test_that("polychoric rows use polycor's standard error (#181)", {
  skip_if_not_installed("psych")
  skip_if_not_installed("polycor")
  d <- iris
  d$pw <- as.factor(round(d$Petal.Width))
  d$sl <- as.factor(round(d$Sepal.Length))

  out <- cor_test(d, "pw", "sl", method = "polychoric")
  ref <- polycor::polychor(as.numeric(d$pw), as.numeric(d$sl), std.err = TRUE)
  w <- wald_fisher(out$rho, sqrt(ref$var[1, 1]))

  expect_equal(out$z, w$z, tolerance = 1e-8)
  expect_equal(out$p, w$p, tolerance = 1e-8)
  expect_equal(c(out$CI_low, out$CI_high), w$ci, tolerance = 1e-8)
})

test_that("polyserial rows use polycor's standard error (#181)", {
  skip_if_not_installed("polycor")
  d <- iris
  d$sl <- as.factor(round(d$Sepal.Length))

  out <- cor_test(d, "Sepal.Width", "sl", method = "polychoric")
  ref <- polycor::polyserial(d$Sepal.Width, as.numeric(d$sl), std.err = TRUE)
  w <- wald_fisher(out$rho, sqrt(ref$var[1, 1]))

  # the estimate stays the one polyserial() gives without std.err
  expect_identical(out$Method, "Polyserial")
  expect_equal(
    out$rho,
    polycor::polyserial(d$Sepal.Width, as.numeric(d$sl)),
    tolerance = 1e-8
  )
  expect_equal(out$z, w$z, tolerance = 1e-8)
  expect_equal(c(out$CI_low, out$CI_high), w$ci, tolerance = 1e-8)
})

test_that("auto keeps z rows and t rows in one table (#181)", {
  skip_if_not_installed("psych")
  skip_if_not_installed("polycor")
  d <- data.frame(
    x = iris$Sepal.Length,
    w = iris$Sepal.Width,
    a = as.numeric(iris$Sepal.Width > 3),
    b = as.numeric(iris$Petal.Width > 1.2)
  )

  out <- correlation(d, method = "auto")
  expect_true(all(c("t", "df_error", "z") %in% names(out)))
  tetra <- out$Method == "Tetrachoric correlation"
  expect_true(any(tetra))
  expect_true(all(is.na(out$t[tetra])))
  expect_true(all(!is.na(out$z[tetra])))
})

test_that("cor_text() reports z for z rows (#181)", {
  skip_if_not_installed("psych")
  skip_if_not_installed("polycor")
  d <- data.frame(
    x = iris$Sepal.Length,
    a = as.numeric(iris$Sepal.Width > 3),
    b = as.numeric(iris$Petal.Width > 1.2)
  )

  expect_match(
    cor_text(cor_test(d, "a", "b", method = "tetrachoric")),
    "z = -4.11"
  )
  out <- cor_text(correlation(d, method = "auto"))
  expect_match(out[1], "t(148)", fixed = TRUE)
  expect_match(out[3], "z = -4.11", fixed = TRUE)
})
