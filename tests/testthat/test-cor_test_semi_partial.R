d <- mtcars[c("mpg", "wt", "hp", "disp")]

test_that("semi-partial correlations adjust y only (#204)", {
  out <- cor_test(d, "mpg", "wt", partial = "semi")
  res_y <- stats::residuals(stats::lm(wt ~ hp + disp, data = d))
  expect_equal(out$r, stats::cor(d$mpg, res_y), tolerance = 1e-8)
  expect_equal(out$r, -0.2803497, tolerance = 1e-6)
  expect_identical(out$Method, "Pearson")

  # the test is the coefficient test of the linear model
  fit <- summary(stats::lm(mpg ~ wt + hp + disp, data = d))$coefficients
  expect_equal(out$t, fit["wt", "t value"], tolerance = 1e-8)
  expect_equal(out$p, fit["wt", "Pr(>|t|)"], tolerance = 1e-8)
  expect_identical(out$df_error, 28)
  expect_identical(out$CI_low, NA_real_)
  expect_identical(out$CI_high, NA_real_)

  # the semi-partial correlation is not symmetric
  rev <- cor_test(d, "wt", "mpg", partial = "semi")
  expect_false(isTRUE(all.equal(out$r, rev$r)))
})

test_that("semi-partial correlations match ppcor::spcor() (#204)", {
  skip_if_not_installed("ppcor")
  ref <- ppcor::spcor(d)$estimate
  out <- as.data.frame(correlation(d, partial = "semi", p_adjust = "none"))
  expect_equal(
    out$r,
    ref[cbind(out$Parameter1, out$Parameter2)],
    tolerance = 1e-8
  )
})

test_that("semi-partial correlations reject unsupported options (#204)", {
  expect_error(
    cor_test(d, "mpg", "wt", partial = "semi", method = "spearman"),
    "pearson"
  )
  expect_error(
    cor_test(d, "mpg", "wt", partial = "semi", bootstrap = TRUE),
    "not available"
  )
  expect_error(
    cor_test(d, "mpg", "wt", partial = "semi", bayesian = TRUE),
    "not available"
  )
  expect_error(cor_test(d, "mpg", "wt", partial = "other"), "`partial`")
})

test_that("semi-partial results cannot be mirrored into a full matrix (#204)", {
  out <- correlation(iris[1:4], partial = "semi")
  expect_error(as.matrix(out), "cor_to_spcor")
  expect_error(summary(out, redundant = TRUE), "cor_to_spcor")
  expect_error(as.data.frame(out, redundant = TRUE), "cor_to_spcor")
  expect_error(
    correlation(iris[1:4], partial = "semi", redundant = TRUE),
    "cor_to_spcor"
  )
  # the same holds for the result of cor_test()
  single <- cor_test(iris[1:4], "Sepal.Length", "Sepal.Width", partial = "semi")
  expect_error(as.matrix(single), "cor_to_spcor")
  expect_error(summary(single, redundant = TRUE), "cor_to_spcor")
  # the non-redundant summary still works, and cor_to_spcor() gives both directions
  expect_s3_class(summary(out), "easycormatrix")
  skip_if_not_installed("ppcor")
  sp <- cor_to_spcor(cov = stats::cov(iris[1:4]))
  expect_equal(unclass(sp), ppcor::spcor(iris[1:4])$estimate, ignore_attr = TRUE)
})

test_that("semi-partial tests respect `alternative` (#204)", {
  fit <- summary(stats::lm(mpg ~ wt + hp + disp, data = d))$coefficients
  t_wt <- fit["wt", "t value"]
  less <- cor_test(d, "mpg", "wt", partial = "semi", alternative = "less")
  expect_equal(less$p, stats::pt(t_wt, 28), tolerance = 1e-8)
  greater <- cor_test(d, "mpg", "wt", partial = "semi", alternative = "greater")
  expect_equal(greater$p, stats::pt(t_wt, 28, lower.tail = FALSE), tolerance = 1e-8)
  expect_identical(greater$CI_high, NA_real_)
})

test_that("semi-partial tests use winsorized and ranked data (#204)", {
  # t of the partial correlation: residualize, then transform, on n - 4 df
  res_x <- stats::residuals(stats::lm(mpg ~ hp + disp, data = d))
  res_y <- stats::residuals(stats::lm(wt ~ hp + disp, data = d))
  t_of <- function(a, b) {
    r <- stats::cor(a, b)
    r * sqrt(28 / (1 - r^2))
  }

  out <- cor_test(d, "mpg", "wt", partial = "semi", winsorize = 0.2)
  w <- datawizard::winsorize(data.frame(res_x, res_y), threshold = 0.2)
  expect_equal(out$t, t_of(w[[1]], w[[2]]), tolerance = 1e-8)

  out <- cor_test(d, "mpg", "wt", partial = "semi", ranktransform = TRUE)
  t_rank <- t_of(rank(res_x), rank(res_y))
  expect_equal(out$t, t_rank, tolerance = 1e-8)
  expect_equal(out$p, 2 * stats::pt(-abs(t_rank), 28), tolerance = 1e-8)
})
