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
  expect_equal(out$df_error, 28)
  expect_true(is.na(out$CI_low) && is.na(out$CI_high))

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
  expect_error(cor_test(d, "mpg", "wt", partial = "other"), "`partial`")
})
