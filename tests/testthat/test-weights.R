test_that("weights give the weighted Pearson correlation (#143)", {
  set.seed(1)
  d <- mtcars[c("mpg", "hp", "disp")]
  d$w <- stats::runif(32)
  out <- cor_test(d, "mpg", "hp", weights = d$w)
  ref <- stats::cov.wt(d[c("mpg", "hp")], wt = d$w / sum(d$w), cor = TRUE)$cor
  expect_equal(out$r, ref[1, 2], tolerance = 1e-8)
  expect_identical(out$Method, "Weighted Pearson")

  res <- as.data.frame(correlation(d, weights = "w", p_adjust = "none"))
  expect_identical(nrow(res), 3L)
  expect_equal(res$r[res$Parameter2 == "hp" & res$Parameter1 == "mpg"], ref[1, 2])
})

test_that("equal weights reproduce the unweighted test (#143)", {
  d <- mtcars[c("mpg", "hp")]
  a <- as.data.frame(cor_test(d, "mpg", "hp", weights = rep(2, 32)))
  b <- as.data.frame(cor_test(d, "mpg", "hp"))
  expect_equal(a[c("r", "t", "df_error", "p", "CI_low", "CI_high")],
    b[c("r", "t", "df_error", "p", "CI_low", "CI_high")],
    ignore_attr = TRUE, tolerance = 1e-8
  )
})

test_that("weights reject unsupported inputs (#143)", {
  d <- mtcars[c("mpg", "hp")]
  expect_error(cor_test(d, "mpg", "hp", weights = 1:3), "one value per row")
  expect_error(cor_test(d, "mpg", "hp", weights = rep(1, 32), method = "spearman"), "pearson")
  expect_error(cor_test(d, "mpg", "hp", weights = rep(1, 32), partial = TRUE), "cannot be combined")
})

test_that("weighted correlations respect `alternative` (#143)", {
  d <- mtcars[c("mpg", "wt")]
  w <- seq(0.05, 3, length.out = 32)
  r <- stats::cov.wt(d, wt = w / sum(w), cor = TRUE)$cor[1, 2]
  n_eff <- sum(w)^2 / sum(w^2)
  t_stat <- r * sqrt((n_eff - 2) / (1 - r^2))
  se <- 1 / sqrt(n_eff - 3)

  less <- cor_test(d, "mpg", "wt", weights = w, alternative = "less")
  expect_equal(less$p, stats::pt(t_stat, n_eff - 2))
  expect_equal(less$CI_low, -1)
  expect_equal(less$CI_high, tanh(atanh(r) + stats::qnorm(0.95) * se))

  greater <- cor_test(d, "mpg", "wt", weights = w, alternative = "greater")
  expect_equal(greater$p, stats::pt(t_stat, n_eff - 2, lower.tail = FALSE))
  expect_equal(greater$CI_low, tanh(atanh(r) - stats::qnorm(0.95) * se))
  expect_equal(greater$CI_high, 1)
})

test_that("cor_to_pcor() uses the effective sample size of weights (#143)", {
  d <- mtcars[c("mpg", "wt", "qsec")]
  w <- seq(0.05, 3, length.out = 32)
  n_eff <- sum(w)^2 / sum(w^2)
  inverse <- solve(stats::cov.wt(d, wt = w / sum(w), cor = TRUE)$cor)
  r <- -stats::cov2cor(inverse)[1, 2]
  # one covariate
  t_stat <- r * sqrt((n_eff - 3) / (1 - r^2))
  p <- 2 * stats::pt(-abs(t_stat), n_eff - 3)

  res <- correlation(d, weights = w, p_adjust = "none")
  out <- as.data.frame(cor_to_pcor(res))
  expect_equal(out$t[1], t_stat)
  expect_equal(out$df_error[1], n_eff - 3)
  expect_equal(out$p[1], p)

  from_summary <- cor_to_pcor(summary(res, redundant = TRUE))
  expect_equal(attributes(from_summary)$p$wt[1], p)

  # and back
  back <- pcor_to_cor(from_summary)
  expect_equal(attributes(back)$p$wt[1], as.data.frame(res)$p[1])

  d$qsec[1:3] <- NA
  res <- correlation(d, weights = w)
  expect_error(cor_to_pcor(res), "effective sample size")
  expect_error(cor_to_pcor(summary(res, redundant = TRUE)), "effective sample size")
})
