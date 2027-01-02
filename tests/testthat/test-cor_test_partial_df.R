# Degrees of freedom of partial correlations (#181) ---------------------------
#
# With complete data, the test of a partial correlation between x and y given
# k covariates is the test of y's coefficient in the regression of x on y and
# the covariates: t on n - 2 - k df. Its CI is Fisher's z with SE
# 1 / sqrt(n - 3 - k).

lm_test <- function(data, x, y) {
  covariates <- setdiff(names(data), c(x, y))
  f <- stats::reformulate(c(y, covariates), response = x)
  fit <- stats::lm(f, data = data)
  coefs <- summary(fit)$coefficients
  list(
    t = coefs[2, "t value"],
    p = coefs[2, "Pr(>|t|)"],
    df = fit$df.residual
  )
}

fisher_ci <- function(r, n, k, ci = 0.95) {
  z <- atanh(r)
  se <- 1 / sqrt(n - 3 - k)
  tanh(z + c(-1, 1) * stats::qnorm((1 + ci) / 2) * se)
}

test_that("partial correlations use n - 2 - k df (#181)", {
  out <- correlation(mtcars[1:4], partial = TRUE, p_adjust = "none")

  for (i in seq_len(nrow(out))) {
    ref <- lm_test(mtcars[1:4], out$Parameter1[i], out$Parameter2[i])
    expect_identical(out$df_error[i], 28)
    expect_equal(out$t[i], ref$t, tolerance = 1e-8)
    expect_equal(out$p[i], ref$p, tolerance = 1e-8)
    expect_equal(
      c(out$CI_low[i], out$CI_high[i]),
      fisher_ci(out$r[i], n = 32, k = 2),
      tolerance = 1e-8
    )
  }
})

test_that("Pearson partial p-values match ppcor (#181)", {
  skip_if_not_installed("ppcor")
  out <- correlation(mtcars[1:4], partial = TRUE, p_adjust = "none")
  ref <- ppcor::pcor(mtcars[1:4])

  for (i in seq_len(nrow(out))) {
    a <- out$Parameter1[i]
    b <- out$Parameter2[i]
    expect_equal(out$t[i], ref$statistic[a, b], tolerance = 1e-8)
    expect_equal(out$p[i], ref$p.value[a, b], tolerance = 1e-8)
  }
})

test_that("a factor covariate counts once per dummy column (#181)", {
  out <- cor_test(iris, "Sepal.Length", "Sepal.Width", partial = TRUE)
  ref <- lm_test(iris, "Sepal.Length", "Sepal.Width")

  expect_identical(out$df_error, 144)
  expect_equal(out$t, ref$t, tolerance = 1e-8)
  expect_equal(out$p, ref$p, tolerance = 1e-8)
  expect_equal(
    c(out$CI_low, out$CI_high),
    fisher_ci(out$r, n = 150, k = 4),
    tolerance = 1e-8
  )
})

test_that("the df of a partial row count only the rows used (#181)", {
  d <- mtcars[1:4]
  d$cyl[3] <- NA
  out <- cor_test(d, "mpg", "disp", partial = TRUE)

  expect_identical(out$n_Obs, 31L)
  expect_identical(out$df_error, 27)
  expect_equal(out$t, lm_test(d, "mpg", "disp")$t, tolerance = 1e-8)
})

test_that("one-sided partial tests use n - 2 - k df (#181)", {
  out <- cor_test(
    mtcars[1:4],
    "mpg",
    "disp",
    partial = TRUE,
    alternative = "less"
  )
  ref <- lm_test(mtcars[1:4], "mpg", "disp")

  expect_equal(out$p, stats::pt(ref$t, df = 28), tolerance = 1e-8)
  expect_identical(out$CI_low, -1)
  expect_equal(
    out$CI_high,
    tanh(atanh(out$r) + stats::qnorm(0.95) / sqrt(32 - 3 - 2)),
    tolerance = 1e-8
  )
})

test_that("one-sided partial tests follow the alternative cor.test() used (#181)", {
  ref <- lm_test(mtcars[1:4], "mpg", "disp")

  # cor.test() takes the exact name over a partial match
  out <- cor_test(
    mtcars[1:4],
    "mpg",
    "disp",
    partial = TRUE,
    alt = "greater",
    alternative = "less"
  )
  expect_equal(out$p, stats::pt(ref$t, df = 28), tolerance = 1e-8)

  out <- cor_test(mtcars[1:4], "mpg", "disp", partial = TRUE, alt = "greater")
  expect_equal(
    out$p,
    stats::pt(ref$t, df = 28, lower.tail = FALSE),
    tolerance = 1e-8
  )
  expect_identical(out$CI_high, 1)

  # arguments that cor.test() does not use are not evaluated
  expect_no_error(
    cor_test(
      mtcars[1:4],
      "mpg",
      "disp",
      partial = TRUE,
      unused = stop("no", call. = FALSE)
    )
  )
})

test_that("other t-based methods use n - 2 - k df when partial (#181)", {
  methods <- c("biweight", "percentage", "gamma", "gaussian")
  if (requireNamespace("wdm", quietly = TRUE)) {
    methods <- c(methods, "blomqvist")
  }
  for (m in methods) {
    out <- cor_test(mtcars[1:4], "mpg", "disp", method = m, partial = TRUE)
    expect_equal(out$df_error, 28, info = m)
    expect_equal(
      out$t,
      out$r * sqrt(28 / (1 - out$r^2)),
      tolerance = 1e-8,
      info = m
    )
    expect_equal(out$p, 2 * stats::pt(-abs(out$t), df = 28), info = m)
  }
})

test_that("Spearman partial rows keep the rank test on the residuals (#181)", {
  out <- cor_test(
    mtcars[1:4],
    "mpg",
    "disp",
    method = "spearman",
    partial = TRUE
  )
  res_x <- stats::residuals(stats::lm(mpg ~ cyl + hp, data = mtcars))
  res_y <- stats::residuals(stats::lm(disp ~ cyl + hp, data = mtcars))
  ref <- stats::cor.test(res_x, res_y, method = "spearman", exact = FALSE)

  expect_equal(out$rho, ref$estimate[[1]], tolerance = 1e-8)
  expect_equal(out$p, ref$p.value, tolerance = 1e-8)
})

test_that("zero-order rows keep n - 2 df (#181)", {
  out <- cor_test(mtcars, "mpg", "disp")
  expect_identical(out$df_error, 30L)
})

test_that("partial correlations are the correlations of lm() residuals", {
  data(mtcars)
  d <- mtcars[c("mpg", "wt", "hp", "qsec")]
  # missing values, a collinear and a constant column
  d$hp[3] <- NA
  d$wt[7] <- NA
  d$hp2 <- 2 * d$hp
  d$constant <- 1
  res_mpg <- residuals(lm(mpg ~ hp + qsec, data = d, na.action = na.exclude))
  res_wt <- residuals(lm(wt ~ hp + qsec, data = d, na.action = na.exclude))
  r <- cor(res_mpg, res_wt, use = "complete.obs")
  # two covariates
  df_error <- 30 - 2 - 2

  out <- cor_test(d, "mpg", "wt", partial = TRUE)
  expect_equal(out$r, r, tolerance = 1e-8)
  expect_identical(out$df_error, df_error)
  expect_equal(out$t, r * sqrt(df_error / (1 - r^2)), tolerance = 1e-8)

  # columns with a class or an attribute
  d$hp <- structure(
    d$hp,
    class = c("labelled", "numeric"),
    label = "Horsepower"
  )
  d$qsec <- ts(d$qsec)
  out2 <- cor_test(d, "mpg", "wt", partial = TRUE)
  expect_equal(out2$r, r, tolerance = 1e-8)
  expect_identical(out2$df_error, df_error)
})
