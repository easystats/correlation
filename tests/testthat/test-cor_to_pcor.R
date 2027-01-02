test_that("pcor_to_cor", {
  skip_if_not_or_load_if_installed("ppcor")
  skip_if_not_or_load_if_installed("Hmisc")

  set.seed(333)

  # easycormatrix
  out <- correlation(iris, partial = TRUE, p_adjust = "none")
  pcormat <- summary(out, redundant = TRUE)

  ppcor <- ppcor::pcor(iris[1:4])
  expect_equal(
    max(as.matrix(pcormat[2:5]) - as.matrix(ppcor$estimate)),
    0,
    tolerance = 0.01
  )

  # TODO: fix
  # cormat <- pcor_to_cor(pcormat)
  # expect_equal(max(as.matrix(cormat[2:5]) - as.matrix(cor(iris[1:4]))), 0, tolerance = 0.01)

  # hmisc <- Hmisc::rcorr(as.matrix(iris[1:4]), type = c("pearson"))
  # expect_equal(mean(as.matrix(cormat[2:5]) - hmisc$r), 0, tolerance = 0.0001)

  # p <- as.matrix(attributes(cormat)$p[2:5])
  # expect_equal(mean(p - hmisc$P, na.rm = TRUE), 0, tolerance = 0.001)

  # easycorrelation
  cormat <- summary(
    pcor_to_cor(correlation(iris, partial = TRUE)),
    redundant = TRUE
  )

  expect_equal(
    max(as.matrix(cormat[2:5]) - as.matrix(cor(iris[1:4]))),
    0,
    tolerance = 0.01
  )

  hmisc <- Hmisc::rcorr(as.matrix(iris[1:4]), type = c("pearson"))
  expect_equal(mean(as.matrix(cormat[2:5]) - hmisc$r), 0, tolerance = 0.0001)

  p <- as.matrix(attributes(cormat)$p[2:5])
  expect_equal(mean(p - hmisc$P, na.rm = TRUE), 0, tolerance = 0.001)
})


test_that("spcor_to_cor", {
  skip_if_not_or_load_if_installed("ppcor")

  set.seed(333)

  # easycormatrix
  out <- correlation(iris)
  cormat <- summary(out, redundant = TRUE)
  spcormat <- cor_to_spcor(cormat, cov = cov(iris[1:4]))

  spcor <- ppcor::spcor(iris[1:4])
  expect_equal(
    max(as.matrix(spcormat[-1]) - as.matrix(spcor$estimate)),
    0,
    tolerance = 0.01
  )
})

test_that("cor_to_spcor methods match ppcor", {
  skip_if_not_or_load_if_installed("ppcor")

  d <- mtcars[c("mpg", "wt", "hp", "disp")]
  sds <- sapply(d, sd)
  n <- nrow(d)
  k <- ncol(d)
  ref <- ppcor::spcor(d)
  # sr = 0 is tested like pr = 0 and like the regression coefficient
  pref <- ppcor::pcor(d)

  # matrix
  expect_equal(
    unname(cor_to_spcor(cor(d), cov = sds)),
    unname(ref$estimate),
    tolerance = 1e-8
  )

  # easycormatrix: estimates, statistics and p-values (no p-adjustment)
  x <- correlation(d, p_adjust = "none")
  out <- cor_to_spcor(summary(x, redundant = TRUE), cov = sds)
  expect_s3_class(out, "easycormatrix")
  expect_equal(
    unname(as.matrix(out[-1])),
    unname(ref$estimate),
    tolerance = 1e-8
  )
  off <- !diag(k)
  expect_equal(
    unname(as.matrix(attributes(out)$p[-1])[off]),
    unname(pref$p.value[off]),
    tolerance = 1e-6
  )
  expect_equal(
    unname(as.matrix(attributes(out)$t[-1])[off]),
    unname(pref$statistic[off]),
    tolerance = 1e-6
  )

  # easycorrelation: entry [Parameter1, Parameter2] of the matrix
  out <- cor_to_spcor(x, cov = sds)
  expect_s3_class(out, "easycorrelation")
  idx <- cbind(match(out$Parameter1, names(d)), match(out$Parameter2, names(d)))
  expect_equal(out$r, unname(ref$estimate[idx]), tolerance = 1e-8)
  expect_equal(out$p, unname(pref$p.value[idx]), tolerance = 1e-6)
  expect_equal(out$t, unname(pref$statistic[idx]), tolerance = 1e-6)
  expect_equal(out$df_error, rep(n - k, nrow(out)))

  # single pair against the t-test of the regression coefficient
  row <- out[out$Parameter1 == "mpg" & out$Parameter2 == "wt", ]
  coefs <- summary(lm(mpg ~ wt + hp + disp, data = d))$coefficients["wt", ]
  expect_equal(row$t, unname(coefs["t value"]), tolerance = 1e-6)
  expect_equal(row$p, unname(coefs["Pr(>|t|)"]), tolerance = 1e-6)
  expect_equal(row$r, ppcor::spcor.test(d$mpg, d$wt, d[3:4])$estimate)

  # no confidence intervals
  expect_true(all(is.na(out$CI_low)))
  expect_true(all(is.na(out$CI_high)))

  # errors
  expect_error(cor_to_spcor(x), "Covariance matrix")
  expect_error(
    cor_to_spcor(correlation(d, method = "spearman"), cov = sds),
    "Pearson"
  )
})

test_that("cor_to_spcor works on easycorrelation without CI columns", {
  d <- mtcars[c("mpg", "wt", "hp", "disp")]
  sds <- sapply(d, sd)
  x <- correlation(d)
  with_ci <- cor_to_spcor(x, cov = sds)

  x$CI_low <- NULL
  x$CI_high <- NULL
  attr(x, "ci") <- NULL
  out <- cor_to_spcor(x, cov = sds)
  expect_s3_class(out, "easycorrelation")
  expect_false(any(c("CI_low", "CI_high") %in% names(out)))
  expect_equal(out$r, with_ci$r)
  expect_equal(out$p, with_ci$p)
})

test_that("cor_to_pcor methods use n - 2 - k degrees of freedom", {
  skip_if_not_or_load_if_installed("ppcor")

  d <- mtcars[c("mpg", "wt", "hp", "disp")]
  ref <- ppcor::pcor(d)
  n <- nrow(d)
  k <- ncol(d) - 2
  off <- !diag(ncol(d))
  x <- correlation(d, p_adjust = "none")

  # easycorrelation
  out <- cor_to_pcor(x)
  idx <- cbind(match(out$Parameter1, names(d)), match(out$Parameter2, names(d)))
  expect_equal(out$df_error, rep(n - 2 - k, nrow(out)))
  expect_equal(out$p, unname(ref$p.value[idx]), tolerance = 1e-6)
  expect_equal(out$t, unname(ref$statistic[idx]), tolerance = 1e-6)

  # same as correlation(partial = TRUE), including the confidence interval
  direct <- correlation(d, partial = TRUE, p_adjust = "none")
  cols <- c("r", "CI_low", "CI_high", "t", "df_error", "p")
  expect_equal(
    as.data.frame(out)[cols],
    as.data.frame(direct)[cols],
    tolerance = 1e-6
  )

  # single pair against ppcor::pcor.test()
  pt <- ppcor::pcor.test(d$mpg, d$wt, d[c("hp", "disp")])
  row <- out[out$Parameter1 == "mpg" & out$Parameter2 == "wt", ]
  expect_equal(row$p, pt$p.value, tolerance = 1e-6)

  # easycormatrix
  mat <- cor_to_pcor(summary(x, redundant = TRUE))
  expect_equal(
    unname(as.matrix(attributes(mat)$p[-1])[off]),
    unname(ref$p.value[off]),
    tolerance = 1e-6
  )
  expect_true(all(as.matrix(attributes(mat)$df_error[-1]) == n - 2 - k))
})
