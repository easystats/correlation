test_that("cor_ccf() gives the cross-correlations of stats::ccf() (#313)", {
  d <- data.frame(
    mdeaths = as.numeric(datasets::mdeaths),
    fdeaths = as.numeric(datasets::fdeaths)
  )
  rez <- cor_ccf(d, "mdeaths", "fdeaths", lag.max = 3)
  ref <- stats::ccf(d$mdeaths, d$fdeaths, lag.max = 3, plot = FALSE)

  expect_equal(rez$Lag, -3:3)
  expect_equal(rez$r, as.vector(ref$acf), tolerance = 1e-10)
  expect_identical(unique(rez$n_Obs), 72L)
  # white-noise bounds, as drawn by plot(ccf())
  expect_equal(rez$CI_high, rep(stats::qnorm(0.975) / sqrt(72), 7), tolerance = 1e-10)
  expect_equal(rez$CI_low, -rez$CI_high)
  expect_equal(rez$p, 2 * stats::pnorm(-abs(rez$r * sqrt(72))), tolerance = 1e-10)

  # lag 0 is the Pearson correlation
  expect_equal(rez$r[rez$Lag == 0], stats::cor(d$mdeaths, d$fdeaths), tolerance = 1e-10)
  # the direction of the lag is that of stats::ccf(): x[t + k] with y[t]
  n <- nrow(d)
  expect_equal(
    rez$r[rez$Lag == 2],
    stats::cor(d$mdeaths[3:n], d$fdeaths[1:(n - 2)]),
    tolerance = 0.05
  )
})

test_that("cor_ccf() gives the autocorrelations of stats::acf() (#313)", {
  d <- as.data.frame(datasets::ldeaths)
  rez <- cor_ccf(d, "x", lag.max = 6)
  ref <- stats::acf(datasets::ldeaths, lag.max = 6, plot = FALSE)

  # lags count observations; lag 0 is omitted
  expect_equal(rez$Lag, 1:6)
  expect_equal(rez$r, as.vector(ref$acf)[-1], tolerance = 1e-10)
  expect_identical(unique(rez$Parameter2), "x")

  rez90 <- cor_ccf(d, "x", lag.max = 6, ci = 0.9)
  expect_equal(rez90$CI_high, rep(stats::qnorm(0.95) / sqrt(72), 6), tolerance = 1e-10)
})

test_that("cor_ccf() checks its input (#313)", {
  d <- data.frame(a = 1:10, b = letters[1:10])
  expect_error(cor_ccf(d, "z"), regex = "numeric columns")
  expect_error(cor_ccf(d, "a", "b"), regex = "numeric columns")
  expect_error(cor_ccf(data.frame(a = c(1, NA, 3, 4), b = 1:4), "a", "b"), regex = "missing")
})
