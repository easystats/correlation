test_that("missing = 'keep_complete' uses listwise deletion, as cor(use = 'complete.obs') (#217)", {
  set.seed(1)
  d <- data.frame(
    a = rnorm(60),
    b = rnorm(60),
    c = rnorm(60)
  )
  d$a[1:10] <- NA
  d$b[8:20] <- NA
  d$c[15:25] <- NA

  complete <- as.data.frame(correlation(
    d,
    missing = "keep_complete",
    p_adjust = "none"
  ))
  ref <- stats::cor(d, use = "complete.obs")
  expect_equal(
    complete$r,
    ref[cbind(complete$Parameter1, complete$Parameter2)],
    tolerance = 1e-8
  )
  expect_true(all(complete$n_Obs == sum(stats::complete.cases(d))))

  pairwise <- as.data.frame(correlation(
    d,
    missing = "keep_pairwise",
    p_adjust = "none"
  ))
  ref <- stats::cor(d, use = "pairwise.complete.obs")
  expect_equal(
    pairwise$r,
    ref[cbind(pairwise$Parameter1, pairwise$Parameter2)],
    tolerance = 1e-8
  )
})

test_that("multilevel Kendall correlations report tau and the Kendall method (#225)", {
  set.seed(2)
  d <- data.frame(
    x = rnorm(100),
    subject = factor(rep(1:20, each = 5))
  )
  d$y <- d$x + rnorm(100)
  for (partial in c(FALSE, TRUE)) {
    out <- as.data.frame(correlation(
      d,
      method = "kendall",
      multilevel = TRUE,
      partial = partial
    ))
    expect_true("tau" %in% names(out), info = partial)
    expect_false("r" %in% names(out), info = partial)
    expect_match(out$Method, "Kendall", info = partial)
  }
  out <- as.data.frame(correlation(d[c("x", "y")], method = "kendall"))
  expect_match(out$Method, "Kendall")
  expect_true("tau" %in% names(out))
})
