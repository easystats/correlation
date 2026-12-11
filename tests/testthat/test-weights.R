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
