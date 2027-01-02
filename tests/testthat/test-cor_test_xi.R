skip_if_not_or_load_if_installed("XICOR")

test_that("method = 'xi' matches XICOR and is asymmetric (#314)", {
  set.seed(1)
  d <- data.frame(x = stats::rnorm(100))
  d$y <- sin(2 * d$x) + stats::rnorm(100, sd = 0.2)
  ref <- XICOR::xicor(d$x, d$y, pvalue = TRUE, method = "asymptotic")

  rez <- cor_test(d, "x", "y", method = "xi")
  expect_equal(rez$r, ref$xi, tolerance = 1e-10)
  expect_equal(rez$p, ref$pval, tolerance = 1e-10)
  expect_equal(rez$z, ref$xi / ref$sd, tolerance = 1e-10)
  expect_true(is.na(rez$CI_low))
  expect_true(is.na(rez$CI_high))
  expect_identical(rez$Method, "Chatterjee xi")
  expect_identical(rez$n_Obs, 100L)

  # y as a function of x differs from x as a function of y
  rev <- cor_test(d, "y", "x", method = "xi")
  expect_equal(rev$r, XICOR::xicor(d$y, d$x), tolerance = 1e-10)
  expect_false(isTRUE(all.equal(rez$r, rev$r)))
  expect_identical(cor_test(d, "x", "y", method = "chatterjee")$r, rez$r)

  # a nonlinear, non-monotonic relationship that Pearson misses
  expect_gt(rez$r, 0.5)
  expect_lt(abs(cor_test(d, "x", "y")$r), 0.5)

  expect_error(
    cor_test(d, "x", "y", method = "xi", bootstrap = TRUE),
    regex = "not consistent"
  )
  expect_error(
    cor_test(d, "x", "y", method = "xi", bayesian = TRUE),
    regex = "not supported"
  )
})

test_that("correlation() runs xi (#314)", {
  rez <- correlation(mtcars[1:3], method = "xi")
  expect_s3_class(rez, "data.frame")
  expect_length(rez$r, 3L)
  expect_true(all(grepl("Chatterjee xi", rez$Method, fixed = TRUE)))
})

test_that("redundant results of xi hold both directions (#314)", {
  set.seed(1)
  d <- data.frame(x = stats::rnorm(100))
  d$y <- d$x^2 + stats::rnorm(100, sd = 0.3)
  d$z <- stats::rnorm(100)
  # Chatterjee (2021), eq. 1.1, for data without ties
  xi <- function(a, b) {
    1 - 3 * sum(abs(diff(rank(b[order(a)])))) / (length(a)^2 - 1)
  }

  rez <- correlation(d, method = "xi", redundant = TRUE)
  expect_identical(nrow(rez), 9L)
  expect_equal(rez$r[rez$Parameter1 == "x" & rez$Parameter2 == "y"], xi(d$x, d$y))
  expect_equal(rez$r[rez$Parameter1 == "y" & rez$Parameter2 == "x"], xi(d$y, d$x))

  m <- as.matrix(rez)
  expect_equal(m["x", "y"], xi(d$x, d$y))
  expect_equal(m["y", "x"], xi(d$y, d$x))
  full <- summary(rez, redundant = TRUE)
  expect_equal(full$x[full$Parameter == "y"], xi(d$y, d$x))
  upper <- summary(rez)
  expect_equal(upper$y[upper$Parameter == "x"], xi(d$x, d$y))

  two_sets <- correlation(d["x"], d["y"], method = "xi", redundant = TRUE)
  expect_equal(
    two_sets$r[two_sets$Parameter1 == "y" & two_sets$Parameter2 == "x"],
    xi(d$y, d$x)
  )

  one <- correlation(d, method = "xi")
  expect_error(as.matrix(one), regex = "not symmetric")
  expect_error(summary(one, redundant = TRUE), regex = "not symmetric")
  expect_error(as.data.frame(one, redundant = TRUE), regex = "not symmetric")
  upper <- summary(one)
  expect_equal(upper$y[upper$Parameter == "x"], xi(d$x, d$y))
})
