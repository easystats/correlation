skip_if_not_or_load_if_installed("DescTools")

test_that("method = 'tau_a' and 'tau_c' match DescTools (#315)", {
  x <- mtcars$mpg
  y <- mtcars$wt
  ta <- cor_test(mtcars, "mpg", "wt", method = "tau_a")
  tc <- cor_test(mtcars, "mpg", "wt", method = "tau_c")
  ref_a <- DescTools::KendallTauA(x, y, conf.level = 0.95)
  ref_c <- DescTools::StuartTauC(x, y, conf.level = 0.95)

  expect_equal(ta$tau, unname(ref_a[1]), tolerance = 1e-8)
  expect_equal(c(ta$CI_low, ta$CI_high), unname(ref_a[2:3]), tolerance = 1e-8)
  expect_equal(tc$tau, unname(ref_c[1]), tolerance = 1e-8)
  expect_equal(c(tc$CI_low, tc$CI_high), unname(ref_c[2:3]), tolerance = 1e-8)
  expect_identical(ta$Method, "Kendall tau-a")
  expect_identical(tc$Method, "Stuart tau-c")

  # same test as Kendall's tau-b; without ties tau-a equals tau-b
  kb <- cor_test(mtcars, "mpg", "wt", method = "kendall")
  expect_equal(ta$p, kb$p, tolerance = 1e-10)
  expect_equal(tc$p, kb$p, tolerance = 1e-10)
  expect_equal(ta$z, kb$z, tolerance = 1e-10)

  # CI level
  ta90 <- cor_test(mtcars, "mpg", "wt", method = "tau_a", ci = 0.9)
  expect_equal(
    c(ta90$CI_low, ta90$CI_high),
    unname(DescTools::KendallTauA(x, y, conf.level = 0.9)[2:3]),
    tolerance = 1e-8
  )

  # without ties, tau-a is tau-b
  no_ties <- data.frame(a = c(1, 2, 3, 4, 5, 6), b = c(2, 1, 4, 3, 6, 5))
  expect_equal(
    cor_test(no_ties, "a", "b", method = "tau_a")$tau,
    cor_test(no_ties, "a", "b", method = "kendall")$tau,
    tolerance = 1e-8
  )
  # with ties, tau-a is smaller in absolute value than tau-b
  ties <- cor_test(mtcars, "gear", "carb", method = "tau_a")
  tau_b <- cor_test(mtcars, "gear", "carb", method = "kendall")
  expect_lt(abs(ties$tau), abs(tau_b$tau))

  expect_error(
    cor_test(mtcars, "mpg", "wt", method = "tau_a", bayesian = TRUE),
    regex = "not supported"
  )
})

test_that("correlation() runs tau_a and tau_c (#315)", {
  rez <- correlation(mtcars[1:3], method = "tau_c")
  expect_identical(nrow(rez), 3L)
  expect_true(all(grepl("Stuart tau-c", rez$Method, fixed = TRUE)))
})

test_that("tau_a and tau_c honour `alternative` (#315)", {
  for (alternative in c("less", "greater")) {
    ref <- stats::cor.test(
      mtcars$mpg,
      mtcars$wt,
      method = "kendall",
      exact = FALSE,
      alternative = alternative
    )
    for (method in c("tau_a", "tau_c")) {
      out <- cor_test(mtcars, "mpg", "wt", method = method, alternative = alternative)
      expect_equal(out$p, ref$p.value, tolerance = 1e-10)
    }
  }
})
