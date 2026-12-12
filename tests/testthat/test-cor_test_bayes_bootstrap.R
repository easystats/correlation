# Bayesian bootstrap (Rubin, 1981) for tetrachoric, polychoric, and biserial
# correlations

.bb_data <- function(n = 200, rho = 0.5) {
  set.seed(2024)
  z1 <- rnorm(n)
  z2 <- rho * z1 + sqrt(1 - rho^2) * rnorm(n)
  data.frame(
    xb = as.numeric(z1 > 0.2),
    yb = as.numeric(z2 > -0.3),
    xc = z1,
    xo = factor(cut(z1, c(-Inf, -1, 0, 1, Inf), labels = FALSE), ordered = TRUE),
    yo = factor(cut(z2, c(-Inf, -1, 0, 1, Inf), labels = FALSE), ordered = TRUE)
  )
}

test_that("weights of one reproduce the frequentist estimates", {
  skip_if_not_installed("psych")
  skip_if_not_installed("polycor")
  d <- .bb_data()
  ones <- rep(1, nrow(d))
  expect_equal(
    .weighted_tetrachoric(d$xb, d$yb, ones),
    cor_test(d, "xb", "yb", method = "tetrachoric")$rho,
    tolerance = 1e-5
  )
  expect_equal(
    suppressMessages(.weighted_polychoric(
      as.numeric(d$xo),
      as.numeric(d$yo),
      ones
    )),
    cor_test(d, "xo", "yo", method = "polychoric")$rho,
    tolerance = 1e-5
  )
  expect_equal(
    .weighted_biserial(d$xc, d$yb, ones),
    cor_test(d, "xc", "yb", method = "biserial")$rho,
    tolerance = 1e-10
  )
})

test_that("the weighted estimates do not depend on the scale of the weights", {
  skip_if_not_installed("psych")
  d <- .bb_data(100)
  set.seed(1)
  w <- rexp(100)
  expect_equal(
    .weighted_biserial(d$xc, d$yb, w),
    .weighted_biserial(d$xc, d$yb, 3 * w)
  )
  expect_equal(
    .weighted_tetrachoric(d$xb, d$yb, w * 100 / sum(w)),
    .weighted_tetrachoric(d$xb, d$yb, 3 * w * 100 / sum(w)),
    tolerance = 1e-4
  )
})

test_that("cor_test() with bayesian = TRUE and the three methods", {
  skip_if_not_installed("psych")
  skip_if_not_installed("polycor")
  skip_if_not_installed("bayestestR")
  d <- .bb_data()
  cases <- list(
    tetrachoric = c("xb", "yb"),
    polychoric = c("xo", "yo"),
    biserial = c("xc", "yb")
  )
  for (m in names(cases)) {
    v <- cases[[m]]
    set.seed(1)
    out <- suppressMessages(
      cor_test(d, v[1], v[2], method = m, bayesian = TRUE, iterations = 200)
    )
    freq <- suppressMessages(cor_test(d, v[1], v[2], method = m))
    expect_s3_class(out, "easycor_test")
    expect_named(
      out,
      c(
        "Parameter1", "Parameter2", "rho", "CI", "CI_low", "CI_high", "pd",
        "ROPE_Percentage", "BF", "Method", "n_Obs"
      )
    )
    expect_identical(out$Method, paste("Bayesian", tools::toTitleCase(m)))
    expect_true(is.na(out$BF))
    expect_equal(out$n_Obs, 200)
    expect_lt(out$CI_low, out$rho)
    expect_gt(out$CI_high, out$rho)
    expect_lt(abs(out$rho - freq$rho), 0.05)
    expect_gt(out$pd, 0.99)
  }
})

test_that("the draws are reproducible and the interval has the right width", {
  skip_if_not_installed("psych")
  skip_if_not_installed("bayestestR")
  d <- .bb_data(60)
  set.seed(7)
  a <- suppressMessages(
    cor_test(d, "xb", "yb", method = "tetrachoric", bayesian = TRUE, iterations = 100)
  )
  set.seed(7)
  b <- suppressMessages(
    cor_test(d, "xb", "yb", method = "tetrachoric", bayesian = TRUE, iterations = 100)
  )
  expect_identical(a$rho, b$rho)
  set.seed(7)
  draws <- .bayes_bootstrap_draws(d, "xb", "yb", "tetrachoric", 100)$draws
  expect_length(draws, 100)
  eti <- suppressMessages(
    cor_test(
      d, "xb", "yb", method = "tetrachoric", bayesian = TRUE, iterations = 100,
      bayesian_ci_method = "eti", ci = 0.9
    )
  )
  expect_equal(eti$CI, 0.9)
  expect_true(eti$CI_low < eti$rho && eti$rho < eti$CI_high)
})

test_that("bayesian_test selects the columns", {
  skip_if_not_installed("psych")
  skip_if_not_installed("bayestestR")
  d <- .bb_data(60)
  out <- suppressMessages(
    cor_test(
      d, "xc", "yb", method = "biserial", bayesian = TRUE, iterations = 100,
      bayesian_test = "pd"
    )
  )
  expect_true("pd" %in% names(out))
  expect_false("ROPE_Percentage" %in% names(out))
})

test_that("correlation() with bayesian = TRUE", {
  skip_if_not_installed("psych")
  skip_if_not_installed("bayestestR")
  d <- .bb_data(100)
  set.seed(1)
  out <- suppressMessages(
    correlation(d[c("xb", "yb")], method = "tetrachoric", bayesian = TRUE, iterations = 100)
  )
  expect_equal(nrow(out), 1)
  expect_true(all(c("rho", "CI_low", "CI_high", "pd", "BF") %in% names(out)))
  expect_match(out$Method, "Bayesian Tetrachoric")
})

test_that("errors", {
  skip_if_not_installed("psych")
  d <- .bb_data(60)
  expect_error(
    cor_test(d, "xb", "yb", method = "tetrachoric", bayesian = TRUE, iterations = 1),
    regexp = "iterations"
  )
  expect_error(
    cor_test(d, "xc", "yo", method = "polychoric", bayesian = TRUE),
    regexp = "polyserial"
  )
  expect_error(
    cor_test(d, "xc", "yb", method = "pointbiserial", bayesian = TRUE),
    regexp = "Point-biserial"
  )
  expect_error(
    cor_test(d, "xb", "yb", method = "tetrachoric", bayesian = TRUE, bayesian_ci_method = "si"),
    regexp = "bayesian_ci_method"
  )
  expect_error(
    cor_test(d, "xc", "xo", method = "tetrachoric", bayesian = TRUE),
    regexp = "dichotomous"
  )
})
