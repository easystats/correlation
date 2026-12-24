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
  expect_equal(
    .weighted_polyserial(d$xc, as.numeric(d$yo), ones),
    cor_test(d, "xc", "yo", method = "polychoric")$rho,
    tolerance = 1e-10
  )
  # codes with a gap, as from a factor level without observations
  codes <- as.numeric(d$yo)
  codes[codes >= 3] <- codes[codes >= 3] + 1
  expect_equal(
    .weighted_polyserial(d$xc, codes, ones),
    polycor::polyserial(d$xc, codes),
    tolerance = 1e-10
  )
  expect_equal(
    .weighted_pearson(d$xc, d$yb, ones),
    cor_test(d, "xc", "yb", method = "pointbiserial")$rho,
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

test_that("cor_test() with bayesian = TRUE and the five methods", {
  skip_if_not_installed("psych")
  skip_if_not_installed("polycor")
  skip_if_not_installed("bayestestR")
  d <- .bb_data()
  cases <- list(
    list("tetrachoric", "xb", "yb", "Bayesian Tetrachoric"),
    list("polychoric", "xo", "yo", "Bayesian Polychoric"),
    list("polychoric", "yo", "xc", "Bayesian Polyserial"),
    list("biserial", "xc", "yb", "Bayesian Biserial"),
    list("pointbiserial", "yb", "xc", "Bayesian Point-biserial")
  )
  for (case in cases) {
    m <- case[[1]]
    v <- c(case[[2]], case[[3]])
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
    expect_identical(out$Parameter1, v[1])
    expect_identical(out$Method, case[[4]])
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

  # continuous and ordinal variables together
  set.seed(1)
  out <- suppressMessages(correlation(
    d[c("xc", "xo", "yo")],
    method = "polychoric",
    bayesian = TRUE,
    include_factors = TRUE,
    iterations = 100
  ))
  expect_equal(nrow(out), 3)
  expect_setequal(
    out$Method,
    c("Bayesian Polyserial correlation", "Bayesian Polychoric correlation")
  )
})

test_that("an empty cell of a 2x2 table gives a warning", {
  skip_if_not_installed("psych")
  skip_if_not_installed("bayestestR")
  d <- data.frame(
    a = rep(c(0, 1), each = 30),
    b = c(rep(0, 40), rep(1, 20))
  )
  set.seed(1)
  expect_warning(
    cor_test(d, "a", "b", method = "tetrachoric", bayesian = TRUE, iterations = 50),
    regexp = "empty cell"
  )
  expect_silent(
    cor_test(
      d, "a", "b",
      method = "tetrachoric", bayesian = TRUE, iterations = 50,
      verbose = FALSE
    )
  )
})

test_that("errors", {
  skip_if_not_installed("psych")
  d <- .bb_data(60)
  expect_error(
    cor_test(d, "xb", "yb", method = "tetrachoric", bayesian = TRUE, iterations = 1),
    regexp = "iterations"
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
