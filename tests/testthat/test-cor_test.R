test_that("correlation points semi-partial requests to cor_to_spcor", {
  data <- iris[1:4]
  expect_error(correlation(data, partial = "semi"), "cor_to_spcor")
})

test_that("cor_test points semi-partial requests to cor_to_spcor", {
  data <- iris[1:4]
  expect_error(cor_test(data, "Sepal.Length", "Sepal.Width", partial = "semi"), "cor_to_spcor")
})

test_that("cor_test frequentist", {
  expect_error(cor_test(iris, Petal.Length, Petal.Width), regexp = "object")

  out <- cor_test(iris, "Petal.Length", "Petal.Width")
  expect_equal(out$r, 0.962, tolerance = 0.01)
})

test_that("cor_test kendall", {
  out <- cor_test(iris, "Petal.Length", "Petal.Width", method = "kendall")
  out2 <- stats::cor.test(
    iris$Petal.Length,
    iris$Petal.Width,
    method = "kendall"
  )

  expect_equal(out$tau, out2$estimate[[1]], tolerance = 0.001)
  expect_equal(out$p, out2$p.value[[1]], tolerance = 0.001)
})

test_that("cor_test passes exact to cor.test for rank correlations", {
  set.seed(2)
  d <- data.frame(a = rnorm(10))
  d$b <- d$a + rnorm(10)

  for (m in c("spearman", "kendall")) {
    exact_p <- stats::cor.test(d$a, d$b, method = m, exact = TRUE)$p.value
    approx_p <- stats::cor.test(d$a, d$b, method = m, exact = FALSE)$p.value

    # asymptotic p-value by default
    expect_equal(cor_test(d, "a", "b", method = m)$p, approx_p)
    expect_equal(
      cor_test(d, "a", "b", method = m, exact = FALSE)$p,
      approx_p
    )
    expect_equal(cor_test(d, "a", "b", method = m, exact = TRUE)$p, exact_p)
  }
})

test_that("correlation passes exact to cor.test for grouped data", {
  skip_if_not_or_load_if_installed("poorman")
  set.seed(2)
  d <- data.frame(g = rep(c("x", "y"), each = 10), a = rnorm(20))
  d$b <- d$a + rnorm(20)
  exact_p <- vapply(
    split(d, d$g),
    function(s) {
      stats::cor.test(s$a, s$b, method = "kendall", exact = TRUE)$p.value
    },
    numeric(1)
  )
  grouped <- group_by(d, g)

  out <- correlation(
    grouped,
    method = "kendall",
    p_adjust = "none",
    exact = TRUE
  )
  expect_equal(out$p, unname(exact_p))

  # the data2 branch
  out <- correlation(
    group_by(d[c("g", "a")], g),
    group_by(d[c("g", "b")], g),
    method = "kendall",
    p_adjust = "none",
    exact = TRUE
  )
  expect_equal(out$p, unname(exact_p))
})


test_that("cor_test bayesian", {
  skip_if_not_or_load_if_installed("BayesFactor")
  out <- cor_test(iris, "Petal.Length", "Petal.Width", bayesian = TRUE)
  expect_equal(out$rho, 0.9591191, tolerance = 0.01)

  set.seed(123)
  df_1 <- cor_test(iris, "Petal.Length", "Petal.Width", bayesian = TRUE)

  set.seed(123)
  df_2 <- cor_test(
    iris,
    "Petal.Length",
    "Petal.Width",
    method = "auto",
    bayesian = TRUE
  )
  expect_equal(df_1, df_2, tolerance = 0.001)

  out2 <- cor_test(
    iris,
    "Petal.Length",
    "Petal.Width",
    method = "spearman",
    bayesian = TRUE
  )
  expect_equal(out2$rho, 0.9323004, tolerance = 0.01)

  # Bayesian Spearman uses unsigned ranks (matching ranktransform = TRUE),
  # so zeros and negative values are not dropped or distorted (#227)
  df_zeros <- data.frame(
    x = c(0, 0, 1, 2, 2, 2, 3, 4, 5, 5),
    y = c(1, 0, 2, 0, 1, 2, 2, 2, 2, 2)
  )
  set.seed(123)
  sp_zeros <- cor_test(df_zeros, "x", "y", method = "spearman", bayesian = TRUE)
  set.seed(123)
  rt_zeros <- cor_test(
    df_zeros,
    "x",
    "y",
    method = "pearson",
    ranktransform = TRUE,
    bayesian = TRUE
  )
  expect_equal(sp_zeros$rho, rt_zeros$rho, tolerance = 1e-6)
  expect_equal(sp_zeros$BF, rt_zeros$BF, tolerance = 1e-6)

  df_neg <- data.frame(
    x = c(-10, 1, 2, 3, 4, 5, 6, 7),
    y = 1:8
  )
  set.seed(123)
  sp_neg <- cor_test(df_neg, "x", "y", method = "spearman", bayesian = TRUE)
  expect_gt(sp_neg$rho, 0.95)

  df <- iris
  df$Petal.Length2 <- df$Petal.Length
  out3 <- suppressWarnings(cor_test(
    df,
    "Petal.Length",
    "Petal.Length2",
    bayesian = TRUE
  ))
  expect_equal(out3$rho, 1.000, tolerance = 0.01)

  if (getRversion() >= "3.6") {
    set.seed(123)
    out5 <- cor_test(mtcars, "wt", "mpg", method = "shepherd", bayesian = TRUE)
    expect_equal(out5$rho, -0.7795719, tolerance = 0.01)

    set.seed(123)
    out6 <- cor_test(mtcars, "wt", "mpg", method = "gaussian", bayesian = TRUE)
    expect_equal(out6$rho, -0.8294838, tolerance = 0.01)
  }

  # ci is respected (#382)
  set.seed(123)
  out_95 <- cor_test(mtcars, "wt", "mpg", bayesian = TRUE)
  set.seed(123)
  out_50 <- cor_test(mtcars, "wt", "mpg", bayesian = TRUE, ci = 0.5)
  expect_identical(out_50$CI, 0.5)
  expect_lt(out_50$CI_high - out_50$CI_low, out_95$CI_high - out_95$CI_low)

  # unsupported
  expect_error(cor_test(
    mtcars,
    "wt",
    "mpg",
    method = "biserial",
    bayesian = TRUE
  ), regexp = "Biserial Bayesian")
  expect_error(cor_test(
    mtcars,
    "wt",
    "mpg",
    method = "polychoric",
    bayesian = TRUE
  ), regexp = "Polychoric Bayesian")
  expect_error(cor_test(
    mtcars,
    "wt",
    "mpg",
    method = "tetrachoric",
    bayesian = TRUE
  ), regexp = "Tetrachoric Bayesian")
  expect_error(cor_test(
    mtcars,
    "wt",
    "mpg",
    method = "biweight",
    bayesian = TRUE
  ), regexp = "Biweight Bayesian")
  expect_error(cor_test(
    mtcars,
    "wt",
    "mpg",
    method = "distance",
    bayesian = TRUE
  ), regexp = "Bayesian distance")
  expect_error(cor_test(
    mtcars,
    "wt",
    "mpg",
    method = "percentage",
    bayesian = TRUE
  ), regexp = "Bayesian Percentage")
  expect_error(cor_test(
    mtcars,
    "wt",
    "mpg",
    method = "blomqvist",
    bayesian = TRUE
  ), regexp = "Bayesian Blomqvist")
  expect_error(cor_test(
    mtcars,
    "wt",
    "mpg",
    method = "hoeffding",
    bayesian = TRUE
  ), regexp = "Bayesian Hoeffding")
  expect_error(cor_test(mtcars, "wt", "mpg", method = "gamma", bayesian = TRUE), regexp = "Bayesian gamma")
})

test_that("cor_test tetrachoric", {
  skip_if_not_or_load_if_installed("psych")
  skip_if_not_or_load_if_installed("polycor")
  data <- iris
  data$Sepal.Width_binary <- as.numeric(data$Sepal.Width > 3)
  data$Petal.Width_binary <- as.numeric(data$Petal.Width > 1.2)

  # With Factors / Binary
  out <- cor_test(
    data,
    "Sepal.Width_binary",
    "Petal.Width_binary",
    method = "tetrachoric"
  )
  expect_equal(out$rho, -0.526, tolerance = 0.01)

  data$Petal.Width_ordinal <- as.factor(round(data$Petal.Width))
  data$Sepal.Length_ordinal <- as.factor(round(data$Sepal.Length))
  out <- cor_test(
    data,
    "Petal.Width_ordinal",
    "Sepal.Length_ordinal",
    method = "polychoric"
  )

  # 3 x 5 table with empty cells; no empty-cell correction (#404)
  expect_equal(
    out$rho,
    polycor::polychor(
      data$Petal.Width_ordinal,
      data$Sepal.Length_ordinal
    ),
    tolerance = 1e-4
  )

  out <- cor_test(
    data,
    "Sepal.Width",
    "Sepal.Length_ordinal",
    method = "polychoric"
  )
  expect_equal(out$rho, -0.144, tolerance = 0.01)

  # Biserial
  out <- cor_test(
    data,
    "Sepal.Width",
    "Petal.Width_binary",
    method = "pointbiserial"
  )
  expect_equal(out$rho, -0.3212561, tolerance = 0.01)

  out <- cor_test(
    data,
    "Sepal.Width",
    "Petal.Width_binary",
    method = "biserial"
  )
  expect_equal(out$rho, -0.403, tolerance = 0.01)
  out_psych <- psych::biserial(
    data[["Sepal.Width"]],
    data[["Petal.Width_binary"]]
  )[1]

  set.seed(123)
  n <- 100
  k <- 5
  d <- data.frame(
    x1 = sample.int(k, n, TRUE),
    x2 = sample.int(k, n, TRUE),
    x3 = sample.int(k, n, TRUE),
    x4 = sample.int(k, n, TRUE)
  )
  expect_true(all(vapply(d, is.numeric, logical(1))))
  out <- correlation(d, method = "polychoric")
  expect_equal(
    out$rho,
    c(0.07729, -0.02453, -0.13999, 0.06508, -0.17158, 0.17863),
    tolerance = 1e-3
  )
})


test_that("cor_test robust", {
  out1 <- cor_test(
    iris,
    "Petal.Length",
    "Petal.Width",
    method = "pearson",
    ranktransform = TRUE
  )
  out2 <- cor_test(
    iris,
    "Petal.Length",
    "Petal.Width",
    method = "spearman",
    ranktransform = FALSE
  )
  expect_equal(out1$r, out2$rho, tolerance = 0.01)
})


test_that("cor_test distance", {
  skip_if(getRversion() < "4.0")
  skip_if_not_or_load_if_installed("energy")

  out <- cor_test(iris, "Petal.Length", "Petal.Width", method = "distance")
  comparison <- energy::dcorT.test(iris$Petal.Length, iris$Petal.Width)
  expect_equal(out$r, as.numeric(comparison$estimate), tolerance = 0.001)
  expect_identical(out$Method, "Distance (Bias Corrected)")
})


test_that("cor_test percentage", {
  skip_if_not_or_load_if_installed("WRS2")

  out <- cor_test(iris, "Petal.Length", "Petal.Width", method = "percentage")
  comparison <- WRS2::pbcor(iris$Petal.Length, iris$Petal.Width)
  expect_equal(out$r, as.numeric(comparison$cor), tolerance = 0.01)
})


test_that("cor_test shepherd", {
  set.seed(333)
  out <- cor_test(iris, "Petal.Length", "Petal.Width", method = "shepherd")
  expect_equal(out$rho, 0.94762, tolerance = 0.01)

  skip_if_not_or_load_if_installed("BayesFactor")
  set.seed(333)
  out2 <- cor_test(
    iris,
    "Petal.Length",
    "Petal.Width",
    method = "shepherd",
    bayesian = TRUE
  )
  expect_equal(out2$rho, 0.9429992, tolerance = 0.01)
  expect_identical(out2$n_Outliers, out$n_Outliers)
})


test_that("Shepherd's Pi reports the number of outliers for each pair", {
  data <- expand.grid(x = -2:2, y = -2:2, z = -2:2)
  data <- rbind(data, data.frame(x = 25, y = 0, z = 0))
  data$x[c(2, 77)] <- NA
  inliers <- data[-nrow(data), ]

  set.seed(183)
  out <- cor_test(data, "x", "y", method = "shepherd")
  expect_identical(out$n_Outliers, 1L)
  expect_identical(out$n_Obs, 124L)
  expect_equal(
    out$rho,
    stats::cor(inliers$x, inliers$y, use = "complete.obs", method = "spearman"),
    tolerance = 1e-12
  )

  set.seed(183)
  pairs <- correlation(data, method = "shepherd", redundant = TRUE)
  expect_identical(
    pairs$n_Outliers,
    c(NA_integer_, 1L, 1L, 1L, NA_integer_, 0L, 1L, 0L, NA_integer_)
  )
})


test_that("multilevel Shepherd's Pi preserves the outlier count", {
  skip_if_not_or_load_if_installed("lme4")
  data <- iris[c("Sepal.Length", "Petal.Length", "Species")]

  set.seed(183)
  partial <- correlation(data, method = "shepherd", multilevel = TRUE, partial = TRUE)
  set.seed(183)
  out <- correlation(data, method = "shepherd", multilevel = TRUE)

  expect_true(any(out$n_Outliers > 0L))
  expect_identical(out$n_Outliers, partial$n_Outliers)
})


test_that("cor_test blomqvist", {
  skip_if_not_or_load_if_installed("wdm")

  set.seed(333)
  out <- cor_test(iris, "Petal.Length", "Petal.Width", method = "blomqvist")
  expect_equal(out$r, 0.9066667, tolerance = 0.01)
})

test_that("cor_test hoeffding and somers", {
  skip_if_not_or_load_if_installed("Hmisc")
  set.seed(333)
  out <- cor_test(iris, "Petal.Length", "Petal.Width", method = "hoeffding")
  expect_equal(out$r, 0.5629277, tolerance = 0.01)

  set.seed(333)
  df <- data.frame(x = 1:6, y = c(0, 0, 1, 0, 1, 1))
  out2 <- cor_test(df, "y", "x", method = "somers")
  expect_equal(out2$Dxy, 0.7777778, tolerance = 0.01)
})

test_that("cor_test gamma", {
  set.seed(333)
  out <- cor_test(iris, "Petal.Length", "Petal.Width", method = "gamma")
  expect_equal(out$r, 0.8453925, tolerance = 0.01)
})

test_that("cor_test gaussian", {
  skip_if_not_or_load_if_installed("BayesFactor")

  set.seed(333)
  out <- cor_test(iris, "Petal.Length", "Petal.Width", method = "gaussian")
  expect_equal(out$r, 0.87137, tolerance = 0.01)

  out <- cor_test(
    iris,
    "Petal.Length",
    "Petal.Width",
    method = "gaussian",
    bayesian = TRUE
  )
  expect_equal(out$rho, 0.8620878, tolerance = 0.01)
})


# Additional arguments ----------------------------------------------------

test_that("cor_test one-sided p value", {
  baseline <- cor.test(
    iris$Petal.Length,
    iris$Petal.Width,
    alternative = "greater"
  )

  out <- cor_test(iris, "Petal.Length", "Petal.Width", alternative = "greater")
  expect_equal(out$p, baseline$p.value, tolerance = 0.000001)
})


# Edge cases --------------------------------------------------------------

test_that("cor_test 2 valid observations", {
  out <- suppressWarnings(correlation(data.frame(
    v2 = c(2, 1, 1, 2),
    v3 = c(1, 2, NA, NA)
  )))
  expect_true(is.na(out$r))
})

test_that("cor_test pps", {
  skip_if_not_installed("ppsr")

  out <- cor_test(iris, "Petal.Length", "Sepal.Length", method = "pps")
  ref <- ppsr::score(iris, x = "Petal.Length", y = "Sepal.Length")
  expect_equal(out$r, ref$pps)
  expect_identical(out$Method, "Predictive Power Score")

  # asymmetric: a non-linear relationship is predicted in one direction only
  d <- data.frame(x = seq(-3, 3, length.out = 200))
  d$y <- d$x^2
  forward <- cor_test(d, "x", "y", method = "pps")$r
  backward <- cor_test(d, "y", "x", method = "pps")$r
  expect_gt(forward, 0.7)
  expect_lt(backward, 0.1)
  expect_lt(abs(cor_test(d, "x", "y")$r), 0.1)

  expect_error(
    cor_test(iris, "Petal.Length", "Sepal.Length", method = "pps", bayesian = TRUE),
    "not supported"
  )
})

test_that("cor_test() errors for unordered factors and text with 3+ values (#419)", {
  d <- mtcars
  d$cyl_f <- factor(d$cyl)
  d$cyl_chr <- c("four", "six", "eight")[match(d$cyl, c(4, 6, 8))]
  expect_error(cor_test(d, "mpg", "cyl_f"), "unordered factor")
  expect_error(cor_test(d, "cyl_chr", "mpg"), "unordered factor")
  expect_error(cor_test(d, "mpg", "cyl_f", method = "auto"), "unordered factor")

  # ordered factors, two-level factors, and numeric text are not affected
  d$cyl_o <- factor(d$cyl, ordered = TRUE)
  expect_no_error(cor_test(d, "mpg", "cyl_o"))
  d$am_f <- factor(d$am)
  expect_no_error(cor_test(d, "mpg", "am_f"))
  d$cyl_num <- as.character(d$cyl)
  expect_no_error(cor_test(d, "mpg", "cyl_num"))
  # polychoric correlations assume ordered levels
  skip_if_not_installed("psych")
  expect_no_error(cor_test(d, "cyl_f", "gear", method = "polychoric"))
})

test_that("pps keeps categories and both directions", {
  skip_if_not_installed("ppsr")
  # the stand-in score records which of the two columns arrive as categories
  is_category <- function(v) is.factor(v) || is.character(v)
  testthat::local_mocked_bindings(
    score = function(df, x, y, ...) {
      list(pps = 0.5 * is_category(df[[x]]) + 0.25 * is_category(df[[y]]))
    },
    .package = "ppsr"
  )
  d <- data.frame(f = gl(3, 10), n = stats::rnorm(30), s = rep(c("u", "v"), 15))
  pps <- function(x, y) cor_test(d, x, y, method = "pps")$r
  expect_identical(pps("f", "n"), 0.5)
  expect_identical(pps("n", "f"), 0.25)
  expect_identical(pps("s", "n"), 0.5)

  rez <- correlation(d, method = "pps", redundant = TRUE)
  m <- as.matrix(rez)
  expect_identical(m["f", "n"], 0.5)
  expect_identical(m["n", "f"], 0.25)
  expect_identical(m["s", "f"], 0.75)
  two_sets <- correlation(d["n"], d["f"], method = "pps")
  expect_identical(two_sets$r, 0.25)
  two_sets <- correlation(d["n"], d["f"], method = "pps", redundant = TRUE)
  m <- as.matrix(two_sets)
  expect_identical(m["f", "n"], 0.5)
  expect_identical(m["n", "f"], 0.25)

  one <- correlation(d, method = "pps")
  expect_identical(one$r[one$Parameter1 == "f" & one$Parameter2 == "n"], 0.5)
  expect_error(as.matrix(one), "not symmetric")
  expect_error(summary(one, redundant = TRUE), "not symmetric")

  out <- cor_test(d, "f", "n", method = "pps", bootstrap = TRUE, iterations = 20)
  expect_true(is.na(out$p))
})
