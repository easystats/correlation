ci_cols <- c("CI", "CI_low", "CI_high")

test_that("cor_test(ci = NULL) omits the interval", {
  for (method in c("pearson", "spearman", "kendall", "biweight", "gamma")) {
    with_ci <- cor_test(iris, "Sepal.Length", "Sepal.Width", method = method)
    no_ci <- cor_test(
      iris,
      "Sepal.Length",
      "Sepal.Width",
      method = method,
      ci = NULL
    )
    expect_false(any(ci_cols %in% names(no_ci)), info = method)
    expect_null(attr(no_ci, "ci", exact = TRUE), info = method)
    keep <- setdiff(names(with_ci), ci_cols)
    expect_equal(
      as.data.frame(no_ci)[keep],
      as.data.frame(with_ci)[keep],
      info = method
    )
    expect_output(print(no_ci), "Sepal.Width")
  }
})

test_that("correlation(ci = NULL) works with print, summary, as.matrix", {
  for (method in c("pearson", "spearman")) {
    out <- correlation(iris[1:4], ci = NULL, method = method)
    ref <- correlation(iris[1:4], method = method)
    expect_false(any(ci_cols %in% names(out)), info = method)
    expect_equal(out$p, ref$p, info = method)
    expect_output(print(out), "Parameter1")
    expect_s3_class(summary(out), "easycormatrix")
    expect_output(print(summary(out)), "Parameter")
    expect_equal(as.matrix(out), as.matrix(ref), info = method)
    expect_s3_class(summary(out, redundant = TRUE), "easycormatrix")
    expect_type(format(out), "list")
  }
})

test_that("ci = NULL works with partial correlations and cor_to_pcor", {
  out <- correlation(iris[1:4], ci = NULL, partial = TRUE)
  ref <- correlation(iris[1:4], partial = TRUE)
  expect_false(any(ci_cols %in% names(out)))
  expect_identical(out$r, ref$r)
  expect_identical(out$p, ref$p)

  x <- correlation(iris[1:4], ci = NULL)
  pc <- cor_to_pcor(x)
  expect_false(any(ci_cols %in% names(pc)))
  expect_equal(pc$r, ref$r, tolerance = 1e-10)
  expect_s3_class(cor_to_pcor(summary(x, redundant = TRUE)), "easycormatrix")
})

test_that("ci = NULL works with bootstrap", {
  set.seed(1)
  out <- correlation(iris[1:3], ci = NULL, bootstrap = TRUE, iterations = 50)
  expect_false(any(ci_cols %in% names(out)))
  expect_true(all(is.finite(out$p)))
})

test_that("ci = NULL is an error for Bayesian correlations", {
  expect_error(
    cor_test(iris, "Sepal.Length", "Sepal.Width", ci = NULL, bayesian = TRUE),
    "ci = NULL"
  )
  expect_error(
    correlation(iris[1:3], ci = NULL, bayesian = TRUE),
    "ci = NULL"
  )
})
