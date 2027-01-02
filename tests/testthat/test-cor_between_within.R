test_that("cor_between_within() matches psych::statsBy()", {
  skip_if_not_installed("psych")
  vars <- c("Sepal.Length", "Sepal.Width", "Petal.Length", "Petal.Width")
  res <- cor_between_within(iris, group = "Species")
  ref <- psych::statsBy(iris, group = "Species", cors = TRUE)

  expect_s3_class(res, "cor_between_within")
  expect_named(res, c("within", "between"))
  expect_equal(unname(res$within$r), unname(ref$rwg), tolerance = 1e-8)
  expect_equal(unname(res$between$r), unname(ref$rbg), tolerance = 1e-8)
  expect_equal(unname(res$between$p), unname(ref$pbg), tolerance = 1e-8)
  expect_identical(rownames(res$within$r), vars)
  expect_identical(colnames(res$between$r), vars)
  expect_equal(res$within$CI_high[4, 2], res$within$CI_high[2, 4])
  expect_equal(attr(res, "n_groups"), 3L)
  expect_equal(attr(res, "n_obs"), 150L)
})

test_that("cor_between_within() is the within and between split of the data", {
  skip_if_not_installed("psych")
  vars <- c("Sepal.Length", "Sepal.Width")
  d <- iris
  d$Sepal.Length_c <- d$Sepal.Length - ave(d$Sepal.Length, d$Species)
  d$Sepal.Width_c <- d$Sepal.Width - ave(d$Sepal.Width, d$Species)
  res <- cor_between_within(iris, "Species", select = vars)
  expect_equal(
    res$within$r[1, 2],
    stats::cor(d$Sepal.Length_c, d$Sepal.Width_c),
    tolerance = 1e-8
  )
  means <- stats::aggregate(iris[vars], iris["Species"], mean)
  expect_equal(res$between$r[1, 2], stats::cor(means[[2]], means[[3]]), tolerance = 1e-8)
})

test_that("cor_between_within() validates its input", {
  skip_if_not_installed("psych")
  expect_error(cor_between_within(iris, "nope"), "name of one column")
  expect_error(cor_between_within(iris, "Species", select = "Sepal.Length"), "two numeric")
  expect_error(cor_between_within(iris, "Species", ci = 2), "between 0 and 1")
  expect_error(cor_between_within(iris, "Species", select = c("Sepal.Length", "Species")), "numeric columns")
})

test_that("cor_between_within() tests within correlations with N - G - 1 df", {
  skip_if_not_installed("psych")
  set.seed(1)
  g <- rep(1:30, each = 2)
  d <- data.frame(g, x = rnorm(60), y = rnorm(60))
  res <- cor_between_within(d, "g")
  r <- stats::cor(d$x - ave(d$x, d$g), d$y - ave(d$y, d$g))
  df <- 60 - 30 - 1
  expect_equal(res$within$p[1, 2], 2 * stats::pt(-abs(r) * sqrt(df / (1 - r^2)), df))
  limits <- tanh(atanh(r) + c(-1, 1) * stats::qnorm(0.975) / sqrt(60 - 30 - 2))
  expect_equal(c(res$within$CI_low[1, 2], res$within$CI_high[1, 2]), limits)
})

test_that("cor_between_within() handles two groups and groups without data", {
  skip_if_not_installed("psych")
  vars <- c("mpg", "hp", "wt")
  res <- suppressWarnings(cor_between_within(mtcars, "am", vars))
  expect_identical(dimnames(res$between$p), list(vars, vars))
  expect_true(all(is.na(res$between$p[upper.tri(res$between$p)])))
  expect_true(all(is.na(res$between$CI_low[upper.tri(res$between$CI_low)])))
  expect_false(anyNA(res$within$p))

  # unused factor level
  res <- suppressWarnings(cor_between_within(iris[1:100, ], "Species"))
  expect_equal(attr(res, "n_groups"), 2L)

  # a variable without values in one group
  d <- iris
  d$Sepal.Length[1:50] <- NA
  res <- suppressWarnings(cor_between_within(d, "Species"))
  x <- d$Sepal.Length - ave(d$Sepal.Length, d$Species)
  y <- d$Sepal.Width - ave(d$Sepal.Width, d$Species)
  r <- stats::cor(x, y, use = "complete.obs")
  expect_equal(res$within$r[1, 2], r)
  df <- 100 - 2 - 1
  expect_equal(res$within$p[1, 2], 2 * stats::pt(-abs(r) * sqrt(df / (1 - r^2)), df))
  expect_true(is.na(res$between$p[1, 2]))
  expect_false(is.na(res$between$p[2, 3]))
})

test_that("cor_between_within() ranks the group means of the rows", {
  skip_if_not_installed("psych")
  d <- iris[c(1:10, 51:80, 101:150), ]
  means <- data.frame(
    x = ave(d$Sepal.Length, d$Species),
    y = ave(d$Sepal.Width, d$Species),
    g = d$Species
  )
  for (m in c("pearson", "spearman")) {
    res <- suppressWarnings(
      cor_between_within(d, "Species", c("Sepal.Length", "Sepal.Width"), method = m)
    )
    expect_equal(res$between$r[1, 2], stats::cor(means$x, means$y, method = m))
  }
})
