test_that("cor_between_within() matches psych::statsBy()", {
  skip_if_not_installed("psych")
  vars <- c("Sepal.Length", "Sepal.Width", "Petal.Length", "Petal.Width")
  res <- cor_between_within(iris, group = "Species")
  ref <- psych::statsBy(iris, group = "Species", cors = TRUE)

  expect_s3_class(res, "cor_between_within")
  expect_named(res, c("within", "between"))
  expect_equal(unname(res$within$r), unname(ref$rwg), tolerance = 1e-8)
  expect_equal(unname(res$between$r), unname(ref$rbg), tolerance = 1e-8)
  expect_equal(unname(res$within$p), unname(ref$pwg), tolerance = 1e-8)
  expect_equal(unname(res$between$p), unname(ref$pbg), tolerance = 1e-8)
  expect_identical(rownames(res$within$r), vars)
  expect_identical(colnames(res$between$r), vars)

  # intervals are the rows of the psych table, in upper triangle order
  expect_equal(res$within$CI_low[1, 2], ref$ci.wg$r.ci$lower[1], tolerance = 1e-8)
  expect_equal(res$within$CI_high[2, 4], ref$ci.wg$r.ci$upper[5], tolerance = 1e-8)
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
