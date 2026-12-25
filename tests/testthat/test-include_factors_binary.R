test_that("include_factors = 'binary' keeps two-level factors as one column (#79)", {
  d <- mtcars[c("am", "mpg", "wt")]
  d$am <- factor(d$am)

  rez <- correlation(d, include_factors = "binary")
  expect_identical(nrow(rez), 3L)
  expect_setequal(c(rez$Parameter1, rez$Parameter2), c("am", "mpg", "wt"))
  expect_equal(
    rez$r[rez$Parameter1 == "am" & rez$Parameter2 == "mpg"],
    stats::cor(mtcars$am, mtcars$mpg),
    tolerance = 1e-8
  )

  # the dummy coding of include_factors = TRUE gives two columns
  dummy <- correlation(d, include_factors = TRUE)
  expect_true(all(c("am.0", "am.1") %in% c(dummy$Parameter1, dummy$Parameter2)))

  # factors with more levels are still dummy-coded
  iris2 <- iris[c("Sepal.Length", "Species")]
  iris2$two <- factor(ifelse(iris$Sepal.Width > 3, "high", "low"))
  rez3 <- correlation(iris2, include_factors = "binary")
  expect_true("two" %in% c(rez3$Parameter1, rez3$Parameter2))
  expect_true("Species.setosa" %in% c(rez3$Parameter1, rez3$Parameter2))
  expect_false("two.high" %in% c(rez3$Parameter1, rez3$Parameter2))

  # grouping variables and the data of select2 are handled
  grouped <- correlation(
    datawizard::data_group(transform(d, g = factor(rep(c("a", "b"), 16))), "g"),
    select = c("am", "mpg"),
    include_factors = "binary"
  )
  expect_identical(nrow(grouped), 2L)
  expect_setequal(grouped$Group, c("a", "b"))
})

test_that("include_factors = 'binary' keeps multilevel grouping factors (#79)", {
  skip_if_not_installed("lme4")
  set.seed(1)
  d <- data.frame(x = rnorm(60), g = gl(2, 1, 60))
  d$y <- d$x + rnorm(60)
  res <- as.data.frame(correlation(d, multilevel = TRUE, include_factors = "binary"))

  # residuals of the random-intercept models
  res_x <- stats::residuals(lme4::lmer(x ~ (1 | g), data = d))
  res_y <- stats::residuals(lme4::lmer(y ~ (1 | g), data = d))
  expect_identical(nrow(res), 1L)
  expect_equal(res$r, stats::cor(res_x, res_y), tolerance = 1e-6)
})
