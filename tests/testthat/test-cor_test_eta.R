skip_if_not_or_load_if_installed("effectsize")

test_that("method = 'eta' gives the correlation ratio (#356)", {
  d <- mtcars
  d$gear <- factor(d$gear)
  rez <- cor_test(d, "gear", "mpg", method = "eta")

  # multiple R of the one-way ANOVA
  mod <- stats::lm(mpg ~ gear, data = d)
  expect_equal(rez$r, sqrt(summary(mod)$r.squared), tolerance = 1e-8)
  expect_equal(rez$r, 0.655, tolerance = 1e-3)
  expect_equal(rez$F, unname(summary(mod)$fstatistic[1]), tolerance = 1e-8)
  expect_equal(rez$df, 2)
  expect_equal(rez$df_error, 29)
  expect_equal(rez$p, stats::anova(mod)[["Pr(>F)"]][1], tolerance = 1e-8)

  # CI from the noncentral F distribution
  ci <- effectsize::F_to_eta2(rez$F, 2, 29, ci = 0.95, alternative = "two.sided")
  expect_equal(c(rez$CI_low, rez$CI_high), sqrt(c(ci$CI_low, ci$CI_high)), tolerance = 1e-8)

  # x and y can be swapped, and character and logical groups work
  expect_equal(cor_test(d, "mpg", "gear", method = "eta")$r, rez$r)
  d$gear_chr <- as.character(d$gear)
  expect_equal(cor_test(d, "gear_chr", "mpg", method = "eta")$r, rez$r)
  d$am <- as.logical(d$am)
  expect_equal(
    cor_test(d, "am", "mpg", method = "eta")$r,
    abs(stats::cor(mtcars$am, mtcars$mpg)),
    tolerance = 1e-8
  )

  # two numeric or two categorical variables are an error
  expect_error(cor_test(d, "mpg", "hp", method = "eta"), regex = "categorical")
  expect_error(cor_test(d, "gear", "gear_chr", method = "eta"), regex = "categorical")
  expect_error(
    cor_test(d, "gear", "mpg", method = "eta", bayesian = TRUE),
    regex = "not supported"
  )
})

test_that("correlation() with method = 'eta' tests categorical and numeric pairs (#356)", {
  rez <- correlation(iris, method = "eta")
  expect_identical(nrow(rez), 4L)
  expect_true(all(c(rez$Parameter1, rez$Parameter2) %in% names(iris)))
  expected <- vapply(
    names(iris)[1:4],
    function(v) sqrt(summary(stats::lm(iris[[v]] ~ iris$Species))$r.squared),
    numeric(1)
  )
  got <- rez$r[match(names(iris)[1:4], ifelse(rez$Parameter1 == "Species", rez$Parameter2, rez$Parameter1))]
  expect_equal(got, unname(expected), tolerance = 1e-8)

  expect_error(correlation(mtcars, method = "eta"), regex = "categorical")
})

test_that("eta has a redundant form and a matrix form (#356)", {
  r_ref <- sqrt(summary(stats::lm(Sepal.Width ~ Species, data = iris))$r.squared)

  rez <- correlation(iris, method = "eta", redundant = TRUE)
  diagonal <- rez[rez$Parameter1 == rez$Parameter2, ]
  expect_identical(nrow(diagonal), 5L)
  expect_true(all(diagonal$r == 1))
  expect_true(all(is.na(diagonal$p) & is.na(diagonal$F) & is.na(diagonal$df_error)))

  m <- as.matrix(correlation(iris, method = "eta"))
  expect_equal(m["Species", "Sepal.Width"], r_ref, tolerance = 1e-8)
  expect_equal(m["Sepal.Width", "Species"], r_ref, tolerance = 1e-8)
  expect_identical(m["Species", "Species"], 1)
  expect_true(is.na(m["Sepal.Width", "Sepal.Length"]))

  d <- iris
  d$half <- rep(c("a", "b"), 75)
  m <- as.matrix(correlation(datawizard::data_group(d, "half"), method = "eta"))
  expect_identical(m["b - Species", "Species"], 1)
  expect_true(is.na(m["b - Sepal.Width", "Sepal.Length"]))
})

test_that("eta has no bootstrap p-value and no partial form (#356)", {
  set.seed(4)
  d <- data.frame(g = gl(4, 25), y = stats::rnorm(100))
  out <- cor_test(d, "g", "y", method = "eta", bootstrap = TRUE, iterations = 50)
  expect_true(is.na(out$p))
  expect_true(is.na(out$F))

  expect_error(
    cor_test(iris, "Species", "Sepal.Length", method = "eta", partial = TRUE),
    regex = "eta_squared"
  )
  expect_error(
    correlation(iris, method = "eta", partial = TRUE),
    regex = "eta_squared"
  )
})
