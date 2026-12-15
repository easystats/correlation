test_that("partial accepts column names in cor_test() (#311)", {
  d <- mtcars[c("mpg", "wt", "hp", "disp", "cyl")]
  resid_of <- function(v, covariates) {
    stats::residuals(stats::lm(stats::reformulate(covariates, v), data = d))
  }

  rez <- cor_test(d, "mpg", "wt", partial = "hp")
  expect_equal(
    rez$r,
    stats::cor(resid_of("mpg", "hp"), resid_of("wt", "hp")),
    tolerance = 1e-8
  )
  # n - 2 - k degrees of freedom with one covariate
  expect_identical(rez$df_error, 29)

  rez2 <- cor_test(d, "mpg", "wt", partial = c("hp", "disp"))
  expect_equal(
    rez2$r,
    stats::cor(resid_of("mpg", c("hp", "disp")), resid_of("wt", c("hp", "disp"))),
    tolerance = 1e-8
  )

  # the other columns do not matter, unlike with partial = TRUE
  expect_equal(
    cor_test(d[c("mpg", "wt", "hp")], "mpg", "wt", partial = TRUE)$r,
    rez$r,
    tolerance = 1e-8
  )
  expect_false(isTRUE(all.equal(cor_test(d, "mpg", "wt", partial = TRUE)$r, rez$r)))

  expect_error(cor_test(d, "mpg", "wt", partial = "foo"), regex = "not in the data")
  expect_error(cor_test(d, "mpg", "wt", partial = "mpg"), regex = "cannot contain")
})

test_that("partial accepts column names in correlation() (#311)", {
  d <- mtcars[c("mpg", "wt", "hp", "disp", "cyl")]

  # the adjustment variable is not correlated, and select2 works
  rez <- correlation(d, select = "mpg", select2 = c("wt", "disp"), partial = "hp")
  expect_identical(nrow(rez), 2L, label = "number of selected pairs")
  expect_false("hp" %in% c(rez$Parameter1, rez$Parameter2))
  expect_equal(
    rez$r[rez$Parameter2 == "wt"],
    cor_test(d, "mpg", "wt", partial = "hp")$r,
    tolerance = 1e-8
  )

  # without select, all other columns are correlated
  all_cols <- correlation(d, partial = "hp")
  expect_identical(nrow(all_cols), 6L, label = "number of eligible pairs")
  expect_false("hp" %in% c(all_cols$Parameter1, all_cols$Parameter2))
  expect_equal(
    all_cols$r[all_cols$Parameter1 == "wt" & all_cols$Parameter2 == "disp"],
    cor_test(d, "wt", "disp", partial = "hp")$r,
    tolerance = 1e-8
  )

  # grouped data
  grouped <- correlation(
    datawizard::data_group(mtcars, "am"),
    select = c("mpg", "wt"),
    partial = "hp"
  )
  expect_identical(nrow(grouped), 2L, label = "number of grouped results")

  expect_error(
    correlation(d, select = c("mpg", "wt"), partial = "mpg"),
    regex = "cannot be selected"
  )
  expect_error(correlation(d, partial = "foo"), regex = "not in the data")
})
