# select specific variables for correlation -----------------------------

test_that("selecting specific variables works", {
  skip_if_not_or_load_if_installed("poorman")
  set.seed(123)
  df1 <- mtcars %>%
    correlation(
      select = c("cyl", "wt"),
      select2 = "hp"
    )

  set.seed(123)
  df2 <- mtcars %>%
    group_by(am) %>%
    correlation(
      select = c("cyl", "wt"),
      select2 = "hp"
    )

  set.seed(123)
  df3 <- mtcars %>%
    correlation(select = "wt", select2 = "hp")

  set.seed(123)
  df4 <- mtcars %>%
    correlation(select = c("wt", "hp"))

  expect_snapshot(list(df1, df2, df3, df4))

  expect_equal(df3$r, df4$r, tolerance = 0.001)
  expect_equal(df3$t, df4$t, tolerance = 0.001)
})

test_that("select and select2 accept select helpers (#232)", {
  ref <- correlation(iris, select = c("Sepal.Length", "Sepal.Width"))
  expect_identical(correlation(iris, select = starts_with("Sepal")), ref)
  expect_identical(correlation(iris, select = 1:2), ref)
  expect_identical(correlation(iris, select = ~ Sepal.Length + Sepal.Width), ref)

  vars <- c("Sepal.Length", "Sepal.Width")
  expect_identical(correlation(iris, select = vars), ref)

  ref2 <- correlation(
    iris,
    select = "Sepal.Length",
    select2 = c("Petal.Length", "Petal.Width")
  )
  expect_identical(
    correlation(
      iris,
      select = starts_with("Sepal.L"),
      select2 = starts_with("Petal")
    ),
    ref2
  )
})
