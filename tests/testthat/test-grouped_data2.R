test_that("correlation with grouped data", {
  skip_if_not_or_load_if_installed("poorman")
  df <- subset(mtcars, select = c("am", "mpg", "wt")) %>% group_by(am)

  expect_error(
    correlation(
      subset(df, select = c("am", "mpg")),
      subset(df, select = c("wt"))
    ),
    regexp = "object"
  )

  corr_df <- correlation(
    subset(df, select = c("am", "mpg")),
    subset(df, select = c("am", "wt"))
  )

  expect_equal(corr_df$r, c(-0.7676554, -0.9089148), tolerance = 0.001)
})

test_that("correlation() reports different grouping of data and data2", {
  skip_if_not_or_load_if_installed("poorman")
  df1 <- subset(mtcars, select = c("am", "mpg")) %>% group_by(am)
  df2 <- subset(mtcars, select = c("vs", "wt")) %>% group_by(vs)
  expect_error(correlation(df1, df2), "same grouping characteristics")
})
