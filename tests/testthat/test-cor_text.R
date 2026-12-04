test_that("cor_text reports the statistic from a Kendall correlation test", {
  result <- cor_test(mtcars, "mpg", "wt", method = "kendall")

  text <- cor_text(result, show_ci = FALSE, show_sig = FALSE)
  expect_identical(
    text,
    paste0("tau = ", insight::format_value(result$tau), ", z = ", insight::format_value(result$z))
  )
})

test_that("cor_text reports the statistic for each pair in a Kendall correlation table", {
  result <- correlation(mtcars[1:3], method = "kendall")

  text <- cor_text(result, show_ci = FALSE, show_sig = FALSE)
  expect_identical(
    text,
    paste0("tau = ", insight::format_value(result$tau), ", z = ", insight::format_value(result$z))
  )
})
