test_that("cor_text() adds the number of observations with show_n (#275)", {
  rez <- cor_test(mtcars, "mpg", "wt")
  expect_false(grepl("n = ", cor_text(rez), fixed = TRUE))
  expect_match(cor_text(rez, show_n = TRUE), ", n = 32$")
  expect_identical(
    cor_text(rez, show_n = TRUE),
    paste0(cor_text(rez), ", n = 32")
  )

  # one text per pair for a correlation table
  tab <- correlation(mtcars[1:3])
  expect_length(cor_text(tab, show_n = TRUE), 3L)
  expect_true(all(grepl(", n = 32$", cor_text(tab, show_n = TRUE))))
})

test_that("show_n reaches the plot subtitle (#275)", {
  skip_if_not_installed("see")
  rez <- cor_test(mtcars, "mpg", "wt")
  layers <- visualisation_recipe(rez, show_n = TRUE)
  subtitle <- layers[[length(layers)]]$subtitle
  expect_match(subtitle, "n = 32", fixed = TRUE)
})
