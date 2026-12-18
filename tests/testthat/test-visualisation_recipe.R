test_that("visualisation_recipe.easycormatrix show_text removes the labels (#275)", {
  x <- summary(correlation(mtcars[1:4]))
  has_text <- function(recipe) {
    any(vapply(recipe, function(layer) identical(layer$geom, "text"), NA))
  }

  expect_true(has_text(visualisation_recipe(x)))
  expect_false(has_text(visualisation_recipe(x, show_text = FALSE)))
  expect_false(has_text(visualisation_recipe(x, show_values = FALSE)))
})

test_that("visualisation_recipe.easycor_test show_text adds the text to the panel (#275)", {
  rez <- cor_test(mtcars, "mpg", "wt")
  layers <- visualisation_recipe(
    rez,
    show_text = "label",
    show_statistic = FALSE,
    show_ci = FALSE,
    stars = TRUE
  )
  geoms <- vapply(layers, function(layer) layer$geom, character(1))

  expect_true("label" %in% geoms)
  expect_identical(
    layers[[which(geoms == "label")]]$data$label,
    cor_text(rez, show_statistic = FALSE, show_ci = FALSE, stars = TRUE)
  )
})
