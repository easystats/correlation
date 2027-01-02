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

test_that("visualisation_recipe.cor_test draws side densities", {
  skip_if_not_installed("see")
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("ggside")

  rez <- cor_test(iris, "Sepal.Length", "Sepal.Width")
  p <- plot(visualisation_recipe(rez))
  geoms <- vapply(p$layers, function(l) class(l$geom)[1], character(1))
  expect_true(all(c("GeomXsidedensity", "GeomYsidedensity") %in% geoms))

  # The x side density shows Sepal.Length, the y side density Sepal.Width
  xside <- ggplot2::layer_data(p, which(geoms == "GeomXsidedensity"))
  yside <- ggplot2::layer_data(p, which(geoms == "GeomYsidedensity"))
  expect_identical(range(xside$x), range(iris$Sepal.Length))
  expect_identical(range(yside$y), range(iris$Sepal.Width))
  expect_true("density" %in% names(xside))
  expect_true("density" %in% names(yside))
  expect_no_error(ggplot2::ggplot_build(p))
})
