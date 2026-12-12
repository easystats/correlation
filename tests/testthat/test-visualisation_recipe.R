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
