test_that("cor_semipartial_distance follows the energy package", {
  skip_if_not_installed("energy")

  z <- c("hp", "disp")
  zz <- as.matrix(mtcars[z])
  out <- cor_semipartial_distance(mtcars, "mpg", "wt", z = z)

  r_xy <- unname(energy::bcdcor(mtcars$mpg, mtcars$wt))
  r_xz <- unname(energy::bcdcor(mtcars$mpg, zz))
  r_yz <- unname(energy::bcdcor(mtcars$wt, zz))
  expect_equal(out$r, (r_xy - r_xz * r_yz) / sqrt(1 - r_yz^2))

  # the partial coefficient of energy::pdcor() adjusts both variables
  expect_equal(
    out$r,
    unname(energy::pdcor(mtcars$mpg, mtcars$wt, zz) * sqrt(1 - r_xz^2)),
    tolerance = 1e-6
  )

  # default covariates are all other columns
  d <- mtcars[c("mpg", "wt", "hp", "disp")]
  expect_equal(cor_semipartial_distance(d, "mpg", "wt")$r, out$r)

  # not symmetric
  expect_false(isTRUE(all.equal(
    out$r,
    cor_semipartial_distance(mtcars, "wt", "mpg", z = z)$r
  )))

  expect_error(cor_semipartial_distance(mtcars[c("mpg", "wt")], "mpg", "wt"), "covariate")
})

test_that("cor_semipartial_distance uses numeric covariates only", {
  skip_if_not_installed("energy")

  zz <- as.matrix(iris[c("Petal.Length", "Petal.Width")])
  r_xy <- unname(energy::bcdcor(iris$Sepal.Length, iris$Sepal.Width))
  r_xz <- unname(energy::bcdcor(iris$Sepal.Length, zz))
  r_yz <- unname(energy::bcdcor(iris$Sepal.Width, zz))
  out <- cor_semipartial_distance(iris, "Sepal.Length", "Sepal.Width")
  expect_equal(out$r, (r_xy - r_xz * r_yz) / sqrt(1 - r_yz^2))

  expect_error(
    cor_semipartial_distance(iris, "Sepal.Length", "Sepal.Width", z = "Species"),
    "numeric"
  )
})
