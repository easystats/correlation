test_that("cor_table fills triangles, diagonal and descriptives", {
  x <- correlation(mtcars[1:4])
  out <- cor_table(x, stars = FALSE)
  expect_identical(names(out), c("Parameter", "mpg", "cyl", "disp", "hp"))
  expect_identical(out$Parameter, c("mpg", "cyl", "disp", "hp"))
  expect_identical(out$mpg[2], "-0.85")
  expect_identical(out$cyl[1], "-0.85")
  expect_identical(out$mpg[1], "")

  # stars
  expect_identical(cor_table(x)$mpg[2], "-0.85***")

  # separate content in the triangles and diagonal values
  out <- cor_table(x, upper = "p", diagonal = c(0.9, 0.8, 0.85, 0.95))
  expect_identical(out$cyl[1], "< .001")
  expect_identical(out$cyl[2], "0.80")
  expect_identical(out$hp[4], "0.95")
  expect_identical(cor_table(x, upper = "CI")$cyl[1], "[-0.93, -0.72]")

  # second correlation object in the upper triangle
  pc <- correlation(mtcars[1:4], partial = TRUE)
  out <- cor_table(x, pc, stars = FALSE)
  expect_identical(out$mpg[2], "-0.85")
  expect_identical(out$cyl[1], "-0.28")

  # descriptives
  out <- cor_table(x, descriptives = TRUE)
  expect_equal(out$M, colMeans(mtcars[1:4]), ignore_attr = TRUE)
  expect_equal(out$SD, sapply(mtcars[1:4], sd), ignore_attr = TRUE)

  expect_error(cor_table(x, diagonal = 1), "one value per variable")
  expect_error(cor_table(mtcars), "correlation")
})
