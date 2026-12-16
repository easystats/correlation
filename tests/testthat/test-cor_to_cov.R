test_that("cor_to_cov", {
  cor <- cor(iris[1:4])
  expect_error(cor_to_cov(cor), regexp = "variables needs")

  expect_error(cor_to_cov(as.matrix(rnorm(5))), regexp = "matrix should")

  expect_error(cor_to_cov(cor, sd = sapply(iris[1:3], sd)), regexp = "variance")
})
