test_that("cor_to_p() adjusts p-values (#186)", {
  r <- c(0.1, 0.3, 0.5)
  raw <- cor_to_p(r, n = 30)
  expect_identical(cor_to_p(r, n = 30, p_adjust = "none"), raw)
  adj <- cor_to_p(r, n = 30, p_adjust = "bonferroni")
  expect_equal(adj$p, pmin(1, raw$p * 3))
  expect_equal(adj$statistic, raw$statistic)

  # matrix: each pair is adjusted once, and the result stays symmetric
  m <- stats::cor(iris[1:4])
  raw_m <- cor_to_p(m, n = 150)$p
  adj_m <- cor_to_p(m, n = 150, p_adjust = "holm")$p
  expect_identical(dim(adj_m), dim(raw_m))
  expect_true(isSymmetric(adj_m))
  expect_equal(
    adj_m[lower.tri(adj_m)],
    stats::p.adjust(raw_m[lower.tri(raw_m)], method = "holm")
  )
  expect_equal(diag(adj_m), diag(raw_m))

  expect_error(cor_to_p(r, n = 30, p_adjust = "foo"), regex = "arg")
})

test_that("cor_to_p() adjusts all entries of a square cross-correlation matrix (#186)", {
  m <- stats::cor(mtcars[1:3], mtcars[4:6])
  t_stat <- m * sqrt(30 / (1 - m^2))
  raw <- 2 * stats::pt(-abs(t_stat), 30)
  adj <- cor_to_p(m, n = 32, p_adjust = "holm")$p
  expect_identical(dim(adj), dim(m))
  expect_equal(as.vector(adj), stats::p.adjust(as.vector(raw), method = "holm"))
})
