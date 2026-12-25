test_that("compare_correlations() matches psych::r.test() (#264)", {
  skip_if_not_or_load_if_installed("psych")
  rez <- compare_correlations(
    mtcars,
    select = c("mpg", "hp", "drat"),
    group = "am",
    p_adjust = "none"
  )
  expect_identical(nrow(rez), 3L)
  expect_identical(unique(rez$Group), "0 - 1")

  for (i in seq_len(nrow(rez))) {
    ref <- psych::r.test(n = rez$n1[i], r12 = rez$r1[i], r34 = rez$r2[i], n2 = rez$n2[i])
    # psych reports the absolute value of z
    expect_equal(abs(rez$z[i]), abs(ref$z), tolerance = 1e-8)
    expect_equal(rez$p[i], ref$p, tolerance = 1e-8)
  }

  # correlations in each group
  m0 <- mtcars[mtcars$am == 0, ]
  expect_equal(rez$r1[1], stats::cor(m0$mpg, m0$hp), tolerance = 1e-8)
  expect_equal(rez$diff, rez$r1 - rez$r2)
  expect_equal(rez$q, atanh(rez$r1) - atanh(rez$r2))
  expect_true(all(rez$CI_low < rez$q & rez$q < rez$CI_high))
})

test_that("compare_correlations() takes grouped data and adjusts p-values (#264)", {
  grouped <- compare_correlations(
    datawizard::data_group(mtcars, "am"),
    select = c("mpg", "hp", "drat")
  )
  raw <- compare_correlations(
    mtcars,
    select = c("mpg", "hp", "drat"),
    group = "am",
    p_adjust = "none"
  )
  expect_equal(grouped$p, stats::p.adjust(raw$p, method = "holm"))
  expect_equal(grouped$z, raw$z)

  # all pairs of three groups, and Spearman
  three <- compare_correlations(
    iris,
    select = c("Sepal.Length", "Sepal.Width"),
    group = "Species",
    method = "spearman"
  )
  expect_identical(nrow(three), 3L)
  expect_true(all(c("rho1", "rho2") %in% names(three)))
  expect_identical(
    three$Group,
    c("setosa - versicolor", "setosa - virginica", "versicolor - virginica")
  )
  expect_equal(
    three$z[1],
    (atanh(three$rho1[1]) - atanh(three$rho2[1])) /
      sqrt(1.06 / (three$n1[1] - 3) + 1.06 / (three$n2[1] - 3)),
    tolerance = 1e-8
  )
})

test_that("compare_correlations() checks its input (#264)", {
  expect_error(compare_correlations(mtcars, select = c("mpg", "hp")), regex = "group")
  expect_error(
    compare_correlations(mtcars, select = c("mpg", "am"), group = "am"),
    regex = "other than"
  )
  expect_error(
    compare_correlations(mtcars, select = "mpg", group = "am"),
    regex = "Two or more"
  )
  expect_error(
    compare_correlations(mtcars, select = c("mpg", "hp"), group = "vs", method = "kendall"),
    regex = "arg"
  )
})

test_that("compare_correlations() gives no test for groups with n <= 3 (#264)", {
  d <- data.frame(
    g = rep(c("a", "b", "c"), c(20, 20, 3)),
    x = c(mtcars$mpg[1:20], mtcars$mpg[11:30], 1, 2, 4),
    y = c(mtcars$wt[1:20], mtcars$wt[11:30], 2, 1, 5)
  )
  rez <- compare_correlations(d, select = c("x", "y"), group = "g")
  small <- rez$Group != "a - b"
  for (i in c("z", "p", "CI_low", "CI_high")) {
    expect_true(all(is.na(rez[[i]][small])))
  }
  # Holm over the one remaining test leaves the p-value unchanged
  za <- atanh(stats::cor(d$x[1:20], d$y[1:20]))
  zb <- atanh(stats::cor(d$x[21:40], d$y[21:40]))
  expect_equal(rez$p[!small], 2 * stats::pnorm(-abs(za - zb) / sqrt(2 / 17)))
})
