test_that("polychoric and tetrachoric estimates do not use psych", {
  skip_if_not_installed("polycor")

  for (f in c(".cor_test_polychoric", ".cor_test_tetrachoric")) {
    code <- paste(deparse(get(f, envir = asNamespace("correlation"))), collapse = " ")
    expect_false(grepl("psych", code, fixed = TRUE))
  }

  # polychoric
  set.seed(1)
  z <- rnorm(200)
  d <- data.frame(
    a = ordered(cut(z + rnorm(200), c(-Inf, -1, 0, 1, Inf), labels = FALSE)),
    b = ordered(cut(z + rnorm(200), c(-Inf, -0.5, 0.7, Inf), labels = FALSE))
  )
  out <- cor_test(d, "a", "b", method = "polychoric")
  expect_equal(out$rho, polycor::polychor(d$a, d$b), tolerance = 1e-6)

  # tetrachoric, with an empty cell that receives 0.5
  x <- c(rep(0, 50), rep(1, 50))
  y <- x
  y[1:3] <- 1
  out <- cor_test(data.frame(x, y), "x", "y", method = "tetrachoric")
  tab <- unclass(table(x, y))
  tab[tab == 0] <- 0.5
  expect_equal(out$rho, polycor::polychor(tab), tolerance = 1e-6)
  skip_if_not_installed("psych")
  expect_equal(
    out$rho,
    suppressMessages(psych::tetrachoric(data.frame(x, y)))$rho[2, 1],
    tolerance = 1e-3
  )
})

test_that("unused factor levels do not enter the table", {
  skip_if_not_installed("polycor")
  set.seed(1)
  z <- rnorm(100)
  a <- z + rnorm(100) > 0.3
  b <- z + rnorm(100) > 0
  d <- data.frame(a = factor(a, levels = c("FALSE", "TRUE", "maybe")), b = as.numeric(b))
  d0 <- data.frame(a = factor(a), b = as.numeric(b))

  out <- cor_test(d, "a", "b", method = "tetrachoric")
  expect_equal(out$rho, polycor::polychor(table(a, b)), tolerance = 1e-6)
  ref <- cor_test(d0, "a", "b", method = "tetrachoric")
  expect_equal(c(out$CI_low, out$CI_high, out$p), c(ref$CI_low, ref$CI_high, ref$p))

  # unused level between two used ones
  x <- cut(z + rnorm(100), c(-Inf, 0, 1, Inf), labels = c("lo", "mid", "hi"))
  y <- cut(z + rnorm(100), c(-Inf, 0, 1, Inf), labels = c("lo", "mid", "hi"))
  d <- data.frame(x = factor(x, levels = c("lo", "none", "mid", "hi")), y = y)
  out <- cor_test(d, "x", "y", method = "polychoric")
  expect_equal(out$rho, polycor::polychor(table(x, y)), tolerance = 1e-6)
  expect_equal(out$p, stats::cor.test(as.numeric(x), as.numeric(y))$p.value)
})
