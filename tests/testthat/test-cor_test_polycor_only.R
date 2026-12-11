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
