test_that("comparison with other packages", {
  skip_if_not_or_load_if_installed("ppcor")
  skip_if_not_or_load_if_installed("Hmisc")
  skip_if_not_or_load_if_installed("lme4")
  skip_if_not_or_load_if_installed("BayesFactor")

  set.seed(333)

  # Pearson
  out <- correlation(iris, include_factors = FALSE)
  rez <- as.data.frame(summary(out, redundant = TRUE))

  r <- as.matrix(rez[2:5])
  expect_equal(mean(r - cor(iris[1:4])), 0, tolerance = 0.0001)

  hmisc <- Hmisc::rcorr(as.matrix(iris[1:4]), type = c("pearson"))
  expect_equal(mean(r - hmisc$r), 0, tolerance = 0.0001)

  p <- as.matrix(attributes(rez)$p[2:5])
  expect_equal(mean(p - hmisc$P, na.rm = TRUE), 0, tolerance = 0.0001)

  # Spearman
  out <- correlation(iris, include_factors = FALSE, method = "spearman")
  rez <- as.data.frame(summary(out, redundant = TRUE))

  r <- as.matrix(rez[2:5])
  expect_equal(
    mean(r - cor(iris[1:4], method = "spearman")),
    0,
    tolerance = 0.0001
  )

  hmisc <- Hmisc::rcorr(as.matrix(iris[1:4]), type = c("spearman"))
  expect_equal(mean(r - hmisc$r), 0, tolerance = 0.0001)

  p <- as.matrix(attributes(rez)$p[2:5])
  expect_equal(mean(p - hmisc$P, na.rm = TRUE), 0, tolerance = 0.0001)

  # Kendall
  out <- correlation(iris, include_factors = FALSE, method = "kendall")
  rez <- as.data.frame(summary(out, redundant = TRUE))

  r <- as.matrix(rez[2:5])
  expect_equal(
    mean(r - cor(iris[1:4], method = "kendall")),
    0,
    tolerance = 0.0001
  )

  # Biweight
  out <- correlation(iris, include_factors = FALSE, method = "biweight")
  rez <- as.data.frame(summary(out, redundant = TRUE))
  r <- as.matrix(rez[2:5])
  expect_equal(mean(r - cor(iris[1:4])), 0, tolerance = 0.01)

  # X and Y
  out <- correlation(iris[1:2], iris[3:4])
  rez <- as.data.frame(summary(out, redundant = TRUE))
  r <- as.matrix(rez[2:3])
  expect_equal(mean(r - cor(iris[1:2], iris[3:4])), 0, tolerance = 0.0001)

  # Partial
  out <- correlation(
    mtcars,
    include_factors = FALSE,
    partial = TRUE,
    p_adjust = "none"
  )
  rez <- as.data.frame(summary(out, redundant = TRUE))

  r <- as.matrix(rez[2:ncol(rez)])
  ppcor <- ppcor::pcor(mtcars)
  expect_equal(max(r - as.matrix(ppcor$estimate)), 0, tolerance = 0.0001)

  p <- as.matrix(attributes(rez)$p[2:ncol(rez)])
  expect_true(mean(abs(p - as.matrix(ppcor$p.value))) < 0.05)

  # Bayesian
  out <- correlation(iris, include_factors = FALSE, bayesian = TRUE)
  rez <- as.data.frame(summary(out, redundant = TRUE))

  r <- as.matrix(rez[2:5])
  expect_equal(mean(r - cor(iris[1:4])), 0, tolerance = 0.01)

  hmisc <- Hmisc::rcorr(as.matrix(iris[1:4]), type = c("pearson"))
  expect_equal(mean(r - hmisc$r), 0, tolerance = 0.01)

  pd <- as.matrix(attributes(rez)$pd[2:5])
  p <- bayestestR::pd_to_p(pd)
  expect_equal(mean(p - hmisc$P, na.rm = TRUE), 0, tolerance = 0.01)

  # Bayesian - Partial
  out <- correlation(
    iris,
    include_factors = FALSE,
    bayesian = TRUE,
    partial = TRUE
  )
  rez <- as.data.frame(summary(out, redundant = TRUE))

  r <- as.matrix(rez[2:5])
  ppcor <- ppcor::pcor(iris[1:4])
  expect_equal(max(r - as.matrix(ppcor$estimate)), 0, tolerance = 0.02)

  pd <- as.matrix(attributes(rez)$pd[2:ncol(rez)])
  p <- bayestestR::pd_to_p(pd)
  expect_equal(mean(abs(p - as.matrix(ppcor$p.value))), 0, tolerance = 0.001)

  skip_if_not_or_load_if_installed("rstanarm")

  # Bayesian (Full) - Partial
  out <- correlation(
    iris,
    include_factors = FALSE,
    bayesian = TRUE,
    partial = TRUE,
    partial_bayesian = TRUE
  )
  rez <- as.data.frame(summary(out, redundant = TRUE))

  r <- as.matrix(rez[2:5])
  ppcor <- ppcor::pcor(iris[1:4])
  expect_equal(max(r - as.matrix(ppcor$estimate)), 0, tolerance = 0.02)
})


# Size
test_that("format checks", {
  skip_if_not_or_load_if_installed("psych")

  out <- correlation(iris, include_factors = TRUE)
  expect_identical(
    c(
      nrow(summary(out, redundant = TRUE)),
      ncol(summary(out, redundant = TRUE))
    ),
    c(7L, 8L)
  )
  expect_identical(c(nrow(summary(out)), ncol(summary(out))), c(6L, 7L))

  out <- correlation(iris, method = "auto", include_factors = TRUE)
  expect_identical(
    c(
      nrow(summary(out, redundant = TRUE)),
      ncol(summary(out, redundant = TRUE))
    ),
    c(7L, 8L)
  )
  expect_identical(c(nrow(summary(out)), ncol(summary(out))), c(6L, 7L))

  # two dummy-coded levels give the phi coefficient (Pearson)
  expect_setequal(
    out$Method,
    c("Pearson correlation", "Point-biserial correlation")
  )

  # X and Y
  out <- correlation(iris[1:2], iris[3:4])
  expect_identical(c(nrow(out), ncol(out)), c(4L, 11L))
  expect_identical(
    c(
      nrow(summary(out, redundant = TRUE)),
      ncol(summary(out, redundant = TRUE))
    ),
    c(2L, 3L)
  )
  expect_identical(c(nrow(summary(out)), ncol(summary(out))), c(2L, 3L))

  # Grouped
  skip_if_not_or_load_if_installed("poorman")
  library(poorman) # loading the library is necessary to use the pipe operator

  out <- iris %>%
    group_by(Species) %>%
    correlation(include_factors = TRUE)
  expect_identical(c(nrow(out), ncol(out)), c(18L, 12L))
  expect_identical(
    c(
      nrow(summary(out, redundant = TRUE)),
      ncol(summary(out, redundant = TRUE))
    ),
    c(12L, 6L)
  )
  expect_identical(c(nrow(summary(out)), ncol(summary(out))), c(9L, 5L))

  # pipe and select
  out <- iris %>%
    correlation(
      select = "Petal.Width",
      select2 = c("Sepal.Length", "Sepal.Width")
    )
  expect_identical(c(nrow(out), ncol(out)), c(2L, 11L))
  expect_identical(
    c(
      nrow(summary(out, redundant = TRUE)),
      ncol(summary(out, redundant = TRUE))
    ),
    c(1L, 3L)
  )
  expect_identical(c(nrow(summary(out)), ncol(summary(out))), c(1L, 3L))
  expect_equal(out[["r"]], c(0.8179, -0.3661), tolerance = 1e-2)
  expect_identical(out$Parameter1, c("Petal.Width", "Petal.Width"))
  expect_identical(out$Parameter2, c("Sepal.Length", "Sepal.Width"))

  # Bayesian full partial: the rstanarm fits are slow, and the sampler can
  # warn about divergent transitions; only the shape of the output is checked
  skip_on_cran()
  skip_if_not_or_load_if_installed("BayesFactor")
  skip_if_not_or_load_if_installed("lme4")
  skip_if_not_or_load_if_installed("rstanarm")

  set.seed(123)
  out <- suppressWarnings(correlation(
    iris,
    include_factors = TRUE,
    multilevel = TRUE,
    bayesian = TRUE,
    partial = TRUE,
    partial_bayesian = TRUE
  ))
  expect_identical(c(nrow(out), ncol(out)), c(6L, 14L))
  expect_identical(
    c(
      nrow(summary(out, redundant = TRUE)),
      ncol(summary(out, redundant = TRUE))
    ),
    c(4L, 5L)
  )
  expect_identical(c(nrow(summary(out)), ncol(summary(out))), c(3L, 4L))
})


test_that("specific types", {
  skip_on_cran()
  skip_if_not_or_load_if_installed("psych")

  data <- data.frame(
    x = as.ordered(sample(1:5, 20, TRUE)),
    y = as.ordered(sample(letters[1:5], 20, TRUE))
  )

  expect_warning(
    correlation(data, method = "polychoric"),
    regex = "It seems like"
  )
})

test_that("method = 'auto' uses Spearman for ordered factors (#260)", {
  set.seed(260)
  n <- 100
  z <- rnorm(n)
  d <- data.frame(
    x = z + rnorm(n),
    o1 = cut(z + rnorm(n), 4, labels = paste0("L", 1:4), ordered_result = TRUE),
    o2 = cut(z + rnorm(n), 3, labels = paste0("L", 1:3), ordered_result = TRUE),
    b = factor(z + rnorm(n) > 0, ordered = TRUE),
    u = factor(sample(c("p", "q", "r"), n, TRUE))
  )
  spearman <- function(a, b) {
    stats::cor(as.numeric(a), as.numeric(b), method = "spearman")
  }

  out <- cor_test(d, "o1", "o2", method = "auto")
  expect_identical(out$Method, "Spearman")
  expect_equal(out$rho, spearman(d$o1, d$o2), tolerance = 1e-10)

  out <- cor_test(d, "x", "o1", method = "auto")
  expect_identical(out$Method, "Spearman")
  expect_equal(out$rho, spearman(d$x, d$o1), tolerance = 1e-10)

  out <- correlation(
    d[c("x", "o1", "o2")],
    method = "auto",
    include_factors = TRUE
  )
  expect_identical(out$Parameter1, c("x", "x", "o1"))
  expect_identical(out$Parameter2, c("o1", "o2", "o2"))
  expect_identical(out$Method, rep("Spearman correlation", 3))
  expect_equal(
    out$rho,
    c(spearman(d$x, d$o1), spearman(d$x, d$o2), spearman(d$o1, d$o2)),
    tolerance = 1e-10
  )

  # Pearson and Spearman rows in one table
  out <- correlation(
    d[c("x", "u", "o1")],
    method = "auto",
    include_factors = TRUE
  )
  expect_identical(
    out$Method[out$Parameter1 == "x"],
    paste(c(rep("Point-biserial", 3), "Spearman"), "correlation")
  )
  expect_equal(
    out$r[out$Parameter1 == "x" & out$Parameter2 == "o1"],
    spearman(d$x, d$o1),
    tolerance = 1e-10
  )
  expect_true(all(c("t", "S") %in% names(out)))

  # two-level ordered factors become ranks and `correlation()` dummy-codes
  # unordered factors, as before; `cor_test()` cannot correlate the latter
  expect_identical(
    cor_test(d, "x", "b", method = "auto")$Method,
    "Point-biserial"
  )
  expect_error(
    cor_test(d, "x", "u", method = "auto"),
    "unordered factor"
  )
  out <- correlation(
    d[c("x", "b", "u")],
    method = "auto",
    include_factors = TRUE
  )
  expect_identical(
    unique(c(out$Parameter1, out$Parameter2)),
    c("x", "b", "u.p", "u.q", "u.r")
  )

  # partial correlations are handled as before: the ordered factors become
  # ranks
  expect_identical(
    cor_test(d, "x", "o1", method = "auto", partial = TRUE)$Method,
    "Pearson"
  )
  out <- correlation(
    d[c("x", "o1", "o2")],
    method = "auto",
    include_factors = TRUE,
    partial = TRUE
  )
  expect_identical(out$Parameter1, c("x", "x", "o1"))
  expect_false(any(grepl("Spearman", out$Method, fixed = TRUE)))

  # an ordered factor with an unordered factor of three or more levels is an
  # error
  expect_error(
    cor_test(d, "o1", "u", method = "auto"),
    "unordered factor"
  )

  # a two-level factor or a logical with an ordered factor gives Spearman, as
  # the dummy column does in `correlation()`
  d$f <- factor(ifelse(d$b == levels(d$b)[1], "m", "n"))
  d$l <- d$f == "n"
  expect_identical(cor_test(d, "o1", "f", method = "auto")$Method, "Spearman")
  expect_identical(cor_test(d, "o1", "l", method = "auto")$Method, "Spearman")
  out <- correlation(d[c("o1", "f")], method = "auto", include_factors = TRUE)
  expect_equal(
    out$r[out$Parameter1 == "o1" & out$Parameter2 == "f.n"],
    cor_test(d, "o1", "f", method = "auto")$rho,
    tolerance = 1e-10
  )

  # Bayesian correlations are handled as before
  skip_if_not_or_load_if_installed("BayesFactor")
  skip_if_not_or_load_if_installed("rstanarm")

  for (args in list(list(bayesian = TRUE), list(partial_bayesian = TRUE))) {
    out <- suppressWarnings(do.call(
      correlation,
      c(
        list(d[c("x", "o1")], method = "auto", include_factors = TRUE),
        args
      )
    ))
    expect_identical(
      unique(c(out$Parameter1, out$Parameter2)),
      c("x", "o1")
    )
    expect_false(any(grepl("Spearman", out$Method, fixed = TRUE)))
  }
})

test_that("method = 'auto' uses Pearson for two binary variables", {
  set.seed(390)
  d <- data.frame(b1 = rbinom(50, 1, 0.5), b2 = rbinom(50, 1, 0.5))
  out <- cor_test(d, "b1", "b2", method = "auto")
  expect_identical(out$Method, "Pearson")
  expect_equal(out$r, stats::cor(d$b1, d$b2), tolerance = 1e-10)
})

test_that("data2 and select2 keep dummy-coded factors (#277)", {
  set.seed(277)
  lv <- c("TT", "BT", "BB")
  d <- data.frame(
    age = rnorm(60),
    weight = rnorm(60),
    clinical = factor(sample(lv, 60, TRUE), levels = lv),
    histo = factor(sample(lv, 60, TRUE), levels = lv)
  )
  dummies <- function(v) paste0(v, ".", lv)

  # numeric variable against two factors
  out <- correlation(
    d["age"],
    d[c("clinical", "histo")],
    include_factors = TRUE
  )
  expect_identical(out$Parameter1, rep("age", 6))
  expect_identical(out$Parameter2, c(dummies("clinical"), dummies("histo")))
  expect_equal(
    out$r[1],
    stats::cor(d$age, as.numeric(d$clinical == "TT")),
    tolerance = 1e-10
  )

  # factor against factor: only pairs across the two sets
  out <- correlation(d["clinical"], d["histo"], include_factors = TRUE)
  expect_identical(out$Parameter1, rep(dummies("clinical"), each = 3))
  expect_identical(out$Parameter2, rep(dummies("histo"), 3))

  # the same with select and select2
  out2 <- correlation(
    d,
    select = "clinical",
    select2 = "histo",
    include_factors = TRUE
  )
  expect_identical(nrow(out2), 9L)
  expect_identical(out2$Parameter1, out$Parameter1)
  expect_identical(out2$Parameter2, out$Parameter2)

  # numeric second sets are unchanged
  out <- correlation(
    d[c("age", "clinical")],
    d["weight"],
    include_factors = TRUE
  )
  expect_identical(out$Parameter1, c("age", dummies("clinical")))
  expect_identical(out$Parameter2, rep("weight", 4))
})

test_that("data and data2 can share column names", {
  set.seed(277)
  lv <- c("TT", "BT", "BB")
  d1 <- data.frame(x = rnorm(30), z = rnorm(30))
  d2 <- data.frame(x = rnorm(30), w = rnorm(30))

  # the second `x` is renamed to `x.1`, and all four cross pairs are kept
  out <- correlation(d1, d2)
  expect_identical(out$Parameter1, c("x", "x", "z", "z"))
  expect_identical(out$Parameter2, c("x.1", "w", "x.1", "w"))
  expect_equal(out$r[1], stats::cor(d1$x, d2$x), tolerance = 1e-10)

  # the same for dummy-coded factors
  f1 <- data.frame(x = factor(sample(lv, 30, TRUE), levels = lv))
  f2 <- data.frame(x = factor(sample(lv, 30, TRUE), levels = lv))
  out <- correlation(f1, f2, include_factors = TRUE)
  expect_identical(out$Parameter1, rep(paste0("x.", lv), each = 3))
  expect_identical(out$Parameter2, rep(paste0("x.1.", lv), 3))
})

test_that("polychoric correlation() matches polycor for numeric and ordered variables", {
  skip_if_not_or_load_if_installed("psych")
  skip_if_not_or_load_if_installed("polycor")

  # one numeric and one ordered variable (#261)
  set.seed(2024)
  d2 <- data.frame(
    o = factor(sample(LETTERS[1:4], 100, TRUE), ordered = TRUE),
    x = rnorm(100)
  )
  out <- suppressWarnings(correlation(d2, method = "polychoric"))
  expect_identical(out$Method, "Polyserial correlation")
  expect_equal(out$rho, polycor::polyserial(d2$x, d2$o), tolerance = 1e-6)

  # with more variables, the coefficients are not partial correlations
  set.seed(3)
  n <- 200
  z <- rnorm(n)
  d3 <- data.frame(
    x = z + rnorm(n),
    o1 = cut(z + rnorm(n), 4, ordered_result = TRUE),
    o2 = cut(z + rnorm(n), 3, ordered_result = TRUE)
  )
  out <- correlation(d3, method = "polychoric")
  expect_identical(out$Parameter1, c("x", "x", "o1"))
  expect_identical(out$Parameter2, c("o1", "o2", "o2"))
  expect_equal(
    out$rho,
    c(
      polycor::polyserial(d3$x, d3$o1),
      polycor::polyserial(d3$x, d3$o2),
      polycor::polychor(d3$o1, d3$o2)
    ),
    tolerance = 1e-3
  )
})

test_that("correlation doesn't fail when BFs are NA", {
  skip_if_not_or_load_if_installed("ggplot2")
  skip_if_not_or_load_if_installed("BayesFactor")

  df <- ggplot2::msleep

  set.seed(123)
  df_corr <- correlation(subset(df, vore == "carni"), bayesian = TRUE)
  expect_identical(nrow(df_corr), 15L)
})

test_that("as.data.frame for correlation output", {
  skip_on_cran()
  skip_if_not_or_load_if_installed("ggplot2")

  set.seed(123)
  expect_snapshot(as.data.frame(correlation(ggplot2::msleep)))
})

test_that("correlation output with zap_small", {
  set.seed(123)
  d <- data.frame(
    x = rnorm(10000),
    y = rnorm(10000),
    z = rnorm(10000)
  )
  r <- correlation::correlation(d)

  expect_snapshot(summary(r), variant = "windows")
  expect_snapshot(summary(r, zap_small = FALSE), variant = "windows")
})


test_that("missing values", {
  data <- mtcars

  data[1, 1] <- NA

  r_pairwise <- stats::cor(data[, 1:5], use = "pairwise")
  r_complete <- stats::cor(data[, 1:5], use = "complete")

  corr_pairwise <- correlation(data[, 1:5])
  corr_complete <- correlation(data[, 1:5], missing = "keep_complete")

  expect_equal(as.matrix(corr_pairwise), r_pairwise)
  expect_equal(as.matrix(corr_complete), r_complete)

  r_pairwise <- stats::cor(data[, 1:2], data[, 3:5], use = "pairwise")
  r_complete <- stats::cor(data[, 1:2], data[, 3:5], use = "complete")

  corr_pairwise <- correlation(data[, 1:2], data[, 3:5])
  corr_complete <- correlation(
    data[, 1:2],
    data[, 3:5],
    missing = "keep_complete"
  )

  expect_equal(as.matrix(corr_pairwise), r_pairwise)
  expect_equal(as.matrix(corr_complete), r_complete)
})


test_that("biserial correlations accept a dichotomous factor", {
  d <- mtcars[c("am", "hp")]
  d$am <- as.factor(d$am)

  for (m in c("biserial", "pointbiserial")) {
    out <- suppressWarnings(correlation(d, method = m))
    ref <- cor_test(d, "am", "hp", method = m)
    expect_identical(nrow(out), 1L)
    expect_identical(c(out$Parameter1, out$Parameter2), c("am", "hp"))
    expect_equal(out$rho, ref$rho, tolerance = 1e-10)
  }
})


test_that("biserial correlations with data2 skip the pairs within data (#372)", {
  set.seed(42)
  n <- 30
  d1 <- data.frame(var1 = rnorm(n), var2 = rnorm(n), var3 = rnorm(n))
  d2 <- data.frame(binary = sample(0:1, n, replace = TRUE))
  d2_factor <- data.frame(binary = factor(d2$binary))

  for (m in c("biserial", "pointbiserial")) {
    ref <- sapply(names(d1), function(v) {
      cor_test(cbind(d1, d2), v, "binary", method = m)$rho
    })

    out <- correlation(d1, d2, method = m)
    expect_identical(out$Parameter1, names(d1))
    expect_identical(out$Parameter2, rep("binary", 3))
    expect_equal(out$rho, unname(ref), tolerance = 1e-10)

    out <- correlation(d1, d2_factor, method = m, include_factors = TRUE)
    expect_identical(out$Parameter1, names(d1))
    expect_identical(out$Parameter2, rep("binary", 3))
    expect_equal(out$rho, unname(ref), tolerance = 1e-10)
  }
})


test_that("polychoric correlations with data2 skip the pairs within data", {
  skip_if_not_or_load_if_installed("psych")
  skip_if_not_or_load_if_installed("polycor")
  set.seed(42)
  n <- 60
  d1 <- data.frame(a = rnorm(n), b = rnorm(n))
  d2 <- data.frame(r = ordered(sample.int(3, n, TRUE)))

  # the continuous pair within `data` is not computed
  out <- suppressWarnings(correlation(d1, d2, method = "polychoric"))
  expect_identical(out$Parameter1, c("a", "b"))
  expect_identical(out$Parameter2, c("r", "r"))
  ref <- suppressWarnings(cor_test(cbind(d1, d2), "a", "r", method = "polychoric"))
  expect_equal(out$rho[1], ref$rho, tolerance = 1e-10)

  # factors in `data2` are kept, as they are in `data`
  o1 <- data.frame(p = sample.int(3, n, TRUE), q = sample.int(4, n, TRUE))
  o2 <- data.frame(r = sample.int(3, n, TRUE), s = factor(sample.int(3, n, TRUE)))
  out <- suppressWarnings(correlation(o1, o2, method = "polychoric"))
  expect_identical(out$Parameter1, c("p", "p", "q", "q"))
  expect_identical(out$Parameter2, c("r", "s", "r", "s"))
  all_pairs <- suppressWarnings(correlation(cbind(o1, o2), method = "polychoric"))
  keep <- all_pairs$Parameter1 %in% names(o1) & all_pairs$Parameter2 %in% names(o2)
  expect_equal(out$rho, all_pairs$rho[keep], tolerance = 1e-10)
})


test_that("grouped data2 binds groups whose methods name the coefficient differently", {
  d <- iris
  d$g <- rep(c("numeric", "binary"), each = 75)
  d$y <- c(iris$Petal.Length[1:75], rep_len(0:1, 75))
  out <- correlation(
    datawizard::data_group(d, "g"),
    select = c("Sepal.Length", "Sepal.Width"),
    select2 = "y",
    method = "auto"
  )
  expect_identical(nrow(out), 4L)
  expect_identical(
    out$Method,
    rep(c("Point-biserial correlation", "Pearson correlation"), each = 2)
  )
  binary <- d[d$g == "binary", ]
  expect_equal(
    out$r[1],
    cor_test(binary, "Sepal.Length", "y", method = "auto")$rho,
    tolerance = 1e-10
  )
})


test_that("data2 with no pair left after cleaning gives an empty table", {
  set.seed(42)
  d1 <- data.frame(a = rnorm(30), b = rnorm(30))
  d2 <- data.frame(f = factor(sample.int(3, 30, TRUE)))
  out <- correlation(d1, d2)
  expect_identical(nrow(out), 0L)
  expect_true(all(c("Parameter1", "Parameter2", "r", "p") %in% names(out)))
})


test_that("biserial correlations keep the multilevel grouping factor", {
  skip_if_not_or_load_if_installed("lme4")
  # equal 0s and 1s in each group, so the multilevel adjustment keeps `am`
  # dichotomous
  cyl <- factor(rep(1:6, each = 20))
  am <- rep(0:1, 60)
  d <- data.frame(am = am, hp = sin(1:120) + as.numeric(cyl) + am, cyl = cyl)

  for (m in c("biserial", "pointbiserial")) {
    with_factors <- suppressMessages(suppressWarnings(correlation(
      d,
      method = m,
      multilevel = TRUE,
      partial = TRUE,
      include_factors = TRUE
    )))
    ref <- suppressMessages(suppressWarnings(correlation(
      d,
      method = m,
      multilevel = TRUE,
      partial = TRUE
    )))
    expect_identical(nrow(with_factors), 1L)
    expect_identical(
      c(with_factors$Parameter1, with_factors$Parameter2),
      c("am", "hp")
    )
    expect_equal(with_factors$rho, ref$rho, tolerance = 1e-10)
  }
})


test_that("ordered factors are converted to ranks, not dummy-coded", {
  set.seed(1337)
  df <- data.frame(
    a = sample(1:5, 10, replace = TRUE),
    b = factor(
      sample(c("s", "m", "l"), 10, replace = TRUE),
      levels = c("s", "m", "l"),
      ordered = TRUE
    ),
    c = rnorm(10)
  )

  out <- correlation(df, method = "spearman", include_factors = TRUE)
  expect_identical(
    paste(out$Parameter1, out$Parameter2),
    c("a b", "a c", "b c")
  )

  ct <- cor_test(df, "a", "b", method = "spearman")
  expect_equal(out$rho[1], ct$rho, tolerance = 1e-10)
  expect_equal(
    out$rho[1],
    stats::cor(df$a, as.integer(df$b), method = "spearman"),
    tolerance = 1e-10
  )

  # unordered factors are still dummy-coded
  df$b <- factor(df$b, ordered = FALSE)
  out <- correlation(df, method = "spearman", include_factors = TRUE)
  expect_true(all(c("b.s", "b.m", "b.l") %in% out$Parameter1))
})

test_that("full Bayesian partial correlations use partial_bayesian (#301)", {
  skip_on_cran()
  skip_if_not_or_load_if_installed("BayesFactor")
  skip_if_not_or_load_if_installed("rstanarm")

  set.seed(123)
  ref <- cor_test(
    iris[1:3],
    "Sepal.Length",
    "Sepal.Width",
    bayesian = TRUE,
    partial_bayesian = TRUE
  )
  set.seed(123)
  out <- correlation(iris[1:3], bayesian = TRUE, partial_bayesian = TRUE)
  expect_equal(out$rho[1], ref$rho, tolerance = 1e-8)
  expect_true(attributes(out)$partial)
})

test_that("correlation() errors clearly with fewer than two numeric variables (#420)", {
  # the error message is wrapped, so compare it with whitespace collapsed
  error_text <- function(expr) {
    gsub("\\s+", " ", tryCatch(expr, error = conditionMessage))
  }
  df <- data.frame(
    x = as.Date("2020-01-01") + 0:9,
    y = c(1, 3, 2, 5, 4, 6, 8, 7, 9, 10),
    z = c(2, 1, 4, 3, 6, 5, 7, 9, 8, 10)
  )

  err <- error_text(correlation(df[c("x", "y")]))
  expect_match(err, "At least two numeric variables", fixed = TRUE)
  expect_match(err, "`x` (Date)", fixed = TRUE)
  expect_false(grepl("include_factors", err, fixed = TRUE))

  err <- error_text(correlation(data.frame(x = letters[1:10], y = 1:10)))
  expect_match(err, "`x` (character)", fixed = TRUE)
  expect_match(err, "include_factors = TRUE", fixed = TRUE)

  # a single numeric column: no column was left out
  err <- error_text(correlation(df["y"]))
  expect_match(err, "At least two numeric variables", fixed = TRUE)
  expect_false(grepl("not numeric", err, fixed = TRUE))

  # with three columns, factors are not switched on, so a factor is left out
  df3 <- data.frame(df[c("x", "y")], f = factor(rep(c("a", "b"), 5)))
  err <- error_text(correlation(df3))
  expect_match(err, "`x` (Date), `f` (factor)", fixed = TRUE)
  expect_match(err, "include_factors = TRUE", fixed = TRUE)
  df3$f <- factor(df3$f, ordered = TRUE)
  err <- error_text(correlation(df3))
  expect_match(err, "`f` (ordered)", fixed = TRUE)
  expect_match(err, "include_factors = TRUE", fixed = TRUE)

  # data2, select/select2 and grouped data reach the same check
  expect_match(
    error_text(correlation(df["y"], data2 = df["x"])),
    "`x` (Date)",
    fixed = TRUE
  )
  expect_match(
    error_text(correlation(df["x"], data2 = df["y"])),
    "`x` (Date)",
    fixed = TRUE
  )
  expect_match(
    error_text(correlation(df, select = "y", select2 = "x")),
    "`x` (Date)",
    fixed = TRUE
  )
  dfg <- data.frame(g = rep(c("a", "b"), each = 5), df[c("x", "y")])
  expect_match(
    error_text(correlation(datawizard::data_group(dfg, "g"))),
    "`x` (Date)",
    fixed = TRUE
  )

  # with `multilevel`, factors are random effects, not left out
  err <- error_text(correlation(
    data.frame(y = df$y, grp = factor(rep(1:2, 5))),
    multilevel = TRUE,
    verbose = FALSE
  ))
  expect_match(err, "At least two numeric variables", fixed = TRUE)
  expect_false(grepl("not numeric", err, fixed = TRUE))
})

test_that("correlation() standardize_names renames columns", {
  out <- correlation(cars, standardize_names = TRUE)
  expect_true("Coefficient" %in% names(out))
  expect_false("r" %in% names(out))
  expect_named(correlation(cars, standardize_names = "easystats"), names(out))
  expect_true("estimate" %in% names(correlation(cars, standardize_names = "broom")))
  expect_true("r" %in% names(correlation(cars)))
})
