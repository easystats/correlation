#' Difference between two correlations
#'
#' Compares two correlations from independent samples, for example the same
#' pair of variables in two groups. Frequentist Pearson correlations, including
#' partial correlations, are compared with the 'cocor' package: the test is
#' Fisher's (1925) z test and the confidence interval is the one of Zou (2007).
#' The sample size of a partial correlation is reduced by the number of
#' covariates (`df_error + 2`). Bayesian Pearson correlations are compared
#' through the difference of the posterior draws of the two correlations, with
#' the prior of each correlation. Other methods, such as Spearman or Kendall
#' correlations, are not supported.
#'
#' @param x,y Two outputs of [`cor_test()`] (both frequentist or both
#'   Bayesian), computed on independent samples.
#' @param ci Confidence/Credible Interval level.
#' @param iterations Number of posterior draws of each correlation for
#'   Bayesian correlations.
#' @param ... Currently ignored.
#'
#' @return A data frame with the difference `x - y` (`Difference`), its
#'   interval, and the test. Frequentist results have the columns `z` and `p`.
#'   Bayesian results have the columns `pd` (probability of direction) and
#'   the interval is the highest density interval.
#'
#' @references
#' Fisher, R. A. (1925). Statistical methods for research workers. Oliver and
#' Boyd.
#'
#' Zou, G. Y. (2007). Toward using confidence intervals to compare
#' correlations. Psychological Methods, 12(4), 399-413.
#'
#' @examplesIf requireNamespace("cocor", quietly = TRUE)
#' g1 <- cor_test(iris[iris$Species == "setosa", ], "Sepal.Length", "Sepal.Width")
#' g2 <- cor_test(iris[iris$Species == "virginica", ], "Sepal.Length", "Sepal.Width")
#' cor_diff(g1, g2)
#' @export
cor_diff <- function(x, y, ci = 0.95, iterations = 4000, ...) {
  if (!inherits(x, "easycor_test") || !inherits(y, "easycor_test")) {
    insight::format_error("`x` and `y` must be outputs of `cor_test()`.")
  }
  if (nrow(x) != 1L || nrow(y) != 1L) {
    insight::format_error("`x` and `y` must have one row.")
  }
  bayesian <- c(.is_bayesian_cor(x), .is_bayesian_cor(y))
  if (bayesian[1] != bayesian[2]) {
    insight::format_error(
      "`x` and `y` must both be frequentist or both be Bayesian correlations."
    )
  }

  # Fisher's z test and the posterior draws hold for (partial) Pearson
  # correlations
  unsupported <- setdiff(c(x$Method, y$Method), c("Pearson", "Bayesian Pearson"))
  if (length(unsupported) > 0L) {
    insight::format_error(paste0(
      "Correlations can only be compared for `method = \"pearson\"` (also partial), not for: ",
      toString(unsupported),
      "."
    ))
  }

  if (bayesian[1]) {
    .cor_diff_bayesian(x, y, ci = ci, iterations = iterations)
  } else {
    .cor_diff_frequentist(x, y, ci = ci)
  }
}

# `rho` is also the column of Spearman and Shepherd's Pi, so look for the
# columns that only Bayesian results have
.is_bayesian_cor <- function(x) {
  any(c("pd", "BF", "Prior_Distribution") %in% names(x))
}

.cor_diff_frequentist <- function(x, y, ci = 0.95) {
  insight::check_if_installed("cocor", "to compare correlations")

  rez <- cocor::cocor.indep.groups(
    r1.jk = x$r,
    r2.hm = y$r,
    # n minus the number of covariates of a partial correlation
    n1 = x$df_error + 2,
    n2 = y$df_error + 2,
    alternative = "two.sided",
    test = c("fisher1925", "zou2007"),
    conf.level = ci
  )

  data.frame(
    Parameter1 = .cor_diff_label(x),
    Parameter2 = .cor_diff_label(y),
    Difference = x$r - y$r,
    CI_low = rez@zou2007$conf.int[1],
    CI_high = rez@zou2007$conf.int[2],
    z = rez@fisher1925$statistic,
    p = rez@fisher1925$p.value,
    n_Obs1 = x$n_Obs,
    n_Obs2 = y$n_Obs,
    Method = "Fisher's z (independent groups)",
    stringsAsFactors = FALSE
  )
}

.cor_diff_bayesian <- function(x, y, ci = 0.95, iterations = 4000) {
  insight::check_if_installed("BayesFactor", "for Bayesian correlations")
  insight::check_if_installed("bayestestR", "for Bayesian correlations")

  draws <- function(obj) {
    d <- attributes(obj)$data
    vars <- c(obj$Parameter1, obj$Parameter2)
    d <- d[stats::complete.cases(d[vars]), vars]
    # the prior of rho is a beta distribution with both shapes 1 / rscale
    bf <- suppressWarnings(
      BayesFactor::correlationBF(d[[1]], d[[2]], rscale = 1 / obj$Prior_Scale)
    )
    as.numeric(suppressMessages(BayesFactor::posterior(
      bf,
      iterations = iterations,
      progress = FALSE
    ))[, "rho"])
  }
  delta <- draws(x) - draws(y)
  interval <- bayestestR::hdi(delta, ci = ci)

  data.frame(
    Parameter1 = .cor_diff_label(x),
    Parameter2 = .cor_diff_label(y),
    Difference = stats::median(delta),
    CI = ci,
    CI_low = interval$CI_low,
    CI_high = interval$CI_high,
    pd = as.numeric(bayestestR::p_direction(delta)),
    n_Obs1 = x$n_Obs,
    n_Obs2 = y$n_Obs,
    Method = "Bayesian difference of posterior draws",
    stringsAsFactors = FALSE
  )
}

.cor_diff_label <- function(x) {
  paste(x$Parameter1, x$Parameter2, sep = " - ")
}
