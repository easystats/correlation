# Bayesian bootstrap (Rubin, 1981) for tetrachoric, polychoric, and biserial
# correlations. Each draw weights the observations with Dirichlet(1, ..., 1)
# weights and recomputes the coefficient with these weights.

#' @keywords internal
.cor_test_bayes_bootstrap <- function(
  data,
  x,
  y,
  ci = 0.95,
  method = "tetrachoric",
  iterations = 1000,
  bayesian_ci_method = "hdi",
  bayesian_test = c("pd", "rope", "bf"),
  ...
) {
  insight::check_if_installed("bayestestR")
  iterations <- .validate_iterations(iterations)
  bayesian_ci_method <- tolower(bayesian_ci_method)
  if (
    !(length(bayesian_ci_method) == 1 && bayesian_ci_method %in% c("hdi", "eti"))
  ) {
    insight::format_error(
      "`bayesian_ci_method` must be \"hdi\" or \"eti\" for Bayesian tetrachoric, polychoric, and biserial correlations."
    )
  }

  draws <- .bayes_bootstrap_draws(data, x, y, method, iterations)
  est <- .bayes_bootstrap_summary(draws$draws, ci, bayesian_ci_method)

  out <- data.frame(
    Parameter1 = x,
    Parameter2 = y,
    rho = est$rho,
    CI_low = est$CI_low,
    CI_high = est$CI_high,
    pd = est$pd,
    ROPE_Percentage = est$ROPE_Percentage,
    # no Bayes factor from bootstrap draws
    BF = NA_real_,
    Method = draws$method,
    stringsAsFactors = FALSE
  )

  tests <- tolower(bayesian_test)
  if (!"pd" %in% tests) {
    out$pd <- NULL
  }
  if (!"rope" %in% tests) {
    out$ROPE_Percentage <- NULL
  }
  out
}


# The draws of the coefficient from the Bayesian bootstrap and the method label
#' @keywords internal
.bayes_bootstrap_draws <- function(data, x, y, method, iterations = 1000) {
  if (method %in% c("tetra", "tetrachoric")) {
    insight::check_if_installed("psych", "for 'tetrachoric' correlations")
    var_x <- .complete_variable_x(data, x, y)
    var_y <- .complete_variable_y(data, x, y)
    if (length(unique(var_x)) > 2 || length(unique(var_y)) > 2) {
      insight::format_error(
        "Tetrachoric correlations can only be ran on dichotomous data."
      )
    }
    fun <- .weighted_tetrachoric
    label <- "Bayesian Tetrachoric"
  } else if (method %in% c("poly", "polychoric")) {
    insight::check_if_installed("psych", "for 'polychoric' correlations")
    var_x <- .complete_variable_x(data, x, y)
    var_y <- .complete_variable_y(data, x, y)
    if (!is.factor(var_x) && !is.factor(var_y)) {
      insight::format_error(
        "Polychoric correlations can only be ran on ordinal factors."
      )
    }
    if (!is.factor(var_x) || !is.factor(var_y)) {
      insight::format_error(
        "Bayesian polyserial correlations are not supported yet. Get in touch if you want to contribute."
      )
    }
    fun <- .weighted_polychoric
    label <- "Bayesian Polychoric"
  } else {
    prepared <- .biserial_variables(data, x, y)
    cont <- prepared$continuous
    bin <- prepared$binary
    var_x <- .complete_variable_x(prepared$data, cont, bin)
    var_y <- .complete_variable_y(prepared$data, cont, bin)
    fun <- .weighted_biserial
    label <- "Bayesian Biserial"
  }
  var_x <- as.numeric(var_x)
  var_y <- as.numeric(var_y)
  n <- length(var_x)

  # Dirichlet(1, ..., 1) weights, scaled to sum to n so that a weight of one
  # for every row is the unweighted estimate (the weighted psych functions
  # treat the weights as frequencies)
  weights <- matrix(stats::rexp(n * iterations), nrow = n)
  weights <- t(t(weights) * (n / colSums(weights)))

  # psych prints and warns about empty cells; the draws are checked below
  draws <- NULL
  junk <- utils::capture.output({
    draws <- suppressMessages(suppressWarnings(vapply(
      seq_len(iterations),
      function(i) fun(var_x, var_y, weights[, i]),
      numeric(1)
    )))
  })
  draws <- draws[is.finite(draws)]
  if (length(draws) < 2L) {
    insight::format_error(
      "The Bayesian bootstrap gave fewer than two valid draws of the correlation."
    )
  }
  list(draws = draws, method = label)
}


# The summary of the draws with bayestestR: median, interval, probability of
# direction, and the share inside the ROPE [-0.1, 0.1]
#' @keywords internal
.bayes_bootstrap_summary <- function(draws, ci = 0.95, ci_method = "hdi") {
  interval <- bayestestR::ci(draws, ci = ci, method = ci_method)
  list(
    rho = bayestestR::point_estimate(draws, centrality = "median")$Median,
    CI_low = interval$CI_low,
    CI_high = interval$CI_high,
    pd = as.numeric(bayestestR::p_direction(draws)$pd),
    ROPE_Percentage = bayestestR::rope(
      draws,
      range = c(-0.1, 0.1),
      ci = 1
    )$ROPE_Percentage
  )
}


# Weighted coefficients. `w` are frequency weights that sum to n, so that
# w = 1 gives the unweighted estimate. psych estimates the thresholds of the
# tetrachoric correlation with the weights, and those of the polychoric
# correlation only with `global = FALSE`. `correct = 0` leaves empty cells as
# they are, as the unweighted polychoric fit does.
#' @keywords internal
.weighted_tetrachoric <- function(var_x, var_y, w) {
  psych::tetrachoric(data.frame(var_x, var_y), weight = w)$rho[2, 1]
}


#' @keywords internal
.weighted_polychoric <- function(var_x, var_y, w) {
  psych::polychoric(
    data.frame(var_x, var_y),
    weight = w,
    global = FALSE,
    correct = 0
  )$rho[2, 1]
}


# `var_x` continuous and `var_y` the 0/1 variable, as in
# `.cor_test_biserial_biserial()`, with the weighted mean, proportion, and
# variance
#' @keywords internal
.weighted_biserial <- function(var_x, var_y, w) {
  w <- w / sum(w)
  m1 <- stats::weighted.mean(var_x[var_y == 1], w[var_y == 1])
  m0 <- stats::weighted.mean(var_x[var_y == 0], w[var_y == 0])
  quan <- sum(w[var_y == 1])
  p <- 1 - quan
  zp <- stats::dnorm(stats::qnorm(quan))
  sd_x <- sqrt(stats::cov.wt(matrix(var_x, ncol = 1), wt = w)$cov[1, 1])
  ((m1 - m0) * (p * quan / zp)) / sd_x
}
