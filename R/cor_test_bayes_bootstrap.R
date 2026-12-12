# Bayesian bootstrap (Rubin, 1981) for tetrachoric, polychoric, polyserial,
# biserial, and point-biserial correlations. Each draw weights the observations
# with Dirichlet(1, ..., 1) weights and recomputes the coefficient with these
# weights.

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
  verbose = TRUE,
  ...
) {
  insight::check_if_installed("bayestestR")
  iterations <- .validate_iterations(iterations)
  bayesian_ci_method <- tolower(bayesian_ci_method)
  if (
    !(length(bayesian_ci_method) == 1 && bayesian_ci_method %in% c("hdi", "eti"))
  ) {
    insight::format_error(paste(
      "`bayesian_ci_method` must be \"hdi\" or \"eti\" for Bayesian tetrachoric,",
      "polychoric, polyserial, biserial, and point-biserial correlations."
    ))
  }

  draws <- .bayes_bootstrap_draws(data, x, y, method, iterations, verbose)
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
.bayes_bootstrap_draws <- function(
  data,
  x,
  y,
  method,
  iterations = 1000,
  verbose = TRUE
) {
  contingency_table <- FALSE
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
    contingency_table <- TRUE
  } else if (method %in% c("poly", "polychoric")) {
    var_x <- .complete_variable_x(data, x, y)
    var_y <- .complete_variable_y(data, x, y)
    if (!is.factor(var_x) && !is.factor(var_y)) {
      insight::format_error(
        "Polychoric correlations can only be ran on ordinal factors."
      )
    }
    if (is.factor(var_x) && is.factor(var_y)) {
      insight::check_if_installed("psych", "for 'polychoric' correlations")
      fun <- .weighted_polychoric
      label <- "Bayesian Polychoric"
      contingency_table <- TRUE
    } else {
      # polyserial, with `var_x` continuous and `var_y` the factor
      if (is.factor(var_x)) {
        factor_x <- var_x
        var_x <- var_y
        var_y <- factor_x
      }
      fun <- .weighted_polyserial
      label <- "Bayesian Polyserial"
    }
  } else {
    prepared <- .biserial_variables(data, x, y)
    cont <- prepared$continuous
    bin <- prepared$binary
    var_x <- .complete_variable_x(prepared$data, cont, bin)
    var_y <- .complete_variable_y(prepared$data, cont, bin)
    if (method == "biserial") {
      fun <- .weighted_biserial
      label <- "Bayesian Biserial"
    } else {
      fun <- .weighted_pearson
      label <- "Bayesian Point-biserial"
    }
  }
  var_x <- as.numeric(var_x)
  var_y <- as.numeric(var_y)
  n <- length(var_x)

  # The weights of an empty cell sum to zero in every draw. In a 2x2 table, an
  # empty cell puts the estimate at the bound of -1 or 1 (or at the value set
  # by the continuity correction), and the draws vary less than the estimate.
  if (isTRUE(verbose) && contingency_table) {
    cells <- table(var_x, var_y)
    if (all(dim(cells) == 2L) && any(cells == 0)) {
      insight::format_warning(
        sprintf("The 2x2 table of `%s` and `%s` has an empty cell.", x, y),
        "The Bayesian bootstrap keeps this cell empty in every draw, so the interval understates the uncertainty."
      )
    }
  }

  # Dirichlet(1, ..., 1) weights, scaled to sum to n so that a weight of one
  # for every row is the unweighted estimate (the weighted psych functions
  # treat the weights as frequencies)
  draw_weights <- matrix(stats::rexp(n * iterations), nrow = n)
  draw_weights <- t(t(draw_weights) * (n / colSums(draw_weights)))

  # psych prints and warns about empty cells; the draws are checked below
  draws <- NULL
  junk <- utils::capture.output({
    draws <- suppressMessages(suppressWarnings(vapply(
      seq_len(iterations),
      function(i) fun(var_x, var_y, draw_weights[, i]),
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


# `var_x` continuous and `var_y` the codes of the ordinal variable. The
# two-step estimate of `polycor::polyserial()` with the weighted thresholds,
# standard deviation of the codes, and Pearson correlation, within the same
# bound of 0.9999.
#' @keywords internal
.weighted_polyserial <- function(var_x, var_y, w) {
  w <- w / sum(w)
  var_y <- as.numeric(as.factor(var_y))
  # the last cumulative proportion is 1 and has no threshold
  cumulative <- cumsum(rowsum(w, var_y)[, 1])
  cuts <- stats::qnorm(cumulative[-length(cumulative)])
  sd_y <- sqrt(sum(w * (var_y - sum(w * var_y))^2))
  r <- stats::cov.wt(cbind(var_x, var_y), wt = w, cor = TRUE)$cor[1, 2]
  rho <- sd_y * r / sum(stats::dnorm(cuts))
  max(min(rho, 0.9999), -0.9999)
}


# The point-biserial correlation is the Pearson correlation with the 0/1
# variable
#' @keywords internal
.weighted_pearson <- function(var_x, var_y, w) {
  stats::cov.wt(cbind(var_x, var_y), wt = w, cor = TRUE)$cor[1, 2]
}
