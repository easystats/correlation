#' @keywords internal
.cor_test_polychoric <- function(data, x, y, ci = 0.95, ...) {
  insight::check_if_installed("psych", "for 'tetrachronic' correlations")

  var_x <- .complete_variable_x(data, x, y)
  var_y <- .complete_variable_y(data, x, y)

  # valid matrix check
  if (!is.factor(var_x) && !is.factor(var_y)) {
    insight::format_error(
      "Polychoric correlations can only be ran on ordinal factors."
    )
  }

  if (!is.factor(var_x) || !is.factor(var_y)) {
    insight::check_if_installed("polycor", "for 'polyserial' correlations")

    fit_x <- if (is.factor(var_x)) as.numeric(var_y) else as.numeric(var_x)
    fit_y <- if (is.factor(var_x)) as.numeric(var_x) else as.numeric(var_y)
    r <- polycor::polyserial(x = fit_x, y = fit_y)
    se <- .polycor_se(polycor::polyserial, fit_x, fit_y)
    method <- "Polyserial"
  } else {
    # Reconstruct dataframe
    dat <- data.frame(as.numeric(var_x), as.numeric(var_y))
    names(dat) <- c(x, y)
    junk <- utils::capture.output({
      r <- suppressWarnings(psych::polychoric(dat)$rho[2, 1])
    })
    insight::check_if_installed("polycor", "for 'polychoric' correlations")
    se <- .polycor_se(polycor::polychor, as.numeric(var_x), as.numeric(var_y))
    method <- "Polychoric"
  }

  test <- .cor_test_se(r, se, ci = ci)

  data.frame(
    Parameter1 = x,
    Parameter2 = y,
    rho = r,
    z = test$z,
    p = test$p,
    CI_low = test$CI_low,
    CI_high = test$CI_high,
    Method = method,
    stringsAsFactors = FALSE
  )
}


# The standard error of a polycor fit: the two-step fit's, or the ML fit's
# when the two-step fit gives none (it can stop at the 0.9999 bound for a
# strong correlation). NA when neither gives one.
#' @keywords internal
.polycor_se <- function(fun, x, y = NULL) {
  for (ml in c(FALSE, TRUE)) {
    fit <- tryCatch(
      suppressWarnings(
        if (is.null(y)) {
          fun(x, std.err = TRUE, ML = ml)
        } else {
          fun(x, y, std.err = TRUE, ML = ml)
        }
      ),
      error = function(e) NULL
    )
    if (!is.null(fit) && !is.null(fit$var)) {
      se <- sqrt(fit$var[1, 1])
      if (is.finite(se) && se > 0) {
        return(se)
      }
    }
  }
  NA_real_
}


# Fisher-z interval and z test of zero for a correlation with a known standard
# error.
#' @keywords internal
.cor_test_se <- function(r, se, ci = 0.95) {
  if (is.na(se) || !is.finite(r) || abs(r) >= 1) {
    return(list(
      z = NA_real_,
      p = NA_real_,
      CI_low = NA_real_,
      CI_high = NA_real_
    ))
  }
  se_z <- se / (1 - r^2)
  z <- atanh(r) / se_z
  crit <- stats::qnorm((1 + ci) / 2)
  list(
    z = z,
    p = 2 * stats::pnorm(-abs(z)),
    CI_low = tanh(atanh(r) - crit * se_z),
    CI_high = tanh(atanh(r) + crit * se_z)
  )
}
