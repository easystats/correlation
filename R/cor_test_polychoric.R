#' @keywords internal
.cor_test_polychoric <- function(
  data,
  x,
  y,
  ci = 0.95,
  uncertainty = TRUE,
  ...
) {
  insight::check_if_installed("polycor", "for 'polychoric' correlations")

  var_x <- .complete_variable_x(data, x, y)
  var_y <- .complete_variable_y(data, x, y)
  # an unused factor level would add an empty row or column to the table
  if (is.factor(var_x)) var_x <- droplevels(var_x)
  if (is.factor(var_y)) var_y <- droplevels(var_y)

  # valid matrix check
  if (!is.factor(var_x) && !is.factor(var_y)) {
    insight::format_error(
      "Polychoric correlations can only be ran on ordinal factors."
    )
  }

  # The test of zero is the Pearson test of the codes, since the latent
  # correlation is zero exactly when they are uncorrelated. The CI comes from
  # polycor's standard error.
  codes <- data.frame(as.numeric(var_x), as.numeric(var_y))
  names(codes) <- c(x, y)
  observed <- .cor_test_freq(codes, x, y, ci = ci, method = "pearson", ...)

  if (!is.factor(var_x) || !is.factor(var_y)) {
    fit_x <- if (is.factor(var_x)) as.numeric(var_y) else as.numeric(var_x)
    fit_y <- if (is.factor(var_x)) as.numeric(var_x) else as.numeric(var_y)
    r <- polycor::polyserial(x = fit_x, y = fit_y)
    se_z <- if (uncertainty) {
      .polycor_se_z(polycor::polyserial, fit_x, fit_y)
    } else {
      NA_real_
    }
    method <- "Polyserial"
  } else {
    r <- .polychor_table(codes[[1]], codes[[2]])
    se_z <- if (uncertainty) {
      .polycor_se_z(polycor::polychor, codes[[1]], codes[[2]])
    } else {
      NA_real_
    }
    method <- "Polychoric"
  }

  .cor_test_with_se(observed, r, se_z, ci = ci, method = method)
}


# Two-step polychoric (or tetrachoric) estimate from the contingency table.
# Empty cells receive the value `correct` (0 leaves them empty).
#' @keywords internal
.polychor_table <- function(x, y, correct = 0) {
  tab <- unclass(table(x, y))
  if (correct > 0) {
    tab[tab == 0] <- correct
  }
  suppressWarnings(polycor::polychor(tab))
}


# The standard error of a polycor fit on the Fisher-z scale, at the fit's own
# estimate, where it varies little with the correlation. It is the two-step
# fit's, or the ML fit's when the two-step fit gives none (it can stop at the
# 0.9999 bound for a strong correlation). NA when neither gives one.
#' @keywords internal
.polycor_se_z <- function(fun, x, y = NULL) {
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
    if (!is.null(fit) && !is.null(fit$var) && abs(fit$rho) < 1) {
      se_z <- sqrt(fit$var[1, 1]) / (1 - fit$rho^2)
      if (is.finite(se_z) && se_z > 0) {
        return(se_z)
      }
    }
  }
  NA_real_
}


# A row with the t, df and p of the Pearson test of the observed codes, and a
# Fisher-z CI around the estimate `r` with standard error `se_z`, one-sided
# where the observed test was.
#' @keywords internal
.cor_test_with_se <- function(observed, r, se_z, ci = 0.95, method = "") {
  # cor.test() gives no CI below four pairs; the interval is then two-sided
  alternative <- if (isTRUE(observed$CI_low == -1 && observed$r > -1)) {
    "less"
  } else if (isTRUE(observed$CI_high == 1 && observed$r < 1)) {
    "greater"
  } else {
    "two.sided"
  }
  ci_low <- ci_high <- NA_real_
  if (!is.na(se_z) && is.finite(r) && abs(r) < 1) {
    z <- atanh(r)
    ci_low <- switch(
      alternative,
      less = -1,
      greater = tanh(z - stats::qnorm(ci) * se_z),
      tanh(z - stats::qnorm((1 + ci) / 2) * se_z)
    )
    ci_high <- switch(
      alternative,
      less = tanh(z + stats::qnorm(ci) * se_z),
      greater = 1,
      tanh(z + stats::qnorm((1 + ci) / 2) * se_z)
    )
  }

  data.frame(
    Parameter1 = observed$Parameter1,
    Parameter2 = observed$Parameter2,
    rho = r,
    t = observed$t,
    df_error = observed$df_error,
    p = observed$p,
    CI_low = ci_low,
    CI_high = ci_high,
    Method = method,
    stringsAsFactors = FALSE
  )
}
