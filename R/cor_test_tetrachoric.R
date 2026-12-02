#' @keywords internal
.cor_test_tetrachoric <- function(data, x, y, ci = 0.95, ...) {
  insight::check_if_installed("psych", "for 'tetrachronic' correlations")

  var_x <- .complete_variable_x(data, x, y)
  var_y <- .complete_variable_y(data, x, y)

  # valid matrix check
  if (length(unique(var_x)) > 2 && length(unique(var_y)) > 2) {
    insight::format_error(
      "Tetrachoric correlations can only be ran on dichotomous data."
    )
  }

  # Reconstruct dataframe
  dat <- data.frame(var_x, var_y)
  names(dat) <- c(x, y)

  junk <- utils::capture.output(r <- psych::tetrachoric(dat)$rho[2, 1]) # nolint

  # psych replaces an empty cell with 0.5, so the standard error is taken from
  # the same table
  insight::check_if_installed("polycor", "for 'tetrachoric' correlations")
  tab <- table(var_x, var_y)
  tab[tab == 0] <- 0.5
  se <- .polycor_se(polycor::polychor, unclass(tab))
  test <- .cor_test_se(r, se, ci = ci)

  data.frame(
    Parameter1 = x,
    Parameter2 = y,
    rho = r,
    z = test$z,
    p = test$p,
    CI_low = test$CI_low,
    CI_high = test$CI_high,
    Method = "Tetrachoric",
    stringsAsFactors = FALSE
  )
}
