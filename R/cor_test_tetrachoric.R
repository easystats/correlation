#' @keywords internal
.cor_test_tetrachoric <- function(
  data,
  x,
  y,
  ci = 0.95,
  uncertainty = TRUE,
  ...
) {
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

  # The test of zero is the Pearson test of the binary codes, since the
  # tetrachoric is zero exactly when they are uncorrelated. The CI comes from
  # polycor's standard error on the table with psych's 0.5 in each empty
  # cell.
  codes <- data.frame(as.numeric(var_x), as.numeric(var_y))
  names(codes) <- c(x, y)
  observed <- .cor_test_freq(codes, x, y, ci = ci, method = "pearson", ...)
  se_z <- NA_real_
  if (uncertainty) {
    insight::check_if_installed("polycor", "for 'tetrachoric' correlations")
    tab <- table(var_x, var_y)
    tab[tab == 0] <- 0.5
    se_z <- .polycor_se_z(polycor::polychor, unclass(tab))
  }

  .cor_test_with_se(observed, r, se_z, ci = ci, method = "Tetrachoric")
}
