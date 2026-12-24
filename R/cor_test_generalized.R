#' @keywords internal
.cor_test_generalized <- function(data, x, y, ci = 0.95, ...) {
  insight::check_if_installed("generalCorr", "for 'generalized' correlations")

  var_x <- .complete_variable_x(data, x, y)
  var_y <- .complete_variable_y(data, x, y)

  # gmcmtx0() returns an asymmetric matrix with the generalized correlation of
  # each variable on the other. The coefficient with the larger absolute value
  # measures the (non-linear) dependence of the two variables.
  m <- generalCorr::gmcmtx0(data.frame(x = var_x, y = var_y))
  r <- c(m[1, 2], m[2, 1])
  r <- r[which.max(abs(r))]

  data.frame(
    Parameter1 = x,
    Parameter2 = y,
    r = r,
    t = NA,
    df_error = length(var_x) - 2,
    p = NA,
    CI_low = NA,
    CI_high = NA,
    Method = "Generalized",
    stringsAsFactors = FALSE
  )
}
