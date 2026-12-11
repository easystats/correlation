#' @keywords internal
.cor_test_pps <- function(data, x, y, ci = 0.95, ...) {
  insight::check_if_installed("ppsr", "for 'pps' correlations")

  var_x <- .complete_variable_x(data, x, y)
  var_y <- .complete_variable_y(data, x, y)

  # The predictive power score is asymmetric: it is the score of a model that
  # predicts y from x, relative to a naive baseline.
  rez <- ppsr::score(
    data.frame(x = var_x, y = var_y),
    x = "x",
    y = "y"
  )

  data.frame(
    Parameter1 = x,
    Parameter2 = y,
    r = rez$pps,
    t = NA,
    df_error = length(var_x) - 2,
    p = NA,
    CI_low = NA,
    CI_high = NA,
    Method = "Predictive Power Score",
    stringsAsFactors = FALSE
  )
}
