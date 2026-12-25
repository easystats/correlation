# Chatterjee's xi (XICOR): the extent to which `y` is a measurable function of
# `x`. It is not symmetric: `xi(x, y)` differs from `xi(y, x)`.
#' @keywords internal
.cor_test_xi <- function(data, x, y, ci = 0.95, ...) {
  insight::check_if_installed("XICOR", "for 'xi' correlations")

  var_x <- .complete_variable_x(data, x, y)
  var_y <- .complete_variable_y(data, x, y)

  rez <- XICOR::xicor(var_x, var_y, pvalue = TRUE, method = "asymptotic")

  # The `sd` of XICOR is the standard deviation under independence, so there
  # is no CI. The p-value is one-sided (xi is positive under dependence).
  data.frame(
    Parameter1 = x,
    Parameter2 = y,
    r = rez$xi,
    z = rez$xi / rez$sd,
    df_error = length(var_x) - 2,
    p = rez$pval,
    CI_low = NA,
    CI_high = NA,
    Method = "Chatterjee xi",
    stringsAsFactors = FALSE
  )
}
