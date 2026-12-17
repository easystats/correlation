# Correlation ratio (eta): the square root of the proportion of the variance
# of a numeric variable that a categorical variable explains, i.e., the
# multiple R of a one-way ANOVA
#' @keywords internal
.cor_test_eta <- function(data, x, y, ci = 0.95, ...) {
  insight::check_if_installed("effectsize", "for 'eta' correlations")

  var_x <- .complete_variable_x(data, x, y)
  var_y <- .complete_variable_y(data, x, y)

  # exactly one categorical variable (the groups) and one numeric variable
  is_group <- function(v) is.factor(v) || is.character(v) || is.logical(v)
  if (is_group(var_x) && is.numeric(var_y)) {
    groups <- var_x
    values <- var_y
  } else if (is_group(var_y) && is.numeric(var_x)) {
    groups <- var_y
    values <- var_x
  } else {
    insight::format_error(
      "The correlation ratio (`method = \"eta\"`) needs one categorical (factor, character or logical) and one numeric variable."
    )
  }
  groups <- droplevels(as.factor(groups))

  rez <- stats::anova(stats::lm(values ~ groups))
  f_value <- rez[["F value"]][1]
  df <- rez[["Df"]][1]
  df_error <- rez[["Df"]][2]
  eta2 <- rez[["Sum Sq"]][1] / sum(rez[["Sum Sq"]])

  # two-sided CI of eta^2 from the noncentral F distribution
  ci_vals <- effectsize::F_to_eta2(
    f_value,
    df,
    df_error,
    ci = ci,
    alternative = "two.sided"
  )

  data.frame(
    Parameter1 = x,
    Parameter2 = y,
    r = sqrt(eta2),
    F = f_value,
    df = df,
    df_error = df_error,
    p = rez[["Pr(>F)"]][1],
    CI_low = sqrt(ci_vals$CI_low),
    CI_high = sqrt(ci_vals$CI_high),
    Method = "Eta",
    stringsAsFactors = FALSE
  )
}
