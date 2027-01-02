# Kendall's tau-a and Stuart's tau-c, from DescTools
#' @keywords internal
.cor_test_tau <- function(
  data,
  x,
  y,
  ci = 0.95,
  method = "tau_a",
  alternative = "two.sided",
  ...
) {
  insight::check_if_installed("DescTools", "for 'tau_a' and 'tau_c' correlations")

  var_x <- .complete_variable_x(data, x, y)
  var_y <- .complete_variable_y(data, x, y)

  estimator <- if (method == "tau_a") {
    DescTools::KendallTauA
  } else {
    DescTools::StuartTauC
  }
  label <- if (method == "tau_a") "Kendall tau-a" else "Stuart tau-c"

  rez <- estimator(var_x, var_y, conf.level = ci)

  # DescTools gives a CI and no test. Tau-a, tau-b and tau-c share the
  # numerator of Kendall's test (concordant minus discordant pairs), so the
  # test of independence is the normal approximation of `cor.test()`, with
  # the tie correction.
  test <- suppressWarnings(
    stats::cor.test(
      var_x,
      var_y,
      method = "kendall",
      exact = FALSE,
      alternative = alternative
    )
  )

  data.frame(
    Parameter1 = x,
    Parameter2 = y,
    tau = unname(rez[1]),
    z = unname(test$statistic),
    p = test$p.value,
    CI_low = unname(rez[2]),
    CI_high = unname(rez[3]),
    Method = label,
    stringsAsFactors = FALSE
  )
}
