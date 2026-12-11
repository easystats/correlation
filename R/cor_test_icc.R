#' @keywords internal
.cor_test_icc <- function(data, x, y, ci = 0.95, icc_type = "ICC2", ...) {
  insight::check_if_installed("psych", "for 'icc' correlations")

  icc_type <- match.arg(
    icc_type,
    c("ICC1", "ICC2", "ICC3", "ICC1k", "ICC2k", "ICC3k")
  )

  var_x <- .complete_variable_x(data, x, y)
  var_y <- .complete_variable_y(data, x, y)

  # The two variables are the two raters (or the two members of a dyad)
  rez <- suppressMessages(suppressWarnings(psych::ICC(
    data.frame(x = var_x, y = var_y),
    alpha = 1 - ci
  )))$results
  rez <- rez[rez$type == icc_type, ]

  data.frame(
    Parameter1 = x,
    Parameter2 = y,
    r = rez$ICC,
    CI_low = rez[["lower bound"]],
    CI_high = rez[["upper bound"]],
    t = NA,
    df_error = rez$df2,
    p = rez$p,
    Method = paste0("Intraclass (", icc_type, ")"),
    stringsAsFactors = FALSE
  )
}
