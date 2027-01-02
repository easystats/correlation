#' Convert correlation to p-values and CIs
#'
#' Get statistics, *p*-values and confidence intervals (CI) from correlation
#' coefficients.
#'
#' @param cor A correlation matrix or coefficient.
#' @param n The sample size (number of observations).
#' @param p_adjust Adjustment of the *p*-values for multiple comparisons, one
#'   of the methods of [stats::p.adjust()]. Defaults to `"none"`. For a
#'   symmetric correlation matrix with a diagonal of 1, only the off-diagonal
#'   values of one triangle are adjusted, and the adjusted values are mirrored.
#'   For other input, all values are adjusted together. Confidence intervals are
#'   not adjusted by `cor_to_ci()`; use a higher `ci` level for simultaneous
#'   intervals.
#' @inheritParams cor_test
#'
#' @return A list containing a *p*-value and the statistic or the CI bounds.
#'
#' @examples
#' cor.test(iris$Sepal.Length, iris$Sepal.Width)
#' cor_to_p(-0.1175698, n = 150)
#' cor_to_p(cor(iris[1:4]), n = 150)
#' cor_to_p(cor(iris[1:4]), n = 150, p_adjust = "holm")
#' cor_to_ci(-0.1175698, n = 150)
#' cor_to_ci(cor(iris[1:4]), n = 150)
#'
#' cor.test(iris$Sepal.Length, iris$Sepal.Width, method = "spearman", exact = FALSE)
#' cor_to_p(-0.1667777, n = 150, method = "spearman")
#' cor_to_ci(-0.1667777, ci = 0.95, n = 150)
#'
#' cor.test(iris$Sepal.Length, iris$Sepal.Width, method = "kendall", exact = FALSE)
#' cor_to_p(-0.07699679, n = 150, method = "kendall")
#'
#' @references Bishara, A. J., & Hittner, J. B. (2017). Confidence intervals for
#'   correlations when data are not normal. Behavior research methods, 49(1),
#'   294-309.
#'
#' @export
cor_to_p <- function(cor, n, method = "pearson", p_adjust = "none") {
  # Statistic
  if (method == "kendall") {
    insight::format_alert(
      "p-value estimation for Kendall's correlation is not perfectly correct.",
      "Help us to improve it."
    )
    statistic <- (3 * cor * sqrt(n * (n - 1))) / sqrt(2 * (2 * n + 5))
  } else {
    statistic <- cor * sqrt((n - 2) / (1 - cor^2))
  }

  # p-value
  if (method == "kendall") {
    p <- 2 * stats::pnorm(-abs(statistic))
  } else {
    p <- 2 * stats::pt(-abs(statistic), df = n - 2)
  }

  # p-value adjustment
  p_adjust <- match.arg(p_adjust, stats::p.adjust.methods)
  if (p_adjust != "none") {
    is_cormatrix <- is.matrix(cor) &&
      isSymmetric(unname(cor)) &&
      isTRUE(all.equal(unname(diag(cor)), rep(1, nrow(cor))))
    if (is_cormatrix) {
      # a correlation matrix: adjust each pair once and mirror the result
      lower <- lower.tri(p)
      p[lower] <- stats::p.adjust(p[lower], method = p_adjust)
      p[upper.tri(p)] <- t(p)[upper.tri(p)]
    } else {
      p[] <- stats::p.adjust(p, method = p_adjust)
    }
  }

  list(p = p, statistic = statistic)
}
