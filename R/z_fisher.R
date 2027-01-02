#' Fisher z-transformation
#'
#' The Fisher z-transformation converts the standard Pearson's *r* to a normally
#' distributed variable z'. It is used to compute confidence intervals to
#' correlations. The z' variable is different from the *z*-statistic.
#'
#' `z_fisher_se()` returns the standard error of z' for a correlation
#' coefficient. For Pearson's *r*, it is `1 / sqrt(n - 3)`. For Spearman's rho
#' and Kendall's tau, the Pearson formula is too narrow or too wide, and Zar
#' (2014) gives the corrections of Fieller et al. (1957): `sqrt(1.06 / (n - 3))`
#' for Spearman and `sqrt(0.437 / (n - 4))` for Kendall. Bonett and Wright
#' (2000) propose `sqrt((1 + rho^2 / 2) / (n - 3))` for Spearman, and use the
#' formula of Fieller et al. (1957) for Kendall.
#'
#' @param r,z The r or the z' value to be converted. For `z_fisher_se()`, `r`
#'   is only needed for `method = "spearman"` with `correction = "bw"`.
#' @param n The number of observations.
#' @param method The type of correlation: `"pearson"`, `"spearman"`, or
#'   `"kendall"`.
#' @param correction For `z_fisher_se()` with `method = "spearman"` or
#'   `"kendall"`: `"fieller"` (default), `"bw"` (Bonett and Wright, 2000), or
#'   `"none"` for the Pearson formula.
#'
#' @return The transformed value, or the standard error of z' for
#'   `z_fisher_se()`.
#'
#' @examples
#' z_fisher(r = 0.7)
#' z_fisher(z = 0.867)
#'
#' z_fisher_se(n = 50)
#' z_fisher_se(n = 50, method = "spearman")
#' z_fisher_se(n = 50, method = "kendall")
#'
#' @references
#' - Bonett, D. G., and Wright, T. A. (2000). Sample size requirements for
#'   estimating Pearson, Kendall and Spearman correlations. Psychometrika,
#'   65(1), 23-28.
#'
#' - Fieller, E. C., Hartley, H. O., and Pearson, E. S. (1957). Tests for rank
#'   correlation coefficients. I. Biometrika, 44(3/4), 470-481.
#'
#' - Zar, J.H., (2014). Spearman Rank Correlation: Overview. Wiley StatsRef:
#'   Statistics Reference Online. doi:10.1002/9781118445112.stat05964
#'
#' @export
z_fisher <- function(r = NULL, z = NULL) {
  if (is.null(z)) {
    atanh(r)
  } else {
    tanh(z)
  }
}


#' @rdname z_fisher
#' @export
z_fisher_se <- function(
  n,
  method = "pearson",
  r = NULL,
  correction = "fieller"
) {
  method <- match.arg(tolower(method), c("pearson", "spearman", "kendall"))
  correction <- match.arg(tolower(correction), c("fieller", "bw", "none"))
  if (method == "spearman" && correction == "bw" && is.null(r)) {
    insight::format_error("`r` is required for `correction = \"bw\"`.")
  }

  if (method == "kendall" && correction != "none") {
    sqrt(0.437 / (n - 4))
  } else if (method == "spearman" && correction == "fieller") {
    sqrt(1.06 / (n - 3))
  } else if (method == "spearman" && correction == "bw") {
    sqrt((1 + (r^2) / 2) / (n - 3))
  } else {
    1 / sqrt(n - 3)
  }
}
