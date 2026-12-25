#' Semi-partial distance correlation
#'
#' Computes the bias-corrected semi-partial distance correlation of two
#' variables. The variable `y` is adjusted for the covariates `z` and `x` is
#' left unadjusted. The adjustment uses the bias-corrected distance
#' correlations of the 'energy' package, as in [`energy::pdcor()`] (partial
#' distance correlation), which adjusts both variables.
#'
#' With `R_xy`, `R_xz`, and `R_yz` the bias-corrected distance correlations
#' ([`energy::bcdcor()`]) of the pairs, the coefficient is
#' `(R_xy - R_xz * R_yz) / sqrt(1 - R_yz^2)`. The function mirrors the
#' semi-partial correlation of linear models, whose coefficient is
#' `(r_xy - r_xz * r_yz) / sqrt(1 - r_yz^2)`. The result is not symmetric in
#' `x` and `y`. No confidence interval and no p-value are computed.
#'
#' @param data A data frame.
#' @param x,y Names of two variables present in the data.
#' @param z Names of numeric covariates present in the data. Defaults to all
#'   other numeric columns of `data`.
#'
#' @return A data frame with the columns `Parameter1`, `Parameter2`, `r`,
#'   `CI_low`, `CI_high`, `t`, `df_error`, `p`, and `Method`. The columns for
#'   the interval and the test are `NA`.
#'
#' @references
#' Szekely, G. J., & Rizzo, M. L. (2014). Partial distance correlation with
#' methods for dissimilarities. The Annals of Statistics, 42(6), 2382-2412.
#'
#' @examples
#' if (requireNamespace("energy", quietly = TRUE)) {
#'   cor_semipartial_distance(mtcars, "mpg", "wt", z = c("hp", "disp"))
#' }
#' @export
cor_semipartial_distance <- function(data, x, y, z = NULL) {
  insight::check_if_installed("energy", "for semi-partial distance correlations")

  if (is.null(z)) {
    z <- setdiff(names(data)[vapply(data, is.numeric, logical(1))], c(x, y))
  }
  if (length(z) == 0L) {
    insight::format_error("At least one covariate `z` is needed.")
  }
  if (!all(vapply(data[z], is.numeric, logical(1)))) {
    insight::format_error("All columns in `z` must be numeric.")
  }

  data <- data[stats::complete.cases(data[c(x, y, z)]), c(x, y, z), drop = FALSE]
  zz <- as.matrix(data[z])

  r_xy <- unname(energy::bcdcor(data[[x]], data[[y]]))
  r_xz <- unname(energy::bcdcor(data[[x]], zz))
  r_yz <- unname(energy::bcdcor(data[[y]], zz))

  data.frame(
    Parameter1 = x,
    Parameter2 = y,
    r = (r_xy - r_xz * r_yz) / sqrt(1 - r_yz^2),
    CI_low = NA_real_,
    CI_high = NA_real_,
    t = NA_real_,
    df_error = NA_real_,
    p = NA_real_,
    Method = "Semi-partial distance (Bias Corrected)",
    stringsAsFactors = FALSE
  )
}
