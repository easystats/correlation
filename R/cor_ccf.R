#' Auto- and cross-correlations of time series
#'
#' Compute the correlation of one or two time series at several lags, as
#' [stats::acf()] and [stats::ccf()] do, and return the coefficients as a data
#' frame with confidence intervals and *p*-values.
#'
#' @param data A data frame.
#' @param x,y Names of two numeric columns of `data`, in time order. If `y` is
#'   `NULL` (default), the autocorrelation of `x` is computed.
#' @param lag.max Maximum lag. If `NULL` (default), the default of
#'   [stats::acf()] or [stats::ccf()].
#' @param ci Confidence level of the intervals.
#' @param na.action Function that handles missing values, as in [stats::acf()].
#'   Defaults to [stats::na.fail()].
#'
#' @details
#' For the autocorrelation, lag *k* is the correlation of `x[t]` with
#' `x[t + k]`. For the cross-correlation, lag *k* is the correlation of
#' `x[t + k]` with `y[t]`, as in [stats::ccf()]: a positive lag means that `x`
#' lags `y`. The lag 0 of the autocorrelation is omitted.
#'
#' The CI and the *p*-value are those of the test against white noise (no
#' correlation at any lag), with standard error `1 / sqrt(n)`, as drawn in
#' `plot(acf(x))`. They are pointwise, so they do not adjust for the number of
#' lags. The standard error holds if at least one of the series is white noise.
#' Pre-whiten the series, or interpret the intervals with care, if both series
#' are autocorrelated.
#'
#' @return A data frame with the columns `Parameter1`, `Parameter2`, `Lag`,
#'   `r`, `CI`, `CI_low`, `CI_high`, `z`, `p` and `n_Obs`.
#'
#' @examples
#' cor_ccf(as.data.frame(datasets::ldeaths), "x", lag.max = 6)
#' d <- data.frame(mdeaths = as.numeric(datasets::mdeaths), fdeaths = as.numeric(datasets::fdeaths))
#' cor_ccf(d, "mdeaths", "fdeaths", lag.max = 3)
#'
#' @export
cor_ccf <- function(
  data,
  x,
  y = NULL,
  lag.max = NULL,
  ci = 0.95,
  na.action = stats::na.fail
) {
  columns <- c(x, y)
  if (
    !is.character(columns) ||
      !all(columns %in% names(data)) ||
      !all(vapply(data[columns], is.numeric, logical(1)))
  ) {
    insight::format_error("`x` and `y` must name numeric columns of `data`.")
  }
  if (length(x) != 1L || length(y) > 1L) {
    insight::format_error("`x` and `y` must each be one column name.")
  }

  # lags count observations, so drop a time series attribute
  x_values <- as.numeric(data[[x]])
  y_values <- if (!is.null(y)) as.numeric(data[[y]])

  if (is.null(y)) {
    rez <- stats::acf(
      x_values,
      lag.max = lag.max,
      plot = FALSE,
      na.action = na.action
    )
    keep <- as.vector(rez$lag) != 0
    y_name <- x
  } else {
    rez <- stats::ccf(
      x_values,
      y_values,
      lag.max = lag.max,
      plot = FALSE,
      na.action = na.action
    )
    keep <- rep(TRUE, length(rez$lag))
    y_name <- y
  }

  r <- as.vector(rez$acf)[keep]
  n <- rez$n.used
  se <- 1 / sqrt(n)
  crit <- stats::qnorm(1 - (1 - ci) / 2)
  z <- r / se

  data.frame(
    Parameter1 = x,
    Parameter2 = y_name,
    Lag = as.vector(rez$lag)[keep],
    r = r,
    CI = ci,
    CI_low = -crit * se,
    CI_high = crit * se,
    z = z,
    p = 2 * stats::pnorm(-abs(z)),
    n_Obs = n,
    stringsAsFactors = FALSE
  )
}
