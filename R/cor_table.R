#' Correlation table with options per triangle
#'
#' Builds a square table of character values from the output of
#' [`correlation()`]. The lower and the upper triangle can show different
#' statistics or different correlation objects, the diagonal can hold user
#' values, and descriptive statistics can be appended. The result is a plain
#' data frame that can be merged with other tables.
#'
#' @param x The output of [`correlation()`] without `data2`.
#' @param x2 Optional second output of [`correlation()`] that fills the upper
#'   triangle, for example the correlations of a second group, corrected
#'   correlations, or partial correlations. Defaults to `x`.
#' @param lower,upper The statistic shown in the lower triangle (taken from
#'   `x`) and in the upper triangle (taken from `x2`). One of the columns of
#'   the correlation object (for example `"r"`, `"rho"`, or `"p"`), or `"CI"`
#'   for the interval as `[low, high]`.
#' @param diagonal `NULL` leaves the diagonal empty. A vector with one value
#'   per variable (for example reliability coefficients) fills it. A named
#'   vector is matched to the variable names.
#' @param stars If `TRUE`, significance stars are appended to the correlation
#'   coefficients of triangles that show a coefficient.
#' @param descriptives If `TRUE`, the mean `M` and the standard deviation `SD`
#'   of each numeric variable are appended as columns. The data come from
#'   the `data` attribute of `x`.
#' @param digits Number of decimal places.
#'
#' @return A data frame with the column `Parameter` (variable names), one
#'   column per variable, and optionally `M` and `SD`. All columns are
#'   character, except `M` and `SD`, which are numeric.
#'
#' @examples
#' x <- correlation(mtcars[1:4])
#' cor_table(x)
#' cor_table(x, upper = "p")
#' cor_table(x, upper = "CI", diagonal = c(0.9, 0.8, 0.85, 0.95))
#' cor_table(x, descriptives = TRUE)
#'
#' # zero-order correlations below, partial correlations above the diagonal
#' cor_table(x, correlation(mtcars[1:4], partial = TRUE))
#' @export
cor_table <- function(
  x,
  x2 = NULL,
  lower = "r",
  upper = lower,
  diagonal = NULL,
  stars = TRUE,
  descriptives = FALSE,
  digits = 2
) {
  if (!inherits(x, "easycorrelation") || !is.null(attributes(x)$data2)) {
    insight::format_error(
      "`x` must be the output of `correlation()` without `data2`."
    )
  }
  if (is.null(x2)) {
    x2 <- x
  }

  vars <- unique(as.vector(rbind(x$Parameter1, x$Parameter2)))
  n <- length(vars)

  if (!is.null(diagonal)) {
    if (length(diagonal) != n) {
      insight::format_error(
        "`diagonal` must have one value per variable (",
        n,
        ")."
      )
    }
    if (!is.null(names(diagonal))) {
      diagonal <- diagonal[vars]
    }
  }

  out <- matrix("", n, n, dimnames = list(vars, vars))
  for (i in seq_len(n)) {
    for (j in seq_len(n)) {
      if (i > j) {
        out[i, j] <- .cor_table_cell(x, vars[i], vars[j], lower, digits, stars)
      } else if (i < j) {
        out[i, j] <- .cor_table_cell(x2, vars[i], vars[j], upper, digits, stars)
      } else if (!is.null(diagonal)) {
        out[i, j] <- insight::format_value(diagonal[[i]], digits = digits)
      }
    }
  }

  out <- data.frame(Parameter = vars, out, check.names = FALSE, row.names = NULL)

  if (descriptives) {
    x_data <- attributes(x)$data
    if (is.null(x_data)) {
      insight::format_error("`x` does not contain the data for descriptive statistics.")
    }
    out$M <- .cor_table_stat(x_data, vars, mean)
    out$SD <- .cor_table_stat(x_data, vars, stats::sd)
    row.names(out) <- NULL
  }

  out
}

#' @keywords internal
.cor_table_cell <- function(obj, a, b, what, digits, stars) {
  cell_row <- obj[
    (obj$Parameter1 == a & obj$Parameter2 == b) |
      (obj$Parameter1 == b & obj$Parameter2 == a),
    ,
    drop = FALSE
  ][1, ]
  if (is.na(cell_row$Parameter1)) {
    return("")
  }
  if (what == "CI") {
    return(paste0(
      "[",
      insight::format_value(cell_row$CI_low, digits = digits),
      ", ",
      insight::format_value(cell_row$CI_high, digits = digits),
      "]"
    ))
  }
  if (!what %in% names(cell_row)) {
    insight::format_error("`", what, "` is not a column of the correlation object.")
  }
  if (what == "p") {
    return(insight::format_p(cell_row$p, name = NULL, digits = 3))
  }
  out <- insight::format_value(cell_row[[what]], digits = digits)
  if (stars && what %in% c("r", "rho", "tau") && "p" %in% names(cell_row)) {
    out <- paste0(out, insight::format_p(cell_row$p, stars_only = TRUE))
  }
  out
}

#' @keywords internal
.cor_table_stat <- function(data, vars, fun) {
  vapply(
    vars,
    function(v) {
      if (is.numeric(data[[v]])) fun(data[[v]], na.rm = TRUE) else NA_real_
    },
    numeric(1)
  )
}
