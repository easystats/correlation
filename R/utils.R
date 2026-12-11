#' Check if matrix ressembles a correlation matrix
#'
#' @param x A matrix.
#' @return `TRUE` of the matrix is a correlation matrix or `FALSE` otherwise.
#' @export
is.cor <- function(x) {
  square <- isSquare(x)
  symetric <- isSymmetric(x)
  ismatrix <- is.matrix(x)
  diag_one <- all(diag(x) == 1)
  maxi <- max(x) == 1
  all(c(square, symetric, ismatrix, diag_one, maxi))
}


#' Check if Square Matrix
#'
#' @param m A matrix.
#'
#' @return `TRUE` of the matrix is square or `FALSE` otherwise.
#' @export
isSquare <- function(m) {
  if (dim(m)[1] != dim(m)[2]) {
    FALSE
  } else {
    TRUE
  }
}

# `multilevel` is the deprecated name of `random_factors`
#' @keywords internal
.resolve_random_factors <- function(random_factors, multilevel, multilevel_used) {
  if (!multilevel_used) {
    return(random_factors)
  }
  insight::format_warning(
    "Argument `multilevel` is deprecated. Please use `random_factors` instead."
  )
  if (!identical(random_factors, FALSE) && !identical(random_factors, multilevel)) {
    insight::format_error(
      "Please specify only `random_factors`. `multilevel` is deprecated and conflicts with it."
    )
  }
  multilevel
}
