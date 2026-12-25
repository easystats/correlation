#' Summarize correlation results as a matrix
#'
#' Reshapes the output of [correlation()] into a correlation matrix, stored as
#' a data frame. By default, the matrix holds the correlation coefficient. With
#' `target`, it holds any other column of the output, such as the p-values or
#' the number of observations. The other columns are kept as attributes of the
#' matrix.
#'
#' @param object An object returned by [correlation()].
#' @param redundant Should the matrix be square, with redundant (mirrored)
#'   cells filled? Ignored if `data2` was used in [correlation()].
#' @param target Name of the column of `object` to put in the matrix, for
#'   example `"p"`, `"CI_low"`, `"n_Obs"` or `"t"`. By default, the
#'   correlation coefficient (`"r"`, `"rho"`, `"tau"`, ...).
#' @param ... Additional attributes to set on the returned matrix.
#'
#' @return A data frame of class `easycormatrix` with a `Parameter` column
#'   naming the rows (and a `Group` column for grouped results) and one
#'   column for each variable in the matrix. Unless `redundant = TRUE`, only
#'   one triangle is kept, so the first variable has no column and the last
#'   has no row. The cells hold the values of the `target` column.
#'
#' @examples
#' results <- correlation(iris)
#' summary(results)
#'
#' # p-values and number of observations as matrices
#' summary(results, target = "p")
#' summary(results, target = "n_Obs")
#' @export
summary.easycorrelation <- function(
  object,
  redundant = FALSE,
  target = NULL,
  ...
) {
  # If data2 is present
  if (!is.null(attributes(object)$data2)) {
    redundant <- FALSE
  }

  cormatrix <- .get_matrix(object, square = redundant)

  # Add redundant
  if (redundant) {
    object <- .add_redundant(object)
  }

  if (is.null(target)) {
    target <- names(object)[
      names(object) %in% c("r", "rho", "tau", "Median", "Dxy")
    ][1]
    if (is.na(target)) {
      target <- names(object)[
        !names(object) %in% c("Parameter1", "Parameter2")
      ][1]
    }
  } else {
    target <- target[target %in% names(object)][1]
    if (is.na(target) || length(target) == 0) {
      stop(
        "`target` must be a column name in the correlation object.",
        call. = FALSE
      )
    }
  }

  out <- .create_matrix(
    cormatrix,
    object,
    column = target,
    redundant = redundant
  )

  # Fill attributes
  for (i in names(object)[
    !names(object) %in% c("Group", "Parameter1", "Parameter2", target)
  ]) {
    attri <- .create_matrix(
      cormatrix,
      object,
      column = i,
      redundant = redundant
    )
    attr(out, i) <- attri
  }

  # Transfer attributes
  attributes(out) <- c(
    attributes(out),
    attributes(object)[
      !names(attributes(object)) %in%
        c("names", "row.names", "class", names(attributes(out)))
    ]
  )
  attributes(out) <- c(attributes(out), list(...))
  attr(out, "redundant") <- redundant
  attr(out, "coefficient_name") <- target

  if (inherits(object, "grouped_easycorrelation")) {
    class(out) <- c(
      "easycormatrix",
      "see_easycormatrix",
      "grouped_easycormatrix",
      class(out)
    )
  } else {
    class(out) <- c("easycormatrix", "see_easycormatrix", class(out))
  }

  out
}


#' @export
`[.easycormatrix` <- function(x, ...) {
  out <- NextMethod()

  # Only a labelled matrix keeps its attributes (it is what format() needs)
  if (!is.data.frame(out) || !"Parameter" %in% names(out)) {
    return(out)
  }

  rows <- match(row.names(out), row.names(x))
  cols <- match(names(out), names(x))
  if (anyNA(rows) || anyNA(cols)) {
    return(out)
  }

  # Attributes that are matrices of the same shape are subsetted the same way
  attri <- attributes(x)
  attri <- attri[!names(attri) %in% c("names", "row.names", "class")]
  for (i in names(attri)) {
    if (
      is.data.frame(attri[[i]]) &&
        identical(names(attri[[i]]), names(x)) &&
        nrow(attri[[i]]) == nrow(x)
    ) {
      attri[[i]] <- attri[[i]][rows, cols, drop = FALSE]
    }
    attr(out, i) <- attri[[i]]
  }
  out
}


#' @export
as.data.frame.easycorrelation <- function(x, ..., redundant = FALSE) {
  if (redundant) {
    x <- .add_redundant(x)
  }
  as.data.frame.data.frame(x)
}


#' @export
as.table.easycorrelation <- function(x, ...) {
  .Deprecated("summary(..., redundant = TRUE)")
  summary(x, redundant = TRUE)
}

# @examples
# as.matrix(correlation(mtcars))
#' @export
as.matrix.easycorrelation <- function(x, ...) {
  mat <- summary(x, redundant = TRUE)

  if (inherits(mat, "grouped_easycormatrix")) {
    mat$Parameter <- paste(mat$Group, "-", mat$Parameter)
    row.names(mat) <- mat$Parameter
    mat <- mat[-c(1:2)]
    # self-correlations
    mat[is.na(mat)] <- 1
  } else {
    row.names(mat) <- mat$Parameter
    mat <- mat[-1]
  }

  m <- as.matrix(mat)
  class(m) <- c("easycormatrix", class(m))
  m
}

# @examples
# as.list(correlation(mtcars))
#' @export
as.list.easycorrelation <- function(x, cols = NULL, redundant = FALSE, ...) {
  if (inherits(x, "grouped_easycorrelation")) {
    lx <- split(x, x$Group)
    lx <- lapply(lx, .create_matrix_list, cols = cols)
  } else {
    lx <- .create_matrix_list(x, cols = cols)
  }

  if (inherits(x, "grouped_easycorrelation")) {
    class(lx) <- c("grouped_easymatrixlist", "easymatrixlist")
  }

  lx
}


# @examples
# insight::standardize_names(correlation(mtcars[1:4], method = "kendall"))
# insight::standardize_names(correlation(mtcars[1:4], method = "kendall"), style = "broom")
# correlation(mtcars[1:4], method = "kendall", standardize_names = TRUE)
#' @export
standardize_names.easycorrelation <- function(data, ...) {
  ori <- data
  names(data)[
    names(data) ==
      datawizard::extract_column_names(
        data,
        select = "(rho|tau)",
        regex = TRUE,
        verbose = FALSE
      )
  ] <- "r"
  data <- insight::standardize_names(as.data.frame(data), ...)
  class(data) <- class(ori)
  data
}


# Internals ---------------------------------------------------------------

#' @keywords internal
.create_matrix <- function(frame, object, column = "r", redundant = TRUE) {
  if ("Group" %in% names(object)) {
    out <- data.frame()
    for (g in unique(object$Group)) {
      my_data <- object[object$Group == g, ]
      m <- .fill_matrix(frame, my_data, column = column, redundant = redundant)
      m$Group <- g
      out <- rbind(out, m)
    }
    out <- out[c("Group", names(out)[names(out) != "Group"])]
  } else {
    out <- .fill_matrix(frame, object, column = column, redundant = redundant)
  }

  out
}


#' @keywords internal
.fill_matrix <- function(frame, object, column = "r", redundant = TRUE) {
  # Find the row of `object` for each cell. Each pair belongs to two cells, and
  # the last value that is assigned to a cell is kept. This is the first row with
  # the direction of the cell, or else the first row with the other direction.
  pairs <- rev(seq_len(nrow(object)))
  x <- object$Parameter1[pairs]
  y <- object$Parameter2[pairs]
  cells <- cbind(
    match(c(y, x), row.names(frame)),
    match(c(x, y), colnames(frame))
  )
  found <- stats::complete.cases(cells)
  rows <- matrix(NA_integer_, nrow(frame), ncol(frame))
  rows[cells[found, , drop = FALSE]] <- c(pairs, pairs)[found]
  frame[] <- object[[column]][rows]

  # Add Parameter column
  frame <- as.data.frame(frame)
  frame$Parameter <- row.names(frame)
  frame <- frame[c("Parameter", names(frame)[names(frame) != "Parameter"])]
  row.names(frame) <- NULL

  # Remove upper triangular
  if (!redundant && is.null(attributes(object)$data2)) {
    frame[-1][lower.tri(frame[-1])] <- NA
    frame <- frame[c(1, ncol(frame):2)]
  }

  frame
}


#' @keywords internal
.create_matrix_list <- function(object, cols = NULL, redundant = FALSE, ...) {
  if (inherits(object, "grouped_easycorrelation")) {
    class(object) <- class(object)[class(object) != "grouped_easycorrelation"]
  }

  if (is.null(cols)) {
    cols <- colnames(object)[
      !colnames(object) %in% c("Group", "Parameter1", "Parameter2")
    ]
  }

  sx <- summary(object = object, redundant = redundant, ...)

  .corr <- sx
  attributes(.corr) <- attributes(.corr)[c("names", "row.names")]
  class(.corr) <- c("easycormatrix", "data.frame")

  lx <- c(
    list(coefficient = .corr),
    attributes(sx)[cols[cols %in% names(attributes(sx))]]
  )

  lx <- lapply(
    lx,
    `attributes<-`,
    value = attributes(.corr)
  )

  names(lx)[1] <- attributes(sx)$coefficient_name

  attributes(lx) <- c(
    attributes(lx),
    class = "easymatrixlist",
    attributes(sx)[
      !names(attributes(sx)) %in%
        c("names", "row.names", "class", "coefficient_name", names(lx))
    ]
  )

  lx
}
