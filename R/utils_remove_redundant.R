#' @keywords internal
.remove_redundant <- function(params) {
  if (
    all(params$Parameter1 %in% params$Parameter2) &&
      all(params$Parameter2 %in% params$Parameter1)
  ) {
    m <- .get_matrix(params)
    m[upper.tri(m, diag = TRUE)] <- NA
    rows_NA <- .get_rows_non_NA(m)
    out <- params[
      !paste0(params$Parameter1, "_", params$Parameter2) %in% rows_NA,
    ]
  } else {
    # Might be some edgecases here
    out <- params
  }

  out <- out[out$Parameter1 != out$Parameter2, ]
  row.names(out) <- NULL
  out
}


#' @keywords internal
.add_redundant <- function(params, data = NULL) {
  # save in case of failure
  original_params <- params

  if (any(grepl("Predictive Power Score", params$Method, fixed = TRUE))) {
    # The predictive power score is not symmetric: a mirrored value would be
    # wrong, so both directions must have been computed
    .check_both_directions(params)
    if (any(params$Parameter1 == params$Parameter2)) {
      return(params)
    }
  } else {
    # inverse parameters
    inversed <- params
    inversed[, c("Parameter1", "Parameter2")] <- params[, c(
      "Parameter2",
      "Parameter1"
    )]
    params <- rbind(params, inversed)
  }

  # get diagonal data
  diagonal <- .create_diagonal(params)

  # skip diagonal if no matching data was found...
  if (ncol(diagonal) != ncol(params)) {
    return(original_params)
  }

  params <- rbind(params, diagonal)

  # Reorder
  if (!is.null(data)) {
    params <- params[
      order(
        match(params$Parameter1, names(data)),
        match(params$Parameter2, names(data))
      ),
    ]
  }

  params
}


#' @keywords internal
.get_rows_non_NA <- function(m) {
  rows <- NULL
  cols <- NULL

  for (col in colnames(m)) {
    for (row in seq_len(nrow(m))) {
      if (!is.na(m[row, col])) {
        rows <- c(rows, row.names(m)[row])
        cols <- c(cols, col)
      }
    }
  }

  paste0(rows, "_", cols)
}

#' @keywords internal
.check_both_directions <- function(params) {
  keys <- paste(params$Group, params$Parameter1, params$Parameter2, sep = "\r")
  inversed <- paste(params$Group, params$Parameter2, params$Parameter1, sep = "\r")
  if (!all(inversed %in% keys)) {
    insight::format_error(
      "The predictive power score is not symmetric, so one direction per pair cannot be mirrored into a full matrix or into redundant rows. Compute both directions first with `correlation(..., redundant = TRUE)`."
    )
  }
}
