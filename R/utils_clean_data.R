#' @keywords internal
.clean_data <- function(
  data,
  include_factors = TRUE,
  multilevel = FALSE,
  keep_ordinal = FALSE
) {
  if (!multilevel) {
    if (include_factors) {
      # ordered factors become their level ranks, as in `cor_test()`, unless
      # `keep_ordinal`; unordered factors are dummy-coded
      keep <- keep_ordinal & vapply(data, .is_ordinal, logical(1))
      ordered_cols <- vapply(data, is.ordered, logical(1)) & !keep
      data[ordered_cols] <- lapply(data[ordered_cols], as.integer)
      if (any(keep)) {
        data <- do.call(
          cbind,
          lapply(names(data), function(i) {
            if (keep[[i]]) {
              data[i]
            } else {
              datawizard::to_numeric(data[i], dummy_factors = TRUE)
            }
          })
        )
      } else {
        data <- datawizard::to_numeric(data, dummy_factors = TRUE)
      }
    } else {
      data <- data[sapply(data, is.numeric)]
    }
  }
  data
}

# stop with the dropped columns when fewer than two variables remain
#' @keywords internal
.stop_no_pairs <- function(data, include_factors = FALSE) {
  msg <- "At least two numeric variables are needed to compute correlations."
  dropped <- names(data)[!vapply(data, is.numeric, logical(1))]
  if (length(dropped) > 0L) {
    classes <- vapply(
      data[dropped],
      function(i) toString(class(i)),
      character(1)
    )
    msg <- c(
      msg,
      paste0(
        "Dropped because they are not numeric: ",
        toString(paste0("`", dropped, "` (", classes, ")")),
        "."
      )
    )
    can_include <- any(vapply(
      data[dropped],
      function(i) is.factor(i) || is.character(i) || is.logical(i),
      logical(1)
    ))
    msg <- c(
      msg,
      if (!include_factors && can_include) {
        "Use `include_factors = TRUE` to include factors, or convert the columns with `as.numeric()`."
      } else {
        "Convert the columns with `as.numeric()` to include them."
      }
    )
  }
  insight::format_error(msg)
}
