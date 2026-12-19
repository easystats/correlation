#' Correlations within and between groups
#'
#' Decomposes the correlations of numeric variables into a within-group part
#' and a between-group part, for data in which the observations are nested in
#' the levels of a grouping variable (for example repeated measures of
#' participants). The within-group correlations are those of the values
#' centered on their group mean. The between-group correlations are those of
#' the group means. The function wraps [psych::statsBy()].
#'
#' @param data A data frame.
#' @param group Name of the grouping variable in `data`.
#' @param select Names of the numeric variables to correlate. By default, all
#'   numeric columns except `group`.
#' @param method Correlation method, one of `"pearson"`, `"spearman"`, or
#'   `"kendall"`.
#' @param ci Confidence level of the intervals.
#'
#' @return A list of class `cor_between_within` with the elements `within` and
#'   `between`. Each element is a list of the square matrices `r` (correlation
#'   coefficients), `p` (p-values), `CI_low` and `CI_high` (confidence
#'   limits). The attributes `n_groups` and `n_obs` give the number of groups and
#'   the number of observations. The p-values and confidence intervals are
#'   those of [psych::statsBy()]. They are not adjusted for multiple tests.
#'   With few groups, the between-group intervals can be `NaN`.
#'
#' @details Both sets of correlations are descriptive of one grouping variable.
#' For the correlation of two variables adjusted for a random factor, use the
#' argument `random_factors` of [cor_test()] and [correlation()].
#'
#' @seealso [cor_test()], [correlation()]
#'
#' @examplesIf requireNamespace("psych", quietly = TRUE)
#' res <- cor_between_within(iris, group = "Species")
#' res$within$r
#' res$between$r
#'
#' @references
#' Revelle, W. psych: Procedures for Psychological, Psychometric, and
#' Personality Research. <https://CRAN.R-project.org/package=psych>
#'
#' @export
cor_between_within <- function(
  data,
  group,
  select = NULL,
  method = "pearson",
  ci = 0.95
) {
  insight::check_if_installed("psych")
  method <- match.arg(method, c("pearson", "spearman", "kendall"))
  select <- .check_between_within(data, group, select, ci)

  dat <- as.data.frame(data[c(select, group)])
  dat <- dat[!is.na(dat[[group]]), , drop = FALSE]

  stats <- psych::statsBy(
    dat,
    group = group,
    cors = TRUE,
    method = method,
    alpha = 1 - ci
  )

  out <- list(
    within = .stats_by_part(stats, "wg", select),
    between = .stats_by_part(stats, "bg", select)
  )
  attr(out, "n_groups") <- as.integer(stats$nG[[1L]])
  attr(out, "n_obs") <- nrow(dat)
  attr(out, "method") <- method
  attr(out, "ci") <- ci
  class(out) <- "cor_between_within"
  out
}


# Validate the arguments of `cor_between_within()` and return the variables
#' @keywords internal
.check_between_within <- function(data, group, select, ci) {
  if (!is.data.frame(data)) {
    insight::format_error("`data` must be a data frame.")
  }
  if (!is.character(group) || length(group) != 1L || !group %in% names(data)) {
    insight::format_error("`group` must be the name of one column in `data`.")
  }
  if (!is.numeric(ci) || length(ci) != 1L || is.na(ci) || ci <= 0 || ci >= 1) {
    insight::format_error("`ci` must be a number between 0 and 1.")
  }
  .between_within_vars(data, group, select)
}

#' @keywords internal
.between_within_vars <- function(data, group, select) {
  if (is.null(select)) {
    select <- names(data)[vapply(data, is.numeric, logical(1))]
  }
  numeric_cols <- all(select %in% names(data)) &&
    all(vapply(data[select], is.numeric, logical(1)))
  if (!numeric_cols) {
    insight::format_error("`select` must name numeric columns of `data`.")
  }
  select <- setdiff(unique(select), group)
  if (length(select) < 2L) {
    insight::format_error("At least two numeric variables are needed.")
  }
  select
}


# Convert one part (within "wg" or between "bg") of a `psych::statsBy()` object
# to matrices
#' @keywords internal
.stats_by_part <- function(stats, part, vars) {
  r <- stats[[paste0("r", part)]]
  p <- stats[[paste0("p", part)]]
  ci <- stats[[paste0("ci.", part)]][["r.ci"]]

  r <- .name_matrix(r, vars)
  p <- .name_matrix(p, vars)
  diag(p) <- 0

  # the rows of the interval table follow the upper triangle, row by row
  idx <- utils::combn(length(vars), 2L)
  limits <- list(CI_low = "lower", CI_high = "upper")
  ci_mat <- lapply(limits, function(col) {
    m <- matrix(NA_real_, length(vars), length(vars), dimnames = dimnames(r))
    diag(m) <- 1
    values <- as.numeric(ci[[col]])
    m[t(idx)] <- values
    m[t(idx[2:1, , drop = FALSE])] <- values
    m
  })

  c(list(r = r, p = p), ci_mat)
}

#' @keywords internal
.name_matrix <- function(m, vars) {
  m <- as.matrix(m)
  dimnames(m) <- list(vars, vars)
  m
}

#' @export
print.cor_between_within <- function(x, digits = 2, ...) {
  cat("Within-group correlations (", attr(x, "n_obs"), " observations, ",
      attr(x, "n_groups"), " groups)\n", sep = "")
  print(round(x$within$r, digits))
  cat("\nBetween-group correlations\n")
  print(round(x$between$r, digits))
  invisible(x)
}
