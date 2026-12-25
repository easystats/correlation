#' Correlations within and between groups
#'
#' Decomposes the correlations of numeric variables into a within-group part
#' and a between-group part, for data in which the observations are nested in
#' the levels of a grouping variable (for example repeated measures of
#' participants). The within-group correlations are those of the values
#' centered on their group mean. The between-group correlations are those of
#' the group means, weighted by the number of rows of each group. For
#' `method = "spearman"` and `"kendall"`, each row gets the mean of its group
#' before ranking. The coefficients come from [psych::statsBy()].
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
#'   the number of observations. The p-values come from t-tests and the
#'   intervals from Fisher's z transformation with standard error
#'   `1 / sqrt(df - 1)`. Within groups, `df` is `N - G - 1`, with `N` complete
#'   rows of the pair and `G` groups with data. Between groups, `df` is `G - 2`.
#'   Values that cannot be computed are `NA`, for example between-group
#'   p-values with fewer than 3 groups and between-group intervals with fewer
#'   than 4 groups. The p-values are not adjusted for multiple tests.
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
  # an unused factor level would be an empty group
  if (is.factor(dat[[group]])) {
    dat[[group]] <- droplevels(dat[[group]])
  }

  # `cors = FALSE`: the correlations of the single groups are not needed, and
  # they fail for a group without values in one variable
  stats <- psych::statsBy(dat, group = group, cors = FALSE, method = method)

  observed <- 1 * !is.na(dat[select])
  # within: N - G - 1, where G counts the groups with a complete row of the pair
  groups_within <- Reduce(
    `+`,
    lapply(split.data.frame(observed, dat[[group]], drop = TRUE), function(i) {
      crossprod(i) > 0
    })
  )
  # between: G - 2, where G counts the groups with a mean of both variables
  groups_between <- crossprod(1 * (rowsum(observed, dat[[group]]) > 0))

  out <- list(
    within = .between_within_part(
      stats$rwg,
      crossprod(observed) - groups_within - 1,
      ci,
      select
    ),
    between = .between_within_part(stats$rbg, groups_between - 2, ci, select)
  )
  attr(out, "n_groups") <- length(unique(dat[[group]]))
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


# Matrices of one part (within or between) from its correlations and the df of
# their t-tests. The standard error of Fisher's z is 1 / sqrt(df - 1).
#' @keywords internal
.between_within_part <- function(r, df, ci, vars) {
  r <- .name_matrix(r, vars)
  df[df < 1] <- NA
  p <- 2 * stats::pt(-abs(r * sqrt(df / (1 - r^2))), df)

  df_z <- df - 1
  df_z[which(df_z <= 0)] <- NA
  margin <- stats::qnorm((1 + ci) / 2) / sqrt(df_z)
  out <- list(
    r = r,
    p = p,
    CI_low = tanh(atanh(r) - margin),
    CI_high = tanh(atanh(r) + margin)
  )

  diag(out$p) <- 0
  diag(out$CI_low) <- 1
  diag(out$CI_high) <- 1
  out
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
