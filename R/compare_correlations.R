#' Compare correlations between groups
#'
#' Test whether the correlation between two variables differs between two
#' independent groups, for each pair of variables and each pair of groups. The
#' test compares the Fisher z-transformed coefficients (Cohen's *q*), as
#' `psych::r.test()` does for independent correlations.
#'
#' @param data A data frame. A grouped data frame (see
#'   [datawizard::data_group()]) is split by its grouping variable.
#' @param select Names of the variables to correlate. If `NULL` (default), all
#'   numeric columns except `group`.
#' @param group Name of the column that defines the groups, if `data` is not
#'   grouped. It must be one column. Each pair of its values is compared.
#' @param method `"pearson"` (default) or `"spearman"`. For Spearman
#'   coefficients, the variance of the Fisher z-transformed coefficient is
#'   `1.06 / (n - 3)` (Fieller et al., 1957), as in [cor_to_ci()].
#' @param ci Confidence level of the interval of the difference of the
#'   Fisher z-transformed coefficients.
#' @param p_adjust Adjustment of the *p*-values for multiple comparisons, one
#'   of the methods of [stats::p.adjust()]. Defaults to `"holm"`, as in
#'   [correlation()]. The adjustment covers all rows of the result.
#'
#' @return A data frame with one row for each pair of variables and each pair
#'   of groups. The columns are `Group` (the two groups, for example
#'   `"0 - 1"`), `Parameter1`, `Parameter2`, the coefficients `r1` and `r2`
#'   (`rho1` and `rho2` for Spearman), their difference `diff`, the difference
#'   of the Fisher z-transformed coefficients `q` with its confidence interval
#'   (`CI`, `CI_low`, `CI_high`), the test statistic `z`, the *p*-value, and
#'   the sample sizes `n1` and `n2`.
#'
#' @details
#' The groups are independent samples. Correlations that share a group
#' (dependent correlations) are not supported. Each pair of groups is tested
#' for each pair of variables, and missing values are dropped pairwise within
#' a group as in [correlation()]. If a group has three or fewer observations for
#' a pair, `z`, `p`, `CI_low` and `CI_high` are `NA`, and the row does not
#' count in the *p*-value adjustment.
#'
#' @examples
#' compare_correlations(mtcars, select = c("mpg", "hp", "drat"), group = "am")
#'
#' mtcars |>
#'   datawizard::data_group("am") |>
#'   compare_correlations(select = c("mpg", "hp"))
#'
#' @references Fieller, E. C., Hartley, H. O., & Pearson, E. S. (1957). Tests
#'   for rank correlation coefficients. I. Biometrika, 44(3/4), 470-481.
#'
#' @export
compare_correlations <- function(
  data,
  select = NULL,
  group = NULL,
  method = "pearson",
  ci = 0.95,
  p_adjust = "holm"
) {
  method <- match.arg(tolower(method), c("pearson", "spearman"))
  p_adjust <- match.arg(p_adjust, stats::p.adjust.methods)

  # the group variable
  if (inherits(data, "grouped_df")) {
    group <- setdiff(colnames(attributes(data)$groups), ".rows")
    data <- as.data.frame(data)
  }
  if (!is.character(group) || length(group) != 1L || !group %in% names(data)) {
    insight::format_error(
      "`group` must be the name of one column of `data`, or `data` must be grouped by one variable."
    )
  }

  # the variables
  if (is.null(select)) {
    select <- names(data)[vapply(data, is.numeric, logical(1))]
    select <- setdiff(select, group)
  }
  if (!all(select %in% names(data)) || group %in% select) {
    insight::format_error(
      "`select` must name columns of `data` other than `group`."
    )
  }
  if (length(select) < 2L) {
    insight::format_error("Two or more variables are needed in `select`.")
  }

  levels_group <- sort(unique(data[[group]][!is.na(data[[group]])]))
  if (length(levels_group) < 2L) {
    insight::format_error("`group` needs two or more distinct values.")
  }

  # correlations in each group
  per_group <- lapply(levels_group, function(g) {
    rows <- !is.na(data[[group]]) & data[[group]] == g
    out <- correlation(
      data[rows, select, drop = FALSE],
      method = method,
      ci = ci,
      p_adjust = "none",
      verbose = FALSE
    )
    out <- as.data.frame(out)
    coefficient <- intersect(c("r", "rho"), names(out))[1]
    data.frame(
      Parameter1 = out$Parameter1,
      Parameter2 = out$Parameter2,
      r = out[[coefficient]],
      n = out$n_Obs,
      stringsAsFactors = FALSE
    )
  })
  names(per_group) <- as.character(levels_group)

  # Fisher z variance of one coefficient
  variance_factor <- if (method == "spearman") 1.06 else 1
  crit <- stats::qnorm(1 - (1 - ci) / 2)

  rows <- lapply(utils::combn(length(levels_group), 2L, simplify = FALSE), function(i) {
    a <- per_group[[i[1]]]
    b <- per_group[[i[2]]]
    q <- atanh(a$r) - atanh(b$r)
    # no test with three or fewer observations in a group
    n1 <- ifelse(a$n > 3, a$n, NA)
    n2 <- ifelse(b$n > 3, b$n, NA)
    se <- sqrt(variance_factor / (n1 - 3) + variance_factor / (n2 - 3))
    z <- q / se
    data.frame(
      Group = paste(names(per_group)[i], collapse = " - "),
      Parameter1 = a$Parameter1,
      Parameter2 = a$Parameter2,
      r1 = a$r,
      r2 = b$r,
      diff = a$r - b$r,
      q = q,
      CI = ci,
      CI_low = q - crit * se,
      CI_high = q + crit * se,
      z = z,
      p = 2 * stats::pnorm(-abs(z)),
      n1 = a$n,
      n2 = b$n,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  out$p <- stats::p.adjust(out$p, method = p_adjust)
  if (method == "spearman") {
    names(out)[names(out) %in% c("r1", "r2")] <- c("rho1", "rho2")
  }
  row.names(out) <- NULL
  out
}
