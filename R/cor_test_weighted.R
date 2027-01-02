#' @keywords internal
.validate_weights <- function(
  weights,
  n,
  method = "pearson",
  partial = FALSE,
  partial_bayesian = FALSE,
  multilevel = FALSE,
  bayesian = FALSE,
  bootstrap = FALSE,
  winsorize = FALSE,
  ranktransform = FALSE
) {
  if (!is.numeric(weights) || length(weights) != n) {
    insight::format_error(
      "`weights` must be a numeric vector with one value per row of `data`."
    )
  }
  if (any(weights < 0, na.rm = TRUE) || all(is.na(weights) | weights == 0)) {
    insight::format_error(
      "`weights` must be non-negative and not all zero or missing."
    )
  }
  if (!tolower(method) %in% c("pearson", "auto")) {
    insight::format_error(
      "`weights` are available for `method = \"pearson\"` only."
    )
  }
  if (
    !isFALSE(partial) ||
      partial_bayesian ||
      multilevel ||
      bayesian ||
      bootstrap ||
      !isFALSE(winsorize) ||
      ranktransform
  ) {
    insight::format_error(
      "`weights` cannot be combined with `partial`, `partial_bayesian`, `multilevel`, `bayesian`, `bootstrap`, `cluster`, `winsorize`, or `ranktransform`."
    )
  }
  invisible(TRUE)
}

# Weighted Pearson correlation of the rows with a value in x and y. The test
# uses the effective sample size of the weights.
#' @keywords internal
.cor_test_weighted <- function(
  data,
  x,
  y,
  weights,
  ci = 0.95,
  alternative = "two.sided",
  ...
) {
  alternative <- match.arg(alternative, c("two.sided", "less", "greater"))
  rows <- stats::complete.cases(data[[x]], data[[y]])
  var_x <- data[[x]][rows]
  var_y <- data[[y]][rows]
  w <- weights[rows] / sum(weights[rows])

  center_x <- sum(w * var_x)
  center_y <- sum(w * var_y)
  r <- sum(w * (var_x - center_x) * (var_y - center_y)) /
    sqrt(sum(w * (var_x - center_x)^2) * sum(w * (var_y - center_y)^2))

  n_eff <- 1 / sum(w^2)
  df <- n_eff - 2
  out <- data.frame(Parameter1 = x, Parameter2 = y, stringsAsFactors = FALSE)
  out$r <- r
  if (x == y) {
    out$t <- Inf
    out$df_error <- df
    out$p <- 0
    out$CI_low <- 1
    out$CI_high <- 1
  } else {
    out$t <- r * sqrt(df / (1 - r^2))
    out$df_error <- df
    out$p <- switch(
      alternative,
      less = stats::pt(out$t, df),
      greater = stats::pt(out$t, df, lower.tail = FALSE),
      2 * stats::pt(-abs(out$t), df)
    )
    if (n_eff > 3) {
      z <- atanh(r)
      se <- 1 / sqrt(n_eff - 3)
      # as stats::cor.test(): -1 or 1 at the open side
      limits <- tanh(switch(
        alternative,
        less = c(-Inf, z + stats::qnorm(ci) * se),
        greater = c(z - stats::qnorm(ci) * se, Inf),
        z + c(-1, 1) * stats::qnorm((1 + ci) / 2) * se
      ))
      out$CI_low <- limits[1]
      out$CI_high <- limits[2]
    } else {
      out$CI_low <- NA_real_
      out$CI_high <- NA_real_
    }
  }
  out$Method <- "Weighted Pearson"
  out
}
