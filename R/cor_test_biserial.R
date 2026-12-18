#' @keywords internal
.cor_test_biserial <- function(
  data,
  x,
  y,
  ci = 0.95,
  method = "biserial",
  ...
) {
  prepared <- .biserial_variables(data, x, y)
  data <- prepared$data
  binary <- prepared$binary
  continuous <- prepared$continuous

  # Get biserial or point-biserial correlation
  if (method == "biserial") {
    out <- .cor_test_biserial_biserial(
      data,
      x,
      y,
      continuous,
      binary,
      ci,
      ...
    )
  } else {
    out <- .cor_test_biserial_pointbiserial(
      data,
      x,
      y,
      continuous,
      binary,
      ci,
      ...
    )
  }

  out
}


#' @keywords internal
.biserial_variables <- function(data, x, y) {
  # valid matrix
  if (.vartype(data[[x]])$is_binary && !.vartype(data[[y]])$is_binary) {
    binary <- x
    continuous <- y
  } else if (.vartype(data[[y]])$is_binary && !.vartype(data[[x]])$is_binary) {
    binary <- y
    continuous <- x
  } else {
    insight::format_error(
      "Biserial and point-biserial correlations can only be applied for one dichotomous and one continuous variables."
    )
  }

  # Rescale to 0-1
  if (
    .vartype(data[[binary]])$is_factor || .vartype(data[[binary]])$is_character
  ) {
    data[[binary]] <- as.numeric(as.factor(data[[binary]]))
  }

  data[[binary]] <- as.vector(
    (data[[binary]] - min(data[[binary]], na.rm = TRUE)) /
      (diff(range(data[[binary]], na.rm = TRUE), na.rm = TRUE))
  )

  list(data = data, binary = binary, continuous = continuous)
}


#' @keywords internal
.cor_test_biserial_pointbiserial <- function(
  data,
  x,
  y,
  continuous,
  binary,
  ci,
  ...
) {
  out <- .cor_test_freq(
    data,
    continuous,
    binary,
    ci = ci,
    method = "pearson",
    ...
  )
  names(out)[names(out) == "r"] <- "rho"
  out$Parameter1 <- x
  out$Parameter2 <- y
  out$Method <- "Point-biserial"

  out
}


#' @keywords internal
.cor_test_biserial_biserial <- function(
  data,
  x,
  y,
  continuous,
  binary,
  ci,
  ...
) {
  var_x <- .complete_variable_x(data, continuous, binary)
  var_y <- .complete_variable_y(data, continuous, binary)
  n <- length(var_x)

  m1 <- mean(var_x[var_y == 1])
  m0 <- mean(var_x[var_y == 0])
  quan <- mean(var_y)
  p <- 1 - quan
  zp <- stats::dnorm(stats::qnorm(quan))

  r <- (((m1 - m0) * (p * quan / zp)) / stats::sd(var_x))

  # The biserial is the point-biserial times a constant set by the split and n,
  # so its CI is the point-biserial CI times that constant (capped at -1 and
  # 1), and its test of zero is the point-biserial test (Schmidt & Hunter, 2015,
  # ch. 3).
  pointbiserial <- .cor_test_biserial_pointbiserial(
    data,
    x,
    y,
    continuous,
    binary,
    ci,
    ...
  )
  correction <- sqrt(p * quan) / zp * sqrt((n - 1) / n)
  ci_low <- min(1, max(-1, pointbiserial$CI_low * correction))
  ci_high <- min(1, max(-1, pointbiserial$CI_high * correction))

  data.frame(
    Parameter1 = x,
    Parameter2 = y,
    rho = r,
    t = pointbiserial$t,
    df_error = pointbiserial$df_error,
    p = pointbiserial$p,
    CI_low = ci_low,
    CI_high = ci_high,
    Method = "Biserial",
    stringsAsFactors = FALSE
  )
}
