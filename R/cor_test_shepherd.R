#' @keywords internal
.cor_test_shepherd <- function(data, x, y, ci = 0.95, bayesian = FALSE, ...) {
  data <- data[stats::complete.cases(data[[x]], data[[y]]), , drop = FALSE]
  d <- .robust_bootstrap_mahalanobis(cbind(data[[x]], data[[y]]))
  not_outliers <- d < 6
  data <- data[not_outliers, , drop = FALSE]

  if (bayesian) {
    data[c(x, y)] <- datawizard::ranktransform(
      data[c(x, y)],
      sign = FALSE,
      method = "average"
    )
    out <- .cor_test_bayes(data, x, y, ci = ci)
  } else {
    out <- .cor_test_freq(data, x, y, ci = ci, method = "spearman")
  }
  out$Method <- "Shepherd's Pi"
  out$n_Outliers <- sum(!not_outliers)
  out
}


# Utils -------------------------------------------------------------------

#' @keywords internal
.robust_bootstrap_mahalanobis <- function(data, iterations = 1000) {
  Ms <- replicate(n = iterations, {
    # Draw random numbers from 1:n with replacement
    idx <- sample(nrow(data), replace = TRUE)
    # Resample data
    dat <- data[idx, ]
    # Calculating the Mahalanobis distance for each actual observation using resampled data
    stats::mahalanobis(data, center = colMeans(dat), cov = stats::cov(dat))
  })

  apply(Ms, 1, stats::median)
}
