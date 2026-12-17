#' @keywords internal
.cor_test_phik <- function(data, x, y, ci = 0.95, bins = 10, ...) {
  insight::check_if_installed("pbivnorm", "for 'phik' correlations")

  var_x <- .complete_variable_x(data, x, y)
  var_y <- .complete_variable_y(data, x, y)

  tab <- table(.phik_bin(var_x, bins), .phik_bin(var_y, bins))
  tab <- tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
  n <- sum(tab)
  dof <- (nrow(tab) - 1) * (ncol(tab) - 1)

  r <- NA_real_
  p <- NA_real_
  if (dof > 0) {
    chi2 <- unname(suppressWarnings(
      stats::chisq.test(tab, correct = FALSE)
    )$statistic)
    p <- stats::pchisq(chi2, dof, lower.tail = FALSE)
    r <- .phik_from_chi2(chi2, tab)
  }

  data.frame(
    Parameter1 = x,
    Parameter2 = y,
    r = r,
    t = NA,
    df_error = dof,
    p = p,
    CI_low = NA,
    CI_high = NA,
    Method = "Phik",
    stringsAsFactors = FALSE
  )
}


# Numeric variables with more than `bins` distinct values are cut into `bins`
# intervals of equal width. Other variables are used as categories.
#' @keywords internal
.phik_bin <- function(v, bins) {
  if (is.numeric(v) && length(unique(v)) > bins) {
    return(cut(v, breaks = bins))
  }
  v
}


# Phik is the correlation of a bivariate normal distribution whose table, with
# the marginals of the observed table, has the same Pearson chi-square
# statistic as the observed table (Baak et al., 2020).
#' @keywords internal
.phik_from_chi2 <- function(chi2, tab) {
  n <- sum(tab)
  p_row <- rowSums(tab) / n
  p_col <- colSums(tab) / n
  indep <- outer(p_row, p_col)
  # standard normal thresholds; +-10 stands for the infinite ends
  a <- c(-10, stats::qnorm(cumsum(p_row)[-length(p_row)]), 10)
  b <- c(-10, stats::qnorm(cumsum(p_col)[-length(p_col)]), 10)
  cells <- expand.grid(i = seq_along(a), j = seq_along(b))

  chi2_binormal <- function(rho) {
    # joint cumulative probabilities on the cells of thresholds
    cdf <- matrix(
      pbivnorm::pbivnorm(a[cells$i], b[cells$j], rho = rho),
      nrow = length(a)
    )
    nr <- nrow(cdf)
    nc <- ncol(cdf)
    cell <- cdf[-1, -1] - cdf[-1, -nc] - cdf[-nr, -1] + cdf[-nr, -nc]
    n * sum((cell - indep)^2 / indep)
  }

  upper <- 0.9999
  if (chi2 >= chi2_binormal(upper)) {
    return(1)
  }
  if (chi2 <= 0) {
    return(0)
  }
  stats::uniroot(
    function(rho) chi2_binormal(rho) - chi2,
    lower = 0,
    upper = upper,
    tol = 1e-8
  )$root
}
