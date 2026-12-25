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
# intervals of equal width between minimum and maximum, closed on the right.
# As in the Python package 'phik', the first edge is lowered by a relative
# 1e-14, so the minimum is included (and a value on an inner edge counts to the
# upper interval). Other variables are used as categories.
#' @keywords internal
.phik_bin <- function(v, bins) {
  if (is.numeric(v) && length(unique(v)) > bins) {
    first <- min(v) - max(1e-14 * abs(min(v)), .Machine$double.xmin)
    return(cut(v, breaks = seq(first, max(v), length.out = bins + 1)))
  }
  v
}


# Phik (Baak et al., 2020), as in the Python package 'phik': the correlation of
# a bivariate normal distribution, binned uniformly on [-5, 5] with the
# dimensions of the observed table, whose noise-corrected chi-square statistic
# equals the one of the observed table.
#' @keywords internal
.phik_from_chi2 <- function(chi2, tab) {
  n <- sum(tab)
  nr <- nrow(tab)
  nc <- ncol(tab)
  # statistic expected under independence, and its maximum
  pedestal <- (nr - 1) * (nc - 1)
  chi2_max <- n * min(nr - 1, nc - 1)
  if (chi2 <= pedestal) {
    return(0)
  }
  if (chi2 >= chi2_max) {
    return(1)
  }

  a <- seq(-5, 5, length.out = nr + 1)
  b <- seq(-5, 5, length.out = nc + 1)
  indep <- outer(diff(stats::pnorm(a)), diff(stats::pnorm(b)))
  nodes <- expand.grid(a = a, b = b)

  # chi-square distance of the binned bivariate normal from independence
  distance <- function(rho) {
    if (rho == 0) {
      return(0)
    }
    # joint cumulative probabilities on the grid of bin edges
    cdf <- if (rho == 1) {
      stats::pnorm(pmin(nodes$a, nodes$b))
    } else {
      pbivnorm::pbivnorm(nodes$a, nodes$b, rho = rho)
    }
    cdf <- matrix(cdf, nrow = nr + 1)
    cell <- cdf[-1, -1] - cdf[-1, -(nc + 1)] - cdf[-(nr + 1), -1] +
      cdf[-(nr + 1), -(nc + 1)]
    sum(((cell - indep)^2 / indep)[indep > 0])
  }

  ratio <- (chi2_max - pedestal) / distance(1)
  stats::uniroot(
    function(rho) pedestal + ratio * distance(rho) - chi2,
    lower = 0,
    upper = 1,
    tol = 1e-8
  )$root
}
