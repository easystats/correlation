#' @rdname cor_to_pcor
#' @export
cor_to_spcor <- function(
  cor = NULL,
  cov = NULL,
  tol = .Machine$double.eps^(2 / 3)
) {
  UseMethod("cor_to_spcor")
}


#' @export
cor_to_spcor.default <- function(
  cor = NULL,
  cov = NULL,
  tol = .Machine$double.eps^(2 / 3)
) {
  .cor_to_spcor(cor = cor, cov = cov, tol = tol)
}


#' @export
cor_to_spcor.easycormatrix <- function(
  cor = NULL,
  cov = NULL,
  tol = .Machine$double.eps^(2 / 3)
) {
  if (inherits(cor, "matrix")) {
    NextMethod()
  } else {
    .cor_to_spcor_easycormatrix(cor = cor, cov = cov, tol = tol)
  }
}


#' @export
cor_to_spcor.easycorrelation <- function(
  cor = NULL,
  cov = NULL,
  tol = .Machine$double.eps^(2 / 3)
) {
  .cor_to_spcor_easycorrelation(cor = cor, cov = cov, tol = tol)
}


# Internals ---------------------------------------------------------------

# Semi-partial correlation matrix. Entry [i, j] correlates variable i with
# variable j after removing all other variables from variable j only
# (identical to `ppcor::spcor()$estimate`).
#' @keywords internal
.cor_to_spcor <- function(
  cor = NULL,
  cov = NULL,
  tol = .Machine$double.eps^(2 / 3)
) {
  cor <- .get_cor(cor, cov)

  # Semi-partial
  if (is.null(cov)) {
    insight::format_error(
      "Covariance matrix (or vector of SD of variables) needs to be passed for semi-partial correlations."
    )
  } else {
    if (!is.matrix(cov)) {
      # match a named vector of SDs to the variable order of `cor`
      if (!is.null(names(cov)) && !is.null(colnames(cor))) {
        cov <- cov[colnames(cor)]
      }
      cov <- cor_to_cov(cor, sd = cov)
    }
    inverted <- .invert_matrix(cov, tol = tol)
    out <- -stats::cov2cor(inverted) /
      sqrt(diag(cov)) /
      sqrt(abs(diag(inverted) - t(t(inverted^2) / diag(inverted))))
  }

  diag(out) <- 1
  out
}


# Test statistic and p-values of semi-partial correlations. The null
# hypothesis sr = 0 is equivalent to pr = 0 and to a zero regression
# coefficient, so the exact test is the t-test of the partial correlation `pcor`
# with n - k degrees of freedom, where k is the number of variables. No
# confidence interval is returned, because no standard interval exists for a
# semi-partial correlation from summary statistics.
#' @keywords internal
.spcor_stats <- function(pcor, n) {
  dof <- n - ncol(pcor)
  tstat <- pcor * sqrt(dof / (1 - pcor^2))
  list(
    statistic = tstat,
    df = dof,
    p = 2 * stats::pt(abs(tstat), df = dof, lower.tail = FALSE)
  )
}


# Only Pearson correlations can be converted, because the standard deviations
# and the matrix inversion refer to the observed variables.
#' @keywords internal
.check_spcor_pearson <- function(method) {
  method <- unlist(method)
  if (!all(grepl("pearson", method, ignore.case = TRUE))) {
    insight::format_error(
      "Semi-partial correlations are only available for Pearson correlations."
    )
  }
}


#' @keywords internal
.cor_to_spcor_easycorrelation <- function(
  cor,
  cov = NULL,
  tol = .Machine$double.eps^(2 / 3)
) {
  .check_spcor_pearson(cor$Method)
  cormat <- .get_cor(summary(cor, redundant = TRUE), cov = NULL)
  r <- .cor_to_spcor(cormat, cov = cov, tol = tol)

  # Extract info
  p_adjust <- attributes(cor)$p_adjust
  number_obs <- as.matrix(attributes(summary(cor, redundant = TRUE))$n_Obs[-1])
  stats <- .spcor_stats(.cor_to_pcor(cormat), n = number_obs)

  # Replace
  newdata <- data.frame()
  for (i in seq_len(nrow(cor))) {
    row_index <- row.names(r) == cor[i, "Parameter1"]
    col_index <- colnames(r) == cor[i, "Parameter2"]
    newdata <- rbind(
      newdata,
      data.frame(
        r = r[row_index, col_index],
        CI_low = NA_real_,
        CI_high = NA_real_,
        t = stats$statistic[row_index, col_index],
        df_error = stats$df[row_index, col_index],
        p = stats$p[row_index, col_index],
        Method = "Pearson",
        n_Obs = number_obs[row_index, col_index],
        stringsAsFactors = FALSE
      )
    )
  }

  # no confidence intervals when `ci = NULL`
  if (is.null(attr(cor, "ci", exact = TRUE))) {
    newdata[c("CI_low", "CI_high")] <- NULL
  }

  # Format
  newdata <- cbind(cor[1:2], newdata)
  cor <- cor[, seq_len(ncol(newdata))]
  cor[, ] <- newdata
  names(cor) <- names(newdata)

  # P-values adjustments
  cor$p <- stats::p.adjust(cor$p, method = p_adjust, n = nrow(cor))
  attributes(cor)$p_adjust <- p_adjust

  cor
}


#' @keywords internal
.cor_to_spcor_easycormatrix <- function(
  cor,
  cov = NULL,
  tol = .Machine$double.eps^(2 / 3)
) {
  .check_spcor_pearson(attributes(cor)$method)
  if (isFALSE(attributes(cor)$redundant)) {
    insight::format_error(
      "Use `summary(x, redundant = TRUE)` to convert a correlation matrix."
    )
  }
  cormat <- .get_cor(cor, cov = NULL)
  r <- .cor_to_spcor(cormat, cov = cov, tol = tol)

  # Extract info
  p_adjust <- attributes(cor)$p_adjust
  number_obs <- as.matrix(attributes(cor)$n_Obs[-1])
  stats <- .spcor_stats(.cor_to_pcor(cormat), n = number_obs)

  r <- cbind(data.frame(Parameter = row.names(r)), r)
  row.names(r) <- NULL

  # P-values adjustments
  n_comp <- sum(upper.tri(stats$p))
  stats$p[upper.tri(stats$p)] <- stats::p.adjust(
    stats$p[upper.tri(stats$p)],
    method = p_adjust,
    n = n_comp
  )
  stats$p[lower.tri(stats$p)] <- stats::p.adjust(
    stats$p[lower.tri(stats$p)],
    method = p_adjust,
    n = n_comp
  )
  attributes(cor)$p_adjust <- p_adjust

  # Statistic and p-value
  attributes(cor)$pd <- attributes(cor)$BF <- NULL
  attributes(cor)$p[-1] <- stats$p
  attributes(cor)$t[-1] <- stats$statistic
  attributes(cor)$df_error[-1] <- stats$df
  attributes(cor)$CI_low[-1] <- NA_real_
  attributes(cor)$CI_high[-1] <- NA_real_

  attributes(r) <- attributes(cor)
  r
}
