#' Correlation Matrix to (Semi) Partial Correlations
#'
#' Convert a correlation matrix to a (semi)partial correlation matrix. Partial
#' correlations are a measure of the correlation between two variables that
#' remains after controlling for (i.e., "partialling" out) all the other
#' relationships. They can be used for graphical Gaussian models, as they
#' represent the direct interactions between two variables, conditioned on all
#' remaining variables. This means that the squared partial correlation between
#' a predictor X1 and a response variable Y can be interpreted as the proportion
#' of (unique) variance accounted for by X1 relative to the residual or
#' unexplained variance of Y that cannot be accounted by the other variables.
#'
#' The semi-partial correlation is similar to the partial correlation statistic.
#' However, it represents (when squared) the proportion of (unique) variance
#' accounted for by the predictor X1, relative to the total variance of Y. Thus,
#' it might be seen as a better indicator of the "practical relevance" of a
#' predictor, because it is scaled to (i.e., relative to) the total variability
#' in the response variable.
#'
#' @param cor A correlation matrix, or a partial or a semipartial
#'   correlation matrix.
#' @param pcor A correlation matrix, or a partial or a semipartial
#'   correlation matrix.
#' @param cov A covariance matrix (or a vector of the SD of the variables).
#'   Required for semi-partial correlations.
#' @param tol Relative tolerance to detect zero singular values.
#'
#' @return The (semi) partial correlation matrix.
#'
#' @examples
#' cor <- cor(iris[1:4])
#'
#' # Partialize
#' cor_to_pcor(cor)
#' cor_to_spcor(cor, cov = sapply(iris[1:4], sd))
#'
#' # Inverse
#' round(pcor_to_cor(cor_to_pcor(cor)) - cor, 2) # Should be 0
#' @export

cor_to_pcor <- function(cor, tol = .Machine$double.eps^(2 / 3)) {
  UseMethod("cor_to_pcor")
}


#' @export
cor_to_pcor.matrix <- function(cor, tol = .Machine$double.eps^(2 / 3)) {
  cor <- .get_cor(cor, cov = NULL)
  .cor_to_pcor(cor)
}


#' @export
cor_to_pcor.easycormatrix <- function(cor, tol = .Machine$double.eps^(2 / 3)) {
  if (inherits(cor, "matrix")) {
    NextMethod()
  } else {
    .cor_to_pcor_easycormatrix(cor = cor, tol = tol)
  }
}


#' @export

cor_to_pcor.easycorrelation <- function(
  cor,
  tol = .Machine$double.eps^(2 / 3)
) {
  .cor_to_pcor_easycorrelation(cor = cor, tol = tol)
}


# pcor to cor -------------------------------------------------------------

#' @rdname cor_to_pcor
#' @export
pcor_to_cor <- function(pcor, tol = .Machine$double.eps^(2 / 3)) {
  UseMethod("pcor_to_cor")
}


#' @export
pcor_to_cor.matrix <- function(pcor, tol = .Machine$double.eps^(2 / 3)) {
  pcor <- .get_cor(pcor, cov = NULL)
  .pcor_to_cor(pcor)
}


#' @export
pcor_to_cor.easycormatrix <- function(pcor, tol = .Machine$double.eps^(2 / 3)) {
  if (inherits(pcor, "matrix")) {
    NextMethod()
  } else {
    .cor_to_pcor_easycormatrix(pcor = pcor, tol = tol)
  }
}


#' @export
pcor_to_cor.easycorrelation <- function(
  pcor,
  tol = .Machine$double.eps^(2 / 3)
) {
  .cor_to_pcor_easycorrelation(pcor = pcor, tol = tol)
}


# Convenience Functions --------------------------------------------------------

#' @keywords internal
.cor_to_pcor_easycorrelation <- function(
  pcor = NULL,
  cor = NULL,
  tol = .Machine$double.eps^(2 / 3)
) {
  # a partial correlation controls for all other variables
  n_cov <- if (is.null(cor)) 0L else NA_integer_
  if (is.null(cor)) {
    r <- .pcor_to_cor(.get_cor(summary(pcor, redundant = TRUE), cov = NULL))
    cor <- pcor
  } else {
    r <- .cor_to_pcor(.get_cor(summary(cor, redundant = TRUE), cov = NULL))
  }

  # Extract info
  p_adjust <- attributes(cor)$p_adjust
  number_obs <- as.matrix(attributes(summary(cor, redundant = TRUE))$n_Obs[-1])

  # Get Statistics
  if (is.na(n_cov)) {
    n_cov <- ncol(r) - 2L
  }
  n_test <- number_obs
  method <- "Pearson"
  if (any(startsWith(cor$Method, "Weighted"))) {
    n_test[] <- .weighted_effective_n(cor$df_error, n_cov = ncol(r) - 2L - n_cov)
    method <- cor$Method[1]
  }
  stats <- .pcor_stats(r, n = n_test, n_cov = n_cov, ci = attributes(cor)$ci)

  # Replace
  newdata <- data.frame()
  for (i in seq_len(nrow(cor))) {
    row_index <- row.names(r) == cor[i, "Parameter1"]
    col_index <- colnames(r) == cor[i, "Parameter2"]
    newdata <- rbind(
      newdata,
      data.frame(
        r = r[row_index, col_index],
        CI_low = stats$CI_low[row_index, col_index],
        CI_high = stats$CI_high[row_index, col_index],
        t = stats$statistic[row_index, col_index],
        df_error = stats$df[row_index, col_index],
        p = stats$p[row_index, col_index],
        Method = method,
        n_Obs = number_obs[row_index, col_index],
        stringsAsFactors = FALSE
      )
    )
  }

  # Fix for spearman
  if (any(cor$Method %in% c("Spearman", "Kendall"))) {
    newdata$df <- NULL
    if (any(cor$Method == "Spearman")) {
      names(newdata)[names(newdata) == "t"] <- "S"
      newdata$Method <- "Spearman"
    } else {
      names(newdata)[names(newdata) == "t"] <- "z"
      newdata$Method <- "Kendall"
    }
  }

  # Format
  newdata <- cbind(cor[1:2], newdata)
  cor <- cor[, seq_len(ncol(newdata))]
  cor[,] <- newdata
  names(cor) <- names(newdata)

  # P-values adjustments
  cor$p <- stats::p.adjust(cor$p, method = p_adjust, n = nrow(cor))
  attributes(cor)$p_adjust <- p_adjust

  cor
}


# t, p, and Fisher z CI of a correlation matrix `r` that is partial with
# `n_cov` covariate parameters: n - 2 - n_cov degrees of freedom for the t-test
# (as `ppcor::pcor.test()`) and n - n_cov as sample size for the Fisher z CI.
#' @keywords internal
.pcor_stats <- function(r, n, n_cov = 0L, ci = 0.95) {
  dof <- n - 2 - n_cov
  statistic <- r * sqrt(dof / (1 - r^2))
  p <- 2 * stats::pt(abs(statistic), df = dof, lower.tail = FALSE)
  ci_vals <- cor_to_ci(r, n = n - n_cov, ci = ci)
  list(
    statistic = statistic,
    df = dof,
    p = p,
    CI_low = ci_vals$CI_low,
    CI_high = ci_vals$CI_high
  )
}


# The effective sample size of weighted correlations with `n_cov` covariates is
# `df_error + 2 + n_cov`. The conversion needs one value for all pairs.
#' @keywords internal
.weighted_effective_n <- function(df_error, n_cov) {
  n_eff <- df_error[!is.na(df_error)] + 2 + n_cov
  if (!isTRUE(all.equal(min(n_eff), max(n_eff)))) {
    insight::format_error(
      paste(
        "The pairs of weighted correlations have different effective sample",
        "sizes because of missing values. Remove the rows with missing values",
        "before calling `correlation()`."
      )
    )
  }
  n_eff[1]
}


# Revert multilevel partial correlations back to r in correlation()
#' @keywords internal
.pcor_to_cor_params <- function(
  params,
  ci = 0.95,
  method = "pearson",
  tol = .Machine$double.eps^(2 / 3)
) {
  coefficient_name <- intersect(c("r", "rho", "tau"), names(params))[1]
  if (is.na(coefficient_name)) {
    insight::format_error(
      paste0(
        "`multilevel = TRUE` with `partial = FALSE` is not available for `method = \"",
        method,
        "\"`."
      )
    )
  }
  vars <- unique(c(params$Parameter1, params$Parameter2))

  pcor <- diag(length(vars))
  dimnames(pcor) <- list(vars, vars)
  index <- cbind(params$Parameter1, params$Parameter2)
  pcor[index] <- params[[coefficient_name]]
  pcor[index[, 2:1, drop = FALSE]] <- params[[coefficient_name]]

  r <- .pcor_to_cor(pcor, tol = tol)[index]
  n <- params$n_Obs
  p <- cor_to_p(r, n = n, method = "pearson")
  ci_vals <- cor_to_ci(r, n = n, ci = ci)

  out <- data.frame(
    Parameter1 = params$Parameter1,
    Parameter2 = params$Parameter2,
    r = r,
    CI = ci,
    CI_low = ci_vals$CI_low,
    CI_high = ci_vals$CI_high,
    t = p$statistic,
    df_error = n - 2,
    p = p$p,
    Method = params$Method,
    n_Obs = n,
    stringsAsFactors = FALSE
  )
  out$n_Outliers <- params$n_Outliers
  names(out)[names(out) == "r"] <- coefficient_name
  attr(out, "coefficient_name") <- coefficient_name
  out
}


#' @keywords internal
.cor_to_pcor_easycormatrix <- function(
  pcor = NULL,
  cor = NULL,
  tol = .Machine$double.eps^(2 / 3)
) {
  n_cov <- if (is.null(cor)) 0L else NA_integer_
  if (is.null(cor)) {
    r <- .pcor_to_cor(.get_cor(pcor, cov = NULL))
    cor <- pcor
  } else {
    r <- .cor_to_pcor(.get_cor(cor, cov = NULL))
  }

  # Extract info
  if (inherits(cor, "matrix")) {
    return(r)
  }

  p_adjust <- attributes(cor)$p_adjust
  number_obs <- as.matrix(attributes(cor)$n_Obs[-1])
  if (is.na(n_cov)) {
    n_cov <- ncol(r) - 2L
  }
  if (any(startsWith(unlist(attributes(cor)$Method[-1]), "Weighted"), na.rm = TRUE)) {
    df_error <- as.matrix(attributes(cor)$df_error[-1])
    number_obs[] <- .weighted_effective_n(
      df_error[row(df_error) != col(df_error)],
      n_cov = ncol(r) - 2L - n_cov
    )
  }
  stats <- .pcor_stats(r, n = number_obs, n_cov = n_cov, ci = attributes(cor)$ci)
  p <- list(p = stats$p, statistic = stats$statistic)
  ci_vals <- stats
  r <- cbind(data.frame(Parameter = row.names(r)), r)
  row.names(r) <- NULL

  # P-values adjustments
  n_comp <- sum(upper.tri(p$p))
  p$p[upper.tri(p$p)] <- stats::p.adjust(
    p$p[upper.tri(p$p)],
    method = p_adjust,
    n = n_comp
  )
  p$p[lower.tri(p$p)] <- stats::p.adjust(
    p$p[lower.tri(p$p)],
    method = p_adjust,
    n = n_comp
  )
  attributes(cor)$p_adjust <- p_adjust

  # Statistic and p-value
  attributes(cor)$pd <- attributes(cor)$BF <- NULL
  attributes(cor)$p[-1] <- p$p
  attributes(cor)$t[-1] <- p$statistic
  attributes(cor)$df_error[-1] <- stats$df
  attributes(cor)$CI_low[-1] <- ci_vals$CI_low
  attributes(cor)$CI_high[-1] <- ci_vals$CI_high

  attributes(r) <- attributes(cor)
  r
}


#' @keywords internal
.cor_to_pcor <- function(cor, tol = .Machine$double.eps^(2 / 3)) {
  # Get cor
  cor <- .get_cor(cor, cov = NULL)

  # Partial
  inverted <- .invert_matrix(cor, tol = tol)
  out <- -stats::cov2cor(inverted)

  diag(out) <- 1
  out
}


#' @keywords internal
.pcor_to_cor <- function(pcor, tol = .Machine$double.eps^(2 / 3)) {
  # negate off-diagonal entries, then invert
  m <- -pcor
  diag(m) <- -diag(m)

  inverted <- .invert_matrix(m, tol = tol)
  out <- stats::cov2cor(inverted)

  out
}


# Internals ---------------------------------------------------------------

#' @keywords internal
.get_cor <- function(cor = NULL, cov = NULL) {
  # Get Cormatrix
  if (is.null(cor)) {
    if (is.null(cov)) {
      insight::format_error("A correlation or covariance matrix is required.")
    }
    cor <- stats::cov2cor(cov)
  } else if (
    inherits(cor, "easycormatrix") && colnames(cor)[1] == "Parameter"
  ) {
    row.names(cor) <- cor$Parameter
    cor <- as.matrix(cor[-1])
  }
  cor
}
