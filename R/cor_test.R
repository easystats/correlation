#' Correlation test
#'
#' This function performs a correlation test between two variables.
#' You can easily visualize the result using [`plot()`][visualisation_recipe.easycormatrix()] (see examples [**here**](https://easystats.github.io/correlation/reference/visualisation_recipe.easycormatrix.html#ref-examples)).
#'
#' @param data A data frame. Rows with a missing value in `x` or `y` are
#'   dropped before the test, as in [stats::cor.test()]. With `partial` or
#'   `multilevel`, rows with a missing value in the other columns of `data` are
#'   dropped as well, and with `cluster`, rows with a missing cluster value. The
#'   `n_Obs` column of the result gives the number of rows left after these
#'   drops.
#' @param x,y Names of two variables present in the data.
#' @param ci Confidence/Credible Interval level. If `"default"`, then it is
#'   set to `0.95` (`95%` CI).
#' @param method A character string indicating which correlation coefficient is
#'   to be used for the test. One of `"pearson"` (default), `"kendall"`,
#'   `"spearman"` (but see also the `ranktransform` argument), `"biserial"`,
#'   `"polychoric"`, `"tetrachoric"`, `"biweight"`, `"distance"`, `"percentage"`
#'   (for percentage bend correlation), `"blomqvist"` (for Blomqvist's
#'   coefficient), `"hoeffding"` (for Hoeffding's D), `"gamma"`, `"gaussian"`
#'   (for Gaussian Rank correlation) or `"shepherd"` (for Shepherd's Pi
#'   correlation). Setting `"auto"` will attempt at selecting the most relevant
#'   method: Spearman when an ordered factor with three or more levels is paired
#'   with a numeric or logical variable, a factor with two levels, or another
#'   ordered factor, point-biserial if one variable is dichotomous and the other
#'   continuous, and Pearson otherwise, which gives the phi coefficient for two
#'   dichotomous variables. Partial correlations never use Spearman, and
#'   Bayesian correlations always use Pearson. See below the **details** section
#'   for a description of these indices.
#' @param bayesian If `TRUE`, will run the correlations under a Bayesian
#'   framework.
#' @param partial_bayesian If partial correlations under a Bayesian framework
#'   are needed, you will also need to set `partial_bayesian` to `TRUE` to
#'   obtain "full" Bayesian partial correlations. Otherwise, you will obtain
#'   pseudo-Bayesian partial correlations (i.e., Bayesian correlation based on
#'   frequentist partialization).
#' @param include_factors Accepted for compatibility with [correlation()].
#'   The `method` argument determines how `cor_test()` handles factors
#'   supplied as `x` or `y`.
#' @param partial Set to `TRUE` to compute partial correlations, to `"semi"`
#'   to compute semi-partial correlations, or to `FALSE` (default). A
#'   semi-partial correlation adjusts `y` (the second variable of a pair) for
#'   all other variables and leaves `x` unadjusted, so it is not symmetric. It
#'   is available for Pearson correlations, not with `bayesian`, `bootstrap`,
#'   `multilevel` or `partial_bayesian`. Its test is the test of the partial
#'   correlation of the pair (n - 2 - k degrees of freedom), and its confidence
#'   interval is `NA`. `correlation()` computes one direction per pair, so
#'   `as.matrix()`, `as.data.frame(redundant = TRUE)` and
#'   `summary(redundant = TRUE)` stop for semi-partial results. Use
#'   [cor_to_spcor()] with a covariance matrix to obtain semi-partial
#'   correlations in both directions.
#' @param multilevel If `TRUE`, `partial` is set to `TRUE` and `x` and `y` are
#'   each adjusted for the other columns of `data` in a mixed model, with
#'   factors as random intercepts and numeric columns as fixed effects. If
#'   `FALSE` (default), `partial` controls adjustment for covariates. With
#'   `multilevel = FALSE` and `partial = TRUE`, factor covariates enter the
#'   adjustment as fixed effects.
#' @param bayesian_prior For the prior argument, several named values are
#'   recognized: `"medium.narrow"`, `"medium"`, `"wide"`, and `"ultrawide"`.
#'   These correspond to scale values of `1/sqrt(27)`, `1/3`, `1/sqrt(3)` and
#'   `1`, respectively. See the `BayesFactor::correlationBF` function. For
#'   `method = "kendall"`, a numeric scale must be in (0, 2].
#' @param bayesian_ci_method,bayesian_test See arguments in
#'   [`parameters::model_parameters()`] for `BayesFactor` tests. For
#'   `method = "kendall"`, `bayesian_ci_method` must be `"hdi"` or `"eti"`.
#' @param ranktransform If `TRUE`, will rank-transform the variables prior to
#'   estimating the correlation, which is one way of making the analysis more
#'   resistant to extreme values (outliers). Note that, for instance, a
#'   Pearson's correlation on rank-transformed data is equivalent to a
#'   Spearman's rank correlation. Thus, using `ranktransform=TRUE` and
#'   `method="spearman"` is redundant. Nonetheless, it is an easy option to
#'   increase the robustness of the correlation as well as flexible way to
#'   obtain Bayesian or multilevel Spearman-like rank correlations.
#' @param winsorize Another way of making the correlation more "robust" (i.e.,
#'   limiting the impact of extreme values). Can be either `FALSE` or a number
#'   between 0 and 1 (e.g., `0.2`) that corresponds to the desired threshold.
#'   See the [`datawizard::winsorize()`] function for more details.
#' @param bootstrap If `TRUE`, the confidence interval, standard error, and
#'   p-value are obtained from a nonparametric percentile bootstrap instead of
#'   the analytic formulas: rows are resampled with replacement `iterations`
#'   times and the coefficient is recomputed on each resample (with
#'   `partial = TRUE`, each resample is partialled again). See the 'Bootstrap'
#'   section. Not available for Bayesian, full Bayesian partial
#'   (`partial_bayesian`), or multilevel correlations; the interval and p-value
#'   are two-sided, so `alternative` (passed through `...`) must be
#'   `"two.sided"`, the default.
#' @param iterations Number of bootstrap resamples (default `1000`). Only used
#'   when `bootstrap = TRUE` or `cluster` is given.
#' @param cluster Name of a column in `data` identifying clusters of rows
#'   (for example, participants with repeated measures). If given, a cluster
#'   bootstrap is run (`bootstrap` is set to `TRUE`): whole clusters, rather
#'   than rows, are resampled with replacement; rows with a missing cluster
#'   value are dropped. With `partial = TRUE`, the cluster column is not one
#'   of the variables partialled out. See the 'Bootstrap' section.
#' @param verbose Toggle warnings.
#' @param ... Additional arguments (e.g., `alternative`) to be passed to
#'   other methods. See `stats::cor.test` for further details.
#'
#'
#' @inherit correlation details
#' @inherit correlation references
#'
#' @return A data frame of class `easycor_test` with the coefficient, its
#'   confidence interval, the test statistic, and the p-value. Under bootstrap
#'   (`bootstrap = TRUE` or `cluster`), the object also has an `SE` column and
#'   three attributes: `ci_method` (`"bootstrap"` or `"cluster-bootstrap"`),
#'   `iterations` (the number of replicates kept after dropping the failed
#'   ones), and `bootstrap_replicates` (the kept replicate coefficients, from
#'   which `CI_low`, `CI_high`, `SE`, and, except for distance correlation and
#'   Hoeffding's D, `p` are computed). With fewer than three complete
#'   observations the bootstrap is skipped and neither the `SE` column nor
#'   these attributes are added.
#'
#' @examples
#' library(correlation)
#'
#' cor_test(iris, "Sepal.Length", "Sepal.Width")
#' cor_test(iris, "Sepal.Length", "Sepal.Width", method = "spearman")
#' \donttest{
#' # Bootstrap confidence interval, standard error, and p-value
#' cor_test(iris, "Sepal.Length", "Sepal.Width", bootstrap = TRUE, iterations = 200)
#'
#' # Cluster bootstrap: rows of the same cluster are resampled together
#' data <- iris
#' data$id <- rep(1:30, 5)
#' cor_test(data, "Sepal.Length", "Sepal.Width", cluster = "id", iterations = 200)
#'
#' cor_test(iris, "Sepal.Length", "Sepal.Width", method = "kendall")
#' cor_test(iris, "Sepal.Length", "Sepal.Width", method = "biweight")
#' cor_test(iris, "Sepal.Length", "Sepal.Width", method = "distance")
#' cor_test(iris, "Sepal.Length", "Sepal.Width", method = "percentage")
#'
#' if (require("wdm", quietly = TRUE)) {
#'   cor_test(iris, "Sepal.Length", "Sepal.Width", method = "blomqvist")
#' }
#'
#' if (require("Hmisc", quietly = TRUE)) {
#'   cor_test(iris, "Sepal.Length", "Sepal.Width", method = "hoeffding")
#' }
#' cor_test(iris, "Sepal.Length", "Sepal.Width", method = "gamma")
#' cor_test(iris, "Sepal.Length", "Sepal.Width", method = "gaussian")
#' cor_test(iris, "Sepal.Length", "Sepal.Width", method = "shepherd")
#' if (require("BayesFactor", quietly = TRUE)) {
#'   cor_test(iris, "Sepal.Length", "Sepal.Width", bayesian = TRUE)
#' }
#'
#' # Robust (these two are equivalent)
#' cor_test(iris, "Sepal.Length", "Sepal.Width", method = "spearman")
#' cor_test(iris, "Sepal.Length", "Sepal.Width", method = "pearson", ranktransform = TRUE)
#'
#' # Winsorized
#' cor_test(iris, "Sepal.Length", "Sepal.Width", winsorize = 0.2)
#'
#' # Tetrachoric
#' if (require("psych", quietly = TRUE) &&
#'   require("polycor", quietly = TRUE) &&
#'   require("rstanarm", quietly = TRUE)) {
#'   data <- iris
#'   data$Sepal.Width_binary <- ifelse(data$Sepal.Width > 3, 1, 0)
#'   data$Petal.Width_binary <- ifelse(data$Petal.Width > 1.2, 1, 0)
#'   cor_test(data, "Sepal.Width_binary", "Petal.Width_binary", method = "tetrachoric")
#'
#'   # Biserial
#'   cor_test(data, "Sepal.Width", "Petal.Width_binary", method = "biserial")
#'
#'   # Polychoric
#'   data$Petal.Width_ordinal <- as.factor(round(data$Petal.Width))
#'   data$Sepal.Length_ordinal <- as.factor(round(data$Sepal.Length))
#'   cor_test(data, "Petal.Width_ordinal", "Sepal.Length_ordinal", method = "polychoric")
#'
#'   # When one variable is continuous, will run 'polyserial' correlation
#'   cor_test(data, "Sepal.Width", "Sepal.Length_ordinal", method = "polychoric")
#' }
#'
#' # Partial
#' cor_test(iris, "Sepal.Length", "Sepal.Width", partial = TRUE)
#' if (require("lme4", quietly = TRUE)) {
#'   cor_test(iris, "Sepal.Length", "Sepal.Width", multilevel = TRUE)
#' }
#' if (require("rstanarm", quietly = TRUE)) {
#'   cor_test(iris, "Sepal.Length", "Sepal.Width", partial_bayesian = TRUE)
#' }
#' }
#' @export
cor_test <- function(
  data,
  x,
  y,
  method = "pearson",
  ci = 0.95,
  bayesian = FALSE,
  bayesian_prior = "medium",
  bayesian_ci_method = "hdi",
  bayesian_test = c("pd", "rope", "bf"),
  include_factors = FALSE,
  partial = FALSE,
  partial_bayesian = FALSE,
  multilevel = FALSE,
  ranktransform = FALSE,
  winsorize = FALSE,
  bootstrap = FALSE,
  iterations = 1000,
  cluster = NULL,
  verbose = TRUE,
  ...
) {
  # valid matrix checks
  if (!all(x %in% names(data)) || !all(y %in% names(data))) {
    insight::format_error(
      "The names you entered for x and y are not available in the dataset. Make sure there are no typos!"
    )
  }

  if (ci == "default") {
    ci <- 0.95
  }
  if (!isTRUE(partial) && !isFALSE(partial) && !identical(partial, "semi")) {
    insight::format_error("`partial` must be `TRUE`, `FALSE`, or `\"semi\"`.")
  }
  if (isFALSE(partial) && (partial_bayesian || multilevel)) {
    partial <- TRUE
  }

  # one column when x == y
  vars <- unique(c(x, y))

  # "auto" with ordered factors: pick Spearman before factors are converted
  if (
    tolower(method) == "auto" &&
      !bayesian &&
      isFALSE(partial) &&
      any(vapply(data[vars], .is_ordinal, logical(1))) &&
      all(vapply(
        data[vars],
        # a two-level factor or a logical is a 0/1 column, as in `correlation()`
        function(v) {
          is.numeric(v) || is.logical(v) || is.ordered(v) || nlevels(v) == 2
        },
        logical(1)
      ))
  ) {
    method <- "spearman"
  }

  # Bootstrap arguments
  if (!isTRUE(bootstrap) && !isFALSE(bootstrap)) {
    insight::format_error("`bootstrap` must be `TRUE` or `FALSE`.")
  }
  if (!is.null(cluster)) {
    bootstrap <- TRUE
  }
  if (bootstrap) {
    if (bayesian) {
      insight::format_error(
        "Bootstrap confidence intervals are not available for Bayesian correlations (`bayesian = TRUE`)."
      )
    }
    if (partial_bayesian) {
      insight::format_error(
        "Bootstrap confidence intervals are not available for full Bayesian partial correlations (`partial_bayesian = TRUE`)."
      )
    }
    if (multilevel) {
      insight::format_error(
        "Bootstrap confidence intervals are not available for multilevel correlations (`multilevel = TRUE`)."
      )
    }
    iterations <- .validate_iterations(iterations)
    # the bootstrap interval and p-value are two-sided; a one-sided
    # `alternative` passed on to the analytic test would be silently ignored
    # (matched as stats::cor.test() would, so that `alt = "less"` is caught)
    dots <- list(...)
    dots_names <- names(dots)
    if (is.null(dots_names)) {
      dots_names <- character(length(dots))
    }
    is_alternative <- nzchar(dots_names) &
      startsWith("alternative", dots_names)
    if (
      any(is_alternative) &&
        !identical(dots[[which(is_alternative)[1]]], "two.sided")
    ) {
      insight::format_error(
        "Bootstrap confidence intervals are two-sided; `alternative` must be \"two.sided\" (the default) when `bootstrap = TRUE` or `cluster` is given."
      )
    }
    if (!is.null(cluster)) {
      if (
        !is.character(cluster) ||
          length(cluster) != 1L ||
          !cluster %in% names(data)
      ) {
        insight::format_error(
          "`cluster` must be the name of one column in the data."
        )
      }
      if (cluster %in% c(x, y)) {
        insight::format_error(
          "`cluster` must name a column other than `x` and `y`."
        )
      }
      # rows with a missing cluster value cannot be resampled: drop them
      # here so the estimate, `n_Obs`, and the interval use the same rows
      data <- data[!is.na(data[[cluster]]), , drop = FALSE]
    }
  }

  # The integer codes of an unordered factor or of text depend on the order of
  # the levels, so they cannot be correlated
  if (!tolower(method) %in% c("tetra", "tetrachoric", "poly", "polychoric")) {
    for (v in vars) {
      if (.is_unordered_categorical(data[[v]])) {
        insight::format_error(sprintf(
          "`%s` is an unordered factor or text column with three or more values, and its integer codes depend on the order of its levels. Use `correlation(include_factors = TRUE)` to dummy-code it, or convert it to an ordered factor if its levels have an order.",
          v
        ))
      }
    }
  }

  # Make sure factor is no factor
  if (!method %in% c("tetra", "tetrachoric", "poly", "polychoric")) {
    data[vars] <- datawizard::to_numeric(
      data[vars],
      dummy_factors = FALSE
    )
  }

  # However, for poly, we need factors!
  if (
    method %in%
      c("poly", "polychoric") &&
      all(vapply(data[vars], is.numeric, FUN.VALUE = TRUE))
  ) {
    # convert all input to factors, but only if all input currently is numeric
    # we allow mix of numeric and factors
    data[vars] <- datawizard::to_factor(data[vars])
  }

  # count the clusters with a row that enters the coefficient (after the
  # conversions above)
  if (bootstrap && !is.null(cluster)) {
    counted <- if (isTRUE(partial)) {
      .partial_rows(data, x, y, cluster)$coefficient
    } else {
      stats::complete.cases(data[c(x, y, cluster)])
    }
    n_clusters <- length(unique(data[[cluster]][counted]))
    if (n_clusters < 2L) {
      insight::format_error(
        "`cluster` must have at least 2 distinct values among the complete cases."
      )
    }
    if (n_clusters < 20L && isTRUE(verbose)) {
      insight::format_warning(sprintf(
        "`cluster` has only %d distinct values. The accuracy of the cluster bootstrap is driven by the number of clusters, not the number of rows; with fewer than 20 clusters the interval can undercover.",
        n_clusters
      ))
    }
  }

  # semi-partial
  semi <- identical(partial, "semi")
  if (semi) {
    if (!tolower(method) %in% c("pearson", "auto")) {
      insight::format_error(
        "Semi-partial correlations are available for `method = \"pearson\"` only."
      )
    }
    if (bootstrap || multilevel || partial_bayesian || bayesian) {
      insight::format_error(
        paste(
          "Semi-partial correlations are not available with `bayesian`,",
          "`bootstrap`, `cluster`, `multilevel`, or `partial_bayesian`."
        )
      )
    }
  }

  # set default (if not specified)
  if (isTRUE(winsorize)) {
    winsorize <- 0.2
  }

  # Partial, winsorize, rank transform (repeated in each resample of a partial
  # bootstrap)
  data_before_chain <- data
  data <- .cor_test_chain(
    data,
    x,
    y,
    partial = partial,
    multilevel = multilevel,
    partial_bayesian = partial_bayesian,
    winsorize = winsorize,
    ranktransform = ranktransform,
    cluster = cluster,
    verbose = verbose
  )

  # check if enough no. of obs ------------------------------

  # this is a trick in case the number of valid observations is lower than 3
  n_obs <- length(.complete_variable_x(data, x, y))
  invalid <- FALSE
  if (n_obs < 3L) {
    if (isTRUE(verbose)) {
      insight::format_warning(paste(
        x,
        "and",
        y,
        "have less than 3 complete observations. Returning NA."
      ))
    }
    invalid <- TRUE
    original_info <- list(data = data, x = x, y = y)
    data <- datasets::mtcars # Basically use a working dataset so the correlation doesn't fail
    x <- "mpg"
    y <- "disp"
  }

  # Find method
  method <- tolower(method)
  if (method == "auto" && !bayesian) {
    method <- .find_correlationtype(data, x, y)
  }
  if (method == "auto" && bayesian) {
    method <- "pearson"
  }

  # Frequentist
  if (!bayesian) {
    out <- .cor_test_frequentist(data, x, y, ci = ci, method = method, ...)

    # the test of a partial correlation loses one df per covariate parameter
    if (isTRUE(partial) && !multilevel && !partial_bayesian && !invalid) {
      out <- .partial_df(
        out,
        data_before_chain,
        data,
        x,
        y,
        n = n_obs,
        ci = ci,
        method = method,
        cluster = cluster
      )
    }

    # the test of a semi-partial correlation is the test of the partial
    # correlation of the pair
    if (semi && !invalid && x != y) {
      out <- .semi_partial_test(
        out,
        data_before_chain,
        data,
        x,
        y,
        n = n_obs,
        winsorize = winsorize,
        ranktransform = ranktransform,
        cluster = cluster
      )
    }

    # Bootstrap: replace the analytic CI, SE, and p by resampled ones
    if (bootstrap && !invalid) {
      out <- .cor_test_bootstrap(
        out,
        if (isTRUE(partial)) data_before_chain else data,
        x,
        y,
        ci = ci,
        method = method,
        cluster = cluster,
        iterations = iterations,
        partial = isTRUE(partial),
        winsorize = winsorize,
        ranktransform = ranktransform,
        verbose = verbose,
        ...
      )
      # column reordering below drops custom attributes; re-attach at the end
      bootstrap_attributes <- attributes(out)[c(
        "ci_method",
        "iterations",
        "bootstrap_replicates"
      )]
    }

    # Bayesian
  } else if (method %in% c("tetra", "tetrachoric")) {
    insight::format_error(
      "Tetrachoric Bayesian correlations are not supported yet. Get in touch if you want to contribute."
    )
  } else if (method %in% c("poly", "polychoric")) {
    insight::format_error(
      "Polychoric Bayesian correlations are not supported yet. Get in touch if you want to contribute."
    )
  } else if (method %in% c("biserial", "pointbiserial", "point-biserial")) {
    insight::format_error(
      "Biserial Bayesian correlations are not supported yet. Get in touch if you want to contribute."
    )
  } else if (method == "biweight") {
    insight::format_error(
      "Biweight Bayesian correlations are not supported yet. Get in touch if you want to contribute."
    )
  } else if (method == "distance") {
    insight::format_error(
      "Bayesian distance correlations are not supported yet. Get in touch if you want to contribute."
    )
  } else if (
    method %in% c("percentage", "percentage_bend", "percentagebend", "pb")
  ) {
    insight::format_error(
      "Bayesian Percentage Bend correlations are not supported yet. Get in touch if you want to contribute."
    )
  } else if (method %in% c("blomqvist", "median", "medial")) {
    insight::format_error(
      "Bayesian Blomqvist correlations are not supported yet. Check-out the BBcor package (https://github.com/donaldRwilliams/BBcor)."
    )
  } else if (method == "hoeffding") {
    insight::format_error(
      "Bayesian Hoeffding's correlations are not supported yet. Check-out the BBcor package (https://github.com/donaldRwilliams/BBcor)."
    )
  } else if (method == "gamma") {
    insight::format_error(
      "Bayesian gamma correlations are not supported yet. Get in touch if you want to contribute."
    )
  } else if (method %in% c("shepherd", "sheperd", "shepherdspi", "pi")) {
    out <- .cor_test_shepherd(data, x, y, ci = ci, bayesian = TRUE, ...)
  } else {
    out <- .cor_test_bayes(
      data,
      x,
      y,
      ci = ci,
      method = method,
      bayesian_prior = bayesian_prior,
      bayesian_ci_method = bayesian_ci_method,
      bayesian_test = bayesian_test,
      ...
    )
  }

  # Replace by NANs if invalid
  if (isTRUE(invalid)) {
    data <- original_info$data
    out$Parameter1 <- original_info$x
    out$Parameter2 <- original_info$y
    out[!names(out) %in% c("Parameter1", "Parameter2")] <- NA
    # same columns as a bootstrapped row, so correlation() can bind the pairs
    if (bootstrap) {
      out$SE <- NA_real_
    }
  }

  # Number of observations and CI
  out$n_Obs <- n_obs
  out$CI <- ci

  # Reorder columns
  if ("CI_low" %in% names(out)) {
    col_order <- c(
      "Parameter1",
      "Parameter2",
      "r",
      "rho",
      "tau",
      "Dxy",
      "SE",
      "CI",
      "CI_low",
      "CI_high"
    )
    out <- out[c(
      col_order[col_order %in% names(out)],
      setdiff(colnames(out), col_order[col_order %in% names(out)])
    )]
  }

  # Output
  attr(out, "coefficient_name") <- c("rho", "r", "tau", "Dxy")[
    c("rho", "r", "tau", "Dxy") %in% names(out)
  ][1]
  attr(out, "ci") <- ci
  attr(out, "data") <- data
  # lets as.matrix() and summary(redundant = TRUE) refuse to mirror the pair
  if (semi) {
    attr(out, "partial") <- partial
  }
  if (bootstrap && !invalid) {
    attributes(out) <- c(attributes(out), bootstrap_attributes)
  }
  class(out) <- unique(c(
    "easycor_test",
    "easycorrelation",
    "parameters_model",
    class(out)
  ))
  out
}


# Utilities ---------------------------------------------------------------

# Partial, winsorize, and rank transform x and y, in this order
#' @keywords internal
.cor_test_chain <- function(
  data,
  x,
  y,
  partial = FALSE,
  multilevel = FALSE,
  partial_bayesian = FALSE,
  winsorize = FALSE,
  ranktransform = FALSE,
  cluster = NULL,
  verbose = TRUE
) {
  # one column when x == y
  vars <- unique(c(x, y))

  # Partial; a semi-partial correlation adjusts y only
  if (isTRUE(partial) || identical(partial, "semi")) {
    # the cluster column is never a covariate
    covariates <- setdiff(names(data), cluster)
    if (!identical(partial, "semi")) {
      data[[x]] <- .adjust_variable(
        data[setdiff(covariates, y)],
        x,
        multilevel = multilevel,
        bayesian = partial_bayesian
      )
    }
    data[[y]] <- .adjust_variable(
      data[setdiff(covariates, x)],
      y,
      multilevel = multilevel,
      bayesian = partial_bayesian
    )
  }

  # Winsorize
  if (!isFALSE(winsorize) && !is.null(winsorize)) {
    # winsorize the complete cases of x and y in place, keeping the other
    # columns (the cluster column among them) and the incomplete rows
    complete <- stats::complete.cases(data[vars])
    data[complete, vars] <- as.data.frame(
      datawizard::winsorize(
        data[complete, vars],
        threshold = winsorize,
        verbose = verbose
      )
    )
  }

  # Rank transform (i.e., "robust")
  if (ranktransform) {
    data[vars] <- datawizard::ranktransform(
      data[vars],
      sign = FALSE,
      method = "average"
    )
  }

  data
}

# Methods whose test is the t on r with n - 2 df, which drops to n - 2 - k for a
# partial correlation with k covariate parameters
.partial_t_methods <- c(
  "pearson",
  "gaussian",
  "biweight",
  "percentage",
  "percentage_bend",
  "percentagebend",
  "pb",
  "blomqvist",
  "median",
  "medial",
  "gamma"
)

# Test of a semi-partial correlation: t and p of the partial correlation of the
# same pair on n - 2 - k df (the null hypotheses are equivalent). There is no
# CI for a semi-partial correlation.
.semi_partial_test <- function(
  out,
  data_before_chain,
  data,
  x,
  y,
  n,
  winsorize = FALSE,
  ranktransform = FALSE,
  cluster = NULL
) {
  partial_data <- .cor_test_chain(
    data_before_chain,
    x,
    y,
    partial = TRUE,
    winsorize = winsorize,
    ranktransform = ranktransform,
    cluster = cluster,
    verbose = FALSE
  )
  r_partial <- suppressWarnings(stats::cor(
    partial_data[[x]],
    partial_data[[y]],
    use = "complete.obs"
  ))
  k <- .partial_n_covariates(data_before_chain, data, x, y, cluster)
  # the test of the partial correlation; `out` still has the interval of
  # stats::cor.test(), which tells .partial_t_test() the `alternative`
  test <- out
  test$r <- r_partial
  test <- .partial_t_test(test, n = n, k = k)
  out[c("t", "df_error", "p")] <- test[c("t", "df_error", "p")]
  out$CI_low <- NA_real_
  out$CI_high <- NA_real_
  out
}

# Number of parameters the covariates of a partial pair add to the regression:
# the rank of their model matrix (without the intercept) on the rows of the
# coefficient, as lm() would count them
.partial_n_covariates <- function(
  data_before_chain,
  data,
  x,
  y,
  cluster = NULL
) {
  covariates <- setdiff(names(data_before_chain), c(x, y, cluster))
  rows <- stats::complete.cases(data[c(x, y)])
  covariates <- data_before_chain[rows, covariates, drop = FALSE]
  # a column with one value is collinear with the intercept
  varies <- vapply(
    covariates,
    function(v) length(unique(v[!is.na(v)])) > 1L,
    FUN.VALUE = logical(1)
  )
  covariates <- covariates[varies]
  if (ncol(covariates) == 0L) {
    return(0L)
  }
  qr(stats::model.matrix(~., data = covariates))$rank - 1L
}

# Recompute the test of a partial pair from a method in `.partial_t_methods`
.partial_df <- function(
  out,
  data_before_chain,
  data,
  x,
  y,
  n,
  ci = 0.95,
  method = "pearson",
  cluster = NULL
) {
  if (x == y || !method %in% .partial_t_methods) {
    return(out)
  }
  k <- .partial_n_covariates(data_before_chain, data, x, y, cluster)
  .partial_t_test(out, n = n, k = k, ci = ci)
}

# t, p, and Fisher's z CI of a partial correlation with k covariate parameters,
# with the formulas of stats::cor.test() for n - k observations
.partial_t_test <- function(out, n, k, ci = 0.95) {
  r <- out$r
  # stats::cor.test() sets the bound of a one-sided interval to -1 or 1, so its
  # interval tells which `alternative` it tested
  alternative <- if (isTRUE(out$CI_low == -1)) {
    "less"
  } else if (isTRUE(out$CI_high == 1)) {
    "greater"
  } else {
    "two.sided"
  }
  df_resid <- n - 2 - k
  if (df_resid < 1) {
    out[c("t", "p", "CI_low", "CI_high")] <- NA
    out$df_error <- df_resid
    return(out)
  }
  statistic <- r * sqrt(df_resid / (1 - r^2))
  out$t <- statistic
  out$df_error <- df_resid
  out$p <- switch(
    alternative,
    less = stats::pt(statistic, df_resid),
    greater = stats::pt(statistic, df_resid, lower.tail = FALSE),
    2 * stats::pt(-abs(statistic), df_resid)
  )
  if (df_resid < 2) {
    out$CI_low <- NA
    out$CI_high <- NA
  } else {
    z <- atanh(r)
    se <- 1 / sqrt(df_resid - 1)
    ci_vals <- switch(
      alternative,
      less = c(-Inf, z + stats::qnorm(ci) * se),
      greater = c(z - stats::qnorm(ci) * se, Inf),
      z + c(-1, 1) * stats::qnorm((1 + ci) / 2) * se
    )
    ci_vals <- tanh(ci_vals)
    out$CI_low <- ci_vals[1]
    out$CI_high <- ci_vals[2]
  }
  out
}

# Rows of the partial point estimate: `coefficient` (rows with both values)
# and `used` (rows that enter a regression or the coefficient)
#' @keywords internal
.partial_rows <- function(data, x, y, cluster = NULL) {
  columns <- setdiff(names(data), cluster)
  in_regression <- function(var, other) {
    is.numeric(data[[var]]) &
      stats::complete.cases(data[setdiff(columns, other)])
  }
  has_value <- function(var, other) {
    if (is.numeric(data[[var]])) {
      in_regression(var, other)
    } else {
      !is.na(data[[var]])
    }
  }
  coefficient <- has_value(x, y) & has_value(y, x)
  list(
    coefficient = coefficient,
    used = in_regression(x, y) | in_regression(y, x) | coefficient
  )
}

# As `datawizard::adjust(data)[[var]]`, but fitting only the model for `var`
#' @keywords internal
.adjust_variable <- function(data, var, multilevel = FALSE, bayesian = FALSE) {
  if (!is.numeric(data[[var]])) {
    return(data[[var]])
  }
  # inline `var` as a string, so `select` does not pick a column named `var`
  eval(bquote(datawizard::adjust(
    data,
    select = .(var),
    multilevel = multilevel,
    bayesian = bayesian
  )))[[var]]
}

# Unordered factor or text column with at least three distinct values (text
# that holds only numbers is converted by value, not by level order)
#' @keywords internal
.is_unordered_categorical <- function(x) {
  if (is.factor(x) && !is.ordered(x)) {
    return(length(unique(x[!is.na(x)])) >= 3L)
  }
  if (is.character(x)) {
    values <- unique(x[!is.na(x)])
    return(
      length(values) >= 3L &&
        anyNA(suppressWarnings(as.numeric(values)))
    )
  }
  FALSE
}

#' @keywords internal
.cor_test_frequentist <- function(
  data,
  x,
  y,
  ci = 0.95,
  method = "pearson",
  uncertainty = TRUE,
  ...
) {
  # uncertainty = FALSE skips the polycor standard error, which a bootstrap
  # replicate does not use
  if (method %in% c("tetra", "tetrachoric")) {
    .cor_test_tetrachoric(data, x, y, ci = ci, uncertainty = uncertainty, ...)
  } else if (method %in% c("poly", "polychoric")) {
    .cor_test_polychoric(data, x, y, ci = ci, uncertainty = uncertainty, ...)
  } else if (method %in% c("biserial", "pointbiserial", "point-biserial")) {
    .cor_test_biserial(data, x, y, ci = ci, method = method, ...)
  } else if (method == "biweight") {
    .cor_test_biweight(data, x, y, ci = ci, ...)
  } else if (method == "distance") {
    .cor_test_distance(data, x, y, ci = ci, ...)
  } else if (
    method %in% c("percentage", "percentage_bend", "percentagebend", "pb")
  ) {
    .cor_test_percentage(data, x, y, ci = ci, ...)
  } else if (method %in% c("blomqvist", "median", "medial")) {
    .cor_test_blomqvist(data, x, y, ci = ci, ...)
  } else if (method == "hoeffding") {
    .cor_test_hoeffding(data, x, y, ci = ci, ...)
  } else if (method == "somers") {
    .cor_test_somers(data, x, y, ci = ci, ...)
  } else if (method == "gamma") {
    .cor_test_gamma(data, x, y, ci = ci, ...)
  } else if (method == "gaussian") {
    .cor_test_gaussian(data, x, y, ci = ci, ...)
  } else if (method %in% c("shepherd", "sheperd", "shepherdspi", "pi")) {
    .cor_test_shepherd(data, x, y, ci = ci, bayesian = FALSE, ...)
  } else {
    .cor_test_freq(data, x, y, ci = ci, method = method, ...)
  }
}

#' @keywords internal
.complete_variable_x <- function(data, x, y) {
  data[[x]][stats::complete.cases(data[[x]], data[[y]])]
}

#' @keywords internal
.complete_variable_y <- function(data, x, y) {
  data[[y]][stats::complete.cases(data[[x]], data[[y]])]
}
