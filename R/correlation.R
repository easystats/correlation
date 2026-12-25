#' Correlation Analysis
#'
#' Performs a correlation analysis.
#' You can easily visualize the result using [`plot()`][visualisation_recipe.easycormatrix()]
#' (see examples [**here**](https://easystats.github.io/correlation/reference/visualisation_recipe.easycormatrix.html#ref-examples)).
#'
#' @param data A data frame.
#' @param data2 An optional data frame. If specified, all pair-wise correlations
#'   between the variables in `data` and `data2` will be computed.
#' @param select,select2 (Ignored if `data2` is specified.) Optional names
#'   of variables that should be selected for correlation. Instead of providing
#'   the data frames with those variables that should be correlated, `data`
#'   can be a data frame and `select` and `select2` are (quoted) names
#'   of variables (columns) in `data`. `correlation()` will then
#'   compute the correlation between `data[select]` and
#'   `data[select2]`. If only `select` is specified, all pairwise
#'   correlations between the `select` variables will be computed. This is
#'   a "pipe-friendly" alternative way of using `correlation()` (see
#'   'Examples').
#' @param rename In case you wish to change the names of the variables in
#'   the output, these arguments can be used to specify these alternative names.
#'   Note that the number of names should be equal to the number of columns
#'   selected. Ignored if `data2` is specified.
#' @param p_adjust Correction method for frequentist correlations. Can be one of
#'   `"holm"` (default), `"hochberg"`, `"hommel"`,
#'   `"bonferroni"`, `"BH"`, `"BY"`, `"fdr"` or `"none"`. See
#'   [stats::p.adjust()] for further details.
#' @param redundant Should the data include redundant rows (where each given
#'   correlation is repeated two times).
#' @param verbose Toggle warnings.
#' @param standardize_names This option can be set to `TRUE` to run
#'   [insight::standardize_names()] on the output to get standardized column
#'   names. This option can also be set globally by running
#'   `options(easystats.standardize_names = TRUE)`.
#' @param missing How should missing values be treated? If `"keep_pairwise"`
#'   (default) then the correlation between each pair of variables is computed
#'   using all complete pairs of observations on those variables. If
#'   `"keep_complete"` then missing values are handled by case-wise deletion,
#'   and correlations are computed using only observations with full data (based
#'   on `data2`/`select`/`select2` when applicable).
#' @param include_factors When `multilevel = FALSE`, `TRUE` includes factors
#'   as variables to correlate. Ordered factors become their level ranks, and
#'   other factors become one 0/1 column per level (for example,
#'   `Species.setosa`). Polychoric and biserial correlations are the
#'   exceptions (biserial uses a dichotomous factor as one numeric column).
#'   `FALSE` (default) selects numeric columns. The function retains factors for polychoric
#'   correlations and enables factor inclusion if the input has no numeric
#'   columns or has at most two columns including a factor. With
#'   `multilevel = TRUE`, factors serve as grouping variables regardless of
#'   `include_factors`.
#' @param multilevel If `TRUE`, adjust the variables using random intercepts
#'   for factor covariates. If `FALSE` (default), factor handling follows
#'   `include_factors`.
#' @inheritParams cor_test
#'
#' @details
#'
#' \subsection{Correlation Types}{
#' - **Pearson's correlation**: This is the most common correlation
#' method. It corresponds to the covariance of the two variables normalized
#' (i.e., divided) by the product of their standard deviations.
#'
#' - **Spearman's rank correlation**: A non-parametric measure of rank
#' correlation (statistical dependence between the rankings of two variables).
#' The Spearman correlation between two variables is equal to the Pearson
#' correlation between the rank values of those two variables; while Pearson's
#' correlation assesses linear relationships, Spearman's correlation assesses
#' monotonic relationships (whether linear or not). Confidence Intervals (CI)
#' for Spearman's correlations are computed using the Fieller et al. (1957)
#' correction (see Bishara and Hittner, 2017).
#'
#' - **Kendall's rank correlation**: In the normal case, the Kendall correlation
#' is preferred than the Spearman correlation because of a smaller gross error
#' sensitivity (GES) and a smaller asymptotic variance (AV), making it more
#' robust and more efficient. However, the interpretation of Kendall's tau is
#' less direct than that of Spearman's rho, in the sense that it quantifies the
#' difference between the percentage of concordant and discordant pairs among
#' all possible pairwise events. Confidence Intervals (CI) for Kendall's
#' correlations are computed using the Fieller et al. (1957) correction (see
#' Bishara and Hittner, 2017).
#'
#'   The p-values for Spearman's and Kendall's correlations are asymptotic
#'   (`exact = FALSE` in [stats::cor.test()]); use `exact = TRUE` for exact
#'   p-values. Very small p-values may be reported as 0.
#'
#' - **Biweight midcorrelation**: A measure of similarity that is
#' median-based, instead of the traditional mean-based, thus being less
#' sensitive to outliers. It can be used as a robust alternative to other
#' similarity metrics, such as Pearson correlation (Langfelder & Horvath,
#' 2012).
#'
#' - **Distance correlation**: Distance correlation measures both
#' linear and non-linear association between two random variables or random
#' vectors. This is in contrast to Pearson's correlation, which can only detect
#' linear association between two random variables.
#'
#' - **Percentage bend correlation**: Introduced by Wilcox (1994), it
#' is based on a down-weight of a specified percentage of marginal observations
#' deviating from the median (by default, `20%`).
#'
#' - **Shepherd's Pi correlation**: Equivalent to a Spearman's rank
#' correlation after outliers removal (by means of bootstrapped Mahalanobis
#' distance). `n_Obs` counts the complete pairs before outlier removal, and
#' `n_Outliers` counts the pairs removed as outliers. For multilevel
#' correlations, these counts describe the residual pairs of the partial
#' correlation step. `n_Outliers` is `NA` for diagonal entries with
#' `redundant = TRUE`.
#'
#' - **Blomqvist’s coefficient**: The Blomqvist’s coefficient (also
#' referred to as Blomqvist's Beta or medial correlation; Blomqvist, 1950) is a
#' median-based non-parametric correlation that has some advantages over
#' measures such as Spearman's or Kendall's estimates (see Shmid & Schimdt,
#' 2006). It is computed by `wdm::wdm()`, which splits each variable at its
#' median by average rank (observations with rank at or below `(n + 1) / 2` go
#' in the lower half), so when an observation sits exactly at the split (an odd
#' number of rows, or ties spanning the median) the coefficient is not exactly
#' sign-symmetric.
#'
#' - **Hoeffding’s D**: The Hoeffding’s D statistics is a
#' non-parametric rank based measure of association that detects more general
#' departures from independence (Hoeffding 1948), including non-linear
#' associations. Hoeffding’s D varies between -0.5 and 1 (if there are no tied
#' ranks, otherwise it can have lower values), with larger values indicating a
#' stronger relationship between the variables.
#'
#' - **Somers’ D**: The Somers’ D statistics is a non-parametric rank
#' based measure of association between a binary variable and a continuous
#' variable, for instance, in the context of logistic regression the binary
#' outcome and the predicted probabilities for each outcome. Usually, Somers' D
#' is a measure of ordinal association, however, this implementation it is
#' limited to the case of a binary outcome.
#'
#' - **Point-Biserial and biserial correlation**: Correlation
#' coefficient used when one variable is continuous and the other is dichotomous
#' (binary). Point-Biserial is equivalent to a Pearson's correlation, while
#' Biserial should be used when the binary variable is assumed to have an
#' underlying continuity. For example, anxiety level can be measured on a
#' continuous scale, but can be classified dichotomously as high/low. The
#' biserial correlation is the point-biserial times a constant set by the
#' split and the sample size, so its CI is the point-biserial CI times that
#' constant (capped at -1 and 1), and its t and p-value are those of the
#' point-biserial (Schmidt & Hunter, 2015, ch. 3).
#'
#' - **Chatterjee's xi**: `method = "xi"` (or `"chatterjee"`) measures to what
#' extent `y` is a function of `x`, including nonlinear and non-monotonic
#' functions (Chatterjee, 2021). It is 0 for independent variables and tends to
#' 1 if `y` is a measurable function of `x`, with a maximum below 1 in small
#' samples. It is not symmetric: `cor_test(x = "a", y = "b")` is xi of `b` as
#' a function of `a`. In `correlation()`, each row is xi of the second
#' parameter as a function of the first, and each pair is reported in one
#' direction. With `redundant = TRUE`, both directions are computed, and the
#' p-values are adjusted over all of them. Matrices (`as.matrix()`,
#' `summary(redundant = TRUE)`) need such a redundant result. Their cells are
#' xi of the column variable as a function of the row variable. The
#' coefficient can be slightly negative. The p-value is the one-sided
#' asymptotic test of independence of the XICOR package, and the CI is `NA`,
#' because the standard deviation of the XICOR package holds under
#' independence and the bootstrap is not consistent for xi (Lin & Han, 2024).
#' It needs the XICOR package.
#'
#' - **Gamma correlation**: The Goodman-Kruskal gamma statistic is
#' similar to Kendall's Tau coefficient. It is relatively robust to outliers and
#' deals well with data that have many ties.
#'
#' - **Winsorized correlation**: Correlation of variables that have
#' been formerly Winsorized, i.e., transformed by limiting extreme values to
#' reduce the effect of possibly spurious outliers.
#'
#' - **Gaussian rank Correlation**: The Gaussian rank correlation
#' estimator is a simple and well-performing alternative for robust rank
#' correlations (Boudt et al., 2012). It is based on the Gaussian quantiles of
#' the ranks.
#'
#' - **Polychoric correlation**: Correlation between two theorized
#' normally distributed continuous latent variables, from two observed ordinal
#' variables.
#'
#' - **Tetrachoric correlation**: Special case of the polychoric
#' correlation applicable when both observed variables are dichotomous.
#'
#'   The CIs of polychoric, polyserial and tetrachoric correlations are
#'   Fisher-z intervals from the standard error of [polycor::polychor()] or
#'   [polycor::polyserial()] (the two-step fit's, or the maximum likelihood
#'   fit's when the two-step fit gives none). Their t and p-value are those of
#'   the Pearson correlation of the observed codes, which is zero exactly when
#'   the latent correlation is. The test and the CI come from different
#'   approximations, so near the 0.05 level the CI can include zero when
#'   p < .05, or exclude it when p > .05. The CI is `NA` when polycor gives no
#'   standard error. With `bootstrap = TRUE`, the CI and p-value of these
#'   methods come from the resamples instead.
#' }
#'
#' \subsection{Partial Correlation}{
#' **Partial correlations** are estimated as the correlation between two
#' variables after adjusting for the (linear) effect of one or more other
#' variable. The correlation test is then run on the residuals. For methods
#' tested with a t-statistic on n - 2 degrees of freedom (Pearson, Gaussian
#' rank, biweight, percentage bend, Blomqvist, gamma), the degrees of freedom
#' are reduced by the number of covariate parameters (a factor counts one per
#' level after the first). With complete data, the t- and p-values of Pearson
#' partial correlations (before `p_adjust`) then match `ppcor` and the
#' coefficient test of a linear model. Other methods, and Bayesian and
#' multilevel partial correlations, treat the residuals as a new dataset, so
#' their test statistics, p-values, CIs and BFs (but *not* the correlation
#' coefficient) can differ from other implementations. Such partial
#' correlations can be represented as Gaussian Graphical Models (GGM), an
#' increasingly popular tool in psychology. A GGM traditionally include a set of
#' variables depicted as circles ("nodes"), and a set of lines that visualize
#' relationships between them, which thickness represents the strength of
#' association (see Bhushan et al., 2019).
#'
#' **Multilevel correlations** are a special case of partial correlations where
#' the variable to be adjusted for is a factor and is included as a random
#' effect in a mixed model (note that the remaining continuous variables of the
#' dataset will still be included as fixed effects, similarly to regular partial
#' correlations). The model is a random intercept model, i.e. the multilevel
#' correlation is adjusted for `(1 | groupfactor)`.That said, there is an
#' important difference between using `cor_test()` and `correlation()`: If you
#' set `multilevel=TRUE` in `correlation()` but `partial` is set to `FALSE` (as
#' per default), then a back-transformation from partial to non-partial
#' correlation will be attempted (through [`pcor_to_cor()`][pcor_to_cor]).
#' However, this is not possible when using `cor_test()` so that if you set
#' `multilevel=TRUE` in it, the resulting correlations are partial one. Note
#' that for Bayesian multilevel correlations, if `partial = FALSE`, the back
#' transformation will also recompute *p*-values based on the new *r* scores,
#' and will drop the Bayes factors (as they are not relevant anymore). To keep
#' Bayesian scores, set `partial = TRUE`.
#'
#' To compute a multilevel correlation, each variable is regressed on the
#' remaining numeric variables with a random intercept for each factor (see
#' [datawizard::adjust()], with `multilevel = TRUE`). The residuals of these
#' models are then correlated with Pearson's r. For one grouping factor and no
#' other numeric variable, this is the repeated-measures (within-group)
#' correlation (Bakdash & Marusich, 2017), which is close to correlating the
#' group-mean-centered values. The residuals of a random intercept model
#' differ slightly from group-mean-centered values, because the group means
#' are shrunk toward the grand mean. A dichotomous variable coded 0/1 is
#' treated as any other numeric variable: its residuals are continuous, so the
#' result is the Pearson correlation of the within-group deviations (the
#' proportion of ones in a group is subtracted from each value). For a
#' point-biserial correlation of the observed values, use `method = "pointbiserial"` without
#' `multilevel`.
#' }
#'
#' \subsection{Notes}{
#' Spearman correlations when `bayesian=TRUE`: These are technically Pearson
#' Bayesian correlations of rank transformed data, rather than pure Bayesian
#' rank correlations (which have different priors).
#'
#' Kendall correlations when `bayesian=TRUE` follow van Doorn et al. (2018).
#' The prior on tau comes from a stretched beta prior on the Pearson
#' correlation, with alpha = 1/scale (as in `BayesFactor::correlationBF()`).
#' `tau` is the posterior median and `BF` the Savage-Dickey Bayes factor. Ties
#' are not corrected for.
#' }
#'
#' \subsection{Bootstrap confidence intervals}{
#' With `bootstrap = TRUE`, or when `cluster` names a column, the confidence
#' interval, standard error, and p-value of every non-Bayesian method are
#' obtained by resampling instead of from the analytic formulas above. Without
#' `partial`, the rows with complete data on both variables (and on `cluster`,
#' if given) are resampled with replacement `iterations` times, or, with
#' `cluster`, whole clusters of such rows are, and the coefficient is
#' recomputed on each resample.
#' `CI_low` and `CI_high` are the `(1 - ci) / 2` and
#' `1 - (1 - ci) / 2` quantiles of the replicates (the percentile interval;
#' Efron & Tibshirani, 1993, section 13.3, pp. 170-171); `SE` is the standard
#' deviation of the replicates (Efron & Tibshirani, 1993, eq. 6.6, p. 47); and
#' `p` is the two-sided achieved significance level of the same replicate
#' distribution, `2 * min(sum(t <= 0) + 1, sum(t >= 0) + 1) / (B + 1)` capped
#' at 1, where `t` are the `B` kept replicates (Efron & Tibshirani, 1993,
#' section 15.4, pp. 214-215; the `+ 1` form is the Monte Carlo p-value of
#' Davison & Hinkley, 1997, eq. 4.11, p. 141). This p-value tests whether the
#' population coefficient is 0. It is approximate, somewhat above nominal in
#' small samples, and can never be smaller than `2 / (iterations + 1)`; the
#' `+ 1` makes it slightly conservative relative to the percentile interval,
#' so near the boundary an interval that excludes 0 can go with a `p` just
#' above `1 - ci`. The analytic test statistic and its degrees of freedom are
#' set to `NA`.
#'
#' Distance correlation and Hoeffding's D are degenerate under independence,
#' so the bootstrap cannot test whether they are 0: their `p` is `NA` under
#' bootstrap (use the analytic test instead), and their interval and standard
#' error are reliable only when an association is present.
#'
#' Replicates on which the coefficient cannot be computed (for instance, a
#' resample in which a variable is constant or loses a category) are dropped
#' with a warning naming the number kept; if fewer than half survive, an
#' error is raised. In `correlation()`, this warning is shown for the first
#' pair only, as for every other warning it raises. Without `partial`, the
#' `winsorize` and `ranktransform` transformations are applied once, to the
#' full data, before resampling.
#'
#' With `partial = TRUE`, each resample is partialled again (the `cluster`
#' column is never a covariate), then winsorized and rank transformed if
#' requested. Rows that enter neither the regressions nor the coefficient are
#' not resampled. This is slower than a bootstrap without `partial`.
#'
#' The cluster bootstrap (`cluster`) resamples whole clusters, so the
#' dependence within a cluster (repeated measures of one participant, say)
#' is kept intact. Its accuracy is driven by the number of clusters, not the
#' number of rows: a warning is raised below 20 clusters, and very unequal
#' cluster sizes lower the coverage of the interval (Davison & Hinkley, 1997,
#' section 3.8, pp. 100-102; Field & Welsh, 2007, section 3.3, p. 383, whose
#' cluster bootstrap this is). Giving each row its own cluster, numbered in
#' row order, reproduces the plain bootstrap's replicates (the result is still
#' labelled `"cluster-bootstrap"` and the fewer-than-20-clusters warning
#' applies).
#'
#' In `correlation()` with `p_adjust = "holm"` (the default) or
#' `"bonferroni"`, adjusted p-values cannot fall below
#' `2 * m / (iterations + 1)` for `m` pairs, so with many pairs raise
#' `iterations` (to at least `2 * m / alpha` for a threshold `alpha`) or use
#' `p_adjust = "none"`; the other adjustment methods have a lower floor, but
#' never below `2 / (iterations + 1)`. Hoeffding's D and Shepherd's Pi are slow under
#' bootstrap: each replicate recomputes a statistic quadratic in the number of
#' rows, or an inner 1000-sample outlier bootstrap.
#' }
#'
#' @return
#'
#' A correlation object that can be displayed using the `print`, `summary` or
#' `table` methods. Under bootstrap (`bootstrap = TRUE` or `cluster`), the
#' object has an `SE` column and the attributes `ci_method` (`"bootstrap"` or
#' `"cluster-bootstrap"`) and `iterations` (the number of replicates requested
#' for each pair); the per-pair replicates are not kept. With
#' `method = "shepherd"`, the object has an `n_Outliers` column, the number of
#' pairs removed as outliers.
#'
#' \subsection{Multiple tests correction}{
#' The `p_adjust` argument can be used to adjust p-values for multiple
#' comparisons. All adjustment methods available in `p.adjust` function
#' `stats` package are supported.
#' }
#'
#' @examplesIf all(insight::check_if_installed(c("psych", "polycor", "datawizard"), quietly = TRUE)) && getRversion() >= "4.1.0"
#' library(correlation)
#' data(iris)
#'
#' results <- correlation(iris)
#'
#' results
#' summary(results)
#' summary(results, redundant = TRUE)
#'
#' # pipe-friendly usage with  grouped dataframes from {dplyr} package
#' iris |>
#'   correlation(select = "Petal.Width", select2 = "Sepal.Length")
#'
#' # Grouped dataframe
#' # grouped correlations
#' iris |>
#'   datawizard::data_group(Species) |>
#'   correlation()
#'
#' # selecting specific variables for correlation
#' data(mtcars)
#' mtcars |>
#'   datawizard::data_group(am) |>
#'   correlation(select = c("cyl", "wt"), select2 = "hp")
#'
#' # supplying custom variable names
#' correlation(anscombe, select = c("x1", "x2"), rename = c("var1", "var2"))
#'
#' # automatic selection of correlation method
#' correlation(mtcars[-2], method = "auto")
#'
#' # bootstrap confidence intervals, and a cluster bootstrap
#' correlation(iris[1:4], bootstrap = TRUE, iterations = 200)
#' iris$id <- rep(1:30, 5)
#' correlation(iris, select = c("Sepal.Length", "Petal.Length"), cluster = "id", iterations = 200)
#'
#' @references
#'
#' - Bakdash, J. Z., & Marusich, L. R. (2017). Repeated measures correlation.
#'   Frontiers in Psychology, 8, 456.
#'
#' - Chatterjee, S. (2021). A new coefficient of correlation. Journal of the
#'   American Statistical Association, 116(536), 2009-2022.
#'
#' - Lin, Z., & Han, F. (2024). On the failure of the bootstrap for
#'   Chatterjee's rank correlation. Biometrika, 111(3), 1063-1070.
#'
#' - Davison, A. C., & Hinkley, D. V. (1997). Bootstrap methods and their
#'   application. Cambridge University Press.
#'
#' - Efron, B., & Tibshirani, R. J. (1993). An introduction to the bootstrap.
#'   Chapman & Hall.
#'
#' - Field, C. A., & Welsh, A. H. (2007). Bootstrapping clustered data. Journal
#'   of the Royal Statistical Society: Series B, 69(3), 369-390.
#'
#' - Boudt, K., Cornelissen, J., & Croux, C. (2012). The Gaussian rank
#'   correlation estimator: robustness properties. Statistics and Computing,
#'   22(2), 471-483.
#'
#' - Bhushan, N., Mohnert, F., Sloot, D., Jans, L., Albers, C., & Steg, L.
#'   (2019). Using a Gaussian graphical model to explore relationships between
#'   items and variables in environmental psychology research. Frontiers in
#'   psychology, 10, 1050.
#'
#' - van Doorn, J., Ly, A., Marsman, M., & Wagenmakers, E.-J. (2018). Bayesian
#'   inference for Kendall's rank correlation coefficient. The American
#'   Statistician, 72(4), 303-308. \doi{10.1080/00031305.2016.1264998}
#'
#' - Bishara, A. J., & Hittner, J. B. (2017). Confidence intervals for
#'   correlations when data are not normal. Behavior research methods, 49(1),
#'   294-309.
#'
#' - Schmidt, F. L., & Hunter, J. E. (2015). Methods of meta-analysis:
#'   Correcting error and bias in research findings (3rd ed.). SAGE.
#'   \doi{10.4135/9781483398105}
#'
#' - Fieller, E. C., Hartley, H. O., & Pearson, E. S. (1957). Tests for
#'   rank correlation coefficients. I. Biometrika, 44(3/4), 470-481.
#'
#' - Langfelder, P., & Horvath, S. (2012). Fast R functions for robust
#'   correlations and hierarchical clustering. Journal of statistical software,
#'   46(11).
#'
#' - Blomqvist, N. (1950). On a measure of dependence between two random
#'   variables,Annals of Mathematical Statistics,21, 593–600
#'
#' - Somers, R. H. (1962). A new asymmetric measure of association for
#'   ordinal variables. American Sociological Review. 27 (6).
#'
#' @export
correlation <- function(
  data,
  data2 = NULL,
  select = NULL,
  select2 = NULL,
  rename = NULL,
  method = "pearson",
  missing = "keep_pairwise",
  p_adjust = "holm",
  ci = 0.95,
  bayesian = FALSE,
  bayesian_prior = "medium",
  bayesian_ci_method = "hdi",
  bayesian_test = c("pd", "rope", "bf"),
  redundant = FALSE,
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
  standardize_names = getOption("easystats.standardize_names", FALSE),
  ...
) {
  .check_semi_partial(partial)
  # valid matrix checks
  if (!partial && multilevel) {
    partial <- TRUE
    convert_back_to_r <- TRUE
  } else {
    convert_back_to_r <- FALSE
  }
  # as in cor_test(), full Bayesian partialization implies partial correlations
  if (!partial && partial_bayesian) {
    partial <- TRUE
  }

  # p-adjustment
  if (bayesian) {
    p_adjust <- "none"
  }

  # CI
  if (ci == "default") {
    ci <- 0.95
  }

  # Bootstrap: the cluster column identifies resampling units and is never
  # itself correlated; it must be a column of `data` and not a grouping variable
  if (!isTRUE(bootstrap) && !isFALSE(bootstrap)) {
    insight::format_error("`bootstrap` must be `TRUE` or `FALSE`.")
  }
  if (!is.null(cluster)) {
    bootstrap <- TRUE
    if (
      !is.character(cluster) ||
        length(cluster) != 1L ||
        !cluster %in% colnames(data)
    ) {
      insight::format_error(
        "`cluster` must be the name of one column in the data."
      )
    }
    if (
      inherits(data, "grouped_df") &&
        cluster %in% setdiff(colnames(attributes(data)$groups), ".rows")
    ) {
      insight::format_error(
        "`cluster` cannot be one of the grouping variables of the data."
      )
    }
    if (cluster %in% c(select, select2)) {
      insight::format_error(
        "`cluster` cannot be one of the selected variables (`select`, `select2`)."
      )
    }
    iterations <- .validate_iterations(iterations)
  } else if (isTRUE(bootstrap)) {
    iterations <- .validate_iterations(iterations)
  }

  if (is.null(data2) && !is.null(select)) {
    # check for valid names
    all_selected <- c(select, select2)
    not_in_data <- !all_selected %in% colnames(data)
    if (any(not_in_data)) {
      insight::format_error(
        paste0(
          "Following variables are not in the data: ",
          all_selected[not_in_data],
          collapse = ", "
        )
      )
    }

    # for grouped df, add group variables to both data frames
    if (inherits(data, "grouped_df")) {
      grp_df <- attributes(data)$groups
      grp_var <- setdiff(colnames(grp_df), ".rows")
      select <- unique(c(select, grp_var))
      select2 <- if (!is.null(select2)) unique(c(select2, grp_var))
    } else {
      grp_df <- NULL
    }

    # the cluster column travels with the data without being selected
    select <- unique(c(select, cluster))

    data2 <- if (!is.null(select2)) data[select2]
    data <- data[select]

    attr(data, "groups") <- grp_df
    attr(data2, "groups") <- if (!is.null(select2)) grp_df
  }

  # renaming the columns if so desired
  if (!is.null(rename)) {
    to_rename <- setdiff(colnames(data), cluster)
    if (length(to_rename) != length(rename)) {
      insight::format_warning("Mismatch between number of variables and names.")
    } else {
      colnames(data)[colnames(data) %in% to_rename] <- rename
    }
  }

  missing <- insight::validate_argument(
    missing,
    options = c("keep_pairwise", "keep_complete")
  )
  if (missing == "keep_complete") {
    if (is.null(data2)) {
      oo <- stats::complete.cases(data)
      data <- data[which(oo), ]
    } else {
      oo <- stats::complete.cases(cbind(data, data2))
      data <- data[which(oo), ]
      data2 <- data2[which(oo), ]
    }
  }

  if (inherits(data, "grouped_df")) {
    rez <- .correlation_grouped_df(
      data,
      data2 = data2,
      method = method,
      p_adjust = p_adjust,
      ci = ci,
      bayesian = bayesian,
      bayesian_prior = bayesian_prior,
      bayesian_ci_method = bayesian_ci_method,
      bayesian_test = bayesian_test,
      redundant = redundant,
      include_factors = include_factors,
      partial = partial,
      partial_bayesian = partial_bayesian,
      multilevel = multilevel,
      ranktransform = ranktransform,
      winsorize = winsorize,
      convert_back_to_r = convert_back_to_r,
      bootstrap = bootstrap,
      iterations = iterations,
      cluster = cluster,
      verbose = verbose,
      ...
    )
  } else {
    rez <- .correlation(
      data,
      data2 = data2,
      method = method,
      p_adjust = p_adjust,
      ci = ci,
      bayesian = bayesian,
      bayesian_prior = bayesian_prior,
      bayesian_ci_method = bayesian_ci_method,
      bayesian_test = bayesian_test,
      redundant = redundant,
      include_factors = include_factors,
      partial = partial,
      partial_bayesian = partial_bayesian,
      multilevel = multilevel,
      ranktransform = ranktransform,
      winsorize = winsorize,
      convert_back_to_r = convert_back_to_r,
      bootstrap = bootstrap,
      iterations = iterations,
      cluster = cluster,
      verbose = verbose,
      ...
    )
  }
  out <- rez$params

  attributes(out) <- c(
    attributes(out),
    list(
      data = data,
      data2 = data2,
      modelframe = rez$data,
      ci = ci,
      n = nrow(data),
      method = method,
      bayesian = bayesian,
      p_adjust = p_adjust,
      partial = partial && !convert_back_to_r,
      multilevel = multilevel,
      partial_bayesian = partial_bayesian,
      bayesian_prior = bayesian_prior,
      include_factors = include_factors,
      missing = missing
    )
  )

  # bootstrap attributes: `params <- result` above carried the first pair's
  # `ci_method`, `iterations` (kept), and `bootstrap_replicates` into `out`;
  # overwrite the first two with the whole-table values (`iterations` is the
  # number requested for every pair) and clear the replicates, which are
  # per-pair and not kept
  if (isTRUE(bootstrap)) {
    attr(out, "ci_method") <- if (is.null(cluster)) {
      "bootstrap"
    } else {
      "cluster-bootstrap"
    }
    attr(out, "iterations") <- iterations
    attr(out, "bootstrap_replicates") <- NULL
  }

  attr(out, "additional_arguments") <- list(...)

  if (inherits(data, "grouped_df")) {
    class(out) <- unique(c(
      "easycorrelation",
      "see_easycorrelation",
      "grouped_easycorrelation",
      "parameters_model",
      class(out)
    ))
  } else {
    class(out) <- unique(c(
      "easycorrelation",
      "see_easycorrelation",
      "parameters_model",
      class(out)
    ))
  }

  if (standardize_names) {
    insight::standardize_names(out, ...)
  }
  out
}


#' @keywords internal
.correlation_grouped_df <- function(
  data,
  data2 = NULL,
  method = "pearson",
  p_adjust = "holm",
  ci = "default",
  bayesian = FALSE,
  bayesian_prior = "medium",
  bayesian_ci_method = "hdi",
  bayesian_test = c("pd", "rope", "bf"),
  redundant = FALSE,
  include_factors = TRUE,
  partial = FALSE,
  partial_bayesian = FALSE,
  multilevel = FALSE,
  ranktransform = FALSE,
  winsorize = FALSE,
  convert_back_to_r = FALSE,
  bootstrap = FALSE,
  iterations = 1000,
  cluster = NULL,
  verbose = TRUE,
  ...
) {
  groups <- setdiff(colnames(attributes(data)$groups), ".rows")
  ungrouped_x <- as.data.frame(data)
  xlist <- split(ungrouped_x, ungrouped_x[groups], sep = " - ")

  # If data 2 is not provided
  if (is.null(data2)) {
    modelframe <- data.frame()
    out <- data.frame()
    for (i in names(xlist)) {
      xlist[[i]][groups] <- NULL
      rez <- .correlation(
        xlist[[i]],
        data2,
        method = method,
        p_adjust = p_adjust,
        ci = ci,
        bayesian = bayesian,
        bayesian_prior = bayesian_prior,
        bayesian_ci_method = bayesian_ci_method,
        bayesian_test = bayesian_test,
        redundant = redundant,
        include_factors = include_factors,
        partial = partial,
        partial_bayesian = partial_bayesian,
        multilevel = multilevel,
        ranktransform = ranktransform,
        winsorize = winsorize,
        convert_back_to_r = convert_back_to_r,
        bootstrap = bootstrap,
        iterations = iterations,
        cluster = cluster,
        verbose = verbose,
        ...
      )
      modelframe_current <- rez$data
      rez$params$Group <- modelframe_current$Group <- i
      out <- .rbind_params(out, rez$params)
      modelframe <- rbind(modelframe, modelframe_current)
    }
  } else {
    if (inherits(data2, "grouped_df")) {
      groups2 <- setdiff(colnames(attributes(data2)$groups), ".rows")
      if (!all.equal(groups, groups2)) {
        insight::format_error(
          "'data2' should have the same grouping characteristics as data."
        )
      }
      ungrouped_y <- as.data.frame(data2)
      ylist <- split(ungrouped_y, ungrouped_y[groups], sep = " - ")
      modelframe <- data.frame()
      out <- data.frame()
      for (i in names(xlist)) {
        xlist[[i]][groups] <- NULL
        ylist[[i]][groups] <- NULL
        rez <- .correlation(
          xlist[[i]],
          data2 = ylist[[i]],
          method = method,
          p_adjust = p_adjust,
          ci = ci,
          bayesian = bayesian,
          bayesian_prior = bayesian_prior,
          bayesian_ci_method = bayesian_ci_method,
          bayesian_test = bayesian_test,
          redundant = redundant,
          include_factors = include_factors,
          partial = partial,
          partial_bayesian = partial_bayesian,
          multilevel = multilevel,
          ranktransform = ranktransform,
          winsorize = winsorize,
          convert_back_to_r = convert_back_to_r,
          bootstrap = bootstrap,
          iterations = iterations,
          cluster = cluster,
          verbose = verbose,
          ...
        )
        modelframe_current <- rez$data
        rez$params$Group <- modelframe_current$Group <- i
        out <- .rbind_params(out, rez$params)
        modelframe <- rbind(modelframe, modelframe_current)
      }
    }
  }

  # Group as first column
  out <- out[c("Group", names(out)[names(out) != "Group"])]
  list(params = out, data = modelframe)
}


#' @keywords internal
.correlation <- function(
  data,
  data2 = NULL,
  method = "pearson",
  p_adjust = "holm",
  ci = "default",
  bayesian = FALSE,
  bayesian_prior = "medium",
  bayesian_ci_method = "hdi",
  bayesian_test = c("pd", "rope", "bf"),
  redundant = FALSE,
  include_factors = FALSE,
  partial = FALSE,
  partial_bayesian = FALSE,
  multilevel = FALSE,
  ranktransform = FALSE,
  winsorize = FALSE,
  convert_back_to_r = FALSE,
  bootstrap = FALSE,
  iterations = 1000,
  cluster = NULL,
  verbose = TRUE,
  ...
) {
  if (!is.null(data2)) {
    # make names in `data2` unique (e.g. `x` to `x.1`) before cbind()
    all_names <- make.unique(c(names(data), names(data2)))
    names(data2) <- all_names[-seq_len(ncol(data))]
    data <- cbind(data, data2)
  }

  # set the cluster column aside: it is not a variable to correlate, and the
  # cleaning below would drop or dummy-code a non-numeric one
  if (!is.null(cluster)) {
    cluster_column <- data[cluster]
    data[[cluster]] <- NULL
  }

  if (ncol(data) <= 2L && any(sapply(data, is.factor)) && !include_factors) {
    if (isTRUE(verbose)) {
      insight::format_warning(
        "It seems like there is not enough continuous variables in your data. Maybe you want to include the factors? We're setting `include_factors=TRUE` for you."
      )
    }
    include_factors <- TRUE
  }

  # valid matrix checks ----------------

  # What if only factors
  if (
    sum(sapply(if (is.null(data2)) data else cbind(data, data2), is.numeric)) ==
      0
  ) {
    include_factors <- TRUE
  }

  # definitely need factors for polychoric: keep them as factors when cleaning
  # the data, but do not pass `multilevel = TRUE` on to `cor_test()`, which
  # would turn the coefficients into multilevel partial correlations
  keep_factors <- multilevel
  if (method == "polychoric") {
    keep_factors <- TRUE
    # convert all input to factors, but only if all input currently is numeric
    # we allow mix of numeric and factors
    if (all(vapply(data, is.numeric, FUN.VALUE = TRUE))) {
      data <- datawizard::to_factor(data)
    }
  }

  # biserial needs a dichotomous factor as one numeric column, not dummy-coded;
  # with multilevel, factors are the grouping variables and stay factors
  if (
    include_factors &&
      !multilevel &&
      tolower(method) %in% c("biserial", "pointbiserial", "point-biserial")
  ) {
    data <- datawizard::to_numeric(data, dummy_factors = FALSE)
  }

  # Clean data and get combinations -------------

  # with "auto", keep ordered factors for `cor_test()` to pick Spearman
  keep_ordinal <- tolower(method) == "auto" &&
    isFALSE(partial) &&
    !isTRUE(partial_bayesian) &&
    !isTRUE(bayesian)
  # an asymmetric coefficient cannot be mirrored: compute both directions
  both_directions <- redundant && tolower(method) %in% c("xi", "chatterjee")
  combinations <- .get_combinations(
    data,
    data2 = NULL,
    redundant = both_directions,
    include_factors = include_factors,
    multilevel = keep_factors,
    method = method,
    keep_ordinal = keep_ordinal
  )
  combinations <- combinations[
    combinations$Parameter1 != combinations$Parameter2,
    ,
    drop = FALSE
  ]
  if (nrow(combinations) == 0L) {
    .error_too_few_variables(
      data,
      left_out = !include_factors && !keep_factors
    )
  }
  # with two variable sets, find the cleaned names of the `data2` columns
  # (e.g., dummy-coded factors), and compute only the pairs across the sets;
  # the columns are taken from `data`, after the conversions above, so that
  # their names match those in `combinations`;
  # converting multilevel partial correlations back to r needs every pair, and
  # with no pair across the sets, every pair is computed and then dropped, as
  # before, to build the empty output table
  if (!is.null(data2)) {
    vars2 <- names(.clean_data(
      data[intersect(names(data2), names(data))],
      include_factors = include_factors,
      multilevel = keep_factors,
      keep_ordinal = keep_ordinal
    ))
    across <- !combinations$Parameter1 %in% vars2 &
      combinations$Parameter2 %in% vars2
    if (both_directions) {
      across <- across |
        (combinations$Parameter1 %in% vars2 & !combinations$Parameter2 %in% vars2)
    }
    if (!convert_back_to_r && any(across)) {
      combinations <- combinations[across, ]
    }
  }
  data <- .clean_data(
    data,
    include_factors = include_factors,
    multilevel = keep_factors,
    keep_ordinal = keep_ordinal
  )
  if (!is.null(cluster)) {
    data <- cbind(data, cluster_column)
  }

  # LOOP ----------------

  for (i in seq_len(nrow(combinations))) {
    x <- as.character(combinations[i, "Parameter1"])
    y <- as.character(combinations[i, "Parameter2"])

    # avoid repeated warnings
    if (i > 1) {
      verbose <- FALSE
    }

    result <- cor_test(
      data,
      x = x,
      y = y,
      ci = ci,
      method = method,
      bayesian = bayesian,
      bayesian_prior = bayesian_prior,
      bayesian_ci_method = bayesian_ci_method,
      bayesian_test = bayesian_test,
      partial = partial,
      partial_bayesian = partial_bayesian,
      multilevel = multilevel,
      ranktransform = ranktransform,
      winsorize = winsorize,
      bootstrap = bootstrap,
      iterations = iterations,
      cluster = cluster,
      verbose = verbose,
      ...
    )

    # Merge
    if (i == 1) {
      params <- result
    } else {
      params <- .rbind_params(params, result)
    }
  }

  # Make method column more informative
  if ("Method" %in% names(params)) {
    params$Method <- paste0(params$Method, " correlation")

    # Did Winsorization happen? If yes, Method column should reflect that
    if (!isFALSE(winsorize) && !is.null(winsorize)) {
      params$Method <- paste0("Winsorized ", params$Method)
    }
  }

  # Revert back to r if needed (before the variable sets are split)
  if (convert_back_to_r) {
    params <- .pcor_to_cor_params(params, ci = ci, method = method)
  }

  # Remove superfluous correlations when two variable sets provided
  if (!is.null(data2)) {
    first <- params$Parameter1 %in% vars2
    second <- params$Parameter2 %in% vars2
    params <- params[(!first & second) | (both_directions & first & !second), ]
  }

  # P-values adjustments
  if ("p" %in% names(params)) {
    params$p <- stats::p.adjust(params$p, method = p_adjust)
  }

  # Redundant
  if (redundant) {
    params <- .add_redundant(params, data)
  }

  list(params = params, data = data)
}


# `left_out` is TRUE when cleaning dropped the non-numeric columns of `data`;
# otherwise they were converted or kept as factors, so none is named
#' @keywords internal
.error_too_few_variables <- function(data, left_out = TRUE) {
  not_numeric <- !vapply(data, is.numeric, logical(1))
  if (!left_out || !any(not_numeric)) {
    insight::format_error(
      "At least two numeric variables are needed to compute correlations."
    )
  }
  dropped <- data[not_numeric]
  classes <- vapply(dropped, function(i) class(i)[1], character(1))
  factor_like <- vapply(
    dropped,
    function(i) is.factor(i) || is.character(i),
    logical(1)
  )
  insight::format_error(
    "At least two numeric variables are needed to compute correlations.",
    paste0(
      "These columns are not numeric and were left out: ",
      toString(paste0("`", names(classes), "` (", classes, ")")),
      "."
    ),
    if (any(factor_like)) {
      "Use `include_factors = TRUE` to include factors and character columns."
    }
  )
}


# Bind the rows of two correlation tables whose columns may differ, e.g., an
# `r` column from Pearson next to `rho` from Spearman, or an `S` column from
# Spearman next to `t` from Pearson
#' @keywords internal
.rbind_params <- function(params, result) {
  if (ncol(params) == 0L) {
    return(rbind(params, result))
  }
  if (!all(names(result) %in% names(params))) {
    if ("r" %in% names(params) && !"r" %in% names(result)) {
      names(result)[names(result) %in% c("rho", "tau")] <- "r"
    }
    if ("r" %in% names(result) && !"r" %in% names(params)) {
      names(params)[names(params) %in% c("rho", "tau")] <- "r"
    }
    if (!"r" %in% names(params) && any(c("rho", "tau") %in% names(result))) {
      names(params)[names(params) %in% c("rho", "tau")] <- "r"
      names(result)[names(result) %in% c("rho", "tau")] <- "r"
    }
  }
  # pad both sides
  result[names(params)[!names(params) %in% names(result)]] <- NA
  params[names(result)[!names(result) %in% names(params)]] <- NA
  rbind(params, result)
}


# plot ----------------------------

#' @export
plot.easycorrelation <- function(x, ...) {
  insight::check_if_installed("see", "to plot correlation graphs")

  NextMethod()
}
