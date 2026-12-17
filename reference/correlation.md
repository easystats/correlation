# Correlation Analysis

Performs a correlation analysis. You can easily visualize the result
using
[`plot()`](https://easystats.github.io/correlation/reference/visualisation_recipe.easycormatrix.md)
(see examples
[**here**](https://easystats.github.io/correlation/reference/visualisation_recipe.easycormatrix.html#ref-examples)).

## Usage

``` r
correlation(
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
)
```

## Arguments

- data:

  A data frame.

- data2:

  An optional data frame. If specified, all pair-wise correlations
  between the variables in `data` and `data2` will be computed.

- select, select2:

  (Ignored if `data2` is specified.) Optional names of variables that
  should be selected for correlation. Instead of providing the data
  frames with those variables that should be correlated, `data` can be a
  data frame and `select` and `select2` are (quoted) names of variables
  (columns) in `data`. `correlation()` will then compute the correlation
  between `data[select]` and `data[select2]`. If only `select` is
  specified, all pairwise correlations between the `select` variables
  will be computed. This is a "pipe-friendly" alternative way of using
  `correlation()` (see 'Examples').

- rename:

  In case you wish to change the names of the variables in the output,
  these arguments can be used to specify these alternative names. Note
  that the number of names should be equal to the number of columns
  selected. Ignored if `data2` is specified.

- method:

  A character string indicating which correlation coefficient is to be
  used for the test. One of `"pearson"` (default), `"kendall"`,
  `"spearman"` (but see also the `ranktransform` argument),
  `"biserial"`, `"polychoric"`, `"tetrachoric"`, `"biweight"`,
  `"distance"`, `"percentage"` (for percentage bend correlation),
  `"blomqvist"` (for Blomqvist's coefficient), `"hoeffding"` (for
  Hoeffding's D), `"gamma"`, `"gaussian"` (for Gaussian Rank
  correlation) or `"shepherd"` (for Shepherd's Pi correlation). Setting
  `"auto"` will attempt at selecting the most relevant method: Spearman
  when an ordered factor with three or more levels is paired with a
  numeric or logical variable, a factor with two levels, or another
  ordered factor, point-biserial if one variable is dichotomous and the
  other continuous, and Pearson otherwise, which gives the phi
  coefficient for two dichotomous variables. Partial correlations never
  use Spearman, and Bayesian correlations always use Pearson. See below
  the **details** section for a description of these indices.

- missing:

  How should missing values be treated? If `"keep_pairwise"` (default)
  then the correlation between each pair of variables is computed using
  all complete pairs of observations on those variables. If
  `"keep_complete"` then missing values are handled by case-wise
  deletion, and correlations are computed using only observations with
  full data (based on `data2`/`select`/`select2` when applicable).

- p_adjust:

  Correction method for frequentist correlations. Can be one of `"holm"`
  (default), `"hochberg"`, `"hommel"`, `"bonferroni"`, `"BH"`, `"BY"`,
  `"fdr"` or `"none"`. See
  [`stats::p.adjust()`](https://rdrr.io/r/stats/p.adjust.html) for
  further details.

- ci:

  Confidence/Credible Interval level. If `"default"`, then it is set to
  `0.95` (`95%` CI).

- bayesian:

  If `TRUE`, will run the correlations under a Bayesian framework.

- bayesian_prior:

  For the prior argument, several named values are recognized:
  `"medium.narrow"`, `"medium"`, `"wide"`, and `"ultrawide"`. These
  correspond to scale values of `1/sqrt(27)`, `1/3`, `1/sqrt(3)` and
  `1`, respectively. See the
  [`BayesFactor::correlationBF`](https://rdrr.io/pkg/BayesFactor/man/correlationBF.html)
  function. For `method = "kendall"`, a numeric scale must be in (0,
  2\].

- bayesian_ci_method, bayesian_test:

  See arguments in
  [`parameters::model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.html)
  for `BayesFactor` tests. For `method = "kendall"`,
  `bayesian_ci_method` must be `"hdi"` or `"eti"`.

- redundant:

  Should the data include redundant rows (where each given correlation
  is repeated two times).

- include_factors:

  When `multilevel = FALSE`, `TRUE` includes factors as variables to
  correlate. Ordered factors become their level ranks, and other factors
  become one 0/1 column per level (for example, `Species.setosa`).
  Polychoric and biserial correlations are the exceptions (biserial uses
  a dichotomous factor as one numeric column). `FALSE` (default) selects
  numeric columns. The function retains factors for polychoric
  correlations and enables factor inclusion if the input has no numeric
  columns or has at most two columns including a factor. With
  `multilevel = TRUE`, factors serve as grouping variables regardless of
  `include_factors`.

- partial:

  Set to `TRUE` to compute partial correlations, or `FALSE` (default).
  Use
  [`cor_to_spcor()`](https://easystats.github.io/correlation/reference/cor_to_pcor.md)
  with a covariance matrix to obtain semi-partial correlation estimates.

- partial_bayesian:

  If partial correlations under a Bayesian framework are needed, you
  will also need to set `partial_bayesian` to `TRUE` to obtain "full"
  Bayesian partial correlations. Otherwise, you will obtain
  pseudo-Bayesian partial correlations (i.e., Bayesian correlation based
  on frequentist partialization).

- multilevel:

  If `TRUE`, adjust the variables using random intercepts for factor
  covariates. If `FALSE` (default), factor handling follows
  `include_factors`.

- ranktransform:

  If `TRUE`, will rank-transform the variables prior to estimating the
  correlation, which is one way of making the analysis more resistant to
  extreme values (outliers). Note that, for instance, a Pearson's
  correlation on rank-transformed data is equivalent to a Spearman's
  rank correlation. Thus, using `ranktransform=TRUE` and
  `method="spearman"` is redundant. Nonetheless, it is an easy option to
  increase the robustness of the correlation as well as flexible way to
  obtain Bayesian or multilevel Spearman-like rank correlations.

- winsorize:

  Another way of making the correlation more "robust" (i.e., limiting
  the impact of extreme values). Can be either `FALSE` or a number
  between 0 and 1 (e.g., `0.2`) that corresponds to the desired
  threshold. See the
  [`datawizard::winsorize()`](https://easystats.github.io/datawizard/reference/winsorize.html)
  function for more details.

- bootstrap:

  If `TRUE`, the confidence interval, standard error, and p-value are
  obtained from a nonparametric percentile bootstrap instead of the
  analytic formulas: rows are resampled with replacement `iterations`
  times and the coefficient is recomputed on each resample (with
  `partial = TRUE`, each resample is partialled again). See the
  'Bootstrap' section. Not available for Bayesian, full Bayesian partial
  (`partial_bayesian`), or multilevel correlations; the interval and
  p-value are two-sided, so `alternative` (passed through `...`) must be
  `"two.sided"`, the default.

- iterations:

  Number of bootstrap resamples (default `1000`). Only used when
  `bootstrap = TRUE` or `cluster` is given.

- cluster:

  Name of a column in `data` identifying clusters of rows (for example,
  participants with repeated measures). If given, a cluster bootstrap is
  run (`bootstrap` is set to `TRUE`): whole clusters, rather than rows,
  are resampled with replacement; rows with a missing cluster value are
  dropped. With `partial = TRUE`, the cluster column is not one of the
  variables partialled out. See the 'Bootstrap' section.

- verbose:

  Toggle warnings.

- standardize_names:

  This option can be set to `TRUE` to run
  [`insight::standardize_names()`](https://easystats.github.io/insight/reference/standardize_names.html)
  on the output to get standardized column names. This option can also
  be set globally by running
  `options(easystats.standardize_names = TRUE)`.

- ...:

  Additional arguments (e.g., `alternative`) to be passed to other
  methods. See
  [`stats::cor.test`](https://rdrr.io/r/stats/cor.test.html) for further
  details.

## Value

A correlation object that can be displayed using the `print`, `summary`
or `table` methods. Under bootstrap (`bootstrap = TRUE` or `cluster`),
the object has an `SE` column and the attributes `ci_method`
(`"bootstrap"` or `"cluster-bootstrap"`) and `iterations` (the number of
replicates requested for each pair); the per-pair replicates are not
kept. With `method = "shepherd"`, the object has an `n_Outliers` column,
the number of pairs removed as outliers.

### Multiple tests correction

The `p_adjust` argument can be used to adjust p-values for multiple
comparisons. All adjustment methods available in `p.adjust` function
`stats` package are supported.

## Details

### Correlation Types

- **Pearson's correlation**: This is the most common correlation method.
  It corresponds to the covariance of the two variables normalized
  (i.e., divided) by the product of their standard deviations.

- **Spearman's rank correlation**: A non-parametric measure of rank
  correlation (statistical dependence between the rankings of two
  variables). The Spearman correlation between two variables is equal to
  the Pearson correlation between the rank values of those two
  variables; while Pearson's correlation assesses linear relationships,
  Spearman's correlation assesses monotonic relationships (whether
  linear or not). Confidence Intervals (CI) for Spearman's correlations
  are computed using the Fieller et al. (1957) correction (see Bishara
  and Hittner, 2017).

- **Kendall's rank correlation**: In the normal case, the Kendall
  correlation is preferred than the Spearman correlation because of a
  smaller gross error sensitivity (GES) and a smaller asymptotic
  variance (AV), making it more robust and more efficient. However, the
  interpretation of Kendall's tau is less direct than that of Spearman's
  rho, in the sense that it quantifies the difference between the
  percentage of concordant and discordant pairs among all possible
  pairwise events. Confidence Intervals (CI) for Kendall's correlations
  are computed using the Fieller et al. (1957) correction (see Bishara
  and Hittner, 2017).

  The p-values for Spearman's and Kendall's correlations are asymptotic
  (`exact = FALSE` in
  [`stats::cor.test()`](https://rdrr.io/r/stats/cor.test.html)); use
  `exact = TRUE` for exact p-values. Very small p-values may be reported
  as 0.

- **Biweight midcorrelation**: A measure of similarity that is
  median-based, instead of the traditional mean-based, thus being less
  sensitive to outliers. It can be used as a robust alternative to other
  similarity metrics, such as Pearson correlation (Langfelder & Horvath,
  2012).

- **Distance correlation**: Distance correlation measures both linear
  and non-linear association between two random variables or random
  vectors. This is in contrast to Pearson's correlation, which can only
  detect linear association between two random variables.

- **Percentage bend correlation**: Introduced by Wilcox (1994), it is
  based on a down-weight of a specified percentage of marginal
  observations deviating from the median (by default, `20%`).

- **Shepherd's Pi correlation**: Equivalent to a Spearman's rank
  correlation after outliers removal (by means of bootstrapped
  Mahalanobis distance). `n_Obs` counts the complete pairs before
  outlier removal, and `n_Outliers` counts the pairs removed as
  outliers. For multilevel correlations, these counts describe the
  residual pairs of the partial correlation step. `n_Outliers` is `NA`
  for diagonal entries with `redundant = TRUE`.

- **Blomqvist’s coefficient**: The Blomqvist’s coefficient (also
  referred to as Blomqvist's Beta or medial correlation;
  Blomqvist, 1950) is a median-based non-parametric correlation that has
  some advantages over measures such as Spearman's or Kendall's
  estimates (see Shmid & Schimdt, 2006). It is computed by
  [`wdm::wdm()`](https://tnagler.github.io/wdm-r/reference/wdm.html),
  which splits each variable at its median by average rank (observations
  with rank at or below `(n + 1) / 2` go in the lower half), so when an
  observation sits exactly at the split (an odd number of rows, or ties
  spanning the median) the coefficient is not exactly sign-symmetric.

- **Hoeffding’s D**: The Hoeffding’s D statistics is a non-parametric
  rank based measure of association that detects more general departures
  from independence (Hoeffding 1948), including non-linear associations.
  Hoeffding’s D varies between -0.5 and 1 (if there are no tied ranks,
  otherwise it can have lower values), with larger values indicating a
  stronger relationship between the variables.

- **Somers’ D**: The Somers’ D statistics is a non-parametric rank based
  measure of association between a binary variable and a continuous
  variable, for instance, in the context of logistic regression the
  binary outcome and the predicted probabilities for each outcome.
  Usually, Somers' D is a measure of ordinal association, however, this
  implementation it is limited to the case of a binary outcome.

- **Point-Biserial and biserial correlation**: Correlation coefficient
  used when one variable is continuous and the other is dichotomous
  (binary). Point-Biserial is equivalent to a Pearson's correlation,
  while Biserial should be used when the binary variable is assumed to
  have an underlying continuity. For example, anxiety level can be
  measured on a continuous scale, but can be classified dichotomously as
  high/low. The biserial correlation is the point-biserial times a
  constant set by the split and the sample size, so its CI is the
  point-biserial CI times that constant (capped at -1 and 1), and its t
  and p-value are those of the point-biserial (Schmidt & Hunter, 2015,
  ch. 3).

- **Gamma correlation**: The Goodman-Kruskal gamma statistic is similar
  to Kendall's Tau coefficient. It is relatively robust to outliers and
  deals well with data that have many ties.

- **Winsorized correlation**: Correlation of variables that have been
  formerly Winsorized, i.e., transformed by limiting extreme values to
  reduce the effect of possibly spurious outliers.

- **Gaussian rank Correlation**: The Gaussian rank correlation estimator
  is a simple and well-performing alternative for robust rank
  correlations (Boudt et al., 2012). It is based on the Gaussian
  quantiles of the ranks.

- **Polychoric correlation**: Correlation between two theorized normally
  distributed continuous latent variables, from two observed ordinal
  variables.

- **Tetrachoric correlation**: Special case of the polychoric
  correlation applicable when both observed variables are dichotomous.

  The CIs of polychoric, polyserial and tetrachoric correlations are
  Fisher-z intervals from the standard error of
  [`polycor::polychor()`](https://rdrr.io/pkg/polycor/man/polychor.html)
  or
  [`polycor::polyserial()`](https://rdrr.io/pkg/polycor/man/polyserial.html)
  (the two-step fit's, or the maximum likelihood fit's when the two-step
  fit gives none). Their t and p-value are those of the Pearson
  correlation of the observed codes, which is zero exactly when the
  latent correlation is. The test and the CI come from different
  approximations, so near the 0.05 level the CI can include zero when p
  \< .05, or exclude it when p \> .05. The CI is `NA` when polycor gives
  no standard error. With `bootstrap = TRUE`, the CI and p-value of
  these methods come from the resamples instead.

### Partial Correlation

**Partial correlations** are estimated as the correlation between two
variables after adjusting for the (linear) effect of one or more other
variable. The correlation test is then run on the residuals. For methods
tested with a t-statistic on n - 2 degrees of freedom (Pearson, Gaussian
rank, biweight, percentage bend, Blomqvist, gamma), the degrees of
freedom are reduced by the number of covariate parameters (a factor
counts one per level after the first). With complete data, the t- and
p-values of Pearson partial correlations (before `p_adjust`) then match
`ppcor` and the coefficient test of a linear model. Other methods, and
Bayesian and multilevel partial correlations, treat the residuals as a
new dataset, so their test statistics, p-values, CIs and BFs (but *not*
the correlation coefficient) can differ from other implementations. Such
partial correlations can be represented as Gaussian Graphical Models
(GGM), an increasingly popular tool in psychology. A GGM traditionally
include a set of variables depicted as circles ("nodes"), and a set of
lines that visualize relationships between them, which thickness
represents the strength of association (see Bhushan et al., 2019).

**Multilevel correlations** are a special case of partial correlations
where the variable to be adjusted for is a factor and is included as a
random effect in a mixed model (note that the remaining continuous
variables of the dataset will still be included as fixed effects,
similarly to regular partial correlations). The model is a random
intercept model, i.e. the multilevel correlation is adjusted for
`(1 | groupfactor)`.That said, there is an important difference between
using
[`cor_test()`](https://easystats.github.io/correlation/reference/cor_test.md)
and `correlation()`: If you set `multilevel=TRUE` in `correlation()` but
`partial` is set to `FALSE` (as per default), then a back-transformation
from partial to non-partial correlation will be attempted (through
[`pcor_to_cor()`](https://easystats.github.io/correlation/reference/cor_to_pcor.md)).
However, this is not possible when using
[`cor_test()`](https://easystats.github.io/correlation/reference/cor_test.md)
so that if you set `multilevel=TRUE` in it, the resulting correlations
are partial one. Note that for Bayesian multilevel correlations, if
`partial = FALSE`, the back transformation will also recompute
*p*-values based on the new *r* scores, and will drop the Bayes factors
(as they are not relevant anymore). To keep Bayesian scores, set
`partial = TRUE`.

To compute a multilevel correlation, each variable is regressed on the
remaining numeric variables with a random intercept for each factor (see
[`datawizard::adjust()`](https://easystats.github.io/datawizard/reference/adjust.html),
with `multilevel = TRUE`). The residuals of these models are then
correlated with Pearson's r. For one grouping factor and no other
numeric variable, this is the repeated-measures (within-group)
correlation (Bakdash & Marusich, 2017), which is close to correlating
the group-mean-centered values. The residuals of a random intercept
model differ slightly from group-mean-centered values, because the group
means are shrunk toward the grand mean. A dichotomous variable coded 0/1
is treated as any other numeric variable: its residuals are continuous,
so the result is the Pearson correlation of the within-group deviations
(the proportion of ones in a group is subtracted from each value). For a
point-biserial correlation of the observed values, use
`method = "pointbiserial"` without `multilevel`.

### Notes

Spearman correlations when `bayesian=TRUE`: These are technically
Pearson Bayesian correlations of rank transformed data, rather than pure
Bayesian rank correlations (which have different priors).

Kendall correlations when `bayesian=TRUE` follow van Doorn et al.
(2018). The prior on tau comes from a stretched beta prior on the
Pearson correlation, with alpha = 1/scale (as in
[`BayesFactor::correlationBF()`](https://rdrr.io/pkg/BayesFactor/man/correlationBF.html)).
`tau` is the posterior median and `BF` the Savage-Dickey Bayes factor.
Ties are not corrected for.

### Bootstrap confidence intervals

With `bootstrap = TRUE`, or when `cluster` names a column, the
confidence interval, standard error, and p-value of every non-Bayesian
method are obtained by resampling instead of from the analytic formulas
above. Without `partial`, the rows with complete data on both variables
(and on `cluster`, if given) are resampled with replacement `iterations`
times, or, with `cluster`, whole clusters of such rows are, and the
coefficient is recomputed on each resample. `CI_low` and `CI_high` are
the `(1 - ci) / 2` and `1 - (1 - ci) / 2` quantiles of the replicates
(the percentile interval; Efron & Tibshirani, 1993, section 13.3, pp.
170-171); `SE` is the standard deviation of the replicates (Efron &
Tibshirani, 1993, eq. 6.6, p. 47); and `p` is the two-sided achieved
significance level of the same replicate distribution,
`2 * min(sum(t <= 0) + 1, sum(t >= 0) + 1) / (B + 1)` capped at 1, where
`t` are the `B` kept replicates (Efron & Tibshirani, 1993, section 15.4,
pp. 214-215; the `+ 1` form is the Monte Carlo p-value of Davison &
Hinkley, 1997, eq. 4.11, p. 141). This p-value tests whether the
population coefficient is 0. It is approximate, somewhat above nominal
in small samples, and can never be smaller than `2 / (iterations + 1)`;
the `+ 1` makes it slightly conservative relative to the percentile
interval, so near the boundary an interval that excludes 0 can go with a
`p` just above `1 - ci`. The analytic test statistic and its degrees of
freedom are set to `NA`.

Distance correlation and Hoeffding's D are degenerate under
independence, so the bootstrap cannot test whether they are 0: their `p`
is `NA` under bootstrap (use the analytic test instead), and their
interval and standard error are reliable only when an association is
present.

Replicates on which the coefficient cannot be computed (for instance, a
resample in which a variable is constant or loses a category) are
dropped with a warning naming the number kept; if fewer than half
survive, an error is raised. In `correlation()`, this warning is shown
for the first pair only, as for every other warning it raises. Without
`partial`, the `winsorize` and `ranktransform` transformations are
applied once, to the full data, before resampling.

With `partial = TRUE`, each resample is partialled again (the `cluster`
column is never a covariate), then winsorized and rank transformed if
requested. Rows that enter neither the regressions nor the coefficient
are not resampled. This is slower than a bootstrap without `partial`.

The cluster bootstrap (`cluster`) resamples whole clusters, so the
dependence within a cluster (repeated measures of one participant, say)
is kept intact. Its accuracy is driven by the number of clusters, not
the number of rows: a warning is raised below 20 clusters, and very
unequal cluster sizes lower the coverage of the interval (Davison &
Hinkley, 1997, section 3.8, pp. 100-102; Field & Welsh, 2007, section
3.3, p. 383, whose cluster bootstrap this is). Giving each row its own
cluster, numbered in row order, reproduces the plain bootstrap's
replicates (the result is still labelled `"cluster-bootstrap"` and the
fewer-than-20-clusters warning applies).

In `correlation()` with `p_adjust = "holm"` (the default) or
`"bonferroni"`, adjusted p-values cannot fall below
`2 * m / (iterations + 1)` for `m` pairs, so with many pairs raise
`iterations` (to at least `2 * m / alpha` for a threshold `alpha`) or
use `p_adjust = "none"`; the other adjustment methods have a lower
floor, but never below `2 / (iterations + 1)`. Hoeffding's D and
Shepherd's Pi are slow under bootstrap: each replicate recomputes a
statistic quadratic in the number of rows, or an inner 1000-sample
outlier bootstrap.

## References

- Bakdash, J. Z., & Marusich, L. R. (2017). Repeated measures
  correlation. Frontiers in Psychology, 8, 456.

- Davison, A. C., & Hinkley, D. V. (1997). Bootstrap methods and their
  application. Cambridge University Press.

- Efron, B., & Tibshirani, R. J. (1993). An introduction to the
  bootstrap. Chapman & Hall.

- Field, C. A., & Welsh, A. H. (2007). Bootstrapping clustered data.
  Journal of the Royal Statistical Society: Series B, 69(3), 369-390.

- Boudt, K., Cornelissen, J., & Croux, C. (2012). The Gaussian rank
  correlation estimator: robustness properties. Statistics and
  Computing, 22(2), 471-483.

- Bhushan, N., Mohnert, F., Sloot, D., Jans, L., Albers, C., & Steg, L.
  (2019). Using a Gaussian graphical model to explore relationships
  between items and variables in environmental psychology research.
  Frontiers in psychology, 10, 1050.

- van Doorn, J., Ly, A., Marsman, M., & Wagenmakers, E.-J. (2018).
  Bayesian inference for Kendall's rank correlation coefficient. The
  American Statistician, 72(4), 303-308.
  [doi:10.1080/00031305.2016.1264998](https://doi.org/10.1080/00031305.2016.1264998)

- Bishara, A. J., & Hittner, J. B. (2017). Confidence intervals for
  correlations when data are not normal. Behavior research methods,
  49(1), 294-309.

- Schmidt, F. L., & Hunter, J. E. (2015). Methods of meta-analysis:
  Correcting error and bias in research findings (3rd ed.). SAGE.
  [doi:10.4135/9781483398105](https://doi.org/10.4135/9781483398105)

- Fieller, E. C., Hartley, H. O., & Pearson, E. S. (1957). Tests for
  rank correlation coefficients. I. Biometrika, 44(3/4), 470-481.

- Langfelder, P., & Horvath, S. (2012). Fast R functions for robust
  correlations and hierarchical clustering. Journal of statistical
  software, 46(11).

- Blomqvist, N. (1950). On a measure of dependence between two random
  variables,Annals of Mathematical Statistics,21, 593–600

- Somers, R. H. (1962). A new asymmetric measure of association for
  ordinal variables. American Sociological Review. 27 (6).

## Examples

``` r
library(correlation)
data(iris)

results <- correlation(iris)

results
#> # Correlation Matrix (pearson-method)
#> 
#> Parameter1   |   Parameter2 |     r |         95% CI | t(148) |         p
#> -------------------------------------------------------------------------
#> Sepal.Length |  Sepal.Width | -0.12 | [-0.27,  0.04] |  -1.44 | 0.152    
#> Sepal.Length | Petal.Length |  0.87 | [ 0.83,  0.91] |  21.65 | < .001***
#> Sepal.Length |  Petal.Width |  0.82 | [ 0.76,  0.86] |  17.30 | < .001***
#> Sepal.Width  | Petal.Length | -0.43 | [-0.55, -0.29] |  -5.77 | < .001***
#> Sepal.Width  |  Petal.Width | -0.37 | [-0.50, -0.22] |  -4.79 | < .001***
#> Petal.Length |  Petal.Width |  0.96 | [ 0.95,  0.97] |  43.39 | < .001***
#> 
#> p-value adjustment method: Holm (1979)
#> Observations: 150
summary(results)
#> # Correlation Matrix (pearson-method)
#> 
#> Parameter    | Petal.Width | Petal.Length | Sepal.Width
#> -------------------------------------------------------
#> Sepal.Length |     0.82*** |      0.87*** |       -0.12
#> Sepal.Width  |    -0.37*** |     -0.43*** |            
#> Petal.Length |     0.96*** |              |            
#> 
#> p-value adjustment method: Holm (1979)
summary(results, redundant = TRUE)
#> # Correlation Matrix (pearson-method)
#> 
#> Parameter    | Sepal.Length | Sepal.Width | Petal.Length | Petal.Width
#> ----------------------------------------------------------------------
#> Sepal.Length |              |       -0.12 |      0.87*** |     0.82***
#> Sepal.Width  |        -0.12 |             |     -0.43*** |    -0.37***
#> Petal.Length |      0.87*** |    -0.43*** |              |     0.96***
#> Petal.Width  |      0.82*** |    -0.37*** |      0.96*** |            
#> 
#> p-value adjustment method: Holm (1979)

# pipe-friendly usage with  grouped dataframes from {dplyr} package
iris |>
  correlation(select = "Petal.Width", select2 = "Sepal.Length")
#> # Correlation Matrix (pearson-method)
#> 
#> Parameter1  |   Parameter2 |    r |       95% CI | t(148) |         p
#> ---------------------------------------------------------------------
#> Petal.Width | Sepal.Length | 0.82 | [0.76, 0.86] |  17.30 | < .001***
#> 
#> p-value adjustment method: Holm (1979)
#> Observations: 150

# Grouped dataframe
# grouped correlations
iris |>
  datawizard::data_group(Species) |>
  correlation()
#> # Correlation Matrix (pearson-method)
#> 
#> Group      |   Parameter1 |   Parameter2 |    r |        95% CI | t(48) |         p
#> -----------------------------------------------------------------------------------
#> setosa     | Sepal.Length |  Sepal.Width | 0.74 | [ 0.59, 0.85] |  7.68 | < .001***
#> setosa     | Sepal.Length | Petal.Length | 0.27 | [-0.01, 0.51] |  1.92 | 0.202    
#> setosa     | Sepal.Length |  Petal.Width | 0.28 | [ 0.00, 0.52] |  2.01 | 0.202    
#> setosa     |  Sepal.Width | Petal.Length | 0.18 | [-0.11, 0.43] |  1.25 | 0.217    
#> setosa     |  Sepal.Width |  Petal.Width | 0.23 | [-0.05, 0.48] |  1.66 | 0.208    
#> setosa     | Petal.Length |  Petal.Width | 0.33 | [ 0.06, 0.56] |  2.44 | 0.093    
#> versicolor | Sepal.Length |  Sepal.Width | 0.53 | [ 0.29, 0.70] |  4.28 | < .001***
#> versicolor | Sepal.Length | Petal.Length | 0.75 | [ 0.60, 0.85] |  7.95 | < .001***
#> versicolor | Sepal.Length |  Petal.Width | 0.55 | [ 0.32, 0.72] |  4.52 | < .001***
#> versicolor |  Sepal.Width | Petal.Length | 0.56 | [ 0.33, 0.73] |  4.69 | < .001***
#> versicolor |  Sepal.Width |  Petal.Width | 0.66 | [ 0.47, 0.80] |  6.15 | < .001***
#> versicolor | Petal.Length |  Petal.Width | 0.79 | [ 0.65, 0.87] |  8.83 | < .001***
#> virginica  | Sepal.Length |  Sepal.Width | 0.46 | [ 0.20, 0.65] |  3.56 | 0.003**  
#> virginica  | Sepal.Length | Petal.Length | 0.86 | [ 0.77, 0.92] | 11.90 | < .001***
#> virginica  | Sepal.Length |  Petal.Width | 0.28 | [ 0.00, 0.52] |  2.03 | 0.048*   
#> virginica  |  Sepal.Width | Petal.Length | 0.40 | [ 0.14, 0.61] |  3.03 | 0.012*   
#> virginica  |  Sepal.Width |  Petal.Width | 0.54 | [ 0.31, 0.71] |  4.42 | < .001***
#> virginica  | Petal.Length |  Petal.Width | 0.32 | [ 0.05, 0.55] |  2.36 | 0.045*   
#> 
#> p-value adjustment method: Holm (1979)
#> Observations: 50

# selecting specific variables for correlation
data(mtcars)
mtcars |>
  datawizard::data_group(am) |>
  correlation(select = c("cyl", "wt"), select2 = "hp")
#> # Correlation Matrix (pearson-method)
#> 
#> Group | Parameter1 | Parameter2 |    r |       95% CI |    t | df |         p
#> -----------------------------------------------------------------------------
#> 0     |        cyl |         hp | 0.85 | [0.64, 0.94] | 6.53 | 17 | < .001***
#> 0     |         wt |         hp | 0.68 | [0.33, 0.87] | 3.82 | 17 | 0.001**  
#> 1     |        cyl |         hp | 0.90 | [0.69, 0.97] | 6.87 | 11 | < .001***
#> 1     |         wt |         hp | 0.81 | [0.48, 0.94] | 4.66 | 11 | < .001***
#> 
#> p-value adjustment method: Holm (1979)
#> Observations: 13-19

# supplying custom variable names
correlation(anscombe, select = c("x1", "x2"), rename = c("var1", "var2"))
#> # Correlation Matrix (pearson-method)
#> 
#> Parameter1 | Parameter2 | r |       95% CI | t(9) |         p
#> -------------------------------------------------------------
#> var1       |       var2 | 1 | [1.00, 1.00] |  Inf | < .001***
#> 
#> p-value adjustment method: Holm (1979)
#> Observations: 11

# automatic selection of correlation method
correlation(mtcars[-2], method = "auto")
#> # Correlation Matrix (auto-method)
#> 
#> Parameter1 | Parameter2 |     r |         95% CI | t(30) |         p
#> --------------------------------------------------------------------
#> mpg        |       disp | -0.85 | [-0.92, -0.71] | -8.75 | < .001***
#> mpg        |         hp | -0.78 | [-0.89, -0.59] | -6.74 | < .001***
#> mpg        |       drat |  0.68 | [ 0.44,  0.83] |  5.10 | < .001***
#> mpg        |         wt | -0.87 | [-0.93, -0.74] | -9.56 | < .001***
#> mpg        |       qsec |  0.42 | [ 0.08,  0.67] |  2.53 | 0.222    
#> mpg        |         vs |  0.66 | [ 0.41,  0.82] |  4.86 | < .001***
#> mpg        |         am |  0.60 | [ 0.32,  0.78] |  4.11 | 0.007**  
#> mpg        |       gear |  0.48 | [ 0.16,  0.71] |  3.00 | 0.097    
#> mpg        |       carb | -0.55 | [-0.75, -0.25] | -3.62 | 0.021*   
#> disp       |         hp |  0.79 | [ 0.61,  0.89] |  7.08 | < .001***
#> disp       |       drat | -0.71 | [-0.85, -0.48] | -5.53 | < .001***
#> disp       |         wt |  0.89 | [ 0.78,  0.94] | 10.58 | < .001***
#> disp       |       qsec | -0.43 | [-0.68, -0.10] | -2.64 | 0.197    
#> disp       |         vs | -0.71 | [-0.85, -0.48] | -5.53 | < .001***
#> disp       |         am | -0.59 | [-0.78, -0.31] | -4.02 | 0.009**  
#> disp       |       gear | -0.56 | [-0.76, -0.26] | -3.66 | 0.020*   
#> disp       |       carb |  0.39 | [ 0.05,  0.65] |  2.35 | 0.303    
#> hp         |       drat | -0.45 | [-0.69, -0.12] | -2.75 | 0.170    
#> hp         |         wt |  0.66 | [ 0.40,  0.82] |  4.80 | 0.001**  
#> hp         |       qsec | -0.71 | [-0.85, -0.48] | -5.49 | < .001***
#> hp         |         vs | -0.72 | [-0.86, -0.50] | -5.73 | < .001***
#> hp         |         am | -0.24 | [-0.55,  0.12] | -1.37 | > .999   
#> hp         |       gear | -0.13 | [-0.45,  0.23] | -0.69 | > .999   
#> hp         |       carb |  0.75 | [ 0.54,  0.87] |  6.21 | < .001***
#> drat       |         wt | -0.71 | [-0.85, -0.48] | -5.56 | < .001***
#> drat       |       qsec |  0.09 | [-0.27,  0.43] |  0.50 | > .999   
#> drat       |         vs |  0.44 | [ 0.11,  0.68] |  2.69 | 0.187    
#> drat       |         am |  0.71 | [ 0.48,  0.85] |  5.57 | < .001***
#> drat       |       gear |  0.70 | [ 0.46,  0.84] |  5.36 | < .001***
#> drat       |       carb | -0.09 | [-0.43,  0.27] | -0.50 | > .999   
#> wt         |       qsec | -0.17 | [-0.49,  0.19] | -0.97 | > .999   
#> wt         |         vs | -0.55 | [-0.76, -0.26] | -3.65 | 0.020*   
#> wt         |         am | -0.69 | [-0.84, -0.45] | -5.26 | < .001***
#> wt         |       gear | -0.58 | [-0.77, -0.29] | -3.93 | 0.011*   
#> wt         |       carb |  0.43 | [ 0.09,  0.68] |  2.59 | 0.205    
#> qsec       |         vs |  0.74 | [ 0.53,  0.87] |  6.11 | < .001***
#> qsec       |         am | -0.23 | [-0.54,  0.13] | -1.29 | > .999   
#> qsec       |       gear | -0.21 | [-0.52,  0.15] | -1.19 | > .999   
#> qsec       |       carb | -0.66 | [-0.82, -0.40] | -4.76 | 0.001**  
#> vs         |         am |  0.17 | [-0.19,  0.49] |  0.94 | > .999   
#> vs         |       gear |  0.21 | [-0.15,  0.52] |  1.15 | > .999   
#> vs         |       carb | -0.57 | [-0.77, -0.28] | -3.80 | 0.015*   
#> am         |       gear |  0.79 | [ 0.62,  0.89] |  7.16 | < .001***
#> am         |       carb |  0.06 | [-0.30,  0.40] |  0.32 | > .999   
#> gear       |       carb |  0.27 | [-0.08,  0.57] |  1.56 | > .999   
#> 
#> p-value adjustment method: Holm (1979)
#> Observations: 32

# bootstrap confidence intervals, and a cluster bootstrap
correlation(iris[1:4], bootstrap = TRUE, iterations = 200)
#> # Correlation Matrix (pearson-method)
#> 
#> Parameter1   |   Parameter2 |     r |       SE |         95% CI | t | df |     p
#> --------------------------------------------------------------------------------
#> Sepal.Length |  Sepal.Width | -0.12 |     0.08 | [-0.28,  0.03] |   |    | 0.139
#> Sepal.Length | Petal.Length |  0.87 |     0.02 | [ 0.83,  0.91] |   |    | 0.060
#> Sepal.Length |  Petal.Width |  0.82 |     0.02 | [ 0.77,  0.86] |   |    | 0.060
#> Sepal.Width  | Petal.Length | -0.43 |     0.07 | [-0.56, -0.28] |   |    | 0.060
#> Sepal.Width  |  Petal.Width | -0.37 |     0.07 | [-0.48, -0.22] |   |    | 0.060
#> Petal.Length |  Petal.Width |  0.96 | 5.23e-03 | [ 0.95,  0.97] |   |    | 0.060
#> 
#> p-value adjustment method: Holm (1979)
#> Confidence intervals: percentile bootstrap (200 iterations)
#> Observations: 150
iris$id <- rep(1:30, 5)
correlation(iris, select = c("Sepal.Length", "Petal.Length"), cluster = "id", iterations = 200)
#> # Correlation Matrix (pearson-method)
#> 
#> Parameter1   |   Parameter2 |    r |   SE |       95% CI | t | df |       p
#> ---------------------------------------------------------------------------
#> Sepal.Length | Petal.Length | 0.87 | 0.02 | [0.84, 0.90] |   |    | 0.010**
#> 
#> p-value adjustment method: Holm (1979)
#> Confidence intervals: percentile cluster bootstrap (200 iterations)
#> Observations: 150
```
