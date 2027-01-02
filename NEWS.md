# correlation (devel)

## New features

- `cor_test()` and `correlation()` gain `bootstrap`, `iterations`, and
  `cluster` arguments. With `bootstrap = TRUE`, the confidence interval,
  standard error (new `SE` column), and p-value of every non-Bayesian
  correlation method come from a percentile bootstrap over resampled rows;
  `cluster` names a column whose whole clusters are resampled instead, for
  dependent rows such as repeated measures. The p-value is the achieved
  significance level of the bootstrap distribution for a zero coefficient
  and is `NA` for distance correlation and Hoeffding's D, whose bootstrap
  cannot test independence (#14, #167, #168).

- The bootstrap and cluster bootstrap now work with `partial = TRUE`. Each
  resample is partialled again (#63).

- Shepherd's pi results have a new `n_Outliers` column, the number of pairs
  removed as outliers (#267).

## Changes

- `cor_test()` now stops when `x` or `y` is an unordered factor or a text
  column with three or more values (text that holds only numbers is exempt).
  Their integer codes, and so the coefficient, depended on the order of the
  levels. Use `correlation(include_factors = TRUE)` to dummy-code them, or an
  ordered factor (#419).

- The help page of `display()` now lists the usage of the `easycorrelation`
  method. `cor_lower()`, `cor_smooth()`, `cor_sort()`, `cor_text()`, and
  `visualisation_recipe()` for correlation matrices now document their return
  value (#252).

- The plot of `visualisation_recipe()` for `cor_test()` shows the density of
  each variable at the top and right of the scatter plot when the ggside
  package is installed. ggside needs an explicit `orientation` for layers
  with one mapped aesthetic (jtlandis/ggside#31) (#298).

- `cor_sort()` now sorts non-redundant correlation matrices, such as
  `summary(correlation(data))`. The missing triangle is completed, the
  variables are sorted, and the result keeps the non-redundant layout, with
  its p-values and confidence intervals (#298).

- New `z_fisher_se()` returns the standard error of Fisher's z' for Pearson,
  Spearman (`sqrt(1.06 / (n - 3))`) and Kendall (`sqrt(0.437 / (n - 4))`)
  correlations (Fieller et al., 1957; Zar, 2014). `cor_to_ci()` uses it. A
  simulation (bivariate normal, rho = 0.5, 2000 replications, seed 298) gave
  95% interval coverage of 0.948 (Spearman) and 0.935 (Kendall) at n = 20,
  and 0.951 for both at n = 50, with this standard error. The Pearson formula
  `1 / sqrt(n - 3)` gave 0.940 and 0.993 at n = 20, and 0.943 and 0.996 at
  n = 50. The default of `cor_test()` already used the Fieller standard error
  and stays unchanged (#298).

- `cor_to_ci()` with `method = "kendall"` and `correction = "bw"` used the
  Pearson formula. It now uses `sqrt(0.437 / (n - 4))`, as Bonett and Wright
  (2000) propose for Kendall (#298).

- `cor_to_pcor()` for `correlation()` output and its `summary()` now uses
  n - 2 - k degrees of freedom for the t-test and n - k for the Fisher z
  confidence interval, where k is the number of controlled variables. For
  Pearson correlations, the result matches `correlation(partial = TRUE)` and
  `ppcor::pcor.test()`. For Spearman correlations, it matches only
  `ppcor::pcor.test()`. Previously the degrees of freedom were n - 2.
  `summary()` output also gains the updated `df_error` attribute (#197).

- `cor_test()` and `correlation()` with `method = "kendall"` and
  `bayesian = TRUE` now compute a Bayesian Kendall's tau (van Doorn et al.,
  2018), instead of a Bayesian Pearson correlation of the raw data (#224).

- Documentation was updated and corrected in several places.

- `cor_sort()` gains a `na_action` argument, controlling how undefined
  correlations (which arise when two variables were never observed together) are
  handled when computing the ordering. Defaults to `"infer"`, which estimates
  them from the variables observed with both members of the pair (the
  maximum-entropy positive-definite completion). The sorted matrix that is
  returned keeps its `NA` values.

- `cor_test()` and `correlation()` with `method = "auto"` now compute a
  Pearson correlation (the phi coefficient) for two dichotomous variables,
  instead of a tetrachoric correlation. This changes the results for such
  pairs, for example the dummy-coded factor levels that
  `correlation(..., include_factors = TRUE)` creates (#390).

## Bug Fixes

- `visualisation_recipe()` and `plot()` now respect `show_text = FALSE` for
  correlation matrices and `show_text = "text"` or `"label"` for `cor_test()`
  results. Both were ignored. The help documents the arguments passed through
  `...` (#275).

- `cor_test()` and `correlation()` with `method = "polychoric"` gave wrong
  estimates for factors with different numbers of levels when the table had
  empty cells, because psych's continuity correction of 0.5 was added without
  rescaling the table (0.76 instead of 0.86 for the iris example in the help).
  Some of these tables stopped with an error. The estimate now matches
  `polycor::polychor()` (#404).

- `cor_test()` and `correlation()` with `method = "shepherd"` gave wrong
  estimates when `x` or `y` had missing values, because outliers were removed
  from the wrong rows. With a tibble, they gave an error (#410).

- `cor_text()` now formats the statistic from Kendall correlation results (#403).

- `correlation()` now says it needs at least two numeric variables, and names
  any non-numeric columns it dropped, instead of `object 'params' not found`
  (#420).

- `correlation()` with `data2`, or with `select` and `select2`, now computes
  only the pairs between the two sets, as documented. Previously, it also
  computed the pairs within `data` and within `data2` and dropped them
  afterwards, so methods that cannot fit those pairs failed. For example,
  `method = "biserial"` failed when `data` had two or more continuous
  variables. With `multilevel = TRUE` and `partial = FALSE`, every pair is
  still computed, because the conversion back to correlations needs them. With
  `method = "auto"`, the coefficient column is now named after the methods of
  the pairs that are returned, for example `rho` when all of them are
  point-biserial, where it could be `r` before (#372).

- `correlation()` with `method = "polychoric"`, `"biserial"` or
  `"pointbiserial"` now keeps an unordered factor in `data2` whenever it would
  keep the same factor in `data`. Previously, it returned no rows for it, and
  with polychoric it could return the correlation between that factor and
  another `data2` variable as if it were a pair across `data` and `data2`.
  Because the set of returned pairs changes, the adjusted p-values of the other
  pairs can change.

- `cor_test()` and `correlation()` gave wrong p-values and confidence intervals
  for biserial, tetrachoric, polychoric and polyserial correlations. The
  intervals were usually too narrow and the p-values too small, and a biserial
  above 1 gave `NaN` intervals. The `t`, `df_error` and p-value now test the
  Pearson correlation of the observed variables (the point-biserial, or the
  category codes), which is zero exactly when the corrected correlation is.
  Biserial intervals are the point-biserial interval scaled like the estimate,
  kept within -1 and 1; the others are Fisher-z intervals from the standard
  error of `polycor`. Tetrachoric and polychoric correlations now need
  `polycor`, where `psych` was enough before. The estimates and the names of
  the output columns do not change (#181).

- `cor_test()` and `correlation()` with `partial = TRUE` now test partial
  correlations with n - 2 - k degrees of freedom, where k is the number of
  covariate parameters (a factor covariate counts one per level after the
  first). Previously, they used n - 2, as if there were no covariates, so
  two-sided p-values were too small and confidence intervals too narrow. For
  example, `correlation(mtcars[1:4], partial = TRUE)` reported 30 degrees of
  freedom instead of 28. This affects the Pearson, Gaussian rank, biweight, percentage
  bend, Blomqvist and gamma methods. For Pearson with complete data, the
  t-value and unadjusted p-value now match `ppcor` and the coefficient test
  of `lm()`. Spearman, Kendall, Bayesian and multilevel partial correlations
  are unchanged, as are bootstrapped intervals (#181).

- `cor_sort()` no longer fails with `NA/NaN/Inf in foreign function call` when
  the matrix contains undefined correlations.

- `cor_sort()` no longer mistakes a redundant matrix containing undefined
  correlations for a non-redundant one.

- `cor_test()` works again when `x` and `y` are the same variable (not yet for
  partial or multilevel correlations).

- `cormatrix_to_excel()` now works correctly with openxlsx2 v1.16+. Fixed
  conditional formatting rule ordering to accommodate openxlsx2's new waterfall
  strategy (#361).

- Fixed issue in `correlation()` when using `method = "auto"` if there is missing
  data.

- `correlation()` and `cor_test()` now direct `partial = "semi"` requests to
  `cor_to_spcor()` and document the logical values accepted by `partial` (#355).

- `cor_test()` and `correlation()` now respect the `ci` argument when
  `bayesian = TRUE`. Previously, credible intervals were always 95% (#382).

- If the dichotomous variable is a factor, `correlation()` with
  `method = "biserial"` or `method = "pointbiserial"` now works. Previously,
  the function split the factor into one column per level and then failed with
  an error (#180).

- `correlation()` now converts ordered factors to the ranks of their levels, as
  `cor_test()` does, instead of splitting them into one dummy variable per
  level. Unordered factors are still dummy-coded (#236).

- If the data have one numeric and one ordered variable,
  `correlation(method = "polychoric")` no longer fails. With more variables, it
  no longer returns partial correlations for pairs that include a numeric
  variable. Each pair now gets the same polyserial or polychoric correlation as
  `cor_test()` (#261).

- `cor_test()` and `correlation()` now pass `exact` to `stats::cor.test()`, to
  get exact p-values for Spearman and Kendall correlations (#279).

- Fixed `correlation()` dropping factors in `data2` or `select2` when
  `include_factors = TRUE` (#277, #292).

- Fixed `correlation()` dropping or mislabeling pairs when `data` and `data2`
  share a column name. The column in `data2` is now renamed (e.g. `x.1`).

- Subsetting a correlation matrix from `summary()` now keeps its attributes, so
  significance stars are still shown (#26).

- Fixed `correlation()` with `multilevel = TRUE` for `select2`, `data2`, and
  grouped data. The `Method` column now shows the requested method (#207).

- `cor_test()` and `correlation()` with `method = "auto"` now compute a
  Spearman correlation when an ordered factor with three or more levels is
  paired with a numeric or logical variable, a factor with two levels, or
  another ordered factor. Previously, these pairs did not get the polychoric
  correlation that the documentation described, so earlier results used a
  different method than documented. For partial and Bayesian correlations,
  `"auto"` does not use Spearman (#260).

- `correlation()` with `partial_bayesian = TRUE` now computes full Bayesian
  partial correlations, as `cor_test()` does. Previously, the argument was
  ignored: the variables were partialled out with frequentist regressions, or
  not at all when `partial = FALSE` (#301).

- `cor_test()` and `correlation()` with `method = "biweight"` or
  `method = "tetrachoric"` now compute the p-value and confidence interval
  from the number of complete pairs. Previously, they used the number of rows,
  so with missing values the p-values were too small and the confidence
  intervals too narrow.

# correlation 0.8.8

- `correlation()` gains a `missing=` argument, similar to `stats::cor(use=)`, for controlling how missing data is handled.

- `correlation()` converts numeric input variables automatically into factors when `method = "polychoric"`.

# correlation 0.8.7

- The `format()` method for objects of class `easycormatrix` gets a `zap_small`
  argument, to round very small numbers.

- `cor_sort()` can now deal with non-square matrices.

- Updated required R version to >= 4.1.0 (released May 2021) to pass CRAN checks
  on documentation

# correlation 0.8.6

- Fix CRAN check issues.

# correlation 0.8.5

- New `cormatrix_to_excel()` function for exporting correlation matrices to Excel with color formatting.
- This release changes the licensing model of `{correlation}` to an MIT license.

# correlation 0.8.4

- Minor improvements and code revisions due to changes in other packages.

- Default color scheme for correlation matrices switched to use red for negative
  values and blue for positive values.

# correlation 0.8.3

## Breaking Changes

- `distance_mahalanobis()` is deprecated. Use `performance::check_outliers(method = "mahalanobis_robust")` instead.

- The minimum needed R version has been bumped to `3.6`.

## Minor Changes

- Fixes breakages caused by updates to *parameters* package (#269).

- The visualization recipe (plots) for redundant correlation matrices was
  improved, so self-correlations will no longer be labelled and get a neutral
  color.

- The `print()` method redundant correlation matrices no longer shows the
  diagonal with self-correlations.

# correlation 0.8.2

- Maintenance release for *datawizard* package update.

# correlation 0.8.1

- Maintenance release for *datawizard* package update.

# correlation 0.8.0

## Breaking Changes

- `robust` argument, which was deprecated in favour of `ranktransform` in
  `0.6.1` release, has now been removed.

# correlation 0.7.1

## Bug Fixes

- Bug fix in `plot()` methods

# correlation 0.7.0

## Breaking Changes

- Removes `winsorize()` function, which now lives in `datawizard` package.

## New Features

- New `cor_smooth()` function for smoothing non-positive definite matrices.

## Bug Fixes

- When `data2` was specified `correlation()` was over-correcting for all of the
  combinations of variables in the full x and y tables, rather than in just the
  ones specified (#195).

## Minor Changes

- `correlation()` gains a new argument `rename` to rename variables.

- `simualte_simpson()` function is now re-exported from `bayestestR` package.

- `plot()` for `"easycor_test"` objects now produces an annotated scatter plot.

# correlation 0.6.1

## Breaking Changes

- `simualte_simpson()`: The groups are now named after the pattern `"G_"` (can
  be altered with the `group_prefix` argument).

- `robust` argument deprecated in favour of `ranktransform`.

## New Features

- `correlation` gains two new arguments: `select` and `select2` to select
  specific variables from dataframes to compare (#146).

- `as.matrix` method works for grouped correlations (#148).

- New `as.list` method returns a list of various matrices related to correlation
  analysis (correlation, number of observations, *p*-values, etc.).

## Bug Fixes

- The `0.6.0` release introduced a bug in Winsorized Pearson correlation where
  the missing values were removed from the entire data, instead for each pair
  (#151). This is now fixed.

# correlation 0.6.0

## New Features

- Added `verbose` arguments to some functions, to toggle warnings on/off.

- `cor_test()` (and hence, `correlation()`) now default the `winsorize` argument
  to `.1` when it's set to `TRUE`.

- The `Method` column in output dataframe is now more explicit about the
  correlation method used.

## Bug Fixes

- Winsorization doesn't fail when `NA`s are present (#130).

## Minor Changes

- Fixed CRAN check issues due to changes in dependent packages.

# correlation 0.5.0

## Changes

- Added `winsorize()` function.

- Added `winsorize` argument for Winsorized correlations.

- Added `method = "somers"` to `correlation()`, to compute Somers's Dxy rank
  correlation for binary outcomes.

- New function `display()`, to print output into different formats. Currently,
  only markdown is supported. `print_md()` is an alias for `display(format =
  "markdown")`.

## Bug fixes

- Fix bug in `cor_to_p()` that gave slightly different test statistics.

# correlation 0.4.0

## Changes

- Don't error if less than 3 valid observations
  ([#100](https://github.com/easystats/correlation/issues/100)).

- Add "gaussian" rank method.

- Add "gamma" method.

- Add "hoeffding" method.

- Add "blomqvist" method.

## Bug fixes

- Added `Method` column to Bayesian correlations.

- Fix bug when `robust=TRUE`
  ([#87](https://github.com/easystats/effectsize/issues/87)).

# correlation 0.3.0

## Changes

## Bug fixes

# correlation 0.2.1

## Changes

- Added confidence intervals CI support for Spearman and Kendall (#80)

- Improved documentation (#45, #63)

## Bug fixes

- Removed CI threshold column from `distance_mahalanobis()`

- Fixed bug (#76)

# correlation 0.2.0

## Changes

- Some changes were made.

## Bug fixes

- Some bugs were fixed.

# correlation 0.1.0

## Changes

- Initial CRAN release.

- Add `plot()`-method for `summary()`.

## Bug fixes

- Fixed issue in `correlation()` for some edge cases when `include_factors =
  TRUE`.

- Fixed issue in `correlation()` for correlation coefficients with less than
  four complete pairs of observations (in such cases, `cor_test()` now returns
  `NA` for the confidence intervals).
